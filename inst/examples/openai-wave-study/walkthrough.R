# Run one phase at a time; keep the directory and both saved references.
library(pairwiseLLM)
a <- commandArgs(trailingOnly = TRUE)
stopifnot(length(a) == 2L)
root <- normalizePath(a[[1L]], mustWork = TRUE)
phase <- a[[2L]]
f <- function(x) file.path(root, x)
if (phase == "prepare") {
  responses <- data.frame(item_id = c("01", "02"), text = c(
    "Add a shaded bench near the bus stop so riders can rest in summer.",
    "Move the bus timetable closer to the entrance so riders can find it."
  ))
  criteria <- data.frame(trait_id = "clarity", name = "Clarity",
                         description = "Which proposal explains its practical benefit more clearly?")
  schedule <- data.frame(pair_id = "p1", pair_uid = c("001", "002", "003"),
    trait_id = "clarity", left_item_id = "01", right_item_id = "02",
    source_pair_uid = c(NA_character_, "001", "001"), repetition_index = c(0L, 0L, 1L),
    is_reversal = c(FALSE, TRUE, FALSE))
  schedule$presented_order <- list(c("01", "02"), c("02", "01"), c("01", "02"))
  write_pairwise_responses(responses, f("responses.jsonl"))
  write_pairwise_pairs(schedule, f("pairs.jsonl"))
  spec <- pairwise_spec("openai", "responses", "gpt-6-luna", input = f("responses.jsonl"),
    pairs = f("pairs.jsonl"), criteria = criteria,
    prompt = pairwise_prompt(preset = "pairwise_forced_choice", structured_output = "native",
                             native_mechanism = "openai.responses.text.format"),
    generation = pairwise_generation(max_output_tokens = 2048L),
    execution = pairwise_execution(mode = "batch_native", grouping = "independent",
                                   explanations = FALSE, cache_policy = "off"),
    capture = "full", allow_ties = FALSE, base_dir = root)
  prepared <- prepare_pairwise_batch(spec, schedule, "invented-bus-stop", f("store"),
                                    backend_pin = "openai_comparative_wave_retry")
  saveRDS(list(reference = prepared$reference, schedule = schedule), f("preparation.rds"))
  print(pairwise_batch_status(prepared$reference)$data$batch)
  quit(save = "no")
}
saved <- readRDS(f("preparation.rds"))
ref <- saved$reference
publish <- function(name) {
  x <- import_pairwise_batch_results(saved$schedule, ref$run_id, ref$store, ref$source_manifest_sha256)
  cut <- verify_pairwise_batch_result_cut(ref, x$provenance$manifest$bundle_id)
  saveRDS(cut, f(paste0(name, ".rds")))
  x
}
collect <- function(...) collect_pairwise_batch(ref, credential = "ordinary", progress = TRUE,
  wait_seconds = 4, poll_interval_seconds = 0.1, ...)
if (phase == "submit") {
  print(submit_pairwise_batch(ref)$data$batch)
} else if (phase == "partial") {
  print(collect()$data$batch) # Default collection does not dispatch a later wave.
  x <- publish("partial-cut")
  print(x$scientific[, c("pair_uid", "status")])
} else if (phase == "wait") {
  collect_pairwise_batch(ref, credential = "ordinary", progress = TRUE, wait_seconds = 60)
} else if (phase == "reopen") {
  x <- import_pairwise_batch_results(saved$schedule, reference = ref,
                                      result_cut = readRDS(f("partial-cut.rds")))
  print(x$scientific[, c("pair_uid", "status")])
  print(pairwise_batch_coverage(saved$schedule, x))
} else if (phase == "advance") {
  print(collect(advance_waves = TRUE)$data$batch) # Explicit bounded authorization.
} else if (phase == "original") {
  collect()
  x <- publish("original-cut")
  print(x$scientific[, c("pair_uid", "status")])
} else if (phase == "inspect") {
  inspection <- retry_pairwise_batch(ref, readRDS(f("original-cut.rds")), inspect = TRUE)
  print(inspection[, c("pair_uid", "eligible", "dispatch_ready", "reason")])
} else if (phase == "retry") {
  # Inspection above establishes which original occurrence is safe to retry.
  print(retry_pairwise_batch(ref, readRDS(f("original-cut.rds")), pair_uids = "002"))
} else if (phase == "final") {
  resume_pairwise_batch(ref)
  collect()
  publish("final-cut")
} else if (phase %in% c("analyze-original", "analyze-final")) {
  cut_name <- if (phase == "analyze-original") "original-cut.rds" else "final-cut.rds"
  x <- import_pairwise_batch_results(saved$schedule, reference = ref,
                                      result_cut = readRDS(f(cut_name)))
  print(x$scientific[, c("pair_uid", "status", "winner_id")])
  coverage <- tryCatch(pairwise_batch_coverage(saved$schedule, x), error = identity)
  if (inherits(coverage, "error")) {
    cat("Plan-level coverage unavailable:", conditionMessage(coverage), "\n")
  } else print(coverage)
  print(build_bt_data(x$model))
  usage <- pairwise_request_usage(x)
  print(usage)
  print(pairwise_request_usage_summary(usage))
  saveRDS(list(imported = x, usage = usage), f(paste0(phase, ".rds")))
} else stop("Unknown phase")
