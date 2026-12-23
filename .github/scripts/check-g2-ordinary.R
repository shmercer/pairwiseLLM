# Run in isolated scratch storage under the shared socket-denied fixture.
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L, args %in% c("prepare", "execute", "reopen"),
          identical(Sys.getenv("G2_OFFLINE_R_FIXTURE"), "true"))
phase <- args[[1L]]
library(pairwiseLLM)
console <- normalizePath(Sys.getenv("MANAGED_R_CONSOLE"), mustWork = TRUE)
options(pairwisellm.backend = console)
if (phase == "execute") {
  stopifnot(nzchar(Sys.getenv("OPENAI_API_KEY")))
} else {
  stopifnot(!nzchar(Sys.getenv("OPENAI_API_KEY")))
}

check_decisions <- function() {
  reference <- file.path(getwd(), "comparative-decisions.json")
  result_reference <- paste0(reference, ".result.json")
  if (phase == "prepare") {
    source(system.file("examples", "study-handoff", "ordinary-decisions.R",
                       package = "pairwiseLLM", mustWork = TRUE), local = TRUE)
    spec <- ordinary_decisions_spec()
    prepared <- prepare_pairwise_decisions_run(spec, reference = reference, progress = TRUE)
    stopifnot(nrow(prepared$pairs) == 8L, identical(prepared$saved_reference, reference))
    preview <- preview_pairwise(spec, prepared$pairs$backend_pair_uid[[1L]], prepared = TRUE)
    stopifnot(identical(preview$data$availability, "exact"))
    discovery <- list_pairwise_runs(getwd(), progress = TRUE)
    stopifnot(any(discovery$location == reference & discovery$verification == "verified"))
  } else if (phase == "execute") {
    finished <- start_pairwise_decisions_run(reference, progress = TRUE)
    stopifnot(identical(finished$run_status, "completed"))
    Sys.unsetenv("OPENAI_API_KEY")
    cut <- publish_pairwise_decisions_result_cut(reference = reference, progress = TRUE)
    stopifnot(identical(cut$result_reference, result_reference),
              nrow(cut$scientific) == 8L, nrow(pairwise_request_usage(cut)) == 4L)
    saveRDS(list(science = cut$scientific, usage = pairwise_request_usage(cut)), "expected-cut.rds")
  } else {
    expected <- readRDS("expected-cut.rds")
    cut <- import_pairwise_decisions_result_cut(result_reference, progress = TRUE)
    stopifnot(identical(cut$scientific, expected$science),
              identical(pairwise_request_usage(cut), expected$usage))
  }
}

check_cached_live <- function() {
  model <- Sys.getenv("G2_FIXTURE_OPENAI_MODEL")
  stopifnot(nzchar(model))
  reference <- file.path(getwd(), "cache-comparisons.json")
  responses <- data.frame(item_id = c("essay_01", "essay_02"),
    text = c("Plant a maple to shade the path.", "Put a bench by the gate."))
  pairs <- data.frame(pair_id = "park", pair_uid = c("p01", "p02"),
    left_item_id = "essay_01", right_item_id = "essay_02", trait_id = "02",
    source_pair_uid = c(NA_character_, "p01"), repetition_index = c(0L, 1L),
    is_reversal = FALSE, reversal_group = "park-design")
  pairs$presented_order <- rep(list(responses$item_id), 2L)
  if (phase == "prepare") {
    input <- write_pairwise_responses(responses, "cache-essays.jsonl")
    schedule <- write_pairwise_pairs(pairs, "cache-pairs.jsonl")
    criteria <- data.frame(trait_id = "02", name = "Support", description = "Prefer a specific reason.")
    spec <- pairwise_spec("openai", "responses", model, input, criteria, pairs = schedule,
      capture = "full", allow_ties = FALSE,
      execution = pairwise_execution(mode = "bulk_live", explanations = FALSE,
        cache_policy = "explicit", concurrency = 1L),
      generation = pairwise_generation(max_output_tokens = 500L),
      prompt = pairwise_prompt(structured_output = "native", native_mechanism = "openai.responses.text.format",
        cache_breakpoints = list(list(after = "assessment"))))
    stopifnot(dir.create("cache-store", mode = "0700"))
    prepare_pairwise_live(spec, "cache-comparisons", "cache-store", reference, progress = TRUE)
    preview <- preview_pairwise_live(reference, "p01")
    before <- pairwise_live_status(reference)
    stopifnot(identical(preview$availability, "exact"), identical(preview$model, model),
              before$data$untouched_original_requests == 2L, before$data$results == 0L)
  } else if (phase == "execute") {
    checkpoint <- resume_pairwise_live_run(reference, progress = TRUE, max_new_requests = 1L)
    stopifnot(checkpoint$data$untouched_original_requests == 1L, checkpoint$data$results == 1L)
    finished <- resume_pairwise_live_run(reference, progress = TRUE)
    stopifnot(identical(finished$run_status, "completed"), finished$data$attempts == 2L)
  } else {
    opened <- read_pairwise_live_run(reference, pairs, progress = TRUE)
    usage <- pairwise_request_usage(opened)
    stopifnot(identical(opened$scientific$status, c("accepted", "accepted")),
              nrow(usage) == 2L, !anyDuplicated(usage$attempt_id),
              sum(usage$cache_read_tokens, na.rm = TRUE) == 1024,
              sum(usage$cache_write_tokens, na.rm = TRUE) == 1024)
  }
}

if (identical(Sys.getenv("G2_FIXTURE_DECISIONS"), "true")) {
  check_decisions()
} else {
  check_cached_live()
}
