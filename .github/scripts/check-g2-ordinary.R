# Run in isolated scratch storage under the shared socket-denied fixture.
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L, args %in% c("prepare", "execute", "reopen"),
          identical(Sys.getenv("G2_OFFLINE_R_FIXTURE"), "true"))
phase <- args[[1L]]
library(pairwiseLLM)
console <- normalizePath(Sys.getenv("MANAGED_R_CONSOLE"), mustWork = TRUE)
options(pairwisellm.backend = NULL)
Sys.unsetenv("PAIRWISELLM_BACKEND")
Sys.setenv(PATH = paste(dirname(console), Sys.getenv("PATH"), sep = .Platform$path.sep))
setup <- check_setup(quiet = TRUE, details = TRUE)
stopifnot(identical(setup$build$status, "verified"),
          identical(normalizePath(setup$backend$executable), console))
gemini_mode <- Sys.getenv("G2_FIXTURE_GEMINI_MODE")
key <- if (nzchar(gemini_mode)) "GOOGLE_API_KEY" else "OPENAI_API_KEY"
if (phase == "execute") {
  stopifnot(nzchar(Sys.getenv(key)))
} else {
  stopifnot(!nzchar(Sys.getenv(key)))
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
    expired <- tryCatch(start_pairwise_decisions_run(reference, timeout = 0.001, progress = FALSE),
                        error = identity)
    stopifnot(inherits(expired, "pairwisellm_backend_timeout"), identical(expired$reference, reference),
              !pairwise_decisions_status(reference)$start_requested)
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

check_gemini_cache <- function(mode) {
  stopifnot(mode %in% c("live", "bulk_live", "batch_native"))
  batch <- mode == "batch_native"
  model <- "gemini-compatible-synthetic-vnext"
  store <- file.path(getwd(), "gemini-cache-store")
  reference <- file.path(getwd(), "gemini-cache-run.json")
  run_id <- "gemini-cache-comparisons"
  responses <- data.frame(item_id = c("essay_01", "essay_02"),
    text = c("Plant a maple to shade the path.", "Put a bench by the gate."))
  pairs <- data.frame(pair_id = "park", pair_uid = c("p01", "p02"),
    left_item_id = "essay_01", right_item_id = "essay_02", trait_id = "02",
    source_pair_uid = c(NA_character_, "p01"), repetition_index = c(0L, 1L),
    is_reversal = FALSE, reversal_group = "park-design")
  pairs$presented_order <- rep(list(responses$item_id), 2L)
  check_resource <- function(data) {
    usage <- data$gemini_cache_usage
    stopifnot(usage$confirmed_resources == 1L, usage$create_intents == 1L,
      usage$unresolved_creates == 0L, usage$rejected_creates == 0L,
      usage$confirmed_prefix_tokens > 0L, usage$resources_with_usage == 1L,
      usage$estimated_storage_token_seconds > 0, is.null(usage$actual_charge_usd))
  }

  if (phase == "prepare") {
    input <- write_pairwise_responses(responses, "gemini-essays.jsonl")
    schedule <- write_pairwise_pairs(pairs, "gemini-pairs.jsonl")
    criteria <- data.frame(trait_id = "02", name = "Support", description = "Prefer a specific reason.")
    spec <- pairwise_spec("gemini", "models.generate_content", model, input, criteria, pairs = schedule,
      capture = "full", allow_ties = FALSE,
      execution = pairwise_execution(mode = mode, explanations = FALSE,
        cache_policy = "explicit", concurrency = if (!batch) 1L),
      generation = pairwise_generation(max_output_tokens = 500L),
      prompt = pairwise_prompt(structured_output = "native",
        native_mechanism = "gemini.generate_content.response_json_schema",
        cache_breakpoints = list(list(after = "assessment")), gemini_cache_max_creates = 1L))
    if (batch) {
      prepared <- prepare_pairwise_batch(spec, pairs, run_id, store, max_job_requests = 1L, progress = TRUE)
      stopifnot(prepared$data$batch$jobs == 2L, prepared$data$batch$accepted_jobs == 0L,
                is.null(prepared$data$gemini_cache_usage))
      saveRDS(prepared$reference, reference)
      preview <- preview_pairwise(spec, "p01", prepared = TRUE)$data
      expired <- tryCatch(submit_pairwise_batch(prepared$reference, pairs = pairs, progress = FALSE,
        deadline_seconds = 0.001), error = identity)
      stopifnot(inherits(expired, "pairwisellm_backend_timeout"),
                identical(expired$reference, prepared$reference))
      untouched <- pairwise_batch_status(prepared$reference)$data
      stopifnot(untouched$batch$accepted_jobs == 0L, untouched$batch$unresolved_operations == 0L,
                is.null(untouched$gemini_cache_usage))
    } else {
      stopifnot(dir.create(store, mode = "0700"))
      prepared <- prepare_pairwise_live(spec, run_id, store, reference, progress = TRUE)
      stopifnot(prepared$data$untouched_original_requests == 2L, prepared$data$results == 0L,
                is.null(prepared$data$gemini_cache_usage))
      preview <- preview_pairwise_live(reference, "p01")
    }
    cache <- preview$requests[[1L]]$gemini_named_cache
    stopifnot(identical(preview$availability, "exact"), identical(preview$model, model),
              identical(cache$final_provider_wire, "deferred_until_cache_binding"),
              nzchar(cache$protected_prefix$sha256), cache$ttl_seconds > 0L)
  } else if (phase == "execute") {
    if (batch) {
      saved <- readRDS(reference)
      submitted <- submit_pairwise_batch(saved, pairs = pairs, progress = TRUE, deadline_seconds = 120)
      stopifnot(identical(submitted$status, "ok"), submitted$data$batch$accepted_jobs == 2L)
      check_resource(submitted$data)
      complete <- collect_pairwise_batch(saved, pairs = pairs, wait_seconds = 60,
        poll_interval_seconds = 1, advance_waves = TRUE, progress = TRUE)
      stopifnot(complete$data$batch$accepted_jobs == 2L, complete$data$batch$missing_members == 0L,
                !is.null(complete$result_cut))
      check_resource(complete$data)
      saveRDS(complete$result_cut, "gemini-result-cut.rds")
    } else {
      checkpoint <- resume_pairwise_live_run(reference, progress = TRUE, max_new_requests = 1L)
      stopifnot(checkpoint$data$untouched_original_requests == 1L, checkpoint$data$results == 1L)
      complete <- resume_pairwise_live_run(reference, progress = TRUE)
      stopifnot(identical(complete$run_status, "completed"), complete$data$attempts == 2L)
      check_resource(complete$data)
    }
  } else {
    if (batch) {
      saved <- readRDS(reference)
      check_resource(pairwise_batch_status(saved)$data)
      opened <- import_pairwise_batch_results(pairs, reference = saved,
        result_cut = readRDS("gemini-result-cut.rds"), progress = TRUE)
    } else {
      check_resource(pairwise_live_status(reference)$data)
      opened <- read_pairwise_live_run(reference, pairs, progress = TRUE)
      check_resource(list(gemini_cache_usage = opened$provenance$gemini_cache_usage))
    }
    usage <- pairwise_request_usage(opened)
    stopifnot(identical(opened$scientific$status, c("accepted", "accepted")),
              nrow(usage) == 2L, !anyDuplicated(usage$attempt_id))
  }
}

if (nzchar(gemini_mode)) {
  check_gemini_cache(gemini_mode)
} else if (identical(Sys.getenv("G2_FIXTURE_DECISIONS"), "true")) {
  check_decisions()
} else {
  check_cached_live()
}
