# Anthropic comparative Batch: edit this section for your study.
# Source this file, then run the sections described in README.md.
library(pairwiseLLM)

study_dir <- "anthropic-study"  # Choose a new private directory and reuse its path.
study_file <- function(name) file.path(path.expand(study_dir), name)
model <- "claude-haiku-5-5"
essays <- data.frame(
  item_id = c("essay_01", "essay_02"),
  text = c("Keep the library open late. Shift workers need somewhere quiet after dinner.",
           "Keep two late evenings and count visits for a month before extending the schedule.")
)
# Keep trait_id consistent in the criterion and schedule.
criterion <- c("schema_version: 1", "criteria:", "- trait_id: testability",
               "  name: Testability", "  description: Prefer a proposal with a concrete test.")
prompt <- c("Compare proposals for extending library hours.", "{{ criterion }}",
            "Choose the stronger proposal on that criterion alone.",
            "{{ output_instructions }}", "{{ first_response }}", "{{ second_response }}")

# 1. Prepare locally. Run once for a new study directory.
prepare_study <- function(..., backend_pin = "anthropic_comparative_partitioned_retry") {
  if (!dir.create(study_dir, mode = "0700", showWarnings = FALSE))
    stop("Choose a new study directory in an existing private workspace.")
  folder <- normalizePath(study_dir)
  responses <- file.path(folder, "responses.jsonl")
  criteria <- file.path(folder, "criteria.yaml")
  template <- file.path(folder, "prompt.txt")
  pairs_file <- file.path(folder, "pairs.jsonl")
  write_pairwise_responses(essays, responses)
  writeLines(criterion, criteria)
  writeLines(prompt, template)
  ids <- essays$item_id
  # Three planned presentations: original, reversal and original repeat.
  schedule <- data.frame(pair_id = "01", pair_uid = c("001", "002", "003"),
    left_item_id = ids[[1L]], right_item_id = ids[[2L]], trait_id = "testability",
    source_pair_uid = c(NA_character_, "001", "001"),
    repetition_index = c(0L, 0L, 1L), is_reversal = c(FALSE, TRUE, FALSE))
  schedule$presented_order <- list(ids, rev(ids), ids)
  write_pairwise_pairs(schedule, pairs_file)
  spec <- pairwise_spec("anthropic", "messages", model, responses, criteria, pairs_file,
    prompt = pairwise_prompt(file = template, structured_output = "native",
      native_mechanism = "anthropic.messages.output_config.format", output_order = "together"),
    generation = pairwise_generation(max_output_tokens = 2048L),
    execution = pairwise_execution(mode = "batch_native", cache_policy = "off",
      explanations = FALSE, grouping = "independent"),
    capture = "full", allow_ties = FALSE)
  preview <- preview_pairwise(spec, "002")
  saveRDS(preview, file.path(folder, "preview.rds"))
  prepared <- prepare_pairwise_batch(spec, schedule, "comparative-study",
                                     file.path(folder, "store"),
                                     backend_pin = backend_pin, ...)
  original_job_count <- prepared$data$batch$jobs
  if (!is.vector(original_job_count, mode = "numeric") || length(original_job_count) != 1L ||
      !is.finite(original_job_count) || original_job_count < 1L ||
      original_job_count != floor(original_job_count)) {
    stop("Preparation did not report a valid original job count.")
  }
  save_study_file(list(reference = prepared$reference, schedule = schedule, backend_pin = backend_pin,
                       original_job_count = original_job_count), "preparation.rds")
  print(prepared$data$batch)
  invisible(preview)
}

# 2. Reopen this original preparation in the same or a fresh R session.
open_study <- function() readRDS(study_file("preparation.rds"))
study_status <- function() pairwise_batch_status(open_study()$reference)$data

# 3. Explicit submission can incur charges. Call once, only when ready.
submit_study <- function() {
  saved <- open_study()
  submit_pairwise_batch(saved$reference, pairs = saved$schedule)
}

# 4. Collect accepted original and follow-up jobs without starting queued jobs.
collect_study <- function() {
  saved <- open_study()
  collect_pairwise_batch(saved$reference, pairs = saved$schedule,
    credential = "ordinary", wait_seconds = 60)
}

# 5. Optional multi-job continuation: this can start jobs and incur charges.
advance_study <- function() {
  saved <- open_study()
  collect_pairwise_batch(saved$reference, pairs = saved$schedule,
    credential = "ordinary", wait_seconds = 60, advance_waves = TRUE)
}

# Publish a complete file without replacing an existing one, even if another
# session publishes first. Stage the file in the same directory for the link.
save_study_file <- function(value, name) {
  path <- study_file(name)
  staged <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(staged))
  saveRDS(value, staged)
  if (!isTRUE(suppressWarnings(file.link(staged, path)))) {
    if (file.exists(path)) stop(name, " is already saved. Keep the existing file.")
    stop("Could not save ", name, ". Use a writable local study directory that supports hard links.")
  }
  invisible(value)
}

cut_file <- function(stage) {
  stage <- match.arg(stage, c("original", "partial", "final"))
  paste0(stage, "-cut.rds")
}

open_cut <- function(stage) readRDS(study_file(cut_file(stage)))

# Save a partial view at any time after collecting results. For a settled cut,
# use the collection pass for this study and check the expected physical jobs.
snapshot_study <- function(stage, collected = NULL) {
  stage <- match.arg(stage, c("original", "partial", "final"))
  name <- cut_file(stage)
  if (file.exists(study_file(name))) stop(name, " is already saved. Use report_study() to reopen it.")
  saved <- open_study()
  ref <- saved$reference
  expected_retries <- character()
  if (stage != "partial") {
    expected_jobs <- saved$original_job_count
    if (stage == "final") {
      if (!file.exists(study_file("retry-accepted.rds"))) {
        stop("Wait for retry_study() to confirm that all selected jobs were accepted.")
      }
      selection <- readRDS(study_file("retry-selection.rds"))
      accepted <- readRDS(study_file("retry-accepted.rds"))
      expected_retries <- selection$pair_uids
      stopifnot(identical(accepted$reference, ref),
                identical(accepted$result_cut, selection$original_cut),
                identical(accepted$exit_status, 0L),
                accepted$data$retried_requests == length(expected_retries))
      expected_jobs <- expected_jobs + max(1L, length(accepted$data$retry_shard_ids))
    }
    batch <- collected$data$batch
    sources <- collected$data$collection
    if (!identical(collected$reference, ref) || !identical(collected$exit_status, 0L) ||
        !isTRUE(expected_jobs > 0L && batch$jobs == expected_jobs &&
                batch$accepted_jobs == expected_jobs && batch$unresolved_operations == 0L &&
                batch$missing_members == 0L && batch$conflicts == 0L &&
                !batch$recovery_required && sources$pending_sources == 0L &&
                sources$failed_sources == 0L)) {
      stop("The expected jobs have not settled. Check study_status() and collect again.")
    }
  }

  current <- import_pairwise_batch_results(saved$schedule, reference = ref)
  retries <- Filter(function(row) row$attempt_number > 1L, current$crosswalk)
  if (stage != "partial") {
    retry_ids <- vapply(retries, `[[`, "", "pair_uid")
    if (!identical(sort(retry_ids), sort(expected_retries))) {
      stop("The current results do not contain exactly the expected retry attempts.")
    }
  }
  include_retries <- identical(saved$backend_pin, "anthropic_comparative_large_input_retry") &&
    length(retries) > 0L
  cut <- verify_pairwise_batch_result_cut(ref, current$provenance$manifest$bundle_id,
                                          include_retries = include_retries)
  save_study_file(cut, name)
}

# Review the original saved results offline, then explicitly save all, some,
# or none of the eligible stable occurrence IDs.
inspect_retries <- function() {
  retry_pairwise_batch(open_study()$reference, open_cut("original"), inspect = TRUE)
}

save_retry_selection <- function(pair_uids) {
  name <- "retry-selection.rds"
  if (file.exists(study_file(name))) stop("A retry selection is already saved. Reopen that selection.")
  if (!is.character(pair_uids) || anyNA(pair_uids) || any(!nzchar(pair_uids)) ||
      anyDuplicated(pair_uids)) {
    stop("Choose distinct pair_uid values as character strings, or use character() for none.")
  }

  cut <- open_cut("original")
  inspection <- retry_pairwise_batch(open_study()$reference, cut, inspect = TRUE)
  rows <- inspection[match(pair_uids, inspection$pair_uid), , drop = FALSE]
  if (!isTRUE(all(rows$eligible & rows$dispatch_ready)) || anyNA(rows$request_uid) ||
      any(!nzchar(rows$request_uid)) || anyDuplicated(rows$request_uid)) {
    stop("Choose dispatch-ready, eligible pair_uid values for distinct original requests.")
  }
  save_study_file(list(original_cut = cut, pair_uids = unname(pair_uids)), name)
}

# This is the only retry step that can start billable work. Each call uses the
# saved cut and exact IDs, even after the backend has registered the selection.
retry_study <- function(wait_seconds = NULL) {
  file <- study_file("retry-selection.rds")
  if (!file.exists(file)) {
    message("No saved retry selection. No retry was submitted.")
    return(invisible(NULL))
  }
  selection <- readRDS(file)
  if (identical(selection$pair_uids, character())) {
    message("The saved selection is empty. No retry was submitted.")
    return(invisible(NULL))
  }
  stopifnot(is.character(selection$pair_uids), length(selection$pair_uids) > 0L,
            identical(selection$original_cut, open_cut("original")))

  lock <- study_file("retry.lock")
  if (!dir.create(lock, mode = "0700", showWarnings = FALSE)) {
    stop("Could not reserve this study for retry. Check for another retry session or an interrupted retry.")
  }
  on.exit(unlink(lock, recursive = TRUE))
  accepted <- study_file("retry-accepted.rds")
  already_accepted <- file.exists(accepted)
  if (already_accepted && is.null(wait_seconds)) return(readRDS(accepted))

  outcome <- retry_pairwise_batch(open_study()$reference, selection$original_cut,
                                  pair_uids = selection$pair_uids, wait_seconds = wait_seconds)
  if (!already_accepted && identical(outcome$exit_status, 0L)) {
    save_study_file(outcome, "retry-accepted.rds")
  }
  if (!is.null(outcome$next_action)) message(outcome$next_action)
  outcome
}

# Reopen a named snapshot offline. Use final for reconciled scientific results
# and cumulative physical usage after retries, including original attempts.
report_study <- function(stage = c("original", "partial", "final")) {
  stage <- match.arg(stage)
  saved <- open_study()
  cut <- open_cut(stage)
  imported <- import_pairwise_batch_results(saved$schedule, reference = saved$reference,
                                             result_cut = cut)
  usage <- pairwise_request_usage(imported)
  list(cut = cut, scientific = imported$scientific,
       coverage = pairwise_batch_coverage(saved$schedule, imported),
       usage = usage, usage_summary = pairwise_request_usage_summary(usage),
       model = build_bt_data(imported$model),
       scientific_complete = imported$provenance$scientific_complete)
}
