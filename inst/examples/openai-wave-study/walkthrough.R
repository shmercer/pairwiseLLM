# OpenAI Batch in R or RStudio
# Source this file to load the functions, then run the lines inside each
# section as needed. Sourcing alone makes no provider requests.
library(pairwiseLLM)

# Choose a dedicated private directory and use the same path after restarting R.
study_dir <- "~/pairwise-openai-bus-stop"

# 1. Prepare and submit a small study ----------------
if (FALSE) {
  prepare_study()
  submit_study()  # Can start billable work. Run when authorized.
}

# 2. Collect and analyze the original results ----------------
if (FALSE) {
  collected <- collect_study()  # Reads accepted jobs, even in a new R session.
  collected$exit_status  # 3 means pending. With 0, check settlement below.
  collected$data$batch
  save_original_cut(collected)  # Requires settled original jobs.
  original <- analyze_cut("original")
}

# 3. Optional: save a partial analysis or advance later original jobs --------
if (FALSE) {
  save_study_cut("partial")
  partial <- analyze_cut("partial")  # Can also reopen this cut in a new session.

  advance_study()  # Can start more billable original jobs during the wait.
  collected <- collect_study()
  save_original_cut(collected)  # Repeat collection/advancement until settled.
}

# 4. Optional: retry a verified expiration ----------------
if (FALSE) {
  if (!file.exists(study_file("retry-selection.rds"))) {
    inspection <- inspect_retries()
    ready <- inspection$pair_uid[inspection$eligible & inspection$dispatch_ready]
    chosen <- ready  # Or choose a subset of these occurrence IDs.
    if (length(chosen)) save_retry_selection(chosen)
  }

  retry <- retry_study()  # Can start billable work. Reads the saved cut and IDs.
  if (!is.null(retry)) {
    retry$next_action
    collected <- collect_study()
    # If retry returns exit 3, repeat retry_study() as directed above.
    if (retry$exit_status == 0L && collected$exit_status == 0L) {
      save_final_cut(collected)  # Requires settled original and retry jobs.
      final <- analyze_cut("final")
    }
  }
}

# Functions used above ----------------

study_file <- function(name) file.path(path.expand(study_dir), name)

save_study_file <- function(object, name) {
  path <- study_file(name)
  temporary <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(temporary))
  saveRDS(object, temporary)
  if (!file.rename(temporary, path)) stop("Could not save ", path)
}

prepare_study <- function(backend_pin = "openai_comparative_partitioned_retry") {
  root <- path.expand(study_dir)
  if (!dir.exists(root)) dir.create(root, recursive = TRUE, mode = "0700")
  root <- normalizePath(root, mustWork = TRUE)
  if (bitwAnd(file.info(root)$mode, as.octmode("077")) != 0L) {
    stop("Choose a private study directory with permissions 0700.")
  }
  f <- function(name) file.path(root, name)
  if (any(file.exists(f(c("responses.jsonl", "pairs.jsonl", "store", "preparation.rds"))))) {
    stop("This directory already has study files. Reopen the saved study or choose a new directory.")
  }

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
                                    backend_pin = backend_pin)
  save_study_file(list(reference = prepared$reference, schedule = schedule), "preparation.rds")
  study_status()
}

open_study <- function() readRDS(study_file("preparation.rds"))

study_status <- function() {
  status <- pairwise_batch_status(open_study()$reference)
  print(status$data$batch)
  invisible(status)
}

submit_study <- function() submit_pairwise_batch(open_study()$reference)

collect_study <- function(wait_seconds = 120) {
  collect_pairwise_batch(open_study()$reference, credential = "ordinary",
                         wait_seconds = wait_seconds)
}

advance_study <- function(wait_seconds = 60) {
  collect_pairwise_batch(open_study()$reference, credential = "ordinary",
                         wait_seconds = wait_seconds, advance_waves = TRUE)
}

resume_study <- function() resume_pairwise_batch(open_study()$reference)

save_study_cut <- function(name, collected = NULL) {
  stopifnot(name %in% c("partial", "original", "final"))
  saved <- open_study()
  ref <- saved$reference
  if (name != "partial") {
    batch <- collected$data$batch
    sources <- collected$data$collection
    original_jobs <- collected$data$original_jobs
    # A single-job receipt has no original job list.
    original_count <- if (is.null(original_jobs)) 1L else length(original_jobs)
    expected_jobs <- original_count
    if (name == "final") {
      outcome_file <- study_file("retry-outcome.rds")
      if (!file.exists(outcome_file)) stop("Use retry_study() to check acceptance for the saved selection.")
      outcome <- readRDS(outcome_file)
      if (!identical(outcome$reference, ref) || !identical(outcome$exit_status, 0L)) {
        stop("Follow retry_study() guidance until the saved selection has been accepted.")
      }
      expected_jobs <- original_count + max(1L, length(outcome$data$retry_shard_ids))
    }
    if (!identical(collected$reference, ref) || !identical(collected$exit_status, 0L) ||
        !isTRUE(expected_jobs > 0L && batch$jobs == expected_jobs &&
                batch$accepted_jobs == expected_jobs && batch$unresolved_operations == 0L &&
                batch$missing_members == 0L && batch$conflicts == 0L &&
                !batch$recovery_required && sources$pending_sources == 0L &&
                sources$failed_sources == 0L)) {
      stop("Collection has not settled the expected jobs. Check study_status() and collect again.")
    }
  }

  cut_file <- paste0(name, "-cut.rds")
  if (name != "partial" && file.exists(study_file(cut_file))) {
    return(invisible(readRDS(study_file(cut_file))))
  }
  imported <- import_pairwise_batch_results(saved$schedule, ref$run_id, ref$store,
                                             ref$source_manifest_sha256)
  links <- imported$crosswalk
  retried <- vapply(links, function(row) row$attempt_number > 1L, logical(1))
  expected_retries <- if (name == "final") {
    readRDS(study_file("retry-selection.rds"))$pair_uids
  } else character()
  if (name != "partial" &&
      !identical(sort(vapply(links[retried], `[[`, "", "pair_uid")), sort(expected_retries))) {
    stop("The cut does not contain the expected attempts. Check the saved retry selection.")
  }
  cut <- verify_pairwise_batch_result_cut(ref, imported$provenance$manifest$bundle_id)
  save_study_file(cut, cut_file)
  invisible(cut)
}

save_original_cut <- function(collected) save_study_cut("original", collected)

save_final_cut <- function(collected) save_study_cut("final", collected)

inspect_retries <- function(cut = readRDS(study_file("original-cut.rds"))) {
  ref <- open_study()$reference
  if (is.null(pairwise_batch_status(ref)$data$original_jobs)) {
    message("The single-job receipt does not support linked retries on this backend.")
    return(data.frame(pair_uid = character(), request_uid = character(), eligible = logical(),
                      dispatch_ready = logical(), reason = character()))
  }
  rows <- retry_pairwise_batch(ref, cut, inspect = TRUE)
  rows[, c("pair_uid", "request_uid", "eligible", "dispatch_ready", "reason")]
}

retry_selection_rows <- function(pair_uids, inspection) {
  if (!is.character(pair_uids) || !length(pair_uids) || anyNA(pair_uids) ||
      anyDuplicated(pair_uids)) {
    stop("Choose distinct pair_uid values from the original schedule.")
  }
  rows <- inspection[match(pair_uids, inspection$pair_uid), , drop = FALSE]
  if (anyNA(rows$request_uid) || anyDuplicated(rows$request_uid) || any(!nzchar(rows$request_uid))) {
    stop("Each chosen comparison must represent a distinct physical request.")
  }
  rows
}

save_retry_selection <- function(pair_uids) {
  if (!length(pair_uids)) {
    message("No comparisons selected. Continue with the settled original cut.")
    return(invisible(NULL))
  }
  active <- study_file("retry-selection.rds")
  already_saved <- "A retry selection is already saved. Use retry_study() to reopen it."
  if (file.exists(active)) stop(already_saved)

  cut <- readRDS(study_file("original-cut.rds"))
  rows <- retry_selection_rows(pair_uids, inspect_retries(cut))
  if (!all(rows$eligible & rows$dispatch_ready)) {
    stop("Choose a pair_uid that is eligible and dispatch_ready.")
  }
  selection <- list(original_cut = cut, pair_uids = pair_uids)
  staged <- tempfile(tmpdir = dirname(active))
  on.exit(unlink(staged))
  saveRDS(selection, staged)
  # Publish the complete file only if the destination is still free.
  if (!isTRUE(suppressWarnings(file.link(staged, active)))) {
    if (file.exists(active)) stop(already_saved)
    stop("Could not save the retry selection. Use a writable local study directory that supports hard links.")
  }
  invisible(selection)
}

retry_study <- function(wait_seconds = NULL) {
  active <- study_file("retry-selection.rds")
  if (!file.exists(active)) {
    message("No saved retry selection. No retry was submitted.")
    return(invisible(NULL))
  }
  selection <- readRDS(active)
  # Check the request identity on the saved original cut. Current eligibility
  # can change after an earlier call registered or accepted this same retry.
  retry_selection_rows(selection$pair_uids, inspect_retries(selection$original_cut))
  outcome <- retry_pairwise_batch(open_study()$reference, selection$original_cut,
                                  pair_uids = selection$pair_uids, wait_seconds = wait_seconds)
  save_study_file(outcome, "retry-outcome.rds")
  if (!is.null(outcome$next_action)) message(outcome$next_action)
  outcome
}

analyze_cut <- function(name = c("original", "partial", "final")) {
  name <- match.arg(name)
  saved <- open_study()
  cut <- readRDS(study_file(paste0(name, "-cut.rds")))
  imported <- import_pairwise_batch_results(saved$schedule, reference = saved$reference,
                                             result_cut = cut)
  bt_data <- build_bt_data(imported$model)
  usage <- pairwise_request_usage(imported)
  usage_summary <- pairwise_request_usage_summary(usage)
  coverage <- tryCatch(pairwise_batch_coverage(saved$schedule, imported), error = function(e) {
    if (!startsWith(conditionMessage(e), "Coverage requires the original schedule")) stop(e)
    message("Plan-level coverage unavailable. Inspect the scientific dispositions.")
    NULL
  })

  message(switch(name, partial = "Partial analysis", original = "Settled original analysis",
                 final = "Settled original and retry analysis"))
  print(imported$scientific[, c("pair_uid", "status", "winner_id")])
  print(coverage)
  print(bt_data)
  print(usage_summary)
  analysis <- list(stage = name, cut = cut, imported = imported, coverage = coverage,
                   bt_data = bt_data, usage = usage, usage_summary = usage_summary)
  save_study_file(analysis, paste0("analyze-", name, ".rds"))
  invisible(analysis)
}

# Optional Rscript entry point for one section at a time ----------------
if (sys.nframe() == 0L && !interactive()) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 2L) stop("Supply the private study directory and one step.")
  study_dir <- args[[1L]]
  switch(args[[2L]],
    prepare = prepare_study(),
    status = study_status(),
    submit = print(submit_study()$data$batch),
    wait = print(collect_study()$data$batch),
    original = save_original_cut(collect_study()),
    `analyze-original` = analyze_cut("original"),
    partial = { collect_study(); save_study_cut("partial") },
    reopen = analyze_cut("partial"),
    advance = print(advance_study()$data$batch),
    inspect = {
      rows <- inspect_retries()
      print(rows)
      if (!file.exists(study_file("retry-selection.rds"))) {
        ready <- rows$pair_uid[rows$eligible & rows$dispatch_ready]
        save_retry_selection(ready)
      }
    },
    retry = print(retry_study()),
    final = {
      # The fixture may need a bounded pass after an earlier expiration.
      # Require every original job to be accepted before that pass.
      status <- study_status()
      states <- vapply(status$data$original_jobs, `[[`, "", "state")
      stopifnot(file.exists(study_file("original-cut.rds")),
                length(states) > 0L, all(states == "accepted"))
      resume_study()
      save_final_cut(collect_study())
    },
    `analyze-final` = analyze_cut("final"),
    stop("Unknown study step.")
  )
}
