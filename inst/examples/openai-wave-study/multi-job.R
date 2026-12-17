# Open this file in RStudio for an authorized paid study. Run selected
# lines as directed in the example README. Sourcing the file is inert.

# 1. Open the saved preparation and inspect local status ----------------
if (FALSE) {
  library(pairwiseLLM)
  study_dir <- normalizePath("/path/to/private-study", mustWork = TRUE)
  executable <- "/path/to/verified/judgmentllm"
  saved <- readRDS(file.path(study_dir, "preparation.rds"))
  reference <- saved$reference
  schedule <- saved$schedule

  status <- pairwise_batch_status(reference, executable = executable)
  status$data$batch
  vapply(status$data$original_jobs, function(job) job$state, "")
}

# 2. Start the first original job ---------------------------------------
if (FALSE) {
  # For a real study, select these lines only when authorized to start paid work.
  submitted <- submit_pairwise_batch(reference, executable = executable)
  submitted$data$batch
}

# 3. Collect accepted work and inspect interim coverage -----------------
if (FALSE) {
  # RStudio Stop interrupts the local wait. Run section 1 in a fresh R
  # session and return here to continue with the same preparation.
  # This is collect-only. It never submits a job.
  collected <- collect_pairwise_batch(
    reference, executable = executable, wait_seconds = 45, progress = TRUE,
    advance_waves = FALSE
  )
  collected$exit_status
  collected$data$batch

  # Repeat collection until the first job's results are available.
  interim <- import_pairwise_batch_results(
    schedule, reference = reference, executable = executable
  )
  coverage <- pairwise_batch_coverage(schedule, interim)
  coverage$comparisons
  head(coverage$gaps)
}

# 4. Explicitly allow the next original job to start --------------------
if (FALSE) {
  # This can submit the next original job. In a real study, run it only
  # when authorized to start more paid work.
  advanced <- resume_pairwise_batch(reference, executable = executable)
  advanced$data$batch
}

# 5. Collect to settlement and save a verified result cut ---------------
if (FALSE) {
  # This is collect-only. It never submits a job.
  collected <- collect_pairwise_batch(
    reference, executable = executable, wait_seconds = 45, progress = TRUE,
    advance_waves = FALSE
  )
  collected$data$batch
  batch <- collected$data$batch
  sources <- collected$data$collection
  stopifnot(
    collected$exit_status == 0L, batch$accepted_jobs == batch$jobs,
    batch$unresolved_operations == 0L, batch$missing_members == 0L,
    batch$conflicts == 0L, !batch$recovery_required,
    sources$pending_sources == 0L, sources$failed_sources == 0L
  )
  snapshot <- import_pairwise_batch_results(
    schedule, reference = reference, executable = executable
  )
  cut <- verify_pairwise_batch_result_cut(
    reference, snapshot$provenance$manifest$bundle_id, executable = executable
  )
  cut_path <- file.path(study_dir, "multi-job-cut.rds")
  stopifnot(!file.exists(cut_path))
  saveRDS(cut, cut_path)
}

# 6. Reopen that exact cut and export for analysis ----------------------
if (FALSE) {
  # This section and section 1 work in a fresh R session without a provider key.
  cut <- readRDS(file.path(study_dir, "multi-job-cut.rds"))
  imported <- import_pairwise_batch_results(
    schedule, reference = reference, result_cut = cut, executable = executable
  )
  coverage <- pairwise_batch_coverage(schedule, imported)
  coverage$comparisons
  head(coverage$gaps)

  judgments <- cbind(imported$model, build_bt_data(imported$model))
  usage <- pairwise_request_usage(imported)
  usage_summary <- pairwise_request_usage_summary(usage)
  usage_summary$tokens

  out <- file.path(study_dir, "multi-job-analysis")
  stopifnot(dir.create(out, mode = "0700"))
  write.csv(coverage$comparisons, file.path(out, "coverage.csv"), row.names = FALSE)
  write.csv(judgments, file.path(out, "bradley-terry.csv"), row.names = FALSE)
  write.csv(usage, file.path(out, "request-usage.csv"), row.names = FALSE, na = "")
  saveRDS(list(reference = reference, result_cut = cut, schedule = schedule,
               coverage = coverage, judgments = judgments, usage = usage,
               usage_summary = usage_summary), file.path(out, "analysis.rds"))
}
