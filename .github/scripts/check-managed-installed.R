# Invoked once per phase by JudgmentLLM's offline managed CI driver.
library(pairwiseLLM)
phase <- commandArgs(TRUE)[[1L]]
console <- Sys.getenv("MANAGED_R_CONSOLE")
stopifnot(identical(normalizePath(getNamespaceInfo(asNamespace("pairwiseLLM"), "path")),
                    normalizePath(file.path(Sys.getenv("MANAGED_R_LIBRARY"), "pairwiseLLM"))))
options(pairwisellm.backend = console)

example <- function(name) {
  functions <- new.env()
  sys.source(system.file("examples", "study-handoff", name, package = "pairwiseLLM",
                         mustWork = TRUE), envir = functions)
  functions
}
reference <- "writing.decisions-run.json"
publish <- function(folder) publish_pairwise_decisions_result_cut(reference = reference, destination = folder)
reopen <- function(digest, folder) import_pairwise_decisions_result_cut(reference, digest, destination = folder)

switch(phase,
  setup = {
    options(pairwisellm.backend = NULL)
    stopifnot(identical(pairwisellm_backend(managed = TRUE)$executable, console),
              check_setup(details = TRUE, quiet = TRUE)$build$status == "verified")
    Sys.setenv(PAIRWISELLM_BACKEND = console)
    stopifnot(identical(pairwisellm_backend(managed = TRUE)$executable, console),
              check_setup(details = TRUE, quiet = TRUE)$build$status == "verified")
    print(sessionInfo())
  },
  interrupt = {
    study <- example("synthetic-study.R")$prepare_synthetic_study("study")
    study$spec$execution$concurrency <- 1L
    dir.create("store", mode = "0700")
    fault <- tryCatch(run_pairwise_decisions(study$spec, "writing-study", "store", reference,
      progress = FALSE), error = identity)
    if (!inherits(fault, "pairwisellm_invalid_backend_control")) stop(fault)
    stopifnot(file.exists(reference), file.exists("interrupted"))
    options(pairwisellm.backend = Sys.getenv("PACKAGE_E_MANAGED_TEST_CONSOLE"))
    status <- pairwise_decisions_status(reference)
    stopifnot(status$run_status != "completed", status$data$results == 1L,
              status$data$submission_certainty$accepted == 2L)
    cut <- publish("partial")
    admitted <- cut$scientific[cut$scientific$status == "accepted", ]
    stopifnot(nrow(admitted) == 1L,
              admitted$attempt_id == readLines("admitted-attempt.txt", warn = FALSE))
    saveRDS(list(seal = status$reference$source_manifest_sha256, schedule = study$schedule, spec = study$spec,
                 digest = cut$provenance$handoff_sha256, science = cut$scientific,
                 admitted = admitted), "partial.rds")
  },
  continue = {
    prior <- readRDS("partial.rds")
    status <- resume_pairwise_decisions_run(reference, progress = FALSE)
    stopifnot(status$run_status == "completed",
              identical(status$reference$source_manifest_sha256, prior$seal))
    cut <- publish("settled")
    partial <- reopen(prior$digest, "partial")
    usage <- pairwise_request_usage(cut)
    retained <- cut$scientific[match(prior$admitted$attempt_id, cut$scientific$attempt_id), ]
    expected_winners <- vapply(prior$schedule$presented_order, `[[`, character(1L), 2L)
    stopifnot(identical(partial$scientific, prior$science),
              identical(prior$admitted, retained),
              identical(cut$scientific$pair_uid, prior$schedule$pair_uid),
              identical(cut$scientific$presented_order, prior$schedule$presented_order),
              all(cut$scientific$status == "accepted"), all(cut$scientific$winner_pos == 2L),
              identical(cut$scientific$winner_id, expected_winners),
              nrow(usage) == nrow(prior$schedule), !anyDuplicated(usage$attempt_id),
              setequal(usage$attempt_id, cut$scientific$attempt_id))
    saveRDS(list(digest = cut$provenance$handoff_sha256, science = cut$scientific, usage = usage),
            "settled.rds")
    writeLines(as.character(nrow(usage)), "physical-count.txt")
  },
  reopen = {
    saved <- readRDS("settled.rds")
    stopifnot(file.rename("store", "inactive-store"))
    cut <- reopen(saved$digest, "settled")
    stopifnot(identical(cut$scientific, saved$science), identical(pairwise_request_usage(cut), saved$usage))
  },
  publication = {
    # Reuse the completed eight-request run. Test catalog reuse with a single
    # occurrence rather than prepare and execute the entire example again.
    stopifnot(file.rename("inactive-store", "store"))
    prior <- readRDS("partial.rds")
    saved <- readRDS("settled.rds")
    recovered <- recover_pairwise_decisions_result_cut(reference = reference, destination = "settled")
    stopifnot(identical(recovered$provenance$handoff_sha256, saved$digest),
              identical(recovered$scientific, saved$science),
              identical(pairwise_request_usage(recovered), saved$usage))

    spec <- prior$spec
    spec$pairs <- write_pairwise_pairs(prior$schedule[1L, ], "other-pair.jsonl")
    other <- "other.decisions-run.json"
    status <- run_pairwise_decisions(spec, "other-study", "store", other, progress = FALSE)
    stopifnot(status$run_status == "completed", status$data$results == 1L,
              !identical(status$reference$source_manifest_sha256, prior$seal))
    publish_pairwise_decisions_result_cut(reference = other, destination = "other-cut")
    refused <- tryCatch(recover_pairwise_decisions_result_cut(reference = reference,
      destination = "other-cut"), error = identity)
    stopifnot(inherits(refused, "error"))
    lost <- tryCatch(publish("other-cut"), error = identity)
    stopifnot(inherits(lost, "pairwisellm_decisions_publication_incomplete"),
              grepl("^[a-f0-9]{64}$", lost$cut_id))
    regenerated <- publish_pairwise_decisions_result_cut(reference = reference,
      destination = "regenerated", cut_id = lost$cut_id)
    stopifnot(identical(regenerated$scientific, saved$science),
              identical(pairwise_request_usage(regenerated), saved$usage))
  },
  `batch-prepare` = {
    run <- example("native-batch.R")$prepare_native_comparisons("comparative", "anthropic",
                                                               max_job_requests = 2L)
    status <- pairwise_batch_status(run$reference)
    stopifnot(status$data$batch$jobs == 2L, status$data$batch$accepted_jobs == 0L)
    saveRDS(run, "batch-run.rds")
  },
  `batch-submit` = {
    run <- readRDS("batch-run.rds")
    submission <- submit_pairwise_batch(run$reference)
    stopifnot(submission$data$batch$accepted_jobs == 1L)
  },
  `batch-collect` = {
    run <- readRDS("batch-run.rds")
    partial <- collect_pairwise_batch(run$reference, advance_waves = FALSE, wait_seconds = 7,
                                     progress = FALSE)
    stopifnot(partial$data$batch$jobs == 2L, partial$data$batch$accepted_jobs == 1L,
              partial$data$batch$missing_members == 2L, !is.null(partial$result_cut))
    cut <- import_pairwise_batch_results(run$pairs, reference = run$reference,
      result_cut = partial$result_cut, executable = Sys.getenv("PACKAGE_E_MANAGED_TEST_CONSOLE"))
    admitted <- cut$scientific$status == "accepted"
    stopifnot(identical(cut$scientific$pair_uid, run$pairs$pair_uid),
              identical(admitted, c(TRUE, TRUE, FALSE, FALSE)),
              !cut$provenance$scientific_complete,
              all(is.na(cut$scientific$winner_id[!admitted])))
  },
  `batch-advance` = {
    run <- readRDS("batch-run.rds")
    result <- collect_pairwise_batch(run$reference, advance_waves = TRUE, wait_seconds = 7,
                                    progress = FALSE)
    stopifnot(result$data$batch$accepted_jobs == 2L, result$data$batch$missing_members == 0L,
              !is.null(result$result_cut))
    saveRDS(result$result_cut, "batch-cut.rds")
  },
  `batch-reopen` = {
    run <- readRDS("batch-run.rds")
    cut <- import_pairwise_batch_results(run$pairs, reference = run$reference,
                                        result_cut = readRDS("batch-cut.rds"))
    usage <- pairwise_request_usage(cut)
    # The synthetic response names position one. Reversals must map it to the
    # first presented item, even though the written schedule uses original IDs.
    expected_winners <- vapply(run$pairs$presented_order, `[[`, character(1L), 1L)
    stopifnot(identical(cut$scientific$pair_uid, run$pairs$pair_uid),
              identical(cut$scientific$is_reversal, run$pairs$is_reversal),
              nrow(cut$scientific) == 4L, all(cut$scientific$status == "accepted"),
              identical(cut$scientific$winner_id, expected_winners),
              all(cut$scientific$winner_pos == 1L),
              all(is.na(cut$scientific$p_left)), all(is.na(cut$scientific$p_right)),
              nrow(usage) == 4L, !anyNA(usage$observation_id), !anyDuplicated(usage$attempt_id),
              setequal(usage$attempt_id, cut$scientific$attempt_id),
              all(usage$input_tokens == 7), all(usage$output_tokens == 3))
  },
  stop("Unknown managed CI phase: ", phase)
)
cat("Verified pairwiseLLM", phase, "\n")
