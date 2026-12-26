# Invoked once per phase by JudgmentLLM's offline managed CI driver.
library(pairwiseLLM)
phase <- commandArgs(TRUE)[[1L]]
console <- normalizePath(Sys.getenv("MANAGED_R_CONSOLE"), mustWork = TRUE)
stopifnot(identical(normalizePath(getNamespaceInfo(asNamespace("pairwiseLLM"), "path")),
                    normalizePath(file.path(Sys.getenv("MANAGED_R_LIBRARY"), "pairwiseLLM"))))
options(pairwisellm.backend = console)

check_installed_case <- function(file, name) {
  path <- system.file("tests", "testthat", file, package = "pairwiseLLM", mustWork = TRUE)
  result <- as.data.frame(testthat::test_file(path, package = "pairwiseLLM", desc = name,
                                           stop_on_failure = TRUE, stop_on_warning = TRUE))
  stopifnot(nrow(result) == 1L, identical(result$test, name), !result$skipped, result$passed > 0)
  cat("Verified installed test:", name, "(", result$passed, "assertions)\n")
}

example <- function(name) {
  functions <- new.env()
  sys.source(system.file("examples", "study-handoff", name, package = "pairwiseLLM",
                         mustWork = TRUE), envir = functions)
  functions
}

prepare_batch_case <- function(prepare, provider, folder, policy = "off") {
  saved <- prepare(folder, provider, max_job_requests = 2L, cache_policy = policy,
                   concurrency = if (provider == "anthropic" && policy == "off") 1L)
  preview <- saved$preview$data
  stopifnot(identical(preview$availability, "exact"), length(preview$requests) == 1L)
  entry <- preview$requests[[1L]]
  schema <- switch(provider,
    anthropic = entry$body$output_config$format$schema,
    gemini = entry$body$generationConfig$responseJsonSchema,
    openai = entry$body$text$format$schema)
  stopifnot(identical(preview$provider, provider),
            identical(entry$body, jsonlite::parse_json(entry$payload_text)),
            identical(entry$tasks[[1L]]$pair_uid, saved$pairs$pair_uid[[1L]]),
            identical(entry$batch_choice$original_order, as.list(saved$pairs$original_order[[1L]])),
            identical(entry$batch_choice$presented_order, as.list(saved$pairs$presented_order[[1L]])),
            identical(schema$required, list("winner_id")),
            identical(schema$properties$winner_id$enum, list("essay_01", "essay_02")))
  if (provider == "openai") {
    stopifnot(identical(entry$body$prompt_cache_options, list(mode = "explicit")))
  }
  if (policy == "explicit") {
    prefix <- entry$cache$prefixes[[1L]]
    prefix_text <- rawToChar(charToRaw(enc2utf8(entry$prompt_text))[seq_len(prefix$prefix$byte_length)])
    stopifnot(identical(entry$cache$qualification, "offline_candidate"),
              identical(prefix$matching_requests, 4L),
              !grepl("Save the footbridge.", prefix_text, fixed = TRUE),
              !grepl("We should retain the crossing", prefix_text, fixed = TRUE))
  } else {
    stopifnot(is.null(entry$cache))
  }
  status <- pairwise_batch_status(saved$reference)
  stopifnot(identical(status$data$source_manifest_sha256, saved$reference$source_manifest_sha256),
            status$data$batch$jobs == 2L, status$data$batch$accepted_jobs == 0L,
            status$data$batch$unresolved_operations == 0L)
  cat("Verified installed exact preview and local preparation:", provider, policy, "\n")
  saved
}

assert_refused <- function(action, message) {
  error <- tryCatch(action(), error = identity)
  stopifnot(inherits(error, "pairwisellm_invalid_spec"),
            grepl(message, conditionMessage(error), fixed = TRUE))
}

reference <- "writing.decisions-run.json"
publish <- function(folder) publish_pairwise_decisions_result_cut(reference = reference, destination = folder)
reopen <- function(digest, folder) import_pairwise_decisions_result_cut(reference, digest, destination = folder)

switch(phase,
  setup = {
    options(pairwisellm.backend = NULL)
    pins <- jsonlite::read_json(system.file("judgmentllm-compatibility.json", package = "pairwiseLLM",
                                           mustWork = TRUE))
    setup <- check_setup(details = TRUE, quiet = TRUE)$build
    reviewed_roles <- c("managed_study_backend_h_release", "managed_study_backend_h",
                        "managed_study_backend_g3", "managed_study_backend")
    role <- intersect(reviewed_roles, setup$roles)[1L]
    stopifnot(!is.na(role))
    pin <- pins[[role]]
    stopifnot(identical(pairwisellm_backend(managed = TRUE)$executable, console),
              setup$status == "verified", role %in% setup$roles,
              identical(setup$package_payload_sha256, pin$package_payload_sha256))
    cat("Verified managed backend payload", setup$package_payload_sha256, "\n")
    Sys.setenv(PAIRWISELLM_BACKEND = console)
    stopifnot(identical(pairwisellm_backend(managed = TRUE)$executable, console),
              check_setup(details = TRUE, quiet = TRUE)$build$status == "verified")
    print(sessionInfo())
    prepare <- example("native-batch.R")$prepare_native_comparisons
    prepare_batch_case(prepare, "openai", "openai-comparative")
    gemini <- prepare_batch_case(prepare, "gemini", "gemini-comparative")
    if (role %in% c("managed_study_backend_h_release", "managed_study_backend_h",
                    "managed_study_backend_g3")) {
      pending <- retry_pairwise_batch(gemini$reference, inspect = TRUE)
      stopifnot(pending$dispatch_qualified, pending$eligible_explicit$physical_requests == 0L)
      err <- tryCatch(retry_pairwise_batch(gemini$reference, pair_uids = gemini$pairs$pair_uid[[1L]]),
                      error = identity)
      stopifnot(inherits(err, "pairwisellm_backend_command_error"), err$category == "validation")
    } else {
      assert_refused(function() retry_pairwise_batch(gemini$reference, NULL,
                                                   pair_uids = gemini$pairs$pair_uid[[1L]]),
                     "Gemini Developer retry dispatch awaits provider qualification")
    }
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
    prepare <- example("native-batch.R")$prepare_native_comparisons
    run <- prepare_batch_case(prepare, "anthropic", "comparative")
    saveRDS(run, "batch-run.rds")
    explicit <- lapply(c("openai", "anthropic"), function(provider) {
      prepare_batch_case(prepare, provider, paste0(provider, "-explicit-comparative"), "explicit")
    })
    saveRDS(lapply(explicit, `[[`, "reference"), "explicit-preparations.rds")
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

    ordinary <- identical(pairwisellm_backend(managed = TRUE)$ordinary_capability_contract_version, 1L)
    for (ref in readRDS("explicit-preparations.rds")) {
      status <- pairwise_batch_status(ref)
      stopifnot(identical(status$data$source_manifest_sha256, ref$source_manifest_sha256),
                status$data$batch$jobs == 2L, status$data$batch$accepted_jobs == 0L,
                status$data$batch$unresolved_operations == 0L)
      if (ordinary) {
        stopifnot(!nzchar(Sys.getenv("OPENAI_API_KEY")), !nzchar(Sys.getenv("ANTHROPIC_API_KEY")))
        stopifnot(inherits(tryCatch(submit_pairwise_batch(ref), error = identity), "error"))
        after <- pairwise_batch_status(ref)
        stopifnot(after$data$batch$accepted_jobs == 0L, after$data$batch$unresolved_operations == 0L)
      } else {
        for (action in list(submit_pairwise_batch, collect_pairwise_batch, resume_pairwise_batch)) {
          assert_refused(function() action(ref), "Provider operations require separate qualification")
        }
      }
    }
    cat("Verified fresh explicit-cache reopening and credential-free admission boundaries\n")
    check_installed_case("test-0056-pairwise-batch-research.R",
                        "Batch usage counts equal counters once per distinct member attempt")
    check_installed_case("test-0090-pairwise-study-batch-evidence.R",
                        "comparative Batch inspection separates failed jobs, member results and unresolved attempts")
  },
  stop("Unknown managed CI phase: ", phase)
)
cat("Verified pairwiseLLM", phase, "\n")
