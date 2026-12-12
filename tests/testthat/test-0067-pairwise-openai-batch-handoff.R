test_that("setup identifies the reviewed ordinary OpenAI build", {
  console <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY")
  skip_if(!nzchar(console), "Select the installed reviewed ordinary OpenAI console.")
  pin <- pairwiseLLM:::read_backend_pin()$openai_comparative_ordinary
  report <- pairwiseLLM::check_setup(executable = console, quiet = TRUE, details = TRUE)
  expect_identical(report$backend$status, "available")
  expect_identical(report$backend$version, pin$version)
  expect_identical(report$build$status, "verified")
  expect_identical(report$build$roles, "openai_comparative_ordinary")
  expect_identical(report$build$package_payload_sha256, pin$package_payload_sha256)
})

test_that("new ordinary references select the verified build for offline preparation and reading", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  console <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY")
  alternate <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ALTERNATE")
  skip_if(!all(nzchar(c(console, alternate))), "Supply the verified #193 and alternate consoles.")
  skip_if(!nzchar(system.file("tests", package = "pairwiseLLM")) ||
            isTRUE(getOption("pkgload.test")), "Requires installed pairwiseLLM with tests.")

  folder <- withr::local_tempdir(pattern = "ordinary identity caf\u00e9 ; ")
  study <- p4_study_spec(folder)
  pin <- read_backend_pin()$openai_comparative_ordinary
  store <- file.path(folder, "store")
  role <- "openai_comparative_ordinary"
  withr::local_options(pairwisellm.backend = console)
  prepare <- function(executable = NULL) {
    prepare_pairwise_batch(study$spec, study$pairs, "001", store, executable, backend_pin = role)
  }
  expect_error(prepare(alternate), class = "pairwisellm_batch_backend_build_mismatch")
  expect_false(file.exists(store))
  prepared <- prepare()
  ref <- prepared$reference
  expect_identical(ref$backend, pin)
  expect_identical(pairwise_batch_status(ref)$crosswalk, prepared$crosswalk)
  expect_error(pairwise_batch_status(ref, alternate), class = "pairwisellm_batch_backend_build_mismatch")
  read_cut <- function(executable = NULL) {
    import_pairwise_batch_results(study$pairs, ref$run_id, ref$store, ref$source_manifest_sha256, executable)
  }
  expect_error(read_cut(alternate), class = "pairwisellm_batch_backend_build_mismatch")
  cut <- read_cut()
  expect_identical(cut$provenance$compatibility_pin, pin)
  expect_equal(nrow(cut$model), 0L)
  reader <- Sys.getenv("PAIRWISELLM_TEST_BATCH_RESULT_READER")
  if (nzchar(reader)) {
    cut_ref <- verify_pairwise_batch_result_cut(ref, cut$provenance$manifest$bundle_id, reader)
    reopened <- import_pairwise_batch_results(study$pairs, executable = reader,
                                               reference = ref, result_cut = cut_ref)
    expect_identical(reopened$provenance$manifest, cut$provenance$manifest)
    expect_identical(reopened$scientific, cut$scientific)
    expect_false(reopened$provenance$scientific_complete)
  }
})

test_that("the verified ordinary build preserves an earlier reference and the original receipt", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  ordinary <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY")
  ordinary_fixture <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY_FIXTURE")
  earlier <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_EARLIER")
  alternate <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ALTERNATE")
  skip_if(!all(nzchar(c(ordinary, ordinary_fixture, earlier, alternate))),
          "Supply the verified #193 console and fixture, #191 console and same-version alternate console.")
  skip_if(!nzchar(system.file("tests", package = "pairwiseLLM")) ||
            isTRUE(getOption("pkgload.test")), "Requires installed pairwiseLLM with tests.")

  folder <- withr::local_tempdir(pattern = "ordinary handoff caf\u00e9 ; ")
  withr::local_envvar(c(OPENAI_API_KEY = NA_character_))
  python_for <- function(console) file.path(dirname(console), "python")
  driver <- normalizePath(test_path("fixtures", "compare-batch-350", "openai-collection.py"))
  env <- c(PATH = Sys.getenv("PATH"), HOME = folder, TMPDIR = tempdir(), LC_ALL = "C.UTF-8")
  drive <- function(action, ...) {
    result <- processx::run(python_for(ordinary),
      c("-IB", driver, action, ordinary_fixture, folder, ...),
      env = env, timeout = 60000L, error_on_status = FALSE)
    expect_identical(result$status, 0L, info = result$stderr)
    result$stdout
  }
  events <- function() lapply(jsonlite::parse_json(drive("events")), unlist)
  checkpoint <- file.path(folder, "interrupt-after-create")
  launcher <- function() {
    name <- "verified console"
    path <- file.path(folder, name)
    writeLines(c("#!/bin/sh",
      'case "$1 $2 ${3-}" in',
      '  "batch collect --help") [ -z "${OPENAI_API_KEY+x}" ] || exit 71 ;;',
      '  "batch submit "*|"batch collect "*) ;;',
      '  *) [ -z "${OPENAI_API_KEY+x}" ] || exit 71 ;;',
      "esac",
      'for arg do',
      '  case "$arg" in --openai-*|*synthetic-*-key*) exit 72 ;; esac',
      'done',
      paste('if [ "$1 $2" = "batch submit" ] && [ -f', shQuote(checkpoint),
            ']; then export JUDGMENTLLM_TEST_OPENAI_CUT=create_receipt; fi'),
      paste("exec env JUDGMENTLLM_TEST_OPENAI_STUDY=1",
            paste(shQuote(c(python_for(ordinary), "-IB", ordinary_fixture, "cli", folder, ordinary)),
                  collapse = " "), '"$@"')
    ), path, useBytes = TRUE)
    Sys.chmod(path, "0700")
    path
  }
  console <- launcher()
  withr::local_options(pairwisellm.backend = console)
  original_key <- c(OPENAI_API_KEY = "synthetic-batch-key")
  lookup <- c("LOOKUP", "openai")
  posts <- list(c("POST", "/v1/files"), c("POST", "/v1/batches"))

  study <- p4_study_spec(folder)
  pairs <- study$pairs[1:3, ]
  unlink(study$spec$pairs)
  write_pairwise_pairs(pairs, study$spec$pairs)
  pin <- pairwiseLLM:::read_backend_pin()
  role <- "openai_comparative_ordinary"
  wrong_build <- function(expr) {
    error <- expect_error(expr, "Wrong JudgmentLLM build.*Install the reviewed",
                          class = "pairwisellm_batch_backend_build_mismatch")
    expect_identical(error$package_version, pin[[role]]$version)
    expect_identical(error$expected_payload_sha256, pin[[role]]$package_payload_sha256)
    expect_false(identical(error$observed_payload_sha256, error$expected_payload_sha256))
  }
  # Use the earlier console and the original V1 reference for the single send.
  prepared <- prepare_pairwise_batch(study$spec, pairs, "001", file.path(folder, "store"), earlier)
  ref <- prepared$reference
  expect_identical(ref$backend, pin$backend)
  drive("configure-ordinary", prepared$crosswalk[[2L]]$member_key,
        prepared$crosswalk[[3L]]$member_key, "retain-receipt")
  wrong_build(submit_pairwise_batch(ref, alternate))
  wrong_build(collect_pairwise_batch(ref, alternate, credential = "ordinary"))
  wrong_build(import_pairwise_batch_results(pairs, ref$run_id, ref$store,
                                           ref$source_manifest_sha256, alternate, backend_pin = role))
  expect_error(submit_pairwise_batch(ref, earlier), "Install the reviewed",
               class = "pairwisellm_batch_backend_identity_unavailable")
  expect_identical(events(), list())
  expect_true(file.create(checkpoint))
  withr::with_envvar(original_key, expect_error(submit_pairwise_batch(ref),
    class = "pairwisellm_batch_submit_response_lost"))
  unlink(checkpoint)
  expect_identical(events(), c(list(lookup), posts))
  drive("read-only")
  expect_identical(pairwise_batch_status(ref)$data$batch$accepted_jobs, 0L)
  receipt_paths <- function() {
    paths <- list.files(ref$store, pattern = "[.]json$", recursive = TRUE, full.names = TRUE)
    paths[basename(dirname(paths)) == "operations"]
  }
  receipts <- receipt_paths()
  expect_length(receipts, 2L)
  committed <- c(file.path(ref$store, "pairwise-batch.json"), receipts)
  hashes <- vapply(committed, p2_manifest_sha, "")

  saved <- file.path(folder, "reference.rds")
  recovered <- file.path(folder, "recovered.rds")
  saveRDS(ref, saved)
  fresh <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
    paste("args <- commandArgs(TRUE); library(pairwiseLLM);",
          "saveRDS(submit_pairwise_batch(readRDS(args[1L])), args[2L])"),
    saved, recovered), env = c(env, PAIRWISELLM_BACKEND = console,
      R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    timeout = 60000L, error_on_status = FALSE)
  expect_identical(fresh$status, 0L, info = fresh$stderr)
  sent <- readRDS(recovered)
  expect_identical(sent$exit_status, 0L)
  expect_identical(sent$reference, ref)
  expect_identical(sent$submission_backend, pin[[role]])
  expect_identical(sent$data$batch$accepted_jobs, 1L)
  receipt <- sent$data$create_receipt
  expect_identical(receipt$remote_id, "batch_1")
  identities <- lapply(receipts, jsonlite::read_json)
  expect_setequal(vapply(identities, `[[`, "", "remote_id"), c("file-input_1", receipt$remote_id))
  expect_identical(vapply(identities, `[[`, "", "outcome"), rep("accepted", 2L))
  create <- identities[[match(paste0(receipt$instance_id, ".json"), basename(receipts))]]
  expect_identical(create[sort(names(create))], receipt[sort(names(receipt))])
  reopened <- pairwise_batch_status(ref)
  expect_identical(reopened, pairwise_batch_status(ref, earlier))
  expect_identical(reopened$reference, ref)
  expect_identical(reopened$data$batch$accepted_jobs, 1L)
  expect_identical(events(), c(list(lookup), posts))
  refused <- withr::with_envvar(c(OPENAI_API_KEY = "synthetic-replacement-key"), expect_error(
    collect_pairwise_batch(ref, credential = "ordinary", progress = TRUE),
    class = "pairwisellm_backend_command_error"
  ))
  expect_identical(refused$exit_status, 2L)
  expect_identical(refused$category, "validation")
  expect_identical(events(), c(list(lookup), posts, list(lookup)))

  drive("settle")
  messages <- capture.output(collected <- withr::with_envvar(original_key,
    collect_pairwise_batch(ref, credential = "ordinary", wait_seconds = 60,
                           progress = TRUE)), type = "message")
  expect_true(any(startsWith(messages, "Batch: Collection settled")))
  expect_identical(collected$collection_backend, pin[[role]])
  expect_identical(collected$exit_status, 0L)
  expect_identical(collected$reference, ref)
  expect_identical(collected$data$batch$accepted_jobs, 1L)
  ledger <- events()
  expect_identical(Filter(function(x) x[1L] == "POST", ledger), posts)
  expect_identical(Filter(function(x) x[1L] == "GET" && startsWith(x[2L], "/v1/batches/"), ledger),
                   list(c("GET", paste0("/v1/batches/", receipt$remote_id))))

  cut <- import_pairwise_batch_results(pairs, ref$run_id, ref$store, ref$source_manifest_sha256,
                                       backend_pin = role)
  expect_identical(cut$provenance$compatibility_pin, pin[[role]])
  comparison <- import_pairwise_batch_results(pairs, ref$run_id, ref$store,
                                               ref$source_manifest_sha256, earlier)
  fields <- c("crosswalk", "scientific", "model", "audit")
  expect_identical(cut[fields], comparison[fields])
  expect_identical(cut$crosswalk, prepared$crosswalk)
  expect_identical(cut$scientific[names(pairs)], tibble::as_tibble(pairs))
  expect_identical(cut$scientific$winner_pos, c(1L, 2L, 2L))
  expect_identical(build_bt_data(cut$model), p2_frozen_binary())
  attempts <- vapply(prepared$crosswalk, `[[`, "", "attempt_id")
  expect_identical(cut$scientific$attempt_id, attempts)
  expect_identical(cut$model$attempt_id, attempts)
  expect_setequal(cut$audit$results$attempt_id, attempts)
  expect_identical(cut$audit$results$disposition, rep("selected", 3L))
  expect_length(cut$audit$jobs, 1L)
  job <- cut$audit$jobs[[1L]]
  expect_identical(job$remote_id, receipt$remote_id)
  expect_length(cut$audit$members, 3L)
  usage <- lapply(cut$audit$members, function(member) member$evidence$usage)
  expect_identical(vapply(usage, `[[`, "", "attempt_id"), attempts)
  expect_identical(vapply(usage, `[[`, "", "submission_id"), rep(job$submission_id, 3L))
  tokens <- list(input_tokens = 20L, output_tokens = 10L, total_tokens = 30L,
                 cache_read_tokens = 3L, reasoning_tokens = 2L)
  expect_identical(lapply(usage, `[`, names(tokens)), rep(list(tokens), 3L))
  expect_identical(events(), ledger)
  expect_identical(receipt_paths(), receipts)
  expect_identical(vapply(committed, p2_manifest_sha, ""), hashes)
  drive("ordinary-privacy")

  reader <- Sys.getenv("PAIRWISELLM_TEST_BATCH_RESULT_READER")
  if (nzchar(reader)) {
    paths <- list.files(ref$store, recursive = TRUE, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    before <- vapply(paths, p2_manifest_sha, "")
    named <- verify_pairwise_batch_result_cut(ref, cut$provenance$manifest$bundle_id, reader)
    result <- import_pairwise_batch_results(pairs, executable = reader, reference = ref, result_cut = named)
    expect_identical(result[fields], cut[fields])
    expect_identical(result$provenance$preparation_backend, pin$backend)
    expect_identical(result$provenance$compatibility_pin, pin$comparative_batch_result_reader)
    expect_identical(result$provenance$manifest, cut$provenance$manifest)
    expect_error(import_pairwise_batch_results(pairs, executable = earlier, reference = ref, result_cut = named),
                 class = "pairwisellm_batch_backend_identity_unavailable")
    expect_identical(list.files(ref$store, recursive = TRUE, all.files = TRUE, no.. = TRUE, full.names = TRUE), paths)
    expect_identical(vapply(paths, p2_manifest_sha, ""), before)
  }
})
