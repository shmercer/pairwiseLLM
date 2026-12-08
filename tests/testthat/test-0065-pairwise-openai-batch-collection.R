test_that("collection validates typed wait controls before invoking the backend", {
  local_mocked_bindings(run_backend_process = function(...) stop("unexpected backend launch"),
                        .package = "pairwiseLLM")
  for (value in list(0, -1, 86401, Inf, NA_real_, "60", c(1, 2))) {
    expect_error(collect_pairwise_batch(NULL, wait_seconds = value), "wait_seconds",
                 class = "pairwisellm_invalid_spec")
  }
  expect_error(collect_pairwise_batch(NULL, poll_interval_seconds = 0), "poll_interval_seconds")
  expect_error(collect_pairwise_batch(NULL, deadline_seconds = 31), "deadline_seconds")
  expect_error(collect_pairwise_batch(NULL, max_result_rows = 129L), "max_result_rows")
  expect_error(collect_pairwise_batch(NULL, wait_seconds = 86400),
               "original preparation reference", class = "pairwisellm_unverified_native_batch")
})

test_that("the installed CLI collects the original receipt and admits its winner-only cuts", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  base_console <- p2_console()
  console <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_COLLECTION")
  fixture <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_FIXTURE")
  skip_if(!nzchar(console) || !nzchar(fixture), "Supply the #181 installed console and private fixture.")
  skip_if(!nzchar(system.file("tests", package = "pairwiseLLM")) ||
            isTRUE(getOption("pkgload.test")), "Requires installed pairwiseLLM with tests.")
  folder <- withr::local_tempdir(pattern = "original Batch caf\u00e9 ; ")
  python <- file.path(dirname(console), "python")
  fixture_driver <- normalizePath(test_path("fixtures", "compare-batch-350", "openai-collection.py"))
  drive <- function(action, ...) {
    result <- processx::run(python, c("-IB", fixture_driver, action, fixture, folder, ...),
                            timeout = 60000L, error_on_status = FALSE)
    expect_identical(result$status, 0L, info = result$stderr)
    result$stdout
  }
  study <- p4_study_spec(folder)
  pairs <- study$pairs[1:3, ]
  rownames(pairs) <- NULL
  unlink(study$spec$pairs)
  write_pairwise_pairs(pairs, study$spec$pairs)
  store <- file.path(folder, "store")
  prepared <- prepare_pairwise_batch(study$spec, pairs, "001", store, base_console)
  ref <- prepared$reference
  config <- file.path(store, "pairwise-batch-config.json")
  prepared_ref <- file.path(store, "pairwise-batch.json")
  local_sha <- p2_manifest_sha(prepared_ref)
  saved <- file.path(folder, "original.rds")
  saveRDS(list(pairs = pairs, reference = ref), saved)

  refusal <- expect_error(collect_pairwise_batch(ref, console),
                          class = "pairwisellm_backend_command_error")
  expect_identical(refusal$exit_status, 2L)
  expect_identical(refusal$category, "unsupported_capability")
  expect_identical(p2_manifest_sha(prepared_ref), local_sha)

  drive("admit", console, ref$source_manifest_sha256,
        prepared$crosswalk[[2L]]$member_key, prepared$crosswalk[[3L]]$member_key)
  status <- pairwise_batch_status(ref, base_console)
  expect_identical(status$data$batch$accepted_jobs, 0L)
  operations <- list.files(store, pattern = "[.]json$", recursive = TRUE, full.names = TRUE)
  receipts <- operations[basename(dirname(operations)) == "operations"]
  expect_length(receipts, 2L)
  create <- Filter(function(path) identical(jsonlite::read_json(path)$remote_id, "batch_1"),
                   receipts)
  expect_length(create, 1L)
  receipt_hashes <- function() vapply(receipts, p2_manifest_sha, "")
  original_receipts <- receipt_hashes()
  uploads <- list(c("POST", "/v1/files"), c("POST", "/v1/batches"))
  events <- function() lapply(jsonlite::parse_json(drive("events")), unlist)
  expect_identical(events(), uploads)

  # The launcher enters the existing private transport fixture, which executes
  # the installed console. The admission override has already been disabled.
  launcher <- file.path(folder, "synthetic console")
  bus <- "unix:path=/synthetic-batch-keyring-session"
  writeLines(c("#!/bin/sh",
    'if [ "$1" = batch ] && [ "$2" = collect ]; then',
    paste('  [ "${DBUS_SESSION_BUS_ADDRESS-}" =', shQuote(bus), "] || exit 71"),
    "else",
    '  [ -z "${DBUS_SESSION_BUS_ADDRESS-}" ] || exit 71',
    "fi",
    paste("exec env JUDGMENTLLM_TEST_OPENAI_STUDY=1",
    "JUDGMENTLLM_TEST_OPENAI_KEYRING=1", paste(shQuote(c(python, "-IB", fixture,
      "cli", folder, console)), collapse = " "), '"$@"')), launcher, useBytes = TRUE)
  Sys.chmod(launcher, "0700")
  fresh <- function(..., error = FALSE) {
    output <- tempfile("collection-", tmpdir = folder)
    process <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
      paste0("args <- commandArgs(TRUE); library(pairwiseLLM); original <- readRDS(args[1L]); ",
             "out <- tryCatch(do.call(collect_pairwise_batch, c(list(original$reference, args[2L]), ",
             "jsonlite::fromJSON(args[5L], simplifyVector=FALSE))), error = identity); ",
             "if (!inherits(out, 'error')) out$cut <- import_pairwise_batch_results(original$pairs, ",
             "original$reference$run_id, original$reference$store, ",
             "original$reference$source_manifest_sha256, args[3L]); saveRDS(out, args[4L])"),
      saved, launcher, base_console, output, jsonlite::toJSON(list(...), auto_unbox = TRUE)),
      env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
              OPENAI_API_KEY = "synthetic-must-be-filtered", DBUS_SESSION_BUS_ADDRESS = bus),
      error_on_status = FALSE, timeout = 60000L)
    expect_identical(process$status, 0L, info = process$stderr)
    out <- readRDS(output)
    if (!error) {
      expect_identical(out$reference, ref)
      expect_identical(out$collection_backend, pairwiseLLM:::read_backend_pin()$openai_comparative_collection)
      expect_identical(out$cut$crosswalk, prepared$crosswalk)
      expect_identical(out$cut$scientific[names(pairs)], tibble::as_tibble(pairs))
      expect_identical(out$cut$audit$jobs[[1L]]$remote_id, "batch_1")
      expect_identical(p2_manifest_sha(prepared_ref), local_sha)
      expect_identical(receipt_hashes(), original_receipts)
    }
    out
  }
  pending <- fresh(wait_seconds = 34, poll_interval_seconds = 31, deadline_seconds = 5)
  expect_identical(pending$exit_status, 3L)
  expect_identical(pending$status, "partial")
  expect_identical(pending$data$batch$accepted_jobs, 1L)
  expect_identical(pending$data$batch$missing_members, 3L)
  expect_identical(pending$cut$scientific$status, rep("missing", 3L))
  expect_equal(nrow(pending$cut$model), 0L)
  get <- c("GET", "/v1/batches/batch_1")
  expect_identical(events(), c(uploads, list(get, c("SLEEP", "31.0"), get, c("SLEEP", "3.0"))))

  # Removal of the original create receipt blocks collection before a read.
  detached <- paste0(create, ".detached")
  expect_true(file.rename(create, detached))
  before <- events()
  missing <- fresh(wait_seconds = 1, error = TRUE)
  expect_true(file.rename(detached, create))
  expect_s3_class(missing, "pairwisellm_backend_command_error")
  expect_identical(missing$exit_status, 2L)
  expect_identical(events(), before)

  drive("settle")
  partial <- fresh(wait_seconds = 1, max_result_rows = 1L)
  expect_identical(partial$exit_status, 3L)
  expect_identical(partial$status, "partial")
  expect_identical(partial$data$batch$missing_members, 2L)
  expect_identical(partial$cut$scientific$status, c("missing", "missing", "accepted"))
  expect_identical(partial$cut$model$pair_uid, pairs$pair_uid[3L])
  expect_identical(partial$cut$model$better_id, "002")

  settled <- fresh(wait_seconds = 64, poll_interval_seconds = 31)
  expect_identical(settled$exit_status, 0L)
  expect_identical(settled$status, "ok")
  expect_identical(settled$run_status, "completed")
  expect_identical(settled$data$batch$missing_members, 0L)
  expect_identical(settled$cut$scientific$winner_id, c("001", "001", "002"))
  expect_identical(settled$cut$scientific$winner_pos, c(1L, 2L, 2L))
  missing_fields <- c("p_left", "p_right", "p_tie", "p_first", "p_second", "confidence")
  expect_true(all(is.na(settled$cut$scientific[missing_fields])))
  records <- settled$cut$audit$results$record
  expect_true(all(vapply(records, function(row) {
    all(vapply(row[c("p_left", "p_right", "p_tie", "confidence", "explanation")], is.null, logical(1L)))
  }, logical(1L))))
  expect_identical(settled$cut$model$pair_uid, pairs$pair_uid)
  expect_identical(build_bt_data(settled$cut$model), p2_frozen_binary())
  expect_identical(fresh()$cut$scientific, settled$cut$scientific)
  expect_identical(Filter(function(event) event[1L] == "POST", events()), uploads)
  expect_identical(unlink(c(study$paths, config)), 0L)
  reopened <- import_pairwise_batch_results(pairs, ref$run_id, ref$store,
    ref$source_manifest_sha256, base_console)
  expect_identical(reopened$scientific, settled$cut$scientific)
  expect_error(import_pairwise_batch_results(pairs[c(2L, 1L, 3L), ], ref$run_id, ref$store,
    ref$source_manifest_sha256, base_console), "preparation schedule commitment")
})
