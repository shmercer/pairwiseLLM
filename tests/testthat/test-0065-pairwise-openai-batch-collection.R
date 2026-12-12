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
  for (value in list(NA, 1L, "TRUE", c(TRUE, FALSE), logical(), matrix(TRUE))) {
    expect_error(collect_pairwise_batch(NULL, progress = value), "progress",
                 class = "pairwisellm_invalid_spec")
  }
  expect_error(collect_pairwise_batch(NULL, wait_seconds = 86400),
               "original preparation reference", class = "pairwisellm_unverified_native_batch")
})

test_that("ordinary Terra preparation rejects unsupported settings before launching the backend", {
  local_mocked_bindings(run_backend_process = function(...) stop("unexpected backend launch"),
                        .package = "pairwiseLLM")
  folder <- withr::local_tempdir()
  study <- p4_study_spec(folder, "gpt-6.1-terra")
  store <- file.path(folder, "unsupported")
  prepare <- function(spec) {
    prepare_pairwise_batch(spec, study$pairs, "001", store,
                           backend_pin = "openai_comparative_ordinary")
  }
  for (generation in list(pairwise_generation(), pairwise_generation(max_output_tokens = 2047L),
                          pairwise_generation(max_output_tokens = 2049L))) {
    spec <- study$spec
    spec$generation <- generation
    expect_error(prepare(spec), "2,048 token cap", class = "pairwisellm_invalid_spec")
    expect_false(file.exists(store))
  }
  spec <- study$spec
  spec$model <- "gpt-6.1-terra-preview"
  expect_error(prepare(spec), "supported comparative model", class = "pairwisellm_invalid_spec")
  spec <- study$spec
  spec$endpoint <- "chat.completions"
  expect_error(prepare(spec), class = "pairwisellm_invalid_spec")
  spec <- study$spec
  spec$prompt$structured_output <- "text"
  expect_error(prepare(spec), class = "pairwisellm_invalid_spec")
  expect_false(file.exists(store))
})

test_that("the ordinary route rejects a multi-shard Terra preparation", {
  manifest <- list(generation = list(model = "gpt-6.1-terra"), batch_shard_count = 2L)
  expect_error(pairwiseLLM:::pairwise_verify_ordinary_batch_route(manifest), "single-shard",
               class = "pairwisellm_invalid_spec")
})

p4_check_readonly_result_cuts <- function(accepted, partial, settled, reader, ordinary) {
  pairs <- accepted$pairs
  ref <- accepted$ref
  store <- ref$store
  folder <- dirname(store)
  snapshot <- function() {
    paths <- list.files(store, all.files = TRUE, recursive = TRUE, include.dirs = TRUE,
                        full.names = TRUE, no.. = TRUE)
    setNames(vapply(paths, function(path) if (dir.exists(path)) "directory" else p2_manifest_sha(path), ""), paths)
  }
  before <- snapshot()
  ledger <- accepted$events()
  partial_id <- partial$provenance$manifest$bundle_id
  settled_id <- settled$provenance$manifest$bundle_id
  expect_false(identical(partial_id, settled_id))

  separate <- file.path(folder, "independent crosswalks")
  expect_true(dir.create(separate))
  expect_error(verify_pairwise_batch_result_cut(ref, partial_id, reader, separate),
               class = "pairwisellm_backend_command_error")
  expect_length(list.files(separate, all.files = TRUE, no.. = TRUE), 0L)
  expect_identical(snapshot(), before)
  p2_cli(reader, c("batch", "crosswalk"), store, "--file", paste0("--bundle-id=", partial_id),
         paste0("--destination=", separate))
  expect_identical(snapshot(), before)

  partial_ref <- verify_pairwise_batch_result_cut(ref, partial_id, reader, separate)
  settled_ref <- verify_pairwise_batch_result_cut(ref, settled_id, reader)
  expect_identical(settled_ref$reader$package_payload_sha256,
                   read_backend_pin()$comparative_batch_result_reader$package_payload_sha256)
  expect_identical(partial_ref$source_manifest_sha256, settled_ref$source_manifest_sha256)
  expect_false(identical(partial_ref$audit_manifest_sha256, settled_ref$audit_manifest_sha256))
  expect_identical(snapshot(), before)

  saved <- file.path(folder, "saved partial.rds")
  output <- file.path(folder, "reopened partial.rds")
  research <- file.path(folder, "research replay")
  saveRDS(list(pairs = pairs, reference = ref, result_cut = partial_ref), saved)
  result <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
    paste("args <- commandArgs(TRUE); library(pairwiseLLM); original <- readRDS(args[1L]);",
          "cut <- do.call(import_pairwise_batch_results, c(original, research_dir = args[2L]));",
          "saveRDS(cut, args[3L])"), saved, research, output),
    env = c(PATH = Sys.getenv("PATH"), HOME = folder, TMPDIR = tempdir(), LC_ALL = "C.UTF-8",
            PAIRWISELLM_BACKEND = reader, R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    timeout = 60000L, error_on_status = FALSE)
  expect_identical(result$status, 0L, info = result$stderr)
  previous <- readRDS(output)
  latest <- import_pairwise_batch_results(pairs, executable = reader, reference = ref, result_cut = settled_ref)
  fields <- c("crosswalk", "audit", "scientific", "model")
  expect_identical(previous[fields], partial[fields])
  expect_identical(latest[fields], settled[fields])
  expect_identical(previous$provenance$manifest, partial$provenance$manifest)
  expect_identical(latest$provenance$manifest, settled$provenance$manifest)
  expect_identical(latest$provenance$preparation_backend, ref$backend)
  expect_null(previous$provenance$run_status)
  expect_false(previous$provenance$scientific_complete)
  expect_true(latest$provenance$scientific_complete)
  expect_identical(previous$model$pair_uid, pairs$pair_uid[3L])
  expect_identical(build_bt_data(latest$model), p2_frozen_binary())
  replayed <- replay_pairwise_batch_results(research, previous$research_export$manifest_sha256)
  expect_identical(replayed$scientific, previous$scientific)
  expect_identical(replayed$provenance$result_cut, previous$provenance$result_cut)
  expect_false(replayed$provenance$scientific_complete)

  read <- function(schedule = pairs, preparation = ref, cut = partial_ref, executable = reader, ...) {
    import_pairwise_batch_results(schedule, executable = executable, reference = preparation,
                                  result_cut = cut, ...)
  }
  expect_error(read(schedule = pairs[c(2L, 1L, 3L), ]), "preparation schedule commitment")
  expect_error(read(executable = ordinary), class = "pairwisellm_batch_backend_build_mismatch")
  expect_error(read(research_dir = file.path(store, "research")), "outside the original execution store")
  expect_error(read(cut = NULL), "saved result cut")
  wrong <- partial_ref
  wrong$bundle_id <- settled_id
  expect_error(read(cut = wrong), class = "pairwisellm_backend_command_error")
  wrong <- partial_ref
  wrong$run_id <- "002"
  expect_error(read(cut = wrong), "saved result cut")
  wrong <- ref
  wrong$source_manifest_sha256 <- strrep("b", 64L)
  expect_error(read(preparation = wrong), "store receipt")
  expect_identical(snapshot(), before)
  expect_identical(accepted$events(), ledger)
}

p4_check_ordinary_batch <- function(model) {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  console <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY")
  fixture <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY_FIXTURE")
  skip_if(!nzchar(console) || !nzchar(fixture), "Supply the verified #193 console and fixture.")
  skip_if(!nzchar(system.file("tests", package = "pairwiseLLM")) ||
            isTRUE(getOption("pkgload.test")), "Requires installed pairwiseLLM with tests.")
  python <- file.path(dirname(console), "python")
  driver <- normalizePath(test_path("fixtures", "compare-batch-350", "openai-collection.py"))
  original_key <- "synthetic-batch-key"
  ordinary_pin <- pairwiseLLM:::read_backend_pin()$openai_comparative_ordinary
  prepare <- function(disposition, cut = FALSE) {
    folder <- withr::local_tempdir(pattern = "ordinary Batch caf\u00e9 ; ", .local_envir = parent.frame())
    study <- p4_study_spec(folder, model)
    pairs <- study$pairs[1:3, ]
    unlink(study$spec$pairs)
    write_pairwise_pairs(pairs, study$spec$pairs)
    store <- file.path(folder, "store")
    prepared <- prepare_pairwise_batch(study$spec, pairs, "001", store, console,
                                       backend_pin = "openai_comparative_ordinary")
    ref <- prepared$reference
    expect_identical(ref$kind, "pairwise_openai_responses_batch")
    expect_identical(ref$backend, ordinary_pin)
    expect_identical(prepared$data$batch$jobs, 1L)
    expect_identical(prepared$data$batch$accepted_jobs, 0L)
    saved <- file.path(folder, "original.rds")
    saveRDS(list(pairs = pairs, reference = ref), saved)
    env <- c(PATH = Sys.getenv("PATH"), HOME = folder, TMPDIR = tempdir(), LC_ALL = "C.UTF-8",
             R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
    drive <- function(action, ...) {
      result <- processx::run(python, c("-IB", driver, action, fixture, folder, ...),
                             env = env, timeout = 60000L, error_on_status = FALSE)
      expect_identical(result$status, 0L, info = result$stderr)
      result$stdout
    }
    drive("configure-ordinary", prepared$crosswalk[[2L]]$member_key,
          prepared$crosswalk[[3L]]$member_key, disposition)
    write_launcher <- function(name, checkpoint = "") {
      launcher <- file.path(folder, name)
      writeLines(c("#!/bin/sh",
        'case "$1 $2" in',
        '  "batch submit"|"batch collect") ;;',
        '  *) [ -z "${OPENAI_API_KEY+x}" ] || exit 71 ;;',
        'esac',
        'for arg do',
        '  case "$arg" in --openai-*|*synthetic-*-key*) exit 72 ;; esac',
        'done',
        '[ -z "${DBUS_SESSION_BUS_ADDRESS+x}${OPENAI_PROJECT+x}${ANTHROPIC_API_KEY+x}" ] || exit 73',
        paste("exec env JUDGMENTLLM_TEST_OPENAI_STUDY=1",
          paste0("JUDGMENTLLM_TEST_OPENAI_CUT=", shQuote(checkpoint)),
          paste(shQuote(c(python, "-IB", fixture, "cli", folder, console)), collapse = " "), '"$@"')
      ), launcher, useBytes = TRUE)
      Sys.chmod(launcher, "0700")
      launcher
    }
    launcher <- write_launcher("ordinary synthetic console")
    interrupted <- if (cut) write_launcher("interrupt after receipt", "create_receipt")
    fresh <- function(operation, key = NULL, executable = launcher, rows = 128L, wait = 0) {
      output <- tempfile("ordinary-", tmpdir = folder)
      result <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
        paste0("args <- commandArgs(TRUE); library(pairwiseLLM); original <- readRDS(args[1L]); ",
               "ref <- original$reference; console <- args[2L]; wait <- as.numeric(args[5L]); ",
               "out <- tryCatch(switch(args[3L], submit = submit_pairwise_batch(ref, console), ",
               "status = pairwise_batch_status(ref, console), ",
               "collect = collect_pairwise_batch(ref, console, credential = 'ordinary', ",
               "max_result_rows = as.integer(args[4L]), ",
               "wait_seconds = if (wait > 0) wait)), error = identity); ",
               "if (args[3L] == 'collect' && !inherits(out, 'error')) ",
               "out$cut <- import_pairwise_batch_results(original$pairs, ref$run_id, ref$store, ",
               "ref$source_manifest_sha256, console, backend_pin = 'openai_comparative_ordinary'); ",
               "saveRDS(out, args[6L])"),
        saved, executable, operation, as.character(rows), as.character(wait), output),
        env = c(env, if (!is.null(key)) c(OPENAI_API_KEY = key),
                DBUS_SESSION_BUS_ADDRESS = "unix:path=/synthetic-must-be-filtered",
                OPENAI_PROJECT = "synthetic-project-must-be-filtered",
                ANTHROPIC_API_KEY = "synthetic-other-provider-must-be-filtered"),
        error_on_status = FALSE, timeout = 60000L)
      expect_identical(result$status, 0L, info = result$stderr)
      readRDS(output)
    }
    list(pairs = pairs, ref = ref, crosswalk = prepared$crosswalk, drive = drive,
         fresh = fresh, interrupted = interrupted,
         events = function() lapply(jsonlite::parse_json(drive("events")), unlist))
  }
  lookup <- c("LOOKUP", "openai")
  sent <- list(lookup, c("POST", "/v1/files"), c("POST", "/v1/batches"))

  accepted <- prepare("retain-receipt", cut = TRUE)
  expect_identical(accepted$events(), list())
  first <- accepted$fresh("submit", original_key, accepted$interrupted)
  expect_s3_class(first, "pairwisellm_batch_submit_response_lost")
  expect_identical(first$reference, accepted$ref)
  expect_identical(accepted$events(), sent)
  accepted$drive("read-only")
  expect_identical(accepted$fresh("status")$data$batch$accepted_jobs, 0L)
  expect_identical(accepted$events(), sent)
  files <- list.files(accepted$ref$store, recursive = TRUE, full.names = TRUE)
  receipts <- files[basename(dirname(files)) == "operations" & endsWith(files, ".json")]
  expect_length(receipts, 2L)
  hashes <- vapply(receipts, p2_manifest_sha, "")
  expect_false(any(grepl("approval|budget", basename(files))))
  uploaded <- jsonlite::parse_json(accepted$drive("ordinary-wire", model))
  expect_identical(names(uploaded), vapply(accepted$crosswalk, `[[`, "", "member_key"))
  expect_identical(unname(unlist(uploaded)), rep(2048L, 3L))

  recovered <- accepted$fresh("submit")
  expect_identical(recovered$exit_status, 0L)
  expect_identical(recovered$status, "ok")
  expect_identical(recovered$reference, accepted$ref)
  expect_identical(recovered$submission_backend, ordinary_pin)
  expect_identical(recovered$data$batch$accepted_jobs, 1L)
  receipt <- recovered$data$create_receipt
  expect_identical(receipt$remote_id, "batch_1")
  expect_identical(receipt$outcome, "accepted")
  on_disk <- jsonlite::read_json(receipts[basename(receipts) == paste0(receipt$instance_id, ".json")])
  expect_identical(receipt[sort(names(receipt))], on_disk[sort(names(on_disk))])
  expect_identical(accepted$fresh("submit")$data$create_receipt, receipt)
  expect_identical(accepted$events(), sent)
  expect_identical(vapply(receipts, p2_manifest_sha, ""), hashes)

  missing <- accepted$fresh("collect")
  expect_s3_class(missing, "pairwisellm_batch_collection_missing_key")
  expect_identical(accepted$events(), sent)
  replacement <- accepted$fresh("collect", "synthetic-replacement-key")
  expect_s3_class(replacement, "pairwisellm_backend_command_error")
  expect_identical(replacement$exit_status, 2L)
  expect_identical(replacement$category, "validation")
  expect_identical(accepted$events(), c(sent, list(lookup)))

  accepted$drive("settle")
  partial <- accepted$fresh("collect", original_key, rows = 1L, wait = 1)
  expect_identical(partial$exit_status, 3L)
  expect_identical(partial$cut$scientific$status, c("missing", "missing", "accepted"))
  settled <- accepted$fresh("collect", original_key, wait = 60)
  expect_identical(settled$exit_status, 0L)
  expect_identical(settled$collection_backend, ordinary_pin)
  expect_identical(settled$reference, accepted$ref)
  expect_identical(settled$cut$audit$jobs[[1L]]$remote_id, receipt$remote_id)
  expect_identical(settled$cut$provenance$compatibility_pin, ordinary_pin)
  expect_identical(settled$cut$crosswalk, accepted$crosswalk)
  expect_identical(settled$cut$scientific[names(accepted$pairs)], tibble::as_tibble(accepted$pairs))
  expect_identical(settled$cut$scientific$winner_id, c("001", "001", "002"))
  expect_identical(settled$cut$scientific$winner_pos, c(1L, 2L, 2L))
  expect_true(all(is.na(settled$cut$scientific[c("p_left", "p_right", "p_tie", "confidence")])))
  expect_identical(settled$cut$scientific$status, rep("accepted", 3L))
  expect_identical(settled$cut$model$pair_uid, accepted$pairs$pair_uid)
  expect_identical(build_bt_data(settled$cut$model), p2_frozen_binary())
  expect_identical(vapply(receipts, p2_manifest_sha, ""), hashes)
  events <- accepted$events()
  expect_identical(Filter(function(event) event[1L] == "POST", events), sent[-1L])
  expect_true(any(vapply(events, identical, logical(1L), c("GET", "/v1/batches/batch_1"))))
  reader <- Sys.getenv("PAIRWISELLM_TEST_BATCH_RESULT_READER")
  if (identical(model, "gpt-6.1-terra") && nzchar(reader)) {
    p4_check_readonly_result_cuts(accepted, partial$cut, settled$cut, reader, console)
  }
  accepted$drive("ordinary-privacy")

  if (identical(model, "gpt-6-luna")) {
    unknown <- prepare("lose-create-ack")
    unclear <- unknown$fresh("submit", original_key)
    expect_identical(unclear$exit_status, 3L)
    expect_identical(unclear$status, "partial")
    expect_identical(unclear$reference, unknown$ref)
    expect_null(unclear$data$create_receipt)
    expect_identical(unclear$data$batch$unresolved_operations, 1L)
    expect_identical(unknown$events(), sent)
    expect_identical(unknown$fresh("submit")$data, unclear$data)
    expect_identical(unknown$fresh("submit", original_key)$data, unclear$data)
    expect_identical(unknown$events(), sent)
    unknown$drive("ordinary-privacy")
  }
}

test_that("ordinary installed Luna Batch recovers a capped submission and collects with its original key", {
  p4_check_ordinary_batch("gpt-6-luna")
})

test_that("ordinary installed Terra Batch recovers a capped submission and imports its original comparisons", {
  p4_check_ordinary_batch("gpt-6.1-terra")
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
  bus <- "unix:path=/synthetic-batch-keyring-session"
  write_launcher <- function(name, console, fixture) {
    launcher <- file.path(folder, name)
    python <- file.path(dirname(console), "python")
    writeLines(c("#!/bin/sh",
      'if [ "$1" = batch ] && [ "$2" = collect ] && [ "$3" != --help ]; then',
      paste('  [ "${DBUS_SESSION_BUS_ADDRESS-}" =', shQuote(bus), "] || exit 71"),
      "else",
      '  [ -z "${DBUS_SESSION_BUS_ADDRESS-}" ] || exit 71',
      "fi",
      '[ -z "${OPENAI_API_KEY+x}" ] || exit 72',
      paste("exec env JUDGMENTLLM_TEST_OPENAI_STUDY=1",
      "JUDGMENTLLM_TEST_OPENAI_KEYRING=1", paste(shQuote(c(python, "-IB", fixture,
        "cli", folder, console)), collapse = " "), '"$@"')), launcher, useBytes = TRUE)
    Sys.chmod(launcher, "0700")
    launcher
  }
  launcher <- write_launcher("synthetic console", console, fixture)
  fresh <- function(..., error = FALSE, executable = launcher, streaming = FALSE) {
    output <- tempfile("collection-", tmpdir = folder)
    process <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
      paste0("args <- commandArgs(TRUE); library(pairwiseLLM); original <- readRDS(args[1L]); ",
             "out <- tryCatch(do.call(collect_pairwise_batch, c(list(original$reference, args[2L]), ",
             "jsonlite::fromJSON(args[5L], simplifyVector=FALSE))), error = identity); ",
             "if (!inherits(out, 'error')) out$cut <- import_pairwise_batch_results(original$pairs, ",
             "original$reference$run_id, original$reference$store, ",
             "original$reference$source_manifest_sha256, args[3L]); saveRDS(out, args[4L])"),
      saved, executable, base_console, output, jsonlite::toJSON(list(...), auto_unbox = TRUE)),
      env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
              OPENAI_API_KEY = "synthetic-must-be-filtered", DBUS_SESSION_BUS_ADDRESS = bus),
      error_on_status = FALSE, timeout = 60000L)
    expect_identical(process$status, 0L, info = process$stderr)
    out <- readRDS(output)
    if (!error) {
      pin <- pairwiseLLM:::read_backend_pin()
      expect_identical(out$reference, ref)
      expect_identical(out$collection_backend,
                       if (streaming) pin$openai_comparative_progress else pin$openai_comparative_collection)
      expect_identical(out$cut$crosswalk, prepared$crosswalk)
      expect_identical(out$cut$scientific[names(pairs)], tibble::as_tibble(pairs))
      expect_identical(out$cut$audit$jobs[[1L]]$remote_id, "batch_1")
      expect_identical(p2_manifest_sha(prepared_ref), local_sha)
      expect_identical(receipt_hashes(), original_receipts)
    }
    if (streaming) {
      expect_match(process$stderr, "Batch: Collection started", fixed = TRUE)
      expect_match(process$stderr, "Batch: Collection settled", fixed = TRUE)
    } else {
      expect_identical(process$stderr, "")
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
  expect_s3_class(fresh(progress = TRUE, error = TRUE), "pairwisellm_batch_progress_unavailable")
  progress_console <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_PROGRESS")
  progress_fixture <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_PROGRESS_FIXTURE")
  if (nzchar(progress_console) && nzchar(progress_fixture)) {
    progress_launcher <- write_launcher("synthetic progress console", progress_console, progress_fixture)
    streamed <- fresh(progress = TRUE, executable = progress_launcher, streaming = TRUE)
    expect_identical(streamed$exit_status, 0L)
    expect_identical(streamed$cut$scientific, settled$cut$scientific)
  }
  expect_identical(Filter(function(event) event[1L] == "POST", events()), uploads)
  expect_identical(unlink(c(study$paths, config)), 0L)
  reopened <- import_pairwise_batch_results(pairs, ref$run_id, ref$store,
    ref$source_manifest_sha256, base_console)
  expect_identical(reopened$scientific, settled$cut$scientific)
  expect_error(import_pairwise_batch_results(pairs[c(2L, 1L, 3L), ], ref$run_id, ref$store,
    ref$source_manifest_sha256, base_console), "preparation schedule commitment")
})
