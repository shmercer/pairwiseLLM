test_that("installed #185 takes over an ordinary Batch prepared and accepted by #191", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  ordinary <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY")
  ordinary_fixture <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY_FIXTURE")
  progress <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_PROGRESS")
  progress_fixture <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_PROGRESS_FIXTURE")
  skip_if(!all(nzchar(c(ordinary, ordinary_fixture, progress, progress_fixture))),
          "Supply the verified #191 and #185 consoles and their fixtures.")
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
  launcher <- function(name, console, fixture) {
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
      paste("exec env JUDGMENTLLM_TEST_OPENAI_STUDY=1",
            paste(shQuote(c(python_for(console), "-IB", fixture, "cli", folder, console)),
                  collapse = " "), '"$@"')
    ), path, useBytes = TRUE)
    Sys.chmod(path, "0700")
    path
  }
  old <- launcher("ordinary console", ordinary, ordinary_fixture)
  replacement <- launcher("progress console", progress, progress_fixture)
  original_key <- c(OPENAI_API_KEY = "synthetic-batch-key")
  lookup <- c("LOOKUP", "openai")
  posts <- list(c("POST", "/v1/files"), c("POST", "/v1/batches"))

  study <- p4_study_spec(folder)
  pairs <- study$pairs[1:3, ]
  unlink(study$spec$pairs)
  write_pairwise_pairs(pairs, study$spec$pairs)
  prepared <- prepare_pairwise_batch(study$spec, pairs, "001", file.path(folder, "store"), old)
  ref <- prepared$reference
  drive("configure-ordinary", prepared$crosswalk[[2L]]$member_key,
        prepared$crosswalk[[3L]]$member_key, "retain-receipt")
  expect_identical(events(), list())
  sent <- withr::with_envvar(original_key, submit_pairwise_batch(ref, old))
  expect_identical(sent$exit_status, 0L)
  expect_identical(sent$reference, ref)
  expect_identical(sent$data$batch$accepted_jobs, 1L)
  expect_identical(events(), c(list(lookup), posts))
  receipt <- sent$data$create_receipt
  expect_identical(receipt$remote_id, "batch_1")
  receipt_paths <- function() {
    paths <- list.files(ref$store, pattern = "[.]json$", recursive = TRUE, full.names = TRUE)
    paths[basename(dirname(paths)) == "operations"]
  }
  receipts <- receipt_paths()
  expect_length(receipts, 2L)
  identities <- lapply(receipts, jsonlite::read_json)
  expect_setequal(vapply(identities, `[[`, "", "remote_id"), c("file-input_1", receipt$remote_id))
  expect_identical(vapply(identities, `[[`, "", "outcome"), rep("accepted", 2L))
  create <- identities[[match(paste0(receipt$instance_id, ".json"), basename(receipts))]]
  expect_identical(create[sort(names(create))], receipt[sort(names(receipt))])
  committed <- c(file.path(ref$store, "pairwise-batch.json"), receipts)
  hashes <- vapply(committed, p2_manifest_sha, "")

  drive("read-only")
  reopened <- pairwise_batch_status(ref, replacement)
  expect_identical(reopened, pairwise_batch_status(ref, old))
  expect_identical(reopened$reference, ref)
  expect_identical(reopened$data$batch$accepted_jobs, 1L)
  expect_identical(events(), c(list(lookup), posts))
  refused <- withr::with_envvar(c(OPENAI_API_KEY = "synthetic-replacement-key"), expect_error(
    collect_pairwise_batch(ref, replacement, credential = "ordinary", progress = TRUE),
    class = "pairwisellm_backend_command_error"
  ))
  expect_identical(refused$exit_status, 2L)
  expect_identical(refused$category, "validation")
  expect_identical(events(), c(list(lookup), posts, list(lookup)))

  drive("settle")
  messages <- capture.output(collected <- withr::with_envvar(original_key,
    collect_pairwise_batch(ref, replacement, credential = "ordinary", wait_seconds = 60,
                           progress = TRUE)), type = "message")
  expect_true(any(startsWith(messages, "Batch: Collection settled")))
  expect_identical(collected$collection_backend, pairwiseLLM:::read_backend_pin()$openai_comparative_progress)
  expect_identical(collected$exit_status, 0L)
  expect_identical(collected$reference, ref)
  expect_identical(collected$data$batch$accepted_jobs, 1L)
  ledger <- events()
  expect_identical(Filter(function(x) x[1L] == "POST", ledger), posts)
  expect_identical(Filter(function(x) x[1L] == "GET" && startsWith(x[2L], "/v1/batches/"), ledger),
                   list(c("GET", paste0("/v1/batches/", receipt$remote_id))))

  read_cut <- function(console) import_pairwise_batch_results(pairs, ref$run_id, ref$store,
    ref$source_manifest_sha256, console, backend_pin = "openai_comparative_ordinary")
  cut <- read_cut(replacement)
  comparison <- read_cut(old)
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
})
