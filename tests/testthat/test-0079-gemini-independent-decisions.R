test_that("installed Gemini independent original schedules reopen without resending", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_INDEPENDENT")
  skip_if(!nzchar(executable), "Set the verified merged JudgmentLLM console")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  folder <- normalizePath(withr::local_tempdir())
  fixture <- normalizePath(test_path("fixtures", "compare-gemini-decisions"))
  inputs <- p2_sched1_inputs(folder, test_path("fixtures", "compare-decisions-350"))
  env <- pairwiseLLM:::backend_process_env
  fault <- ""
  withr::local_envvar(c(OPENAI_API_KEY = NA_character_, GOOGLE_API_KEY = NA_character_, GEMINI_API_KEY = NA_character_))
  local_mocked_bindings(backend_process_env = function() c(env(), PYTHONPATH = fixture,
    GOOGLE_GENAI_HTTP_CLIENT = "httpx", PAIRWISE_GEMINI_BOUND = "1", PAIRWISE_GEMINI_SINGLE = "1",
    PAIRWISE_GEMINI_LEDGER = ledger, PAIRWISE_GEMINI_FAULT = fault), .package = "pairwiseLLM")
  for (mode in c("live", "bulk_live")) {
    root <- file.path(folder, mode)
    store <- file.path(root, "store")
    dir.create(store, recursive = TRUE)
    ledger <- file.path(root, "forwards")
    saved <- write_pairwise_decisions_schedule(inputs$pairs, inputs$source, store, file.path(root, "schedule.json"))
    spec <- pairwise_spec("gemini", "decisions", "gemini-decision-1", inputs$responses, inputs$criteria,
      pair_presentations = saved$pair_presentations, schema_version = 4L, capture = "full",
      execution = pairwise_execution(mode = mode, explanations = FALSE, concurrency = 1L,
        request_grouping = list(mode = "single")))
    config <- file.path(root, "config.json")
    write_pairwise_spec(spec, config)
    reference <- file.path(root, "run.json")
    prepared <- prepare_pairwise_decisions_run(config, mode, store, saved$schedule_file, reference,
                                                executable, provider = "gemini")
    occurrences <- prepared$occurrences
    expect_length(occurrences, nrow(inputs$pairs))
    expect_length(unique(vapply(occurrences, function(x) x$identity$attempt_id, "")), nrow(inputs$pairs))
    expect_identical(vapply(occurrences, `[[`, "", "source_presentation_id"), inputs$pairs$source_presentation_id)
    expect_false(file.exists(ledger))
    expect_error(start_pairwise_decisions_run(reference, executable, recover = TRUE), "original Gemini start record")
    start <- function() withr::with_envvar(c(GOOGLE_API_KEY = "synthetic-gemini-placeholder"),
      start_pairwise_decisions_run(reference, executable))
    started <- start()
    expect_identical(started$data$retry_operations, 0L)
    expect_identical(readLines(ledger), rep("1", nrow(inputs$pairs)))
    expect_error(start(), "already requested")
    child <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", paste(
      'args <- commandArgs(TRUE); library(pairwiseLLM);',
      'x <- recover_pairwise_decisions_run(args[[1]], args[[2]]); saveRDS(x, args[[3]])'),
      reference, executable, file.path(root, "recovered.rds")),
      env = c(env(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)), timeout = 60000L)
    expect_identical(child$status, 0L, info = child$stderr)
    expect_identical(readRDS(file.path(root, "recovered.rds"))$occurrences, occurrences)
    reopened <- start_pairwise_decisions_run(reference, executable, recover = TRUE)
    expect_identical(reopened$data$retry_operations, 0L)
    expect_identical(readLines(ledger), rep("1", nrow(inputs$pairs)))
    cutfile <- file.path(root, "cut-ref.json")
    cut <- publish_pairwise_decisions_result_cut(reference = reference, executable = executable, reference_out = cutfile)
    expect_identical(import_pairwise_decisions_result_cut(cutfile, executable = executable), cut)
    expect_identical(cut$audit$occurrences$record, occurrences)
    expect_identical(cut$scientific$presented_order, inputs$pairs$presented_order)
    expect_length(cut$audit$physical, nrow(inputs$pairs))
    expect_true(all(vapply(cut$audit$physical, function(p) !is.null(p$selected_usage), logical(1L))))
    q <- cut$audit$questions[match(inputs$pairs$pair_uid, cut$audit$questions$pair_uid), ]
    expect_identical(vapply(q$evidence[c(9L, 12L)], `[[`, "", "confidence_state"), c("omitted", "null"))
    expect_identical(cut$scientific$status[c(9L, 12L)], rep("invalid_confidence", 2L))
    accepted <- c(1:6, 8L, 11L)
    expect_identical(cut$model$pair_uid, inputs$pairs$pair_uid[accepted])
    expect_identical(cut$scientific$winner_id[accepted], c("002", "001", "002", "001", "002", "001", "001", "002"))
    expect_identical(cut$scientific$confidence[accepted], c(.5, .5000002, .7200002, .5, .5000002, .7200002, .5000002, .5000002))
    expect_identical(cut$scientific$p_left[accepted], c(.5, .5, .28, .5, .5, .72, .5, .5))
    expect_identical(cut$scientific$p_right[accepted], c(.5, .5, .72, .5, .5, .28, .5, .5))
  }
})

test_that("fresh R recovery holds an uncertain independent send and never resends it", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_INDEPENDENT")
  skip_if(!nzchar(executable), "Set the verified merged JudgmentLLM console")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  root <- normalizePath(withr::local_tempdir())
  fixture <- normalizePath(test_path("fixtures", "compare-gemini-decisions"))
  inputs <- p2_sched1_inputs(root, test_path("fixtures", "compare-decisions-350"))
  store <- file.path(root, "store")
  dir.create(store)
  ledger <- file.path(root, "forwards")
  fault <- file.path(root, "fault")
  writeLines("forward", fault)
  console <- file.path(root, "console")
  writeLines(c("#!/bin/sh", paste("export PYTHONPATH=", shQuote(fixture), sep = ""),
    "export GOOGLE_GENAI_HTTP_CLIENT=httpx PAIRWISE_GEMINI_BOUND=1 PAIRWISE_GEMINI_SINGLE=1",
    paste("export PAIRWISE_GEMINI_LEDGER=", shQuote(ledger), sep = ""),
    paste("export PAIRWISE_GEMINI_FAULT=\"$(cat ", shQuote(fault), ")\"", sep = ""),
    paste("exec", shQuote(executable), '"$@"')), console)
  Sys.chmod(console, "0700")
  withr::local_envvar(c(OPENAI_API_KEY = NA_character_, GOOGLE_API_KEY = NA_character_, GEMINI_API_KEY = NA_character_))
  saved <- write_pairwise_decisions_schedule(inputs$pairs, inputs$source, store, file.path(root, "schedule.json"))
  spec <- pairwise_spec("gemini", "decisions", "gemini-decision-1", inputs$responses, inputs$criteria,
    pair_presentations = saved$pair_presentations, schema_version = 4L, capture = "full",
    execution = pairwise_execution(mode = "live", explanations = FALSE, concurrency = 1L,
      request_grouping = list(mode = "single")))
  config <- file.path(root, "config.json")
  write_pairwise_spec(spec, config)
  reference <- file.path(root, "run.json")
  prepared <- prepare_pairwise_decisions_run(config, "uncertain", store, saved$schedule_file, reference,
                                              console, provider = "gemini")
  expect_error(withr::with_envvar(c(GOOGLE_API_KEY = "synthetic-gemini-placeholder"),
    start_pairwise_decisions_run(reference, console)), "paid start response is unavailable")
  expect_identical(readLines(ledger), "1")
  expect_identical(pairwise_decisions_status(reference, console)$data$submission_certainty$unknown, 1L)
  writeLines("", fault)
  child <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", paste(
    'a <- commandArgs(TRUE); library(pairwiseLLM); Sys.setenv(GOOGLE_API_KEY="synthetic-gemini-placeholder");',
    'x <- start_pairwise_decisions_run(a[[1]], a[[2]], recover=TRUE); saveRDS(x, a[[3]])'),
    reference, console, file.path(root, "recovered.rds")),
    env = c(pairwiseLLM:::backend_process_env(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    timeout = 90000L, error_on_status = FALSE)
  expect_identical(child$status, 0L, info = child$stderr)
  recovered <- readRDS(file.path(root, "recovered.rds"))
  expect_identical(recovered$data$submission_certainty$unknown, 1L)
  expect_identical(recovered$data$retry_operations, 0L)
  expect_identical(readLines(ledger), rep("1", nrow(inputs$pairs)))
  again <- start_pairwise_decisions_run(reference, console, recover = TRUE)
  expect_identical(again$data$submission_certainty$unknown, 1L)
  expect_identical(readLines(ledger), rep("1", nrow(inputs$pairs)))
  cut <- publish_pairwise_decisions_result_cut(reference = reference, executable = console)
  expect_identical(cut$audit$occurrences$record, prepared$occurrences)
  expect_false(cut$provenance$cut_complete)
  expect_identical(length(Filter(Negate(is.null), lapply(cut$audit$physical, `[[`, "selected_usage"))),
                   nrow(inputs$pairs) - 1L)
})
