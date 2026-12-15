test_that("the bound Jev route rejects grouped managed bulk-live before opening a console", {
  config <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(list(schema_version = 4L, task_kind = "pairwise", provider = "typesafe",
    endpoint = "systemone", execution = list(mode = "bulk_live",
      request_grouping = list(mode = "auto", max_questions_per_request = 3L))),
    config, auto_unbox = TRUE)
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if_not_installed("filelock", "1.0.2")
  root <- withr::local_tempdir()
  ref <- file.path(root, "ref.json")
  expect_error(prepare_pairwise_decisions_run(config, "unused", root, "unused.json", ref,
    executable = file.path(root, "absent"), provider = "typesafe"), "grouped Jev requires live mode")
  expect_length(list.files(root, all.files = TRUE, no.. = TRUE), 0L)
})

jev_bound_fixture_console <- function(root, executable, fixture, wakeup) {
  # The upstream fixture intercepts TypeSafe HTTP in the installed Python
  # process. Validate the child credential scope before loading the hook.
  wrapper <- file.path(root, "judgmentllm")
  writeLines(c(
    "#!/bin/bash", "set -eu",
    paste0("root=", shQuote(root)),
    paste0("export PYTHONPATH=", shQuote(fixture)),
    if (nzchar(wakeup)) paste0("export PAIRWISE_TEST_JEV_WAKEUP=", shQuote(wakeup)),
    'export JLLM_TYPESAFE_FIXTURE_ROOT="$root"',
    "export JLLM_TYPESAFE_FIXTURE_RESPONSE=bound_choice_confidence",
    "export JLLM_TYPESAFE_FIXTURE_DENY_CREDENTIALS=1 JLLM_TYPESAFE_FIXTURE_FAULT=",
    "for name in OPENAI_API_KEY ANTHROPIC_API_KEY GOOGLE_API_KEY GEMINI_API_KEY; do",
    '  if [[ -v "$name" ]]; then touch "$root/credential-leak"; exit 91; fi',
    "done",
    'if [[ "${1-} ${2-}" == "runs start" ]]; then',
    '  if [[ "${TYPESAFE_API_KEY-}" != synthetic-jev-key ]]; then exit 92; fi',
    "  export JLLM_TYPESAFE_FIXTURE_DENY_CREDENTIALS=0",
    '  if [[ -f "$root/fault" ]]; then read -r JLLM_TYPESAFE_FIXTURE_FAULT < "$root/fault"; fi',
    'elif [[ -v TYPESAFE_API_KEY ]]; then touch "$root/credential-leak"; exit 93',
    "fi",
    paste0("exec ", shQuote(executable), ' "$@"')
  ), wrapper)
  Sys.chmod(wrapper, "0700")
  wrapper
}

test_that("installed bound Jev recovers grouped live and independent managed bulk-live Choice", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JEV_BOUND")
  hook <- Sys.getenv("PAIRWISELLM_TEST_JEV_BOUND_FIXTURE")
  skip_if(!nzchar(executable) || !nzchar(hook), "Set the exact #250 installed console and fixture path")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  executable <- normalizePath(executable)
  root <- normalizePath(withr::local_tempdir())
  fixture <- file.path(root, "fixture")
  dir.create(fixture)
  # Hook failures are fatal, so a broken fixture cannot proceed to the command.
  # The launcher for this opt-in test also blocks network sockets.
  hook <- normalizePath(file.path(hook, "sitecustomize.py"), mustWork = TRUE)
  wakeup <- Sys.getenv("PAIRWISELLM_TEST_JEV_BOUND_WAKEUP")
  if (nzchar(wakeup)) wakeup <- normalizePath(wakeup, mustWork = TRUE)
  writeLines(c("import os, runpy",
    "try:",
    "    wakeup = os.environ.get('PAIRWISE_TEST_JEV_WAKEUP')",
    "    if wakeup: runpy.run_path(wakeup)",
    paste0("    runpy.run_path(", jsonlite::toJSON(hook, auto_unbox = TRUE), ")"),
    "except BaseException:",
    "    os._exit(94)"), file.path(fixture, "sitecustomize.py"))

  withr::local_envvar(c(TYPESAFE_API_KEY = "synthetic-jev-key", OPENAI_API_KEY = "inert-openai",
    ANTHROPIC_API_KEY = "inert-anthropic", GOOGLE_API_KEY = "inert-google", GEMINI_API_KEY = "inert-gemini"))
  inputs <- p2_sched1_inputs(root, test_path("fixtures", "compare-decisions-350"))
  inputs$criteria$description <- paste("Compare criterion", 1:3, "using evidence.")
  for (mode in c("live", "bulk_live")) {
    group <- identical(mode, "live")
    count <- if (group) 4L else 12L
    folder <- file.path(root, mode)
    store <- file.path(folder, "store")
    dir.create(store, recursive = TRUE)
    wrapper <- jev_bound_fixture_console(folder, executable, fixture, wakeup)
    saved <- write_pairwise_decisions_schedule(inputs$pairs, inputs$source, store, file.path(folder, "schedule.json"))
    grouping <- if (group) list(mode = "auto", max_questions_per_request = 3L) else list(mode = "single")
    spec <- pairwise_spec("typesafe", "systemone", "jev-1.14.0", inputs$responses, inputs$criteria,
      pair_presentations = saved$pair_presentations, schema_version = 4L, capture = "full",
      strict_capabilities = FALSE, execution = pairwise_execution(mode = mode, explanations = FALSE,
        concurrency = 1L, request_grouping = grouping))
    config <- file.path(folder, "config.json")
    write_pairwise_spec(spec, config)
    reference <- file.path(folder, "run.json")
    result_ref <- file.path(folder, "result.json")
    ledger <- file.path(folder, "forwards")
    fault <- file.path(folder, "fault")
    withr::with_options(list(pairwisellm.backend = wrapper), {
      prepared <- prepare_pairwise_decisions_run(config, mode, store, saved$schedule_file, reference,
                                                  provider = "typesafe")
      expect_identical(prepared$status$data$decisions$physical_requests, count)
      expect_false(prepared$status$start_requested)
      expect_false(file.exists(ledger))
      expect_error(start_pairwise_decisions_run(reference, recover = TRUE), "original Jev start record")
      withr::with_envvar(c(TYPESAFE_API_KEY = NA_character_), {
        expect_error(start_pairwise_decisions_run(reference), class = "pairwisellm_decisions_missing_key")
      })
      expect_false(pairwise_decisions_status(reference)$start_requested)
      # Stop after the final result commits but before the backend reports
      # settlement. Fresh recovery must use the durable evidence without resending.
      writeLines("before_final_status", fault)
      expect_message(expect_error(start_pairwise_decisions_run(reference, progress = TRUE),
                                  class = "pairwisellm_decisions_start_blocked"),
                     "Decisions processing started", fixed = TRUE)
      expect_length(readLines(ledger), count)
      held <- pairwise_decisions_status(reference)
      expect_true(held$start_requested)
      expect_identical(held$data$results, 12L)
      expect_error(start_pairwise_decisions_run(reference), "already requested")
      expect_error(publish_pairwise_decisions_result_cut(reference = reference))
      unlink(fault)
      reopen_script <- file.path(folder, "recover.R")
      writeLines(c(
        "library(pairwiseLLM)",
        "args <- commandArgs(TRUE)",
        "x <- recover_pairwise_decisions_run(args[[1]])",
        "stopifnot(x$status$start_requested, length(x$occurrences) == 12L)",
        "x <- start_pairwise_decisions_run(args[[1]], recover = TRUE, progress = FALSE)",
        "stopifnot(x$exit_status == 3L, x$data$unresolved_submissions == 0L)",
        "invisible(publish_pairwise_decisions_result_cut(reference = args[[1]], reference_out = args[[2]]))"
      ), reopen_script)
      child <- processx::run(file.path(R.home("bin"), "Rscript"),
        c("--vanilla", reopen_script, reference, result_ref), timeout = 90000,
        env = c("current", PAIRWISELLM_BACKEND = wrapper))
      expect_identical(child$stderr, "")
      expect_length(readLines(ledger), count)
    })

    snapshot <- function() {
      files <- list.files(store, recursive = TRUE, all.files = TRUE, full.names = TRUE)
      tools::md5sum(files)
    }
    before <- snapshot()
    cut <- import_pairwise_decisions_result_cut(result_ref, executable = wrapper)
    expect_identical(snapshot(), before)
    expect_true(cut$provenance$cut_complete)
    expect_false(any(file.exists(file.path(folder, c("credential-leak", "unexpected-credential-lookup")))))
    rows <- cut$scientific
    outcomes <- rep(c("invalid_confidence", "invalid_confidence", "accepted"), 4L)
    accepted <- rows$trait_id == "03"
    expect_identical(rows$pair_uid, inputs$pairs$pair_uid)
    expect_identical(rows$source_pair_uid, inputs$pairs$source_pair_uid)
    expect_identical(rows$presented_order, inputs$pairs$presented_order)
    expect_identical(rows$is_reversal, inputs$pairs$is_reversal)
    expect_identical(rows$repetition_index, inputs$pairs$repetition_index)
    expect_identical(rows$status, outcomes)
    expect_identical(rows$confidence, rep(c(NA_real_, NA_real_, 0), 4L))
    audit <- cut$audit$questions[match(rows$pair_uid, cut$audit$questions$pair_uid), ]
    expect_identical(vapply(audit$evidence, `[[`, "", "confidence_state"),
                     rep(c("omitted", "null", "reported"), 4L))
    expect_identical(rows$p_first[accepted], rep(.8, 4L))
    expect_identical(rows$p_second[accepted], rep(.2, 4L))
    left_first <- vapply(rows$presented_order[accepted], `[[`, "", 1L) == rows$left_item_id[accepted]
    expect_identical(rows$p_left[accepted], ifelse(left_first, .8, .2))
    expect_identical(rows$p_right[accepted], ifelse(left_first, .2, .8))
    expect_identical(cut$model$pair_uid, rows$pair_uid[accepted])
    expect_identical(cut$model$better_id, vapply(rows$presented_order[accepted], `[[`, "", 2L))
    expect_length(unique(rows$task_id), 12L)
    expect_length(unique(rows$question_key), 12L)
    expect_length(unique(rows$presentation_id), 4L)
    usage <- pairwise_request_usage(cut)
    expect_equal(nrow(usage), count)
    expect_equal(sum(usage$input_tokens), if (group) 504L else 1464L)
    expect_identical(usage$output_tokens[!is.na(usage$output_tokens)], rep(0, 4L))
    expect_setequal(usage$attempt_id, audit$attempt_id)

    wire <- lapply(readLines(file.path(folder, "wire.jsonl")), jsonlite::fromJSON)
    expect_length(wire, count)
    expect_true(all(lengths(lapply(wire, `[[`, "keys")) == if (group) 3L else 1L))
    expect_setequal(unlist(lapply(wire, `[[`, "keys")), rows$question_key)
  }
})
