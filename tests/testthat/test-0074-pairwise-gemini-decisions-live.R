test_that("the Gemini route binding refuses mismatches before reservation and preserves later failures", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_DECISIONS_LIVE")
  skip_if(!nzchar(executable), "Run with the verified JudgmentLLM #209 console and google extra.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  folder <- normalizePath(withr::local_tempdir())
  fixture <- normalizePath(test_path("fixtures", "compare-gemini-decisions"))
  bound <- p3_bound_fixture(folder, test_path("fixtures", "compare-decisions-350"))
  store <- bound$store
  schedule <- bound$saved$schedule_file
  reference <- file.path(folder, "run.json")
  ledger <- file.path(folder, "forwards")
  fault <- ""
  env <- pairwiseLLM:::backend_process_env
  run_process <- pairwiseLLM:::run_backend_process
  local_mocked_bindings(backend_process_env = function() c(env(),
    PYTHONPATH = fixture, PAIRWISE_GEMINI_BOUND = "1", PAIRWISE_GEMINI_LEDGER = ledger,
    PAIRWISE_GEMINI_FAULT = fault), .package = "pairwiseLLM")

  invoke <- function(..., exit = 0L) {
    result <- run_process(executable, c(..., paste0("--store=", store), "--json"))
    expect_identical(result$status, exit, info = result$stderr)
    jsonlite::parse_json(result$stdout)
  }
  prepare <- function(config, id = "gemini-live", ref = reference) {
    prepare_pairwise_decisions_run(config, id, store, schedule, ref, executable, provider = "gemini")
  }
  expect_error(prepare(bound$config), "expected the gemini/decisions comparative route")
  expect_identical(list.files(store, all.files = TRUE, no.. = TRUE), character())
  expect_false(any(file.exists(reference, paste0(reference, ".prepare.json"), ledger)))

  config <- file.path(folder, "gemini.json")
  spec <- pairwise_spec("gemini", "decisions", "gemini-decision-1",
    bound$inputs$responses, bound$inputs$criteria, schema_version = 4L, capture = "minimal",
    pair_presentations = bound$saved$pair_presentations,
    execution = pairwise_execution(mode = "live", concurrency = 1L, explanations = FALSE,
      request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
  write_pairwise_spec(spec, config)
  original <- readBin(config, "raw", n = file.size(config))
  digest <- p2_manifest_sha(config)

  # Change only the root bytes at the actual prepare boundary, after R has
  # verified a matching plan and persisted its intent.
  stale_reference <- file.path(folder, "stale.json")
  stale <- with_mocked_bindings(
    expect_error(prepare(config, ref = stale_reference), class = "pairwisellm_backend_command_error"),
    run_backend_process = function(exe, args, ...) {
      if (identical(head(args, 2L), c("runs", "prepare"))) {
        expect_true(all(c("--expect-provider=gemini", "--expect-endpoint=decisions",
          paste0("--expect-config-sha256=", digest)) %in% args))
        writeBin(c(original, charToRaw("\n")), config)
      }
      run_process(exe, args, ...)
    }, .package = "pairwiseLLM")
  expect_identical(stale$exit_status, 2L)
  expect_identical(stale$category, "validation")
  stale_intent <- jsonlite::read_json(paste0(stale_reference, ".prepare.json"))
  expect_identical(stale_intent$config_sha256, digest)
  expect_false(file.exists(stale_reference))
  expect_identical(invoke("runs", "list")$data$runs, list())

  # Replan the corrected configuration with exactly the same ID.
  writeBin(original, config)
  prepared <- prepare(config)
  expect_identical(prepared$status$reference$run_id, "gemini-live")
  expect_identical(prepared$status$data$decisions$known_invocations, 0L)
  expect_identical(recover_pairwise_decisions_preparation(reference, executable)$occurrences,
                   prepared$occurrences)

  later <- file.path(folder, "integrity.json")
  fault <- "change_config_during_freeze"
  unsealed <- expect_error(prepare(config, id = "unsealed", ref = later),
                           class = "pairwisellm_backend_command_error")
  fault <- ""
  expect_identical(unsealed$exit_status, 1L)
  expect_identical(unsealed$category, "execution")
  expect_identical(readBin(config, "raw", n = file.size(config)), c(original, charToRaw("\n")))
  expect_false(file.exists(later))
  expect_true(file.exists(paste0(later, ".prepare.json")))
  reserved <- invoke("runs", "status", "--run=unsealed")
  expect_identical(reserved$run_status, "created")
  expect_null(reserved$data[["preparation"]])
  expect_identical(reserved$data$requests, 0L)
  expect_error(recover_pairwise_decisions_preparation(later, executable),
               class = "pairwisellm_backend_command_error")

  writeBin(original, config)
  replacement <- file.path(folder, "replacement.json")
  expect_error(prepare(config, id = "unsealed", ref = replacement),
               class = "pairwisellm_backend_command_error")
  expect_false(any(file.exists(replacement, paste0(replacement, ".prepare.json"), ledger)))
  expect_identical(invoke("runs", "status", "--run=unsealed"), reserved)
})

test_that("the pinned Gemini live console prepares and recovers only the original grouped schedule", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_DECISIONS_LIVE")
  skip_if(!nzchar(executable), "Run with the verified JudgmentLLM #209 console and google extra.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  folder <- normalizePath(withr::local_tempdir())
  fixture <- normalizePath(test_path("fixtures", "compare-gemini-decisions"))
  inputs <- p2_sched1_inputs(folder, test_path("fixtures", "compare-decisions-350"))
  env <- pairwiseLLM:::backend_process_env
  run_process <- pairwiseLLM:::run_backend_process
  old_console <- Sys.getenv("PAIRWISELLM_TEST_DECISIONS_EXTERNAL_CUT")
  fault <- ""
  withr::local_envvar(c(OPENAI_API_KEY = "unused-openai-placeholder",
                       GOOGLE_API_KEY = NA_character_, GEMINI_API_KEY = NA_character_))
  local_mocked_bindings(backend_process_env = function() c(env(),
    PYTHONPATH = fixture, GOOGLE_GENAI_HTTP_CLIENT = "httpx", PAIRWISE_GEMINI_BOUND = "1",
    PAIRWISE_GEMINI_LEDGER = ledger, PAIRWISE_GEMINI_FAULT = fault), .package = "pairwiseLLM")

  for (lose_reply in c(FALSE, TRUE)) {
    root <- file.path(folder, if (lose_reply) "loss" else "normal")
    store <- file.path(root, "store")
    dir.create(store, recursive = TRUE)
    ledger <- file.path(root, "forwards")
    saved <- write_pairwise_decisions_schedule(inputs$pairs, inputs$source, store,
                                               file.path(root, "schedule.json"))
    expect_identical(p2_manifest_sha(saved$pair_presentations), p2_manifest_sha(inputs$source))
    config <- file.path(root, "config.json")
    spec <- pairwise_spec("gemini", "decisions", "gemini-decision-1", inputs$responses,
      inputs$criteria, pair_presentations = saved$pair_presentations, schema_version = 4L,
      capture = if (lose_reply) "full" else "minimal",
      execution = pairwise_execution(mode = "live", explanations = FALSE,
        concurrency = 1L, request_grouping = list(mode = "auto", max_questions_per_request = 3L)))
    write_pairwise_spec(spec, config)
    original <- c(config, saved$pair_presentations, saved$schedule_file, inputs$responses)
    initial_hashes <- vapply(original, p2_manifest_sha, "")
    reference <- file.path(root, "run.json")
    run_id <- "gemini-live"
    prepare <- function(console = executable) prepare_pairwise_decisions_run(
      config, run_id, store, saved$schedule_file, reference, console, provider = "gemini")
    if (!lose_reply) {
      for (unsupported in c("independent", "bulk_live")) {
        wire <- jsonlite::read_json(config)
        if (identical(unsupported, "independent")) {
          wire$pairs <- file.path(root, "independent-pairs.jsonl")
          write_pairwise_pairs(inputs$pairs[1L, c("pair_uid", "pair_id", "trait_id",
            "left_item_id", "right_item_id", "presented_order")], wire$pairs)
          wire$pair_presentations <- NULL
          wire$execution$request_grouping <- list(mode = "single")
        } else {
          wire$execution$mode <- "bulk_live"
        }
        bad_config <- file.path(root, paste0(unsupported, ".json"))
        bad_reference <- file.path(root, paste0(unsupported, "-ref.json"))
        jsonlite::write_json(wire, bad_config, auto_unbox = TRUE)
        expect_error(prepare_pairwise_decisions_run(bad_config, unsupported, store,
          saved$schedule_file, bad_reference, executable, provider = "gemini"),
          class = "pairwisellm_backend_command_error")
        expect_false(file.exists(bad_reference))
      }
      runs <- run_process(executable, c("runs", "list", paste0("--store=", store), "--json"))
      expect_identical(jsonlite::parse_json(runs$stdout)$data$runs, list())
    }
    if (nzchar(old_console)) {
      expect_error(prepare(old_console), class = "pairwisellm_decisions_backend_build_mismatch")
      expect_false(file.exists(paste0(reference, ".prepare.json")))
    }
    if (lose_reply) {
      fault <- "after_preparation_seal"
      expect_error(prepare(), class = "pairwisellm_decisions_prepare_response_lost")
      expect_false(file.exists(reference))
      fault <- ""
      prepared <- recover_pairwise_decisions_preparation(reference, executable)
    } else {
      prepared <- prepare()
    }
    ref <- prepared$status$reference
    expect_identical(ref$backend$commit, "92ecc53a44eb14fd274b9e91f0b193fa0e53fa7b")
    expect_identical(ref$preparation_identity,
      jsonlite::read_json(paste0(reference, ".prepare.json"))$preparation_identity)
    expect_false(prepared$status$start_requested)
    expect_identical(prepared$status$data$decisions$known_invocations, 0L)
    planned <- prepared$occurrences
    expect_length(planned, nrow(inputs$pairs))
    expect_identical(anyDuplicated(vapply(planned, `[[`, "", "task_id")), 0L)
    expect_length(unique(vapply(planned, `[[`, "", "presentation_id")), 4L)
    expect_length(unique(vapply(planned, function(x) x$identity$attempt_id, "")), 4L)
    expect_identical(prepared$provenance$source_manifest_sha256, ref$source_manifest_sha256)
    expect_false(file.exists(ledger))
    expect_error(start_pairwise_decisions_run(reference, executable, recover = TRUE),
                 "original Gemini start record")
    start <- function(recover = FALSE) withr::with_envvar(
      c(GOOGLE_API_KEY = "synthetic-gemini-placeholder", GEMINI_API_KEY = "unused-gemini-placeholder"),
      start_pairwise_decisions_run(reference, executable, recover = recover))

    if (lose_reply) {
      fault <- "forward"
      expect_error(start(), "paid start response is unavailable")
      stopped <- pairwise_decisions_status(reference, executable)
      expect_true(stopped$start_requested)
      expect_true(stopped$data$recovery_required)
      expect_identical(stopped$data$submission_certainty$unknown, 1L)
      expect_identical(readLines(ledger), "3")
      expect_error(start(), "already requested")
      fault <- "after_evidence_receipt"
      expect_error(start(recover = TRUE), "paid start response is unavailable")
      expect_identical(pairwise_decisions_status(reference, executable)$data$results, 6L)
      expect_identical(readLines(ledger), rep("3", 4L))
    }
    fault <- ""
    started <- if (lose_reply) {
      start_pairwise_decisions_run(reference, executable, timeout = 30, recover = TRUE)
    } else {
      start()
    }
    expect_identical(started$exit_status, 3L)
    expect_identical(started$data$results, if (lose_reply) 9L else 12L)
    expect_identical(started$data$submission_certainty$unknown, if (lose_reply) 1L else 0L)
    expect_identical(started$data$retry_operations, 0L)
    expect_identical(readLines(ledger), rep("3", 4L))
    forwarded <- lapply(readLines(paste0(ledger, ".jsonl")), jsonlite::parse_json)
    expect_identical(unlist(forwarded), vapply(planned, `[[`, "", "question_key"))

    # Recovery with receipts alone has no credential in the child environment.
    settled <- start_pairwise_decisions_run(reference, executable, timeout = 30, recover = TRUE)
    expect_identical(settled$data$retry_operations, 0L)
    expect_identical(settled$data$submission_certainty, started$data$submission_certainty)

    # Read the original audit in a fresh R process.
    child <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", paste(
      'args <- commandArgs(TRUE); library(pairwiseLLM);',
      'state <- recover_pairwise_decisions_run(args[[1L]], args[[2L]]);',
      'saveRDS(state, args[[3L]])'
    ), reference, executable, file.path(root, "recovery.rds")),
      env = c(env(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
      timeout = 45000L, error_on_status = FALSE)
    expect_identical(child$status, 0L, info = child$stderr)
    recovered <- readRDS(file.path(root, "recovery.rds"))
    expect_identical(recovered$occurrences, planned)
    expect_identical(recovered$status$data$submission_certainty, started$data$submission_certainty)
    expect_identical(readLines(ledger), rep("3", 4L))
    if (!lose_reply) {
      for (path in original) {
        bytes <- readBin(path, "raw", n = file.size(path))
        writeBin(c(bytes, charToRaw("\n")), path)
        tryCatch({
          if (identical(path, saved$schedule_file)) {
            expect_error(pairwise_decisions_status(reference, executable), "schedule commitment")
          } else {
            expect_error(start(recover = TRUE), "did not report a completed start")
          }
        }, finally = writeBin(bytes, path))
      }
    }
    expect_identical(vapply(original, p2_manifest_sha, ""), initial_hashes)

    # Create disposable V2 evidence for #388's external file-only reader.
    # This works even where the test namespace remaps trusted ancestor UIDs.
    published <- run_process(executable, c("results", "publish-decisions", paste0("--run=", run_id),
      paste0("--store=", store), "--json"))
    expect_identical(published$status, 0L, info = published$stderr)
    directory <- pairwiseLLM:::pairwise_decisions_run_directory(store, run_id)
    destination <- file.path(root, "cut")
    digest <- materialize_pairwise_external_fixture(jsonlite::parse_json(published$stdout),
                                                    directory, destination)
    result_reference <- file.path(root, "cut.json")
    registry <- file.path(store, "registry.sqlite3")
    files <- function() list.files(store, recursive = TRUE, all.files = TRUE, full.names = TRUE)
    inventory <- function() {
      paths <- files()
      list(paths = paths, dirs = list.dirs(store), metadata = file.info(paths)[c("mode", "mtime")],
           hashes = vapply(setdiff(paths, registry), p2_manifest_sha, ""))
    }
    store_paths <- c(files(), list.dirs(store))
    modes <- file.info(store_paths)$mode
    cut <- tryCatch({
      expect_true(all(Sys.chmod(files(), "0400")))
      expect_true(all(Sys.chmod(list.dirs(store), "0500")))
      expect_true(Sys.chmod(registry, "0000"))
      expect_true(file.access(registry, 4L) != 0L)
      before <- inventory()
      value <- recover_pairwise_decisions_result_cut(run_id, store, ref$source_manifest_sha256,
        saved$schedule_file, destination, result_reference, handoff_sha256 = digest, executable = executable)
      expect_identical(import_pairwise_decisions_result_cut(result_reference, executable = executable), value)
      if (nzchar(old_console)) {
        expect_error(import_pairwise_decisions_result_cut(result_reference, executable = old_console),
                     class = "pairwisellm_decisions_backend_build_mismatch")
      }
      expect_identical(inventory(), before)
      value
    }, finally = Sys.chmod(store_paths, modes))
    expect_identical(cut$audit$occurrences$record, planned)
    expect_identical(cut$audit$occurrences$pair_uid, inputs$pairs$pair_uid)
    expect_identical(cut$scientific$presented_order, inputs$pairs$presented_order)
    expect_identical(cut$scientific$original_order, rep(list(c("001", "002")), 12L))
    expect_identical(cut$provenance$manifest$usage_high_water_mark, if (lose_reply) 3L else 4L)
    expect_setequal(vapply(cut$audit$physical, function(x) x$identity$attempt_id, ""),
                    unique(vapply(planned, function(x) x$identity$attempt_id, "")))
    usage <- Filter(Negate(is.null), lapply(cut$audit$physical, `[[`, "selected_usage"))
    expect_length(usage, if (lose_reply) 3L else 4L)
    expect_identical(vapply(usage, `[[`, 0L, "total_tokens"), rep(120L, length(usage)))
    expect_identical(cut$provenance$cut_complete, !lose_reply)
    q <- cut$audit$questions[match(inputs$pairs$pair_uid, cut$audit$questions$pair_uid), ]
    expect_identical(vapply(q$evidence[c(9L, 12L)], `[[`, "", "confidence_state"), c("omitted", "null"))
    expect_identical(vapply(q$evidence[c(9L, 12L)], `[[`, "", "winner_id"), c("002", "001"))
    expect_identical(vapply(q$evidence[c(9L, 12L)], `[[`, 0, "p_left"), c(.28, .72))
    expect_identical(cut$scientific$status[c(9L, 12L)], rep("invalid_confidence", 2L))
    expect_false(any(c("009", "012") %in% cut$model$pair_uid))
    accepted <- c(if (!lose_reply) 1:3, 4:6, 8L, 11L)
    expect_identical(cut$model$pair_uid, inputs$pairs$pair_uid[accepted])
    expect_identical(cut$scientific$winner_id[accepted],
      c(if (!lose_reply) c("002", "001", "002"), "001", "002", "001", "001", "002"))
    expect_identical(cut$scientific$confidence[accepted],
      c(if (!lose_reply) c(.5, .5000002, .7200002), .5, .5000002, .7200002, .5000002, .5000002))
    expect_identical(cut$scientific$p_left[accepted], c(if (!lose_reply) c(.5, .5, .28), .5, .5, .72, .5, .5))
    expect_identical(cut$scientific$p_right[accepted], c(if (!lose_reply) c(.5, .5, .72), .5, .5, .28, .5, .5))
    expect_identical(build_bt_data(cut$model)$result, c(if (!lose_reply) c(1, 0, 1), 1, 0, 1, 0, 0))
    expect_identical(readLines(ledger), rep("3", 4L))
  }
})
