test_that("the installed Gemini V4 import preserves Choices and identities across orientations", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_DECISIONS")
  skip_if(!nzchar(executable), "Run with the verified Gemini comparative Decisions console.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-gemini-decisions"))
  inputs <- p2_sched1_inputs(folder, test_path("fixtures", "compare-decisions-350"))
  original <- inputs$pairs
  env <- pairwiseLLM:::backend_process_env

  wrong_executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_DECISIONS_PREDECESSOR")
  run_process <- pairwiseLLM:::run_backend_process
  inventory <- function(path) {
    files <- list.files(path, recursive = TRUE, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    list(files = files, metadata = file.info(files)[c("size", "mtime")],
         sha256 = vapply(files, function(file) {
           con <- file(file, "rb")
           on.exit(close(con))
           paste0(openssl::sha256(con))
         }, ""))
  }
  for (mode in c("live", "bulk_live")) {
    root <- file.path(folder, mode)
    store <- file.path(root, "store")
    dir.create(store, recursive = TRUE)
    ledger <- file.path(root, "forwards")
    config <- file.path(root, "config.json")
    pairs <- original
    saved <- write_pairwise_decisions_schedule(pairs, inputs$source, store,
                                               file.path(root, "schedule.json"))
    write_pairwise_spec(pairwise_spec("gemini", "decisions", "gemini-decision-1",
      inputs$responses, inputs$criteria, pair_presentations = saved$pair_presentations,
      schema_version = 4L, capture = "minimal", execution = pairwise_execution(
        mode = mode, explanations = FALSE, concurrency = 1L,
        request_grouping = list(mode = "auto", max_questions_per_request = 3L))),
      config)

    # Only the synthetic producer receives a placeholder key and intercepts the SDK.
    produced <- processx::run(executable, c("run", paste0("--config=", config),
      paste0("--store=", store), "--json"), timeout = 30000L, error_on_status = FALSE,
      env = c(env(), PYTHONPATH = fixture, GOOGLE_GENAI_HTTP_CLIENT = "httpx",
              GOOGLE_API_KEY = "synthetic-gemini-placeholder",
              PAIRWISE_GEMINI_LEDGER = ledger))
    expect_identical(produced$status, 3L, info = paste(mode, produced$stderr))
    run <- jsonlite::parse_json(produced$stdout)
    forwards <- rep("3", 4L)
    expect_identical(readLines(ledger), forwards)
    manifest <- run$artifacts$manifest
    seal <- paste0(openssl::sha256(readBin(manifest, "raw", n = file.size(manifest))))
    importer <- function(console = executable, digest = seal) {
      import_pairwise_decisions_results(pairs, run$run_id, store, digest, console, saved$schedule_file)
    }
    commands <- character()
    track <- function(expression) {
      with_mocked_bindings(expression, run_backend_process = function(executable, args, ...) {
        if (!identical(args[[1L]], "--read-retained")) {
          commands <<- c(commands, paste(head(args, 2L), collapse = " "))
        }
        run_process(executable, args, ...)
      }, .package = "pairwiseLLM")
    }
    if (identical(mode, "live")) {
      before <- inventory(store)
      expect_error(track(importer(digest = strrep("0", 64L))), "manifest bytes")
      expect_identical(commands, character())
      if (nzchar(wrong_executable)) {
        expect_error(track(importer(wrong_executable)), class = "pairwisellm_decisions_backend_build_mismatch")
        expect_identical(commands, c("--version", "installed-identity --json"))
        commands <- character()
      }
      expect_identical(inventory(store), before)
    }
    cut <- track(importer())
    expect_identical(commands, c("--version", "installed-identity --json", "runs status",
                                 "results publish-decisions"))
    expect_true(pairwiseLLM:::pairwise_sha256(cut$provenance$handoff_sha256))
    if (identical(mode, "live")) {
      # The public handoff revalidates the snapshot even when the cut already exists.
      commands <- character()
      again <- track(importer())
      expect_true(pairwiseLLM:::pairwise_sha256(again$provenance$handoff_sha256))
      again$provenance$handoff_sha256 <- cut$provenance$handoff_sha256
      expect_identical(again, cut)
      expect_identical(commands, c("--version", "installed-identity --json", "runs status",
                                   "results publish-decisions"))
    }
    expect_identical(readLines(ledger), forwards)
    expect_true(cut$provenance$cut_complete)
    expect_identical(cut$provenance$source$mode, mode)
    expect_identical(cut$provenance$manifest$provenance_manifest_version, 5L)
    expect_identical(cut$provenance$manifest$physical_row_version, 4L)
    expect_identical(cut$provenance$compatibility_pin$commit,
                     "cef14225e0fb8cc5edeb3ad447641cc62907aafa")
    expect_length(cut$audit$physical, length(forwards))
    expect_identical(anyDuplicated(cut$scientific$pair_uid), 0L)
    q <- cut$audit$questions[match(pairs$pair_uid, cut$audit$questions$pair_uid), ]
    expect_identical(q$pair_uid, pairs$pair_uid)
    expect_identical(anyDuplicated(q$question_key), 0L)
    expect_identical(anyDuplicated(q$task_id), 0L)
    expect_identical(cut$scientific$presented_order, original$presented_order)
    expect_identical(cut$scientific$original_order, rep(list(c("001", "002")), 12L))
    expect_identical(cut$audit$occurrences$pair_uid, original$pair_uid)
    expect_identical(cut$audit$occurrences$question_key, q$question_key)

    accepted <- c(1:6, 8L, 11L)
    expect_identical(cut$scientific$status, c(rep("accepted", 6L),
      "choice_probability_mismatch", "accepted", "invalid",
      "choice_probability_mismatch", "accepted", "invalid"))
    expect_identical(cut$model$pair_uid, pairs$pair_uid[accepted])
    s <- cut$scientific[accepted, ]
    expect_identical(s$winner_id, c("002", "001", "002", "001", "002", "001", "001", "002"))
    expect_identical(s$confidence, c(.5, .5000002, .7200002, .5, .5000002, .7200002,
                                     .5000002, .5000002))
    expect_identical(s$p_left, c(.5, .5, .28, .5, .5, .72, .5, .5))
    expect_identical(s$p_right, c(.5, .5, .72, .5, .5, .28, .5, .5))
    expect_identical(build_bt_data(cut$model), tibble::tibble(
      object1 = c("002", "002", "002", "001", "001", "001", "002", "001"),
      object2 = c("001", "001", "001", "002", "002", "002", "001", "002"),
      result = c(1, 0, 1, 1, 0, 1, 0, 0)))
    mismatch <- q$evidence[c(7L, 10L)]
    expect_identical(vapply(mismatch, `[[`, "", "winner_id"), c("001", "002"))
    expect_identical(vapply(mismatch, `[[`, 0, "p_left"), c(.4999996, .5000004))
    expect_identical(vapply(mismatch, `[[`, 0, "p_right"), c(.5000004, .4999996))
    expect_identical(vapply(mismatch, `[[`, 0, "confidence"), c(.5, .5))
    expect_identical(cut$audit$results$record[[q$result_index[9L]]]$error_kind, "invalid_output")
  }
})

test_that("verified independent Gemini input stops before any store command", {
  store <- normalizePath(withr::local_tempdir())
  rows <- tibble::tibble(pair_uid = "001", pair_id = "01", trait_id = "quality",
    left_item_id = "001", right_item_id = "002", presented_order = list(c("001", "002")))
  pair_file <- tempfile(fileext = ".jsonl")
  withr::defer(unlink(pair_file))
  write_pairwise_pairs(rows, pair_file)
  pair_sha <- p2_manifest_sha(pair_file)
  source <- list(role = "pair", schema_version = 1L, format = "jsonl",
                 raw_sha256 = pair_sha, byte_length = file.size(pair_file), record_count = 1L)
  m <- list(kind = "executable_run_manifest", schema_version = 11L, run_spec_version = 4L,
            task_kind = "pairwise", run_id = "run-01", allow_ties = FALSE,
            generation = list(provider = "gemini", endpoint = "decisions", model = "gemini-decision-1"),
            execution = list(mode = "live", explanations = FALSE),
            service_identity = "gemini.decisions.v1beta",
            transport_protocol = "gemini-decisions-production-v1",
            logical_task_count = 1L, sources = list(source))
  directory <- pairwiseLLM:::pairwise_decisions_run_directory(store, m$run_id)
  dir.create(directory, recursive = TRUE)
  manifest_path <- file.path(directory, "manifest.json")
  writeLines(pairwiseLLM:::pairwise_jsonl_line(m), manifest_path, useBytes = TRUE)
  pin <- pairwiseLLM:::read_backend_pin()$gemini_comparative_decisions
  commands <- character()
  local_mocked_bindings(
    find_backend_executable = function(executable) "fixture-console",
    run_backend_process = function(executable, args, ...) {
      commands <<- c(commands, paste(args, collapse = " "))
      if (identical(args, "--version")) return(list(status = 0L, stdout = "judgmentllm 0.1.0a3"))
      stopifnot(identical(args, c("installed-identity", "--json")))
      reply <- list(schema_version = 1L, command = "installed-identity",
        status = "ok", run_id = NULL, run_status = NULL, error = NULL,
        artifacts = stats::setNames(list(), character()),
        data = list(installed_identity_version = pin$installed_identity_version,
                    package_version = pin$version, package_payload_sha256 = pin$package_payload_sha256))
      list(status = 0L, stdout = pairwiseLLM:::pairwise_encode_json(reply))
    },
    .package = "pairwiseLLM"
  )
  seal <- p2_manifest_sha(manifest_path)
  expect_error(import_pairwise_decisions_results(rows, m$run_id, store, seal),
               "independent Gemini Decisions require verified backend revalidation")
  expect_identical(commands, c("--version", "installed-identity --json"))
  expect_identical(list.files(store, recursive = TRUE, full.names = TRUE), manifest_path)
  expect_identical(p2_manifest_sha(manifest_path), seal)
})
