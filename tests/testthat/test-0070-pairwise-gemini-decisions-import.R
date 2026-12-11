test_that("saved Gemini cuts reopen offline after advancement with the original store read-only", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_DECISIONS")
  skip_if(!nzchar(executable), "Run with the verified Gemini comparative Decisions console.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-gemini-decisions"))
  inputs <- p2_sched1_inputs(folder, test_path("fixtures", "compare-decisions-350"))
  original <- inputs$pairs
  pin <- pairwiseLLM:::read_backend_pin()
  pairwiseLLM:::pairwise_check_backend_identity(executable, pin, "gemini_comparative_decisions",
    "test fixture publication", "pairwisellm_decisions_backend")
  env <- pairwiseLLM:::backend_process_env

  wrong_executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_DECISIONS_PREDECESSOR")
  run_process <- pairwiseLLM:::run_backend_process
  inventory <- function(path) {
    files <- list.files(path, recursive = TRUE, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    list(files = files, directories = list.dirs(path), metadata = file.info(files)[c("size", "mtime")],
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

    partial_path <- file.path(root, "partial-publication.json")
    partial_env <- if (identical(mode, "live")) c(
      PAIRWISE_GEMINI_PARTIAL_HANDOFF = partial_path, PAIRWISE_GEMINI_STORE = store)
    # Only the synthetic producer receives an inert SDK placeholder.
    produced <- processx::run(executable, c("run", paste0("--config=", config),
      paste0("--store=", store), "--json"), timeout = 30000L, error_on_status = FALSE,
      env = c(env(), PYTHONPATH = fixture, GOOGLE_GENAI_HTTP_CLIENT = "httpx",
              GOOGLE_API_KEY = "synthetic-gemini-placeholder",
              PAIRWISE_GEMINI_LEDGER = ledger, partial_env))
    expect_identical(produced$status, 3L, info = paste(mode, produced$stderr))
    run <- jsonlite::parse_json(produced$stdout)
    forwards <- rep("3", 4L)
    expect_identical(readLines(ledger), forwards)
    manifest <- run$artifacts$manifest
    seal <- paste0(openssl::sha256(readBin(manifest, "raw", n = file.size(manifest))))
    # Publication is an explicit fixture operation completed before any R import.
    published <- run_process(executable, c("results", "publish-decisions",
      paste0("--run=", run$run_id), paste0("--store=", store), "--json"))
    expect_identical(published$status, 0L)
    final <- jsonlite::parse_json(published$stdout)$data$handoff_sha256
    partial <- if (identical(mode, "live")) jsonlite::read_json(partial_path)$data$handoff_sha256
    unlink(c(config, saved$pair_presentations))
    importer <- function(cut = final, console = executable, seal_sha = seal,
                         selected_store = store, schedule_file = saved$schedule_file, rows = pairs) {
      import_pairwise_decisions_results(rows, run$run_id, selected_store, seal_sha, console,
                                         schedule_file, handoff_sha256 = cut)
    }
    expected_commands <- c("--version", "installed-identity --json", "results open-decisions")
    track <- function(expression, expected = expected_commands) {
      commands <- character()
      on.exit(expect_identical(commands, expected))
      with_mocked_bindings(expression, run_backend_process = function(executable, args, ...) {
        if (!identical(args[[1L]], "--read-retained")) {
          command <- paste(head(args, 2L), collapse = " ")
          stopifnot(command %in% expected_commands, is.null(list(...)[["openai_key"]]))
          commands <<- c(commands, command)
        }
        run_process(executable, args, ...)
      }, .package = "pairwiseLLM")
    }
    if (identical(mode, "live")) {
      other <- file.path(root, "relocated")
      dir.create(other)
      expect_true(file.copy(store, other, recursive = TRUE))
      relocated <- file.path(other, "store")
      relocated_before <- inventory(relocated)
      expect_error(track(importer(selected_store = relocated), character()), "schedule commitment")
      expect_identical(inventory(relocated), relocated_before)
      schedule_link <- file.path(root, "schedule-link.json")
      expect_true(file.symlink(saved$schedule_file, schedule_link))
    }
    before <- inventory(store)
    entries <- c(before$files, before$directories)
    modes <- file.info(entries)$mode
    cut <- tryCatch({
      Sys.chmod(before$files, "0400")
      Sys.chmod(before$directories, "0500")
      registry <- file.path(store, "registry.sqlite3")
      Sys.chmod(registry, "0000")
      if (Sys.info()[["effective_user"]] != "root") {
        expect_true(all(file.access(entries, 2L) != 0L))
        expect_true(file.access(registry, 4L) != 0L)
      }
      if (identical(mode, "live")) {
        expect_error(track(importer(cut = NULL), character()), "already published Gemini comparative V2 cut")
        expect_error(track(importer(cut = strrep("0", 64L))), "published Gemini comparative V2 cut")
        expect_error(track(importer(seal_sha = strrep("0", 64L)), character()), "manifest bytes")
        expect_error(track(importer(schedule_file = schedule_link), character()), "schedule commitment")
        changed <- pairs
        changed$pair_uid[c(1L, 7L)] <- changed$pair_uid[c(7L, 1L)]
        expect_error(track(importer(rows = changed), character()), "schedule commitment")
        if (nzchar(wrong_executable)) {
          expect_error(track(importer(console = wrong_executable), expected_commands[1:2]),
                       class = "pairwisellm_decisions_backend_build_mismatch")
        }
        earlier <- track(importer(cut = partial))
      }
      track(importer())
    }, finally = Sys.chmod(entries, modes))
    expect_identical(inventory(store), before)
    expect_identical(cut$provenance$handoff_sha256, final)
    if (identical(mode, "live")) {
      expect_identical(earlier$provenance$handoff_sha256, partial)
      expect_identical(earlier$provenance$manifest$result_high_water_mark, 3L)
      expect_identical(cut$provenance$manifest$result_high_water_mark, 12L)
      expect_false(earlier$provenance$cut_complete)
      expect_null(earlier$provenance$run_status)
      expect_identical(earlier$audit$occurrences, cut$audit$occurrences)
      expect_identical(build_bt_data(earlier$model), build_bt_data(cut$model)[1:3, ])
      usage <- function(x) Filter(Negate(is.null), lapply(x$audit$physical, `[[`, "selected_usage"))
      expect_identical(vapply(usage(earlier), `[[`, 0L, "input_tokens"), 120L)
      expect_identical(vapply(usage(cut), `[[`, 0L, "input_tokens"), rep(120L, 4L))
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

test_that("independent Gemini input stops before launching the console", {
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
  local_mocked_bindings(
    run_backend_process = function(...) stop("independent Gemini should stop before launching the backend"),
    .package = "pairwiseLLM"
  )
  seal <- p2_manifest_sha(manifest_path)
  expect_error(import_pairwise_decisions_results(rows, m$run_id, store, seal),
               "independent Gemini Decisions require verified backend revalidation")
  expect_identical(list.files(store, recursive = TRUE, full.names = TRUE), manifest_path)
  expect_identical(p2_manifest_sha(manifest_path), seal)
})
