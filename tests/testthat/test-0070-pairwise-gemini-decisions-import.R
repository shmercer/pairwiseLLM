test_that("the installed Gemini V4 import preserves Choices and identities across orientations", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_DECISIONS")
  skip_if(!nzchar(executable), "Run with the verified Gemini comparative Decisions console.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-gemini-decisions"))
  inputs <- p2_sched1_inputs(folder, test_path("fixtures", "compare-decisions-350"))
  original <- inputs$pairs
  env <- pairwiseLLM:::backend_process_env

  for (mode in c("live", "bulk_live")) {
    for (grouped in c(FALSE, TRUE)) {
      root <- file.path(folder, paste(mode, grouped, sep = "-"))
      store <- file.path(root, "store")
      dir.create(store, recursive = TRUE)
      ledger <- file.path(root, "forwards")
      config <- file.path(root, "config.json")
      pairs <- original
      pair_file <- schedule_file <- presentations <- grouping <- NULL
      if (grouped) {
        saved <- write_pairwise_decisions_schedule(pairs, inputs$source, store,
                                                   file.path(root, "schedule.json"))
        schedule_file <- saved$schedule_file
        presentations <- saved$pair_presentations
        grouping <- list(mode = "auto", max_questions_per_request = 3L)
      } else {
        pairs$source_presentation_id <- pairs$source_pair_uid <- NULL
        pair_file <- file.path(root, "pairs.jsonl")
        write_pairwise_pairs(pairs, pair_file)
      }
      write_pairwise_spec(pairwise_spec("gemini", "decisions", "gemini-decision-1",
        inputs$responses, inputs$criteria, pairs = pair_file, pair_presentations = presentations,
        schema_version = 4L, capture = "minimal", execution = pairwise_execution(
          mode = mode, explanations = FALSE, concurrency = 1L, request_grouping = grouping)),
        config)

      # Only the synthetic producer receives a placeholder key and intercepts the SDK.
      produced <- processx::run(executable, c("run", paste0("--config=", config),
        paste0("--store=", store), "--json"), timeout = 30000L, error_on_status = FALSE,
        env = c(env(), PYTHONPATH = fixture, GOOGLE_GENAI_HTTP_CLIENT = "httpx",
                GOOGLE_API_KEY = "synthetic-gemini-placeholder",
                PAIRWISE_GEMINI_LEDGER = ledger))
      expect_identical(produced$status, 3L, info = paste(mode, grouped, produced$stderr))
      run <- jsonlite::parse_json(produced$stdout)
      forwards <- if (grouped) rep("3", 4L) else rep("1", 12L)
      expect_identical(readLines(ledger), forwards)
      manifest <- run$artifacts$manifest
      seal <- paste0(openssl::sha256(readBin(manifest, "raw", n = file.size(manifest))))
      cut <- import_pairwise_decisions_results(pairs, run$run_id, store, seal,
                                               executable, schedule_file)
      expect_identical(readLines(ledger), forwards)
      expect_true(cut$provenance$cut_complete)
      expect_identical(cut$provenance$source$mode, mode)
      expect_identical(cut$provenance$manifest$provenance_manifest_version, if (grouped) 5L else 4L)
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
      if (grouped) {
        expect_identical(cut$audit$occurrences$pair_uid, original$pair_uid)
        expect_identical(cut$audit$occurrences$question_key, q$question_key)
      }

      accepted <- c(1:6, 8L, 11L)
      expect_identical(cut$scientific$status, c(rep("accepted", 6L),
        "choice_probability_mismatch", "accepted", "invalid",
        "choice_probability_mismatch", "accepted", if (grouped) "invalid" else "errored"))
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
      if (!grouped) {
        rejected <- Filter(function(p) !is.null(p$rejection), cut$audit$physical)
        expect_length(rejected, 1L)
        expect_identical(rejected[[1L]]$rejection$http_status, 400L)
      }
    }
  }
})
