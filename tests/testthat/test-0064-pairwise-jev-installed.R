test_that("the installed Jev exporter retains complete and failed single-question Choices", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JEV_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Set the path to the pinned console installed with the typesafe extra.")
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-decisions-350"))
  cases <- c("before", "after", "omitted", "null", "reported")
  reversed <- c(FALSE, TRUE, FALSE, TRUE, FALSE)
  pairs <- tibble::tibble(pair_id = "01", pair_uid = sprintf("%03d", seq_along(cases)),
    left_item_id = "001", right_item_id = "002", trait_id = cases, is_reversal = reversed,
    presented_order = lapply(reversed, function(reverse) if (reverse) c("002", "001") else c("001", "002")))
  criteria <- data.frame(trait_id = cases, name = cases,
    description = paste0("Synthetic Jev fixture case: ", cases, "."))
  responses <- file.path(folder, "responses.jsonl")
  pair_file <- file.path(folder, "pairs.jsonl")
  write_pairwise_responses(data.frame(item_id = c("001", "002"),
    text = c("First synthetic essay.", "Second synthetic essay.")), responses)
  write_pairwise_pairs(pairs, pair_file)
  config <- file.path(folder, "run.json")
  write_pairwise_spec(pairwise_spec("typesafe", "systemone", "jev-1.14.0", responses, criteria,
    pairs = pair_file, schema_version = 4L, capture = "minimal", strict_capabilities = FALSE,
    probability_sum_tolerance = .001, execution = pairwise_execution(mode = "live",
      explanations = FALSE, concurrency = 1L)), config)

  store <- file.path(folder, "store")
  backend_env <- pairwiseLLM:::backend_process_env
  run <- with_mocked_bindings(
    pairwiseLLM:::run_backend_process(executable, c("run", paste0("--store=", store),
                                                    paste0("--config=", config), "--json")),
    backend_process_env = function() c(backend_env(), PYTHONPATH = fixture, PAIRWISE_DECISIONS_MODE = "jev"),
    .package = "pairwiseLLM"
  )
  expect_identical(run$status, 3L, info = paste(run$stdout, run$stderr))
  run <- pairwiseLLM:::parse_backend_control(run$stdout, "run")
  cut <- import_pairwise_decisions_results(pairs, run$run_id, store,
    p2_manifest_sha(run$artifacts$manifest), executable)
  expect_true(cut$provenance$cut_complete)
  expect_identical(cut$scientific$status, c(rep("accepted", 2L), rep("invalid_probabilities", 3L)))
  expect_identical(cut$model$pair_uid, pairs$pair_uid[1:2])
  expect_identical(build_bt_data(cut$model), tibble::tibble(object1 = c("001", "002"),
    object2 = c("002", "001"), result = c(1, 1)))
  expect_length(cut$audit$physical, length(cases))
  expect_equal(nrow(cut$audit$questions), length(cases))
  expect_equal(nrow(cut$audit$results), length(cases))
  audit <- cut$audit$questions[match(pairs$pair_uid, cut$audit$questions$pair_uid), ]
  expect_identical(cut$model$question_key, audit$question_key[1:2])
  expect_identical(cut$model$attempt_id, audit$attempt_id[1:2])
  physical_ids <- vapply(cut$audit$physical, function(p) p$identity$attempt_id, "")
  for (i in seq_along(cases)) {
    q <- audit$record[[i]]
    p <- cut$audit$physical[[match(audit$attempt_id[i], physical_ids)]]
    row <- cut$audit$results$record[[audit$result_index[i]]]
    expect_identical(q$question$ordinal, 0L)
    expect_identical(q$answer$answer_ordinals, list(as.integer(i == 1L)))
    expect_identical(q$answer$answer_ordinals, p$validation$members[[1L]]$answer_ordinals)
    expect_identical(p$validation$unexpected_members, as.integer(i <= 2L))
    expect_identical(q$identity, p$identity)
    expect_identical(q$observation_id, p$observation_id)
    expect_identical(q$question$key, q$answer$key)
    expect_identical(q$question$task_id, row$task_id)
    expect_identical(row$attempt_id, q$identity$attempt_id)
    expect_identical(row$pair_uid, q$source_record_id)
    expect_identical(row$pair_uid, pairs$pair_uid[i])
    expect_identical(unlist(q$question$pair$presented_order), pairs$presented_order[[i]])
    expect_identical(row$presented_order, q$question$pair$presented_order)
    if (cases[i] %in% c("omitted", "null")) {
      expect_identical(row$status, "invalid")
      expect_identical(row$error_kind, "invalid_output")
      expect_identical(unname(row[c("winner_id", "p_left", "p_right", "confidence")]), rep(list(NULL), 4L))
      evidence <- audit$evidence[[i]]
      expect_identical(evidence$winner_id, pairs$presented_order[[i]][2L])
      expect_identical(c(evidence$p_first, evidence$p_second), c(.6, .4001))
      expect_identical(c(evidence$p_left, evidence$p_right),
        if (reversed[i]) c(.4001, .6) else c(.6, .4001))
      expect_identical(evidence$confidence_state, cases[i])
      expect_identical(evidence$confidence, NA_real_)
    } else {
      expect_identical(row$status, "complete")
    }
  }
})
