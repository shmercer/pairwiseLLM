p2_decisions_run <- function(executable, command, store, ..., status = 0L) {
  args <- c(command, paste0("--store=", store), ..., "--json")
  result <- pairwiseLLM:::run_backend_process(executable, args)
  if (!identical(result$status, status)) {
    stop("Unexpected synthetic Decisions exit: ", result$status, "\n", result$stdout, result$stderr)
  }
  pairwiseLLM:::parse_backend_control(result$stdout, command)
}

test_that("the installed OpenAI Decisions cut matches the frozen admission and original CJ constraints", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-decisions-350"))
  criteria <- normalizePath(test_path("fixtures", "compare-batch-350", "criteria_13_traits.yaml"))
  expect_identical(paste0(openssl::sha256(readBin(criteria, "raw", n = file.size(criteria)))),
    "a921ce179d665fe3499b55afde61ddeb60daa2155bb4c634ca5986bcbd8409de")
  traits <- sub("^- trait_id: ", "", grep("^- trait_id: ", readLines(criteria), value = TRUE))
  expect_length(traits, 13L)
  responses <- file.path(folder, "synthetic.jsonl")
  write_pairwise_responses(data.frame(item_id = c("001", "002"),
    text = c("First synthetic essay caf\u00e9.", "Second synthetic essay.")), responses)
  pairs <- tibble::tibble(
    pair_id = "01", pair_uid = sprintf("%03d", seq_len(26L)),
    left_item_id = "001", right_item_id = "002", trait_id = rep(traits, 2L),
    presented_order = rep(list(c("001", "002"), c("002", "001")), each = 13L),
    repetition_index = 0L, is_reversal = rep(c(FALSE, TRUE), each = 13L)
  )
  pairs$source_pair_uid <- rep(sprintf("%02d", seq_len(13L)), 2L)
  pairs$source_presentation_id <- "0001"
  source_path <- file.path(folder, "presentations.jsonl")
  presentation <- list(source_presentation_id = "0001", pair_id = "01",
    left_item_id = "001", right_item_id = "002",
    members = lapply(seq_along(traits), function(i) {
      list(pair_uid = pairs$source_pair_uid[i], trait_id = traits[i])
    }), schedule = list(repetitions = 1L, include_reversals = TRUE, seed = 41L))
  writeLines(pairwiseLLM:::pairwise_encode_json(presentation), source_path, useBytes = TRUE)

  original_env <- pairwiseLLM:::backend_process_env
  receipts <- file.path(folder, "fixture-receipts")
  mode <- "grouped"
  transport <- function() c(original_env(), PYTHONPATH = fixture,
                            PAIRWISE_DECISIONS_MODE = mode, PAIRWISE_DECISIONS_RECEIPTS = receipts)
  local_mocked_bindings(backend_process_env = function() {
    if (is.null(mode)) original_env() else transport()
  }, .package = "pairwiseLLM")
  config <- file.path(folder, "grouped.json")
  write_pairwise_spec(pairwise_spec("openai", "decisions", "gpt-6-luna", responses, criteria,
    schema_version = 4L, capture = "minimal", pair_presentations = source_path,
    execution = pairwise_execution(mode = "live", explanations = FALSE,
      request_grouping = list(mode = "auto", max_questions_per_request = 32L))), config)
  store <- file.path(folder, "grouped-store")
  run <- p2_decisions_run(executable, "run", store, paste0("--config=", config), status = 3L)
  seal <- paste0(openssl::sha256(readBin(run$artifacts$manifest, "raw", n = file.size(run$artifacts$manifest))))
  expect_identical(readLines(receipts), rep("grouped 13", 2L))

  mode <- NULL
  result <- import_pairwise_decisions_results(pairs, run$run_id, store, seal, executable)
  expect_identical(result$mapping_version, 1L)
  expect_identical(result$provenance$canonical_export$result_high_water_mark,
                   result$provenance$manifest$result_high_water_mark)
  expect_identical(result$provenance$manifest$totals$logical_tasks, 26L)
  expect_length(result$audit$physical, 2L)
  expect_identical(vapply(result$audit$physical, function(p) p$selected_usage$input_tokens, 0L),
                   c(120L, 120L))
  expect_length(unique(result$audit$questions$question_key), 26L)
  expect_identical(result$scientific$pair_uid, pairs$pair_uid)
  wanted <- c("choice_probability_mismatch", rep("accepted", 3L), "choice_probability_mismatch",
              rep("invalid_confidence", 2L), rep("accepted", 6L))
  expect_identical(result$scientific$status, rep(wanted, 2L))
  audit <- result$audit$questions[match(pairs$pair_uid, result$audit$questions$pair_uid), ]
  p_left <- c(.49, .75, .5, .4999999975, .49999999, .75, .75, rep(.75, 6L))
  p_right <- c(.51, .25, .5, .5000000025, .50000001, .25, .25, rep(.25, 6L))
  evidence <- audit$evidence
  expect_identical(vapply(evidence, `[[`, "", "winner_id"), rep("001", 26L))
  expect_identical(vapply(evidence, `[[`, 0, "p_left"), rep(p_left, 2L))
  expect_identical(vapply(evidence, `[[`, 0, "p_right"), rep(p_right, 2L))
  expect_identical(vapply(evidence, `[[`, 0, "p_first"), c(p_left, p_right))
  expect_identical(vapply(evidence, `[[`, 0, "p_second"), c(p_right, p_left))
  expect_identical(vapply(evidence, `[[`, 0, "confidence"), rep(ifelse(wanted == "invalid_confidence", NA_real_, .83), 2L))
  expect_identical(vapply(evidence, `[[`, "", "confidence_state"),
                   rep(c(rep("reported", 5L), "omitted", "null", rep("reported", 6L)), 2L))
  for (i in seq_len(nrow(audit))) {
    q <- audit$record[[i]]
    expect_identical(q$answer$answer_ordinals, list(q$question$ordinal))
    if (wanted[(i - 1L) %% 13L + 1L] == "invalid_confidence") {
      row <- result$audit$results$record[[audit$result_index[i]]]
      expect_identical(row$status, "invalid")
      expect_identical(row$error_kind, "invalid_output")
      expect_null(row$winner_id)
      expect_null(row$p_left)
      expect_null(row$p_right)
      expect_null(row$confidence)
    }
  }
  expected <- tibble::tibble(object1 = rep(c("001", "002"), each = 9L),
    object2 = rep(c("002", "001"), each = 9L), result = rep(c(1, 0), each = 9L))
  expect_identical(build_bt_data(result$model), expected)
  expect_identical(result$model$question_key, audit$question_key[rep(wanted == "accepted", 2L)])

  # Reopen an explicit retry after the grouped plan, retaining earlier evidence.
  retry_task <- audit$task_id[6L]
  mode <- "independent"
  p2_decisions_run(executable, "resume", store, paste0("--run=", run$run_id),
    paste0("--retry-task=", retry_task), "--retry-id=confidence-001", status = 3L)
  mode <- NULL
  unlink(c(config, source_path))
  retried <- import_pairwise_decisions_results(pairs, run$run_id, store, seal, executable)
  expect_length(retried$audit$physical, 3L)
  expect_identical(retried$scientific$status[6L], "accepted")
  expect_setequal(retried$audit$questions$disposition[retried$audit$questions$task_id == retry_task],
                  c("invalid_confidence", "selected"))
  expect_identical(sum(retried$model$task_id == retry_task), 1L)
  expect_identical(retried$scientific, import_pairwise_decisions_results(
    pairs, run$run_id, store, seal, executable)$scientific)

  # The study condition uses one independent forced choice per request.
  independent <- pairs
  independent$source_presentation_id <- independent$source_pair_uid <- NULL
  independent <- rbind(independent, independent[13L, ])
  independent$pair_uid[27L] <- "027"
  independent$repetition_index[27L] <- 1L
  pair_path <- file.path(folder, "pairs.jsonl")
  write_pairwise_pairs(independent, pair_path)
  config <- file.path(folder, "independent.json")
  write_pairwise_spec(pairwise_spec("openai", "decisions", "gpt-6-luna", responses, criteria,
    pairs = pair_path, schema_version = 4L, capture = "minimal",
    execution = pairwise_execution(mode = "live", explanations = FALSE)), config)
  store <- file.path(folder, "independent-store")
  mode <- "independent"
  run <- p2_decisions_run(executable, "run", store, paste0("--config=", config))
  seal <- paste0(openssl::sha256(readBin(run$artifacts$manifest, "raw", n = file.size(run$artifacts$manifest))))
  expect_identical(readLines(receipts), c(rep("grouped 13", 2L), rep("independent 1", 28L)))
  mode <- NULL
  unlink(c(config, pair_path, responses))
  result <- import_pairwise_decisions_results(independent, run$run_id, store, seal, executable)
  expect_length(result$audit$physical, 27L)
  expect_identical(result$scientific$status, rep("accepted", 27L))
  expect_identical(build_bt_data(result$model)$result, c(rep(1, 13L), rep(0, 13L), 1))
  expect_false(anyDuplicated(result$model$task_id) > 0L)
  expect_error(import_pairwise_decisions_results(independent[27:1, ], run$run_id, store, seal, executable),
               class = "pairwisellm_unverified_decisions_import")
})
