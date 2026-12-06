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
  grouped <- pairs
  grouped$pair_uid[1:2] <- rev(grouped$pair_uid[1:2])
  without_marker <- grouped
  without_marker$source_presentation_id <- NULL
  for (crosswalk in list(pairs, grouped, without_marker)) {
    expect_error(import_pairwise_decisions_results(crosswalk, run$run_id, store, seal, executable),
      "pre-dispatch record binding the complete expanded R schedule",
      class = "pairwisellm_unverified_decisions_import")
  }

  # The study condition uses one independent forced choice per request.
  pairs$source_presentation_id <- pairs$source_pair_uid <- NULL
  pairs <- rbind(pairs, pairs[13L, ])
  pairs$pair_uid[27L] <- "027"
  pairs$repetition_index[27L] <- 1L
  pair_path <- file.path(folder, "pairs.jsonl")
  write_pairwise_pairs(pairs, pair_path)
  config <- file.path(folder, "independent.json")
  write_pairwise_spec(pairwise_spec("openai", "decisions", "gpt-6-luna", responses, criteria,
    pairs = pair_path, schema_version = 4L, capture = "minimal",
    execution = pairwise_execution(mode = "live", explanations = FALSE)), config)
  store <- file.path(folder, "independent-store")
  mode <- "independent"
  run <- p2_decisions_run(executable, "run", store, paste0("--config=", config), status = 3L)
  seal <- paste0(openssl::sha256(readBin(run$artifacts$manifest, "raw", n = file.size(run$artifacts$manifest))))
  expect_identical(readLines(receipts), c(rep("grouped 13", 2L), rep("independent 1", 27L)))
  mode <- NULL
  result <- import_pairwise_decisions_results(pairs, run$run_id, store, seal, executable)
  expect_identical(result$mapping_version, 1L)
  expect_identical(result$provenance$canonical_export$result_high_water_mark,
                   result$provenance$manifest$result_high_water_mark)
  expect_identical(result$provenance$run_status, "partial")
  expect_true(result$provenance$canonical_export$incomplete_source)
  expect_true(result$provenance$cut_complete)
  expect_identical(result$provenance$manifest$totals$logical_tasks, 27L)
  expect_length(result$audit$physical, 27L)
  expect_identical(vapply(result$audit$physical, function(p) p$selected_usage$input_tokens, 0L),
                   rep(120L, 27L))
  expect_length(unique(result$audit$questions$question_key), 27L)
  expect_identical(result$scientific$pair_uid, pairs$pair_uid)
  wanted <- c("choice_probability_mismatch", rep("accepted", 3L), "choice_probability_mismatch",
              rep("invalid_confidence", 2L), rep("accepted", 6L))
  expect_identical(result$scientific$status, c(rep(wanted, 2L), "accepted"))
  audit <- result$audit$questions[match(pairs$pair_uid, result$audit$questions$pair_uid), ]
  p_left <- c(.49, .75, .5, .4999999975, .49999999, rep(.75, 8L))
  p_right <- c(.51, .25, .5, .5000000025, .50000001, rep(.25, 8L))
  evidence <- audit$evidence
  expect_identical(vapply(evidence, `[[`, "", "winner_id"), rep("001", 27L))
  expect_identical(vapply(evidence, `[[`, 0, "p_left"), c(p_left, p_left, .75))
  expect_identical(vapply(evidence, `[[`, 0, "p_right"), c(p_right, p_right, .25))
  expect_identical(vapply(evidence, `[[`, 0, "p_first"), c(p_left, p_right, .75))
  expect_identical(vapply(evidence, `[[`, 0, "p_second"), c(p_right, p_left, .25))
  expect_identical(vapply(evidence, `[[`, 0, "confidence"), c(rep(ifelse(wanted == "invalid_confidence", NA_real_, .83), 2L), .83))
  expect_identical(vapply(evidence, `[[`, "", "confidence_state"),
                   c(rep(c(rep("reported", 5L), "omitted", "null", rep("reported", 6L)), 2L), "reported"))
  for (i in seq_len(nrow(audit))) {
    q <- audit$record[[i]]
    expect_identical(q$answer$answer_ordinals, list(q$question$ordinal))
    if (result$scientific$status[i] == "invalid_confidence") {
      row <- result$audit$results$record[[audit$result_index[i]]]
      expect_identical(row$status, "invalid")
      expect_identical(row$error_kind, "invalid_output")
      expect_null(row$winner_id)
      expect_null(row$p_left)
      expect_null(row$p_right)
      expect_null(row$confidence)
    }
  }
  expected <- tibble::tibble(object1 = c(rep(c("001", "002"), each = 9L), "001"),
    object2 = c(rep(c("002", "001"), each = 9L), "002"), result = c(rep(c(1, 0), each = 9L), 1))
  expect_identical(build_bt_data(result$model), expected)
  expect_identical(result$model$question_key, audit$question_key[c(rep(wanted == "accepted", 2L), TRUE)])
  expect_false(anyDuplicated(audit$task_id) > 0L)
  expect_error(import_pairwise_decisions_results(pairs[27:1, ], run$run_id, store, seal, executable),
               class = "pairwisellm_unverified_decisions_import")

  # Retry an invalid-confidence occurrence while retaining its earlier evidence.
  retry_task <- audit$task_id[6L]
  mode <- "retry"
  p2_decisions_run(executable, "resume", store, paste0("--run=", run$run_id),
    paste0("--retry-task=", retry_task), "--retry-id=confidence-001", status = 3L)
  mode <- NULL
  unlink(c(config, pair_path, responses, source_path))
  retried <- import_pairwise_decisions_results(pairs, run$run_id, store, seal, executable)
  expect_length(retried$audit$physical, 28L)
  expect_true(retried$provenance$cut_complete)
  expect_identical(retried$scientific$status[6L], "accepted")
  expect_setequal(retried$audit$questions$disposition[retried$audit$questions$task_id == retry_task],
                  c("invalid_confidence", "selected"))
  expect_identical(sum(retried$model$task_id == retry_task), 1L)
  expect_identical(retried$scientific, import_pairwise_decisions_results(
    pairs, run$run_id, store, seal, executable)$scientific)
})

test_that("installed Decisions cuts distinguish recorded failure, pending work and late completion", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-decisions-350"))
  criteria <- normalizePath(test_path("fixtures", "compare-batch-350", "criteria_13_traits.yaml"))
  responses <- file.path(folder, "responses.jsonl")
  write_pairwise_responses(data.frame(item_id = c("001", "002"),
    text = c("First synthetic essay.", "Second synthetic essay.")), responses)
  pairs <- tibble::tibble(
    pair_id = "01", pair_uid = c("01", "02"), left_item_id = "001", right_item_id = "002",
    trait_id = "overall_writing_quality",
    presented_order = list(c("001", "002"), c("002", "001")), is_reversal = c(FALSE, TRUE)
  )
  pair_path <- file.path(folder, "pairs.jsonl")
  write_pairwise_pairs(pairs, pair_path)
  config <- file.path(folder, "config.json")
  write_pairwise_spec(pairwise_spec("openai", "decisions", "gpt-6-luna", responses, criteria,
    pairs = pair_path, schema_version = 4L, capture = "minimal",
    execution = pairwise_execution(mode = "live", explanations = FALSE, concurrency = 1L)), config)
  store <- file.path(folder, "store")
  cut_path <- file.path(folder, "partial.json")
  original_env <- pairwiseLLM:::backend_process_env
  mode <- "cut"
  launch <- function() c(original_env(), PYTHONPATH = fixture, PAIRWISE_DECISIONS_MODE = mode,
    PAIRWISE_DECISIONS_RECEIPTS = file.path(folder, "receipts"),
    PAIRWISE_DECISIONS_CUT_STORE = store, PAIRWISE_DECISIONS_CUT_PATH = cut_path)
  execute <- function(status = 0L) with_mocked_bindings(
    p2_decisions_run(executable, "run", store, paste0("--config=", config), status = status),
    backend_process_env = launch, .package = "pairwiseLLM")
  manifest_sha <- function(run) {
    path <- run$artifacts$manifest
    paste0(openssl::sha256(readBin(path, "raw", n = file.size(path))))
  }

  # The transport captured genuine provenance before returning the last result.
  # Replay that first CLI read, then export from the now-completed store.
  run_process <- pairwiseLLM:::run_backend_process
  import_frozen <- function(run) {
    stdout <- paste(readLines(cut_path, warn = FALSE), collapse = "\n")
    with_mocked_bindings(
      import_pairwise_decisions_results(pairs, run$run_id, store, manifest_sha(run), executable),
      run_backend_process = function(executable, args, ...) {
        if (identical(head(args, 2L), c("results", "provenance"))) {
          return(list(status = 0L, stdout = stdout, stderr = ""))
        }
        run_process(executable, args, ...)
      }, .package = "pairwiseLLM")
  }
  run <- execute()
  frozen <- import_frozen(run)
  expect_identical(frozen$provenance$run_status, "completed")
  expect_false(frozen$provenance$canonical_export$incomplete_source)
  expect_false(frozen$provenance$cut_complete)
  expect_identical(frozen$provenance$canonical_export$result_high_water_mark,
                   frozen$provenance$manifest$result_high_water_mark)
  expect_identical(frozen$provenance$canonical_export$row_count, 1L)
  expect_identical(frozen$model$pair_uid, "01")
  expect_true(any(frozen$audit$questions$disposition == "pending"))

  latest <- import_pairwise_decisions_results(pairs, run$run_id, store, manifest_sha(run), executable)
  expect_identical(latest$provenance$run_status, "completed")
  expect_true(latest$provenance$cut_complete)
  expect_identical(latest$model$pair_uid, pairs$pair_uid)

  store <- file.path(folder, "rejection-store")
  mode <- "rejection"
  run <- execute(status = 3L)
  rejected <- import_pairwise_decisions_results(pairs, run$run_id, store, manifest_sha(run), executable)
  expect_true(rejected$provenance$cut_complete)
  expect_identical(rejected$scientific$status, c("errored", "accepted"))
  expect_identical(rejected$model$pair_uid, "02")
  row <- rejected$audit$results$record[[which(rejected$audit$results$disposition == "errored")]]
  expect_identical(row$error_kind, "transport_not_submitted")
  p <- Filter(function(p) identical(p$identity$attempt_id, row$attempt_id), rejected$audit$physical)[[1L]]
  ids <- c("run_id", "request_uid", "attempt_id", "submission_id")
  expect_identical(p$state, "confirmed_not_submitted")
  expect_identical(p$invocation_evidence, "known")
  expect_null(p$observation_id)
  expect_identical(p$usage_selection, "revision")
  expect_identical(p$selected_usage$observation_kind, "invocation")
  expect_true(pairwiseLLM:::pairwise_id(p$selected_usage$definitive_failure_id))
  expect_identical(p$selected_usage[ids], p$identity[ids])

  frozen <- import_frozen(run)
  expect_false(frozen$provenance$cut_complete)
  expect_equal(nrow(frozen$model), 0L)
  expect_identical(frozen$provenance$canonical_export$result_high_water_mark, 0L)
  p <- Filter(function(p) identical(p$state, "prepared"), frozen$audit$physical)[[1L]]
  expect_identical(p$invocation_evidence, "not_started")
  expect_null(p$selected_usage)

  store <- file.path(folder, "timeout-store")
  mode <- "timeout"
  run <- execute(status = 3L)
  timed_out <- import_pairwise_decisions_results(pairs, run$run_id, store, manifest_sha(run), executable)
  expect_false(timed_out$provenance$cut_complete)
  expect_identical(timed_out$model$pair_uid, "02")
  p <- Filter(function(p) identical(p$state, "uncertain"), timed_out$audit$physical)[[1L]]
  expect_null(p$observation_id)
  expect_null(p$selected_usage$definitive_failure_id)
})
