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
  late <- write_pairwise_decisions_schedule(pairs, source_path, store, file.path(folder, "late.json"))
  expect_error(import_pairwise_decisions_results(pairs, run$run_id, store, seal, executable,
    schedule_file = late$schedule_file), "schedule commitment",
    class = "pairwisellm_unverified_decisions_import")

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

  # The merged pin refuses a live explicit retry without verified original account evidence.
  retry_task <- audit$task_id[6L]
  mode <- "retry"
  retry <- p2_decisions_run(executable, "resume", store, paste0("--run=", run$run_id),
    paste0("--retry-task=", retry_task), "--retry-id=confidence-001", status = 2L)
  expect_identical(retry$error$category, "retry_account_unverified")
  expect_length(readLines(receipts), 29L)
  mode <- NULL
  unlink(c(config, pair_path, responses, source_path))
  retried <- import_pairwise_decisions_results(pairs, run$run_id, store, seal, executable)
  expect_identical(retried$audit, result$audit)
  expect_identical(retried$scientific, result$scientific)
  expect_identical(retried$provenance$manifest, result$provenance$manifest)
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

test_that("the installed V5 cut binds all of SCHED1 before admitting grouped Decisions", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-decisions-350"))
  inputs <- p2_sched1_inputs(folder, fixture)
  source <- inputs$source
  pairs <- inputs$pairs
  criteria <- inputs$criteria
  responses <- inputs$responses
  original_env <- pairwiseLLM:::backend_process_env
  prepare <- function(pairs, folder) {
    dir.create(folder)
    store <- file.path(folder, "store")
    dir.create(store)
    bound <- write_pairwise_decisions_schedule(pairs, source, store, file.path(folder, "schedule.json"))
    config <- file.path(folder, "config.json")
    write_pairwise_spec(pairwise_spec("openai", "decisions", "gpt-6-luna", responses, criteria,
      schema_version = 4L, capture = "minimal", pair_presentations = bound$pair_presentations,
      execution = pairwise_execution(mode = "live", concurrency = 1L, explanations = FALSE,
        request_grouping = list(mode = "auto", max_questions_per_request = 2L))), config)
    receipts <- file.path(folder, "receipts")
    prefix <- file.path(folder, "cut-")
    run <- with_mocked_bindings(
      p2_decisions_run(executable, "run", store, paste0("--config=", config), status = 3L),
      backend_process_env = function() c(original_env(), PYTHONPATH = fixture,
        PAIRWISE_DECISIONS_MODE = "sched1", PAIRWISE_DECISIONS_RECEIPTS = receipts,
        PAIRWISE_DECISIONS_CUT_STORE = store, PAIRWISE_DECISIONS_CUT_PATH = prefix),
      .package = "pairwiseLLM")
    expect_identical(readLines(receipts), rep(c("sched1 2", "sched1 1"), 4L))
    seal <- run$artifacts$manifest
    out <- list(id = run$run_id, store = store, schedule = bound$schedule_file, prefix = prefix,
                sha = paste0(openssl::sha256(readBin(seal, "raw", n = file.size(seal)))))
    unlink(c(config, bound$pair_presentations))
    out
  }
  saved <- prepare(pairs, file.path(folder, "original"))
  import <- function(rows = pairs, run = saved, file = run$schedule, seal = run$sha) {
    import_pairwise_decisions_results(rows, run$id, run$store, seal, executable, schedule_file = file)
  }
  run_process <- pairwiseLLM:::run_backend_process
  at_cut <- function(cut, expression, wrong_export = FALSE) {
    stdout <- paste(readLines(paste0(saved$prefix, cut), warn = FALSE), collapse = "\n")
    with_mocked_bindings(expression, run_backend_process = function(executable, args, ...) {
      if (identical(head(args, 2L), c("results", "provenance"))) {
        expect_true("--include-occurrences" %in% args)
        return(list(status = 0L, stdout = stdout, stderr = ""))
      }
      if (wrong_export && identical(head(args, 2L), c("results", "export"))) {
        args <- args[!startsWith(args, "--high-water-mark=")]
      }
      run_process(executable, args, ...)
    }, .package = "pairwiseLLM")
  }
  empty <- at_cut(0L, import())
  partial <- at_cut(1L, import())
  unlink(responses)
  latest <- import()
  expect_identical(latest$mapping_version, 2L)
  expect_identical(latest$provenance$manifest$provenance_manifest_version, 5L)
  expect_identical(vapply(list(empty, partial, latest), function(x) {
    x$provenance$canonical_export$result_high_water_mark
  }, 0L), c(0L, 2L, 12L))
  expect_false(empty$provenance$cut_complete)
  expect_false(partial$provenance$cut_complete)
  expect_true(latest$provenance$cut_complete)
  expect_identical(empty$audit$occurrences, latest$audit$occurrences)
  expect_identical(partial$audit$occurrences, latest$audit$occurrences)
  expect_identical(empty$scientific$status, rep("unresolved", 12L))
  expect_length(empty$audit$physical, 8L)
  expect_true(all(vapply(empty$audit$physical, function(x) is.null(x$selected_usage), TRUE)))
  expect_equal(nrow(empty$model), 0L)
  expect_identical(partial$model$pair_uid, "002")
  coverage <- pairwise_coverage(pairs, partial)
  expect_equal(sum(coverage$comparisons$planned), 12L)
  expect_equal(sum(coverage$comparisons$admitted), 1L)
  truncated <- partial
  truncated$scientific <- truncated$scientific[-1L, , drop = FALSE]
  expect_error(pairwise_coverage(pairs[-1L, , drop = FALSE], truncated), "original schedule")
  changed <- partial
  changed_pairs <- pairs
  changed_pairs$pair_uid[[1L]] <- changed$scientific$pair_uid[[1L]] <- "replacement"
  expect_error(pairwise_coverage(changed_pairs, changed), "original schedule")
  expect_identical(latest$scientific$pair_uid, pairs$pair_uid)
  expect_length(unique(latest$scientific$backend_pair_uid), 12L)
  expect_length(unique(latest$scientific$presentation_id), 4L)
  expect_identical(latest$scientific$status,
    rep(c("choice_probability_mismatch", "accepted", "invalid_confidence"), 4L))
  expect_identical(latest$model$pair_uid, pairs$pair_uid[c(2L, 5L, 8L, 11L)])
  expect_identical(build_bt_data(latest$model),
    tibble::tibble(object1 = rep(c("002", "001"), 2L), object2 = rep(c("001", "002"), 2L),
                   result = rep(c(0, 1), 2L)))
  evidence <- latest$audit$questions$evidence[match(pairs$pair_uid, latest$audit$questions$pair_uid)]
  expect_identical(vapply(evidence, `[[`, "", "winner_id"), rep("001", 12L))
  expect_identical(vapply(evidence, `[[`, 0, "p_left"), rep(c(.49, .5, .75), 4L))
  expect_identical(vapply(evidence, `[[`, 0, "p_right"), rep(c(.51, .5, .25), 4L))
  expect_identical(vapply(evidence, `[[`, 0, "p_first"), rep(c(.51, .5, .25, .49, .5, .75), 2L))
  expect_identical(vapply(evidence, `[[`, 0, "p_second"), rep(c(.49, .5, .75, .51, .5, .25), 2L))
  expect_identical(vapply(evidence, `[[`, 0, "confidence"), rep(c(.83, .83, NA_real_), 4L))
  expect_length(latest$audit$physical, 8L)
  usage <- vapply(latest$audit$physical, function(x) x$selected_usage$input_tokens, 0L)
  expect_identical(sum(usage), 960L)

  unverified <- "pairwisellm_unverified_decisions_import"
  swapped <- pairs
  swapped$pair_uid[c(1L, 7L)] <- swapped$pair_uid[c(7L, 1L)]
  for (rows in list(swapped, pairs[-12L, ], pairs[c(1:10, 12:11), ])) {
    expect_error(at_cut(0L, import(rows)), "schedule commitment", class = unverified)
  }
  expect_error(import(seal = strrep("0", 64L)), "manifest bytes", class = unverified)
  expect_error(at_cut(0L, import(run = utils::modifyList(saved, list(id = "other-run")))),
               "run identity", class = unverified)
  expect_error(at_cut(0L, import(), wrong_export = TRUE), "canonical result export", class = unverified)
  bad_file <- file.path(folder, "edited-schedule.json")
  writeLines(c(readLines(saved$schedule), ""), bad_file, useBytes = TRUE)
  expect_error(at_cut(0L, import(file = bad_file)), "schedule commitment", class = unverified)

  # Exercise joins on the verified installed companions independently of their
  # file order. A swapped repeat or usage record must fail the identity checks.
  companion <- pairwiseLLM:::pairwise_decisions_companion
  change_evidence <- function(target, change) {
    with_mocked_bindings(import(), pairwise_decisions_companion = function(cut, name) {
      rows <- companion(cut, name)
      if (identical(name, target)) change(rows) else rows
    }, .package = "pairwiseLLM")
  }
  expect_identical(change_evidence("questions.jsonl", rev)$model, latest$model)
  expect_error(change_evidence("questions.jsonl", function(rows) {
    member <- vapply(rows, function(x) {
      identical(x$question$pair$trait_id, "01") && !x$question$pair$is_reversal
    }, TRUE)
    j <- which(member)
    names <- lapply(rows[j], function(x) x$question[c("task_id", "key")])
    rows[[j[1L]]]$question[c("task_id", "key")] <- names[[2L]]
    rows[[j[2L]]]$question[c("task_id", "key")] <- names[[1L]]
    rows
  }), "grouped question, physical attempt or canonical result evidence", class = unverified)
  expect_error(change_evidence("physical.jsonl", function(rows) {
    rows[[1L]]$selected_usage <- rows[[2L]]$selected_usage
    rows
  }), "grouped question, physical attempt or canonical result evidence", class = unverified)

  # Even a genuinely sealed R commitment cannot make a wrong expanded order
  # match the backend's full schedule. Exercise the error at a zero-result cut.
  write_pairwise_responses(data.frame(item_id = c("001", "002"),
    text = c("First synthetic essay.", "Second synthetic essay.")), responses)
  wrong_order <- pairs
  wrong_order$presented_order[[12L]] <- rev(wrong_order$presented_order[[12L]])
  wrong <- prepare(wrong_order, file.path(folder, "wrong-order"))
  expected <- saved
  saved <- wrong
  expect_error(at_cut(0L, import(wrong_order)), "ordered grouped occurrence crosswalk", class = unverified)
  saved <- expected

  # Tamper with the committed occurrence file after the public read and
  # before the R consumer reads it. The same-cut CLI also checks it on reopen.
  data <- jsonlite::read_json(paste0(saved$prefix, "0"))$data
  entry <- Filter(function(x) identical(x$name, "occurrences.jsonl"), data$manifest$files)[[1L]]
  artifact <- file.path(dirname(dirname(data$manifest_path)), entry$artifact$relative_path)
  original <- readBin(artifact, "raw", n = file.size(artifact))
  writeBin(c(original, charToRaw("\n")), artifact)
  expect_error(at_cut(0L, import()), "provenance companion", class = unverified)
  expect_error(import(), "results provenance")
})

test_that("fresh R recovers the original grouped Decisions schedule after partial and interrupted exits", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-decisions-350"))
  inputs <- p2_sched1_inputs(folder, fixture)
  store <- file.path(folder, "original store")
  dir.create(store)
  saved <- write_pairwise_decisions_schedule(inputs$pairs, inputs$source, store,
                                             file.path(folder, "schedule.json"))
  original_env <- pairwiseLLM:::backend_process_env

  dispatch <- function(mode, exit_status) {
    config <- file.path(folder, paste0(mode, ".json"))
    write_pairwise_spec(pairwise_spec("openai", "decisions", "gpt-6-luna", inputs$responses, inputs$criteria,
      schema_version = 4L, capture = "minimal", pair_presentations = saved$pair_presentations,
      execution = pairwise_execution(mode = "live", concurrency = 1L, explanations = FALSE,
        request_grouping = list(mode = "auto", max_questions_per_request = 2L))), config)
    receipts <- file.path(folder, paste0(mode, "-receipts"))
    pid <- file.path(folder, "process-id")
    run <- with_mocked_bindings(
      p2_decisions_run(executable, "run", store, paste0("--config=", config), status = exit_status),
      backend_process_env = function() c(original_env(), PYTHONPATH = fixture,
        PAIRWISE_DECISIONS_MODE = mode, PAIRWISE_DECISIONS_RECEIPTS = receipts,
        PAIRWISE_DECISIONS_TEST_PID = pid),
      .package = "pairwiseLLM")
    # Both exits preserve the exact identity in the original control envelope.
    manifest <- run$artifacts$manifest
    seal <- paste0(openssl::sha256(readBin(manifest, "raw", n = file.size(manifest))))
    path <- file.path(folder, paste0(mode, "-ref.json"))
    write_pairwise_decisions_run_ref(run$run_id, store, seal, saved$schedule_file, path, executable)
    unlink(config)
    list(run = run, id = run$run_id, path = path, receipts = receipts, pid = pid)
  }
  partial <- dispatch("sched1_partial", 3L)
  interrupted <- dispatch("sched1_interrupt", 130L)
  expect_identical(partial$run$status, "partial")
  expect_identical(interrupted$run$error$category, "interrupted")
  expect_false(identical(partial$id, interrupted$id))
  expect_identical(readLines(partial$receipts), rep(c("sched1_partial 2", "sched1_partial 1"), 4L))
  expect_identical(readLines(interrupted$receipts), c("sched1_interrupt 2", "sched1_interrupt 1"))
  if (.Platform$OS.type == "unix") {
    pid <- as.integer(readLines(interrupted$pid, warn = FALSE))
    expect_false(suppressWarnings(tools::pskill(pid, signal = 0L)))
  }
  unlink(c(saved$pair_presentations, inputs$responses))

  # A new R process has only the installed package, the references and the
  # saved local files. The transport fixture was scoped to the two run calls.
  script <- file.path(folder, "recover.R")
  child <- function() {
    args <- commandArgs(TRUE)
    library(pairwiseLLM)
    stopifnot(Sys.getpid() != as.integer(args[5L]))
    paths <- args[1:2]
    executable <- args[3L]
    original <- jsonlite::read_json(paths[1L])
    files <- function() {
      paths <- list.files(original$store, recursive = TRUE, all.files = TRUE)
      paths[!grepl("-(wal|shm)$", paths)]
    }
    before <- files()
    status <- lapply(paths, pairwise_decisions_status, executable = executable)
    stopifnot(identical(before, files()))
    recovered <- lapply(paths, recover_pairwise_decisions_run, executable = executable)
    status_after <- lapply(paths, pairwise_decisions_status, executable = executable)
    bad_ids <- list(withheld = NULL, unknown = "unknown-run", other = status[[2L]]$reference$run_id)
    bad_ref <- tempfile(fileext = ".json")
    identity_errors <- lapply(bad_ids, function(id) {
      original["run_id"] <- list(id)
      jsonlite::write_json(original, bad_ref, auto_unbox = TRUE, null = "null")
      tryCatch(recover_pairwise_decisions_run(bad_ref, executable), error = identity)
    })
    saveRDS(list(status = status, recovered = recovered, status_after = status_after,
                 identity_errors = identity_errors), args[4L])
  }
  writeLines(c("options(warn = 2)", deparse(body(child))), script)
  result <- file.path(folder, "recovered.rds")
  lib <- dirname(getNamespaceInfo(asNamespace("pairwiseLLM"), "path"))
  process <- processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script, partial$path, interrupted$path, executable, result, Sys.getpid()),
    env = c("current", R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep)),
    timeout = 120, error_on_status = FALSE)
  if (process$status != 0L) stop(process$stdout, process$stderr)
  evidence <- readRDS(result)
  expect_identical(vapply(evidence$status, `[[`, "", "run_status")[1L], "partial")
  expect_true(evidence$status[[2L]]$data$recovery_required)
  expect_false(isTRUE(evidence$status[[2L]]$data$executor_active))
  expect_identical(vapply(evidence$status, function(x) x$reference$run_id, ""),
                   c(partial$id, interrupted$id))
  expect_identical(vapply(evidence$recovered, function(x) x$provenance$result_high_water_mark, 0L),
                   c(12L, 14L))
  expect_identical(vapply(evidence$status, function(x) x$data$results, 0L), c(12L, 2L))
  expect_s3_class(evidence$identity_errors$withheld, "pairwisellm_unverified_decisions_run")
  expect_identical(evidence$identity_errors$unknown$category, "not_found")
  expect_match(conditionMessage(evidence$identity_errors$other), "manifest bytes")
  for (i in seq_along(evidence$recovered)) {
    before <- evidence$status[[i]]
    after <- evidence$status_after[[i]]
    recovered <- evidence$recovered[[i]]
    expect_identical(recovered$status$reference, before$reference)
    expect_identical(recovered$provenance$source_manifest_sha256, before$reference$source_manifest_sha256)
    expect_identical(before$settings$execution$request_grouping$max_questions_per_request, 2L)
    expect_identical(before$settings, after$settings)
    expect_identical(before$run_status, after$run_status)
    fields <- c("attempts", "results", "requests", "submission_certainty", "retry_operations")
    expect_identical(before$data[fields], after$data[fields])
    expect_identical(sort(names(recovered)), c("occurrences", "pairs", "provenance", "status"))
    expect_identical(recovered$pairs[names(inputs$pairs)], inputs$pairs)
    expect_length(recovered$occurrences, 12L)
    expect_identical(vapply(recovered$occurrences, function(x) x$identity$run_id, ""), rep(before$reference$run_id, 12L))
  }

  ref <- evidence$status[[1L]]$reference
  expect_error(write_pairwise_decisions_run_ref(NULL, store, ref$source_manifest_sha256,
    saved$schedule_file, file.path(folder, "withheld.json"), executable), "original run ID")
  expect_false(file.exists(file.path(folder, "withheld.json")))
  changed <- file.path(folder, "changed-ref.json")
  change_ref <- function(field, value) {
    edited <- ref
    edited[field] <- list(value)
    writeLines(pairwiseLLM:::pairwise_jsonl_line(edited), changed, useBytes = TRUE)
  }
  for (field in c("configuration_sha256", "schedule_sha256")) {
    change_ref(field, strrep("0", 64L))
    expect_error(pairwise_decisions_status(changed, executable), "settings and schedule seals")
  }
  previous <- ref$backend
  previous$commit <- "967caa7602bd1c8bb1f4e5bc8c4489a5b8914f9a"
  previous$wheel_sha256 <- "497f194685ce34325e94f0d5361d25504a26152091e6cea6c796ef4626598abb"
  change_ref("backend", previous)
  prior_status <- pairwise_decisions_status(changed, executable)
  expect_identical(prior_status$reference, utils::modifyList(ref, list(backend = previous)))
  expect_identical(prior_status$settings, evidence$status[[1L]]$settings)
  for (p4_pin in pairwiseLLM:::read_backend_pin()$previous_backends) {
    change_ref("backend", p4_pin)
    prior_status <- pairwise_decisions_status(changed, executable)
    expect_identical(prior_status$reference, utils::modifyList(ref, list(backend = p4_pin)))
    expect_identical(prior_status$settings, evidence$status[[1L]]$settings)
  }
  previous$wheel_sha256 <- strrep("0", 64L)
  change_ref("backend", previous)
  expect_error(pairwise_decisions_status(changed, executable), "saved reference")
  expect_error(write_pairwise_decisions_run_ref(partial$id, store, ref$source_manifest_sha256,
    saved$schedule_file, partial$path, executable), class = "pairwisellm_file_write_failed")
  expect_identical(jsonlite::read_json(partial$path), ref)
  writeLines(c(readLines(saved$schedule_file, warn = FALSE), ""), saved$schedule_file, useBytes = TRUE)
  expect_error(recover_pairwise_decisions_run(partial$path, executable), "schedule commitment")
  expect_identical(readLines(partial$receipts), rep(c("sched1_partial 2", "sched1_partial 1"), 4L))
  expect_identical(readLines(interrupted$receipts), c("sched1_interrupt 2", "sched1_interrupt 1"))
})

p3_fresh_recovery <- function(folder, reference, executable, action = "prepare") {
  script <- file.path(folder, "fresh.R")
  result <- tempfile(tmpdir = folder, fileext = ".rds")
  child <- function() {
    library(pairwiseLLM)
    args <- commandArgs(TRUE)
    stopifnot(Sys.getpid() != as.integer(args[4L]), Sys.getenv("OPENAI_API_KEY") == "")
    process <- pairwiseLLM:::run_backend_process
    commands <- character()
    testthat::local_mocked_bindings(
      run_backend_process = function(executable, args, ...) {
        force(executable)
        command <- paste(head(args, 2L), collapse = " ")
        stopifnot(command %in% c("--version", "runs status", "runs preparation-proof", "results provenance"))
        commands <<- c(commands, command)
        process(executable, args, ...)
      }, .package = "pairwiseLLM")
    recover <- if (args[1L] == "prepare") recover_pairwise_decisions_preparation else recover_pairwise_decisions_run
    evidence <- tryCatch(recover(args[2L], args[3L]), error = identity)
    saveRDS(list(evidence = evidence, commands = commands), args[5L])
  }
  writeLines(c("local(", deparse(body(child)), ")"), script)
  lib <- dirname(getNamespaceInfo(asNamespace("pairwiseLLM"), "path"))
  processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script, action, reference, executable, Sys.getpid(), result),
    env = c("current", OPENAI_API_KEY = "",
            R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep)), timeout = 120)
  readRDS(result)
}

# Recreate the V2 intent from the advisory lane's pinned historical console.
# Only that console supplies the preparation identity and seals the run.
p3_historical_preparation <- function(config, run_id, store, schedule, reference, executable) {
  pin <- pairwiseLLM:::read_backend_pin()
  backend <- pairwiseLLM:::check_installed_backend(executable, pin)
  sha <- pairwiseLLM:::pairwise_decisions_file_sha
  intent <- list(kind = "pairwise_grouped_decisions_preparation", schema_version = 2L,
                 backend = pin$backend, run_id = run_id, store = store, config = config,
                 config_sha256 = sha(config), schedule_file = schedule,
                 schedule_sha256 = sha(schedule))
  path <- paste0(reference, ".prepare.json")
  stopifnot(!file.exists(reference), !file.exists(path))
  binding <- pairwiseLLM:::pairwise_decisions_prepare_binding_args(backend, intent, "openai")
  reply <- pairwiseLLM:::pairwise_decisions_run_query(backend, intent, c("runs", "prepare-identity"))
  expect_true(pairwiseLLM:::pairwise_decisions_reply_store_matches(reply, store))
  expect_identical(reply$data$preparation_identity_version, backend$schemas$decisions_preparation_identity)
  expect_true(pairwiseLLM:::pairwise_id(reply$data$preparation_identity))
  intent$preparation_identity <- reply$data$preparation_identity
  pairwiseLLM:::pairwise_write_decisions_record(path, intent)
  pairwiseLLM:::pairwise_decisions_seal_saved_intent(backend, intent, binding, managed = FALSE)
  recover_pairwise_decisions_preparation(reference, executable)
}

test_that("bound grouped Decisions preserve single-use start and admission after the normal reply", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-decisions-350"))
  bound <- p3_bound_fixture(folder, fixture)
  store <- bound$store
  config <- bound$config
  saved <- bound$saved
  inputs <- bound$inputs

  env <- pairwiseLLM:::backend_process_env
  process <- pairwiseLLM:::run_backend_process
  mode <- "sched1_partial"
  receipts <- file.path(folder, "synthetic-receipts")
  commands <- character()
  change_status <- NULL
  testthat::local_mocked_bindings(
    backend_process_env = function() c(env(), PYTHONPATH = fixture, PAIRWISE_DECISIONS_BOUND = "1",
      PAIRWISE_DECISIONS_MODE = mode, PAIRWISE_DECISIONS_RECEIPTS = receipts),
    run_backend_process = function(executable, args, ...) {
      command <- paste(args[seq_len(min(2L, length(args)))], collapse = " ")
      commands <<- c(commands, command)
      result <- process(executable, args, ...)
      if (!is.null(change_status) && identical(command, "runs status")) {
        status <- jsonlite::parse_json(result$stdout)
        status$data[[change_status[1L]]][[change_status[2L]]] <- 1L
        result$stdout <- pairwiseLLM:::pairwise_jsonl_line(status)
      }
      result
    }, .package = "pairwiseLLM")
  withr::local_envvar(c(OPENAI_API_KEY = "inert-bound-sdk-placeholder",
    ANTHROPIC_API_KEY = "inert-withheld-sentinel", OPENAI_BASE_URL = "https://withheld.invalid"))
  prepare <- function(id, config_path = config, schedule = saved$schedule_file) {
    p3_historical_preparation(config_path, id, store, schedule,
                              file.path(folder, paste0(id, ".json")), executable)
  }

  fresh <- function(action, reference) {
    p3_fresh_recovery(folder, reference, executable, action)$evidence
  }
  ref <- file.path(folder, "received-prepare.json")
  prepared <- prepare("received-prepare")
  expect_identical(prepared$status$reference$schema_version, 3L)
  expect_identical(fresh("prepare", ref)$occurrences, prepared$occurrences)
  expect_identical(sum(commands == "runs prepare"), 1L)
  expect_true(file.exists(ref))
  expect_identical(prepared$status$run_status, "submitted")
  expect_identical(prepared$status$data$submission_certainty,
                   list(not_started = 0L, not_submitted = 0L, unknown = 0L, accepted = 0L))
  expect_identical(prepared$status$data$decisions$known_invocations, 0L)
  expect_identical(prepared$status$data$decisions$invocation_unknown, 0L)
  expect_false(prepared$status$start_requested)
  expect_identical(prepared$pairs[names(inputs$pairs)], inputs$pairs)
  expect_length(prepared$occurrences, 12L)
  expect_identical(prepared$provenance$result_high_water_mark, 0L)
  expect_false(file.exists(receipts))
  withr::with_envvar(c(OPENAI_API_KEY = ""),
    expect_error(start_pairwise_decisions_run(ref, executable), class = "pairwisellm_decisions_missing_key"))
  expect_false(pairwise_decisions_status(ref, executable)$start_requested)
  for (field in list(c("submission_certainty", "unknown"), c("decisions", "invocation_unknown"),
                     c("decisions", "known_invocations"))) {
    # An ambiguous submission can still have a submitted registry status.
    change_status <- field
    expect_error(start_pairwise_decisions_run(ref, executable), class = "pairwisellm_decisions_start_blocked")
  }
  change_status <- NULL

  started <- start_pairwise_decisions_run(ref, executable)
  expect_identical(started$exit_status, 3L)
  expect_identical(started$run_status, "partial")
  expect_true(started$start_requested)
  expect_identical(readLines(receipts), rep(c("sched1_partial 2", "sched1_partial 1"), 4L))
  expect_identical(started$data$decisions$known_invocations, 8L)
  partial <- fresh("run", ref)
  expect_identical(partial$occurrences, prepared$occurrences)
  expect_identical(partial$status$reference, prepared$status$reference)
  expect_identical(partial$status$data$results, 12L)
  copied_ref <- file.path(folder, "copy.json")
  expect_true(file.copy(ref, copied_ref))
  expect_error(start_pairwise_decisions_run(copied_ref, executable), "already requested")
  audit <- import_pairwise_decisions_results(partial$pairs, started$reference$run_id, store,
    started$reference$source_manifest_sha256, executable, schedule_file = saved$schedule_file)
  expect_identical(audit$scientific$pair_uid, inputs$pairs$pair_uid)
  expect_identical(audit$scientific$status, rep(c("choice_probability_mismatch", "accepted",
                                                   "invalid_confidence"), 4L))

  receipts <- file.path(folder, "lost-start-receipts")
  mode <- "sched1_lost"
  before <- prepare("lost-start")
  lost_ref <- file.path(folder, "lost-start.json")
  expect_error(start_pairwise_decisions_run(lost_ref, executable), "paid start response is unavailable",
               class = "pairwisellm_decisions_start_blocked")
  expect_identical(readLines(receipts), "sched1_lost 2")
  after <- fresh("run", lost_ref)
  expect_identical(after$status$reference, before$status$reference)
  expect_identical(after$pairs, before$pairs)
  expect_identical(after$occurrences, before$occurrences)
  expect_true(after$status$start_requested)
  expect_true(after$status$data$recovery_required)
  expect_identical(after$status$data$submission_certainty$unknown, 1L)
  expect_identical(after$status$data$decisions$invocation_unknown, 1L)
  expect_identical(after$status$data$results, 0L)
  expect_error(start_pairwise_decisions_run(lost_ref, executable), "already requested")
  expect_equal(sum(commands == "runs start"), 2L)
  expect_identical(readLines(receipts), "sched1_lost 2")

  bad_config <- file.path(folder, "singleton-config.json")
  standalone <- jsonlite::read_json(config)
  standalone$execution$request_grouping <- list(mode = "single")
  jsonlite::write_json(standalone, bad_config, auto_unbox = TRUE)
  # A historical executable cannot allocate a fresh managed run.
  prepares <- sum(commands == "runs prepare")
  fresh_store <- file.path(folder, "fresh")
  expect_error(prepare_pairwise_decisions_run(bad_config, "singleton", fresh_store,
    saved$schedule_file, file.path(folder, "singleton.json"), executable),
    "install_backend", class = "pairwisellm_managed_backend_unavailable")
  expect_false(file.exists(fresh_store))
  expect_identical(sum(commands == "runs prepare"), prepares)
  expect_false(file.exists(file.path(folder, "singleton.json.prepare.json")))
  expect_false(file.exists(file.path(folder, "singleton.json")))
  # The unsupported prepare cannot produce a sealed reference.
  expect_error(recover_pairwise_decisions_preparation(file.path(folder, "singleton.json"), executable))
  unlink(c(config, inputs$responses, saved$pair_presentations))
  expect_identical(fresh("run", lost_ref)$occurrences, before$occurrences)
  expect_identical(readLines(receipts), "sched1_lost 2")
})

test_that("the outgoing V1 and V2 references and pre-proof intent retain their local contracts", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  previous <- Sys.getenv("PAIRWISELLM_TEST_PRE_PROOF_JUDGMENTLLM", executable)
  folder <- withr::local_tempdir()
  bound <- p3_bound_fixture(folder, normalizePath(test_path("fixtures", "compare-decisions-350")))
  store <- bound$store
  schedule <- bound$saved$schedule_file
  process <- pairwiseLLM:::run_backend_process
  prepared <- process(previous, c("runs", "prepare", "--run=002", paste0("--store=", store),
                                  paste0("--config=", bound$config), "--json"))
  expect_identical(prepared$status, 0L)
  seal <- jsonlite::parse_json(prepared$stdout)$data$preparation$source_manifest_sha256
  writer <- pairwiseLLM:::pairwise_write_decisions_record
  v1 <- file.path(folder, "v1.json")
  write_pairwise_decisions_run_ref("002", store, seal, schedule, v1, executable)
  reference <- jsonlite::read_json(v1)
  reference$backend <- pairwiseLLM:::read_backend_pin()$previous_backends$grouped_decisions_preparation
  unlink(v1)
  writer(v1, reference)
  v2 <- file.path(folder, "v2.json")
  reference$schema_version <- 2L
  writer(v2, reference)
  sha <- pairwiseLLM:::pairwise_decisions_file_sha
  intent <- list(kind = "pairwise_grouped_decisions_preparation", schema_version = 1L,
    backend = reference$backend, run_id = "002", store = store, config = bound$config,
    config_sha256 = sha(bound$config), schedule_file = schedule, schedule_sha256 = sha(schedule))
  intent_only <- file.path(folder, "intent-only.json")
  intent_file <- paste0(intent_only, ".prepare.json")
  writer(intent_file, intent)
  writer(paste0(v2, ".prepare.json"), intent)
  intent_sha <- sha(intent_file)
  unlink(c(bound$config, bound$inputs$responses, bound$saved$pair_presentations))

  old_status <- lapply(c(v1, v2), pairwise_decisions_status, executable = executable)
  expect_identical(lapply(old_status, function(x) x$reference$schema_version), list(1L, 2L))
  old_v1 <- p3_fresh_recovery(folder, v1, executable, "run")
  old_v2 <- p3_fresh_recovery(folder, v2, executable)
  for (result in list(old_v1, old_v2)) {
    expect_identical(result$commands, c("--version", "--version", "runs status", "results provenance"))
    expect_identical(result$evidence$provenance$source_manifest_sha256, seal)
    expect_identical(result$evidence$pairs[names(bound$inputs$pairs)], bound$inputs$pairs)
    expect_length(result$evidence$occurrences, 12L)
  }
  expect_identical(old_v1$evidence$occurrences, old_v2$evidence$occurrences)
  audit <- import_pairwise_decisions_results(old_v2$evidence$pairs, "002", store, seal,
    executable, schedule_file = schedule)
  expect_identical(audit$audit$occurrences$record, old_v2$evidence$occurrences)
  expect_equal(nrow(audit$model), 0L)

  diagnostic <- p3_fresh_recovery(folder, intent_only, executable)
  expect_identical(diagnostic$commands, c("--version", "--version", "runs status"))
  expect_identical(diagnostic$evidence$run_id, "002")
  expect_identical(diagnostic$evidence$store, store)
  expect_identical(diagnostic$evidence$run_status, "submitted")
  expect_false(diagnostic$evidence$original_preparation_verified)
  expect_null(diagnostic$evidence$data$preparation)
  expect_false(file.exists(intent_only))
  expect_identical(sha(intent_file), intent_sha)

  # A legacy version remains inspectable even if its backend tuple is current.
  current_v2 <- file.path(folder, "current-v2.json")
  reference$backend <- pairwiseLLM:::read_backend_pin()$backend
  writer(current_v2, reference)
  testthat::local_mocked_bindings(
    run_backend_process = function(...) stop("Legacy start must block before CLI execution"),
    .package = "pairwiseLLM")
  for (path in c(v1, v2)) {
    expect_error(start_pairwise_decisions_run(path, executable), "current exact JudgmentLLM backend tuple",
                 class = "pairwisellm_decisions_start_blocked")
  }
  expect_error(start_pairwise_decisions_run(current_v2, executable), "version-3 preparation reference",
               class = "pairwisellm_decisions_start_blocked")
  expect_length(list.files(store, pattern = "^pairwise-decisions-start-"), 0L)
})

test_that("fresh R proves the lost preparation and publishes its complete original schedule without sends", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  folder <- withr::local_tempdir()
  fixture <- normalizePath(test_path("fixtures", "compare-decisions-350"))
  bound <- p3_bound_fixture(folder, fixture)
  store <- bound$store
  schedule <- bound$saved$schedule_file
  ref <- file.path(folder, "lost.json")
  intent_file <- paste0(ref, ".prepare.json")
  run_id <- "001"
  receipts <- file.path(folder, "synthetic-receipts")
  commands <- character()
  original <- NULL
  edit_proof <- NULL
  mark_during_export <- FALSE
  process <- pairwiseLLM:::run_backend_process
  env <- pairwiseLLM:::backend_process_env
  encode <- pairwiseLLM:::pairwise_jsonl_line
  sha <- pairwiseLLM:::pairwise_decisions_file_sha
  testthat::local_mocked_bindings(
    backend_process_env = function() c(env(), PYTHONPATH = fixture, PAIRWISE_DECISIONS_BOUND = "1",
      PAIRWISE_DECISIONS_MODE = "sched1", PAIRWISE_DECISIONS_RECEIPTS = receipts),
    run_backend_process = function(executable, args, ...) {
      command <- paste(head(args, 2L), collapse = " ")
      commands <<- c(commands, command)
      if (identical(command, "runs prepare")) {
        saved <- jsonlite::read_json(intent_file)
        expect_identical(saved$schema_version, 2L)
        expect_identical(saved$run_id, run_id)
        expect_true(paste0("--preparation-identity=", saved$preparation_identity) %in% args)
        expect_false(file.exists(ref))
        original <<- process(executable, args, ...)
        return(list(status = original$status, stdout = ""))
      }
      result <- process(executable, args, ...)
      if (identical(command, "runs preparation-proof") && !is.null(edit_proof)) {
        result <- edit_proof(result)
      }
      if (identical(command, "results provenance") && mark_during_export) writeLines("started", marker)
      result
    }, .package = "pairwiseLLM")
  withr::local_envvar(c(OPENAI_API_KEY = NA, ANTHROPIC_API_KEY = NA, OPENAI_BASE_URL = NA))
  prepare <- function() p3_historical_preparation(bound$config, run_id, store, schedule, ref, executable)
  recover <- function() recover_pairwise_decisions_preparation(ref, executable)
  expect_error(prepare(), class = "pairwisellm_decisions_prepare_response_lost")
  expect_identical(commands, c("--version", paste0("plan --config=", bound$config),
                               "runs prepare-identity", "runs prepare"))
  expect_identical(original$status, 0L)
  reply <- jsonlite::parse_json(original$stdout)
  seal <- reply$data$preparation$source_manifest_sha256
  intent <- jsonlite::read_json(intent_file)
  expect_false(file.exists(ref))
  expect_error(prepare_pairwise_decisions_run(bound$config, "other", store, schedule, ref, executable),
               "use the saved reference", class = "pairwisellm_invalid_spec")
  expect_identical(jsonlite::read_json(intent_file), intent)
  expect_false(file.exists(ref))
  expect_length(which(commands == "runs prepare"), 1L)
  different_ref <- file.path(folder, "different.json")
  expect_error(p3_historical_preparation(bound$config, run_id, store, schedule, different_ref, executable),
               class = "pairwisellm_backend_command_error")
  expect_false(file.exists(paste0(different_ref, ".prepare.json")))
  expect_length(which(commands == "runs prepare"), 1L)
  expect_identical(intent$config_sha256, sha(bound$config))
  expect_identical(intent$schedule_sha256, sha(schedule))

  before_discovery <- length(commands)
  discovery <- list_pairwise_runs(folder, backend = executable)
  expect_identical(discovery$location, intent_file)
  expect_identical(discovery$verification, "verified")
  expect_identical(discovery$run_id, run_id)
  expect_identical(discovery$mode, "live")
  expect_identical(discovery$completed_tasks, 0)
  expect_identical(commands[-seq_len(before_discovery)],
    c("--version", "installed-identity --json", "--version", "--version",
      "runs preparation-proof", "runs status"))
  expect_false(file.exists(ref))
  expect_false(file.exists(receipts))
  schedule_bytes <- readBin(schedule, "raw", file.size(schedule))
  writeBin(c(schedule_bytes, charToRaw("\n")), schedule)
  expect_identical(list_pairwise_runs(folder, backend = executable)$verification, "unverifiable")
  unlink(schedule)
  expect_identical(list_pairwise_runs(folder, backend = executable)$verification, "unverifiable")
  writeBin(schedule_bytes, schedule)

  intent_bytes <- readBin(intent_file, "raw", file.size(intent_file))
  for (field in c("config", "config_sha256")) {
    changed <- intent
    changed[[field]] <- if (field == "config") file.path(folder, "different-config.json") else strrep("0", 64L)
    writeLines(encode(changed), intent_file)
    expect_identical(list_pairwise_runs(folder, backend = executable)$verification, "unverifiable")
    expect_false(file.exists(ref))
  }
  writeBin(intent_bytes, intent_file)

  # These are the ordered initial IDs from the original installed preparation.
  query <- function(command, extra = character(), id = run_id) {
    process(executable, c(command, paste0("--run=", id), paste0("--store=", store), extra, "--json"))
  }
  export <- query(c("results", "provenance"), "--include-occurrences")
  expect_identical(export$status, 0L)
  data <- jsonlite::parse_json(export$stdout)$data
  index <- Filter(function(x) identical(x$name, "occurrences.jsonl"), data$manifest$files)[[1L]]
  original_occurrences <- lapply(readLines(file.path(reply$artifacts$run_directory,
    index$artifact$relative_path)), jsonlite::parse_json)

  for (field in c("command", "schema_version", "run_id", "store", "status",
                  "preparation_proof_version", "preparation_identity", "source_manifest_sha256")) {
    edit_proof <- function(result) {
      proof <- jsonlite::parse_json(result$stdout)
      if (field == "store") {
        proof$artifacts$store <- folder
      } else if (field %in% c("command", "schema_version", "run_id", "status")) {
        proof[[field]] <- "wrong"
      } else {
        proof$data[[field]] <- NULL
      }
      result$stdout <- encode(proof)
      result
    }
    expect_error(recover())
    expect_identical(tail(commands, 1L), "runs preparation-proof")
    expect_false(file.exists(ref))
  }
  edit_proof <- function(result) {
    result$status <- 2L
    result
  }
  expect_error(recover(), class = "pairwisellm_backend_command_error")
  expect_false(file.exists(ref))
  edit_proof <- function(result) {
    proof <- jsonlite::parse_json(result$stdout)
    proof$data$source_manifest_sha256 <- strrep("0", 64L)
    result$stdout <- encode(proof)
    result
  }
  expect_error(recover(), "original preparation seal")
  expect_false(file.exists(ref))
  edit_proof <- NULL

  absent <- query(c("runs", "prepare-identity"), id = "003")
  expect_identical(absent$status, 0L)
  no_run <- intent
  no_run$run_id <- "003"
  no_run$preparation_identity <- jsonlite::parse_json(absent$stdout)$data$preparation_identity
  absent_ref <- file.path(folder, "absent.json")
  pairwiseLLM:::pairwise_write_decisions_record(paste0(absent_ref, ".prepare.json"), no_run)
  expect_error(recover_pairwise_decisions_preparation(absent_ref, executable),
               class = "pairwisellm_backend_command_error")
  expect_false(file.exists(absent_ref))
  wrong_identity_ref <- file.path(folder, "wrong-identity.json")
  wrong_identity <- intent
  wrong_identity$preparation_identity <- no_run$preparation_identity
  pairwiseLLM:::pairwise_write_decisions_record(paste0(wrong_identity_ref, ".prepare.json"), wrong_identity)
  expect_error(recover_pairwise_decisions_preparation(wrong_identity_ref, executable),
               class = "pairwisellm_backend_command_error")
  expect_false(file.exists(wrong_identity_ref))

  # A same-path replacement with the same config and schedule has its own seal.
  parked <- file.path(folder, "original store")
  expect_true(file.rename(store, parked))
  dir.create(store)
  replacement <- query(c("runs", "prepare"), paste0("--config=", bound$config))
  expect_identical(replacement$status, 0L)
  expect_false(identical(jsonlite::parse_json(replacement$stdout)$data$preparation$source_manifest_sha256, seal))
  expect_error(recover(), class = "pairwisellm_backend_command_error")
  expect_false(file.exists(ref))
  expect_true(file.rename(store, file.path(folder, "replacement store")))
  expect_true(file.rename(parked, store))

  schedule_bytes <- readBin(schedule, "raw", file.size(schedule))
  writeBin(c(schedule_bytes, charToRaw("\n")), schedule)
  expect_error(recover(), "schedule commitment")
  expect_false(file.exists(ref))
  writeBin(schedule_bytes, schedule)
  marker <- pairwiseLLM:::pairwise_decisions_start_path(intent)
  writeLines("even a malformed marker blocks publication", marker)
  records <- list_pairwise_runs(folder, backend = executable)
  expect_identical(records$verification[records$location == ref], "unverifiable")
  expect_false(file.exists(ref))
  expect_error(recover(), "already requested", class = "pairwisellm_decisions_start_blocked")
  expect_identical(tail(commands, 1L), "--version")
  expect_false(file.exists(ref))
  unlink(marker)
  if (.Platform$OS.type == "unix") {
    expect_true(file.symlink(file.path(folder, "missing-start-record"), marker))
    expect_error(recover(), "already requested", class = "pairwisellm_decisions_start_blocked")
    expect_false(file.exists(ref))
    unlink(marker)
  }
  mark_during_export <- TRUE
  expect_error(recover(), "already requested", class = "pairwisellm_decisions_start_blocked")
  expect_false(file.exists(ref))
  expect_identical(readLines(marker), "started")
  mark_during_export <- FALSE
  unlink(marker)

  # Proof and export require the saved schedule and store. The original
  # configuration and input bytes are needed only for a later explicit start.
  unlink(c(bound$config, bound$inputs$responses, bound$saved$pair_presentations))
  before <- sha(intent_file)
  fresh <- p3_fresh_recovery(folder, ref, executable)
  expect_identical(fresh$commands, c("--version", "--version",
                                    "runs preparation-proof", "runs status", "results provenance"))
  expect_true(file.exists(ref))
  expect_identical(sha(intent_file), before)
  recovered <- fresh$evidence
  expect_identical(recovered$status$reference, jsonlite::read_json(ref))
  expect_identical(recovered$status$reference$preparation_identity, intent$preparation_identity)
  expect_identical(recovered$status$reference$source_manifest_sha256, seal)
  expect_identical(recovered$provenance$source_manifest_sha256, seal)
  expect_identical(recovered$pairs[names(bound$inputs$pairs)], bound$inputs$pairs)
  expect_length(recovered$occurrences, 12L)
  expect_identical(recovered$occurrences, original_occurrences)
  expect_identical(recovered$status$data$decisions[c("known_invocations", "invocation_unknown", "observed_responses")],
                   list(known_invocations = 0L, invocation_unknown = 0L, observed_responses = 0L))
  reopened <- list_pairwise_runs(folder, backend = executable)
  expect_identical(reopened$location[reopened$verification == "verified"], ref)
  expect_false(any(reopened$verification[reopened$location != ref] == "verified"))
  expect_identical(recovered$status$data$results, 0L)
  expect_identical(recovered$status$data$retry_operations, 0L)
  expect_false(recovered$status$start_requested)
  expect_error(start_pairwise_decisions_run(ref, executable), class = "pairwisellm_decisions_missing_key")
  expect_false(file.exists(marker))
  expect_false(file.exists(receipts))
  expect_false("runs start" %in% commands)
  expect_identical(recover()$occurrences, original_occurrences)

  # An existing destination may only be inspected as this intent's own run.
  conflict <- recovered$status$reference
  conflict$run_id <- "004"
  writeLines(encode(conflict), ref, useBytes = TRUE)
  expect_error(recover(), "reference matching the saved preparation intent")
  expect_identical(jsonlite::read_json(ref), conflict)
})

test_that("preparation publication and a start claim serialize for the same store and run", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  folder <- withr::local_tempdir()
  script <- file.path(folder, "claim-order.R")
  child <- function() {
    library(pairwiseLLM)
    args <- commandArgs(TRUE)
    operation <- args[1L]
    reference <- args[2L]
    executable <- args[3L]
    sync <- args[4L]
    leader <- identical(args[5L], "leader")
    process <- pairwiseLLM:::run_backend_process
    write <- pairwiseLLM:::pairwise_write_decisions_record
    lock <- filelock::lock
    testthat::local_mocked_bindings(
      lock = function(path, ...) {
        if (!leader) {
          # Establish contention at the actual lock call after local verification.
          stopifnot(is.null(lock(path, timeout = 0L)))
          file.create(file.path(sync, "contended"))
        }
        lock(path, ...)
      }, .package = "filelock")
    testthat::local_mocked_bindings(
      run_backend_process = function(executable, args, ...) {
        stopifnot(paste(head(args, 2L), collapse = " ") %in%
                    c("--version", "runs preparation-proof", "runs status", "results provenance"))
        process(executable, args, ...)
      },
      pairwise_write_decisions_record = function(path, record) {
        if (leader) {
          lock_file <- paste0(pairwiseLLM:::pairwise_decisions_start_path(record), ".lock")
          lock_file <- pairwiseLLM:::pairwise_os_path(lock_file)
          stopifnot(file.exists(lock_file))
          file.create(file.path(sync, "holding"))
          deadline <- proc.time()[["elapsed"]] + 45
          while (!file.exists(file.path(sync, "release"))) {
            if (proc.time()[["elapsed"]] >= deadline) stop("Timed out waiting for the test to release the writer")
            Sys.sleep(0.01)
          }
        }
        write(path, record)
      },
      pairwise_decisions_launch = function(backend, ref, operation, extra, timeout, key, stderr_callback) {
        stopifnot(identical(operation, "start"), identical(key, "inert-start-claim"),
                  is.null(stderr_callback), pairwiseLLM:::pairwise_decisions_start_requested(ref))
        writeLines(operation, file.path(sync, "start-boundary"))
        stop(errorCondition("Synthetic start intercepted at the launch boundary.",
                            class = "synthetic_start_intercepted"))
      }, .package = "pairwiseLLM")
    call <- if (operation == "start") start_pairwise_decisions_run else recover_pairwise_decisions_preparation
    result <- tryCatch(call(reference, executable), error = function(e) {
      message(conditionMessage(e))
      list(error = class(e)[1L], message = conditionMessage(e))
    })
    saveRDS(result, file.path(sync, paste0(operation, ".rds")))
  }
  writeLines(c("local(", deparse(body(child)), ")"), script)
  lib <- dirname(getNamespaceInfo(asNamespace("pairwiseLLM"), "path"))
  locale <- Sys.getlocale("LC_CTYPE")
  wait_for <- function(path, process) {
    deadline <- proc.time()[["elapsed"]] + 45
    while (!file.exists(path) && process$is_alive() && proc.time()[["elapsed"]] < deadline) {
      Sys.sleep(0.01)
    }
    if (!file.exists(path)) stop("Missing synchronization record ", basename(path), ". ",
                                paste(readLines(process$get_error_file()), collapse = "\n"))
  }

  for (first in c("recover", "start")) {
    sync <- file.path(folder, first)
    dir.create(sync)
    store_name <- if (first == "recover") "bound store" else "bound caf\u00e9"
    bound <- p3_bound_fixture(sync, normalizePath(test_path("fixtures", "compare-decisions-350")), store_name)
    original <- file.path(sync, "prepared.json")
    start_ref <- file.path(sync, "start.json")
    recover_ref <- file.path(sync, "recover.json")
    later_ref <- file.path(sync, "later.json")
    prepared <- p3_historical_preparation(bound$config, "001", bound$store,
                                               bound$saved$schedule_file, original, executable)
    ref <- prepared$status$reference
    marker <- pairwiseLLM:::pairwise_decisions_start_path(ref)
    marker_file <- pairwiseLLM:::pairwise_os_path(marker)
    for (path in c(start_ref, recover_ref, later_ref)) {
      expect_true(file.copy(paste0(original, ".prepare.json"), paste0(path, ".prepare.json")))
    }
    # Sequential publication supplies the reference used for start.
    expect_identical(recover_pairwise_decisions_preparation(start_ref, executable)$occurrences,
                     prepared$occurrences)
    expect_identical(Sys.getlocale("LC_CTYPE"), locale)
    expect_false(file.exists(marker_file))

    worker <- function(operation, order) {
      path <- if (operation == "start") start_ref else recover_ref
      processx::process$new(file.path(R.home("bin"), "Rscript"),
        c("--vanilla", script, operation, path, executable, sync, order),
        env = c("current", OPENAI_API_KEY = if (operation == "start") "inert-start-claim" else "",
                R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep)),
        stderr = file.path(sync, paste0(operation, ".log")), cleanup_tree = TRUE)
    }
    leader <- worker(first, "leader")
    withr::defer(leader$kill_tree())
    wait_for(file.path(sync, "holding"), leader)
    second <- if (first == "start") "recover" else "start"
    follower <- worker(second, "follower")
    withr::defer(follower$kill_tree())
    wait_for(file.path(sync, "contended"), follower)
    expect_false(file.exists(marker_file))
    expect_false(file.exists(recover_ref))
    expect_true(file.create(file.path(sync, "release")))
    for (process in list(leader, follower)) {
      process$wait(timeout = 30000L)
      expect_identical(process$get_exit_status(), 0L, info = readLines(process$get_error_file()))
    }
    start <- readRDS(file.path(sync, "start.rds"))
    recovery <- readRDS(file.path(sync, "recover.rds"))
    expect_identical(start$error, "synthetic_start_intercepted", info = start$message)
    expect_identical(readLines(file.path(sync, "start-boundary")), "start")
    expect_identical(jsonlite::read_json(marker_file), ref)
    if (first == "recover") {
      expect_true(file.exists(recover_ref))
      expect_identical(recovery$occurrences, prepared$occurrences)
      expect_identical(recovery$status$reference, ref)
    } else {
      expect_identical(recovery$error, "pairwisellm_decisions_start_blocked")
      expect_match(recovery$message, "already requested")
      expect_false(file.exists(recover_ref))
    }
    expect_error(recover_pairwise_decisions_preparation(later_ref, executable), "already requested")
    expect_false(file.exists(later_ref))
    expect_identical(pairwise_decisions_status(start_ref, executable)$data$decisions$known_invocations, 0L)
  }
})
