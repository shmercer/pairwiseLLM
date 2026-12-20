p2_decisions_fixture <- function() {
  schemas <- pairwiseLLM:::read_backend_pin()$schemas
  seal <- strrep("a", 64L)
  pairs <- tibble::tibble(
    pair_id = "01", pair_uid = c("0001", "0002"), left_item_id = "001", right_item_id = "002",
    trait_id = c("trait-a", "trait-b"), presented_order = rep(list(c("002", "001")), 2L)
  )
  schedule <- pairwiseLLM:::pairwise_decisions_schedule(pairs)
  source <- list(requested_model = "gpt-6-luna")
  identity <- list(schema_version = 1L, identity_version = 1L, run_id = "01",
                   attempt_id = "attempt-1", request_uid = "request-1",
                   correlation_id = "correlation-1", submission_id = "submission-1")
  hash <- strrep("b", 64L)
  physical <- list(
    schema_version = 1L, physical_provenance_version = 2L,
    identity = identity, observation_id = "observation-1", shared_input_sha256 = hash,
    commitment_sha256 = hash, payload_sha256 = hash,
    complete_response_evidence = c(identity, list(protocol = "openai-decisions-production-v1",
      acceptance_evidence_version = 2L, payload_sha256 = hash, response_sha256 = hash)),
    validation = list(identity = c(identity, list(observation_id = "observation-1")),
                      correlation_id = identity$correlation_id, recognizable = TRUE,
                      commitment_sha256 = hash, original_sha256 = hash)
  )
  rows <- questions <- vector("list", 2L)
  for (i in 1:2) {
    pair <- c(schedule$wires[[i]], list(repetition_index = 0L, is_reversal = FALSE))
    key <- paste0("question-", i)
    task <- paste0("task-", i)
    answer <- list(schema_version = 1L, key = key, answer_type = "choice", answer_ordinals = list(2L - i))
    physical$validation$members[[i]] <- answer
    questions[[i]] <- list(schema_version = 1L, question_provenance_version = 1L,
      identity = identity, source_record_id = pair$pair_uid, requested_model = source$requested_model,
      observation_id = physical$observation_id, shared_input_sha256 = hash,
      question = list(schema_version = 1L, kind = "choice", ordinal = i - 1L, key = key, task_id = task,
                      trait_id = pair$trait_id, pair = pair, question_sha256 = hash),
      status = "complete", answer = answer)
    rows[[i]] <- c(pair, list(run_id = "01", task_id = task, attempt_id = identity$attempt_id,
      request_uid = identity$request_uid, manifest_sha256 = seal, status = "complete",
      provider = "openai", endpoint = "decisions", mode = "live", task_kind = "pairwise",
      model = source$requested_model, winner_id = "001", p_left = 0.75, p_right = 0.25,
      confidence = 0, tie = FALSE, allow_ties = FALSE))
  }
  list(schemas = schemas, seal = seal, pairs = pairs, schedule = schedule, source = source,
       physical = list(physical), questions = questions, rows = rows)
}

p2_decisions_test_hash <- function(row) {
  line <- as.character(jsonlite::toJSON(row, auto_unbox = TRUE, null = "null", digits = NA))
  pairwiseLLM:::pairwise_decisions_result_hash(line)
}

p2_decisions_seal_rows <- function(fixture) {
  for (i in seq_along(fixture$questions)) {
    fixture$questions[[i]]$normalized_result_sha256 <- p2_decisions_test_hash(fixture$rows[[i]])
  }
  fixture
}

p2_decisions_map <- function(fixture, order = seq_along(fixture$rows), jev = FALSE) {
  d <- fixture
  rows <- d$rows[order]
  canonical <- list(rows = rows, hashes = vapply(rows, p2_decisions_test_hash, ""))
  pairwiseLLM:::pairwise_decisions_map(d$pairs, d$schedule, d$source, d$questions,
    d$physical, canonical, d$schemas, "01", d$seal, if (jev) "typesafe" else "openai")
}

test_that("Decisions usage follows the physical request shared by two questions", {
  d <- p2_decisions_seal_rows(p2_decisions_fixture())
  p <- d$physical[[1L]]
  p$selected_usage <- c(p$identity, list(observation_id = p$observation_id,
    usage_source = "openai.decisions.usage", input_tokens = 25L, output_tokens = 0L, total_tokens = 25L))
  p$usage_selection <- "revision"
  p$retained_kind <- "filtered_replay"
  p$retained_response <- list(relative_path = "screened.json", sha256 = strrep("b", 64L), byte_length = 12L)
  d$physical[[1L]] <- p
  cut <- p2_decisions_map(d)
  cut$provenance <- list(run_id = "01", store = "original store")
  usage <- pairwise_request_usage(cut)
  expect_equal(nrow(cut$scientific), 2L)
  expect_equal(nrow(usage), 1L)
  expect_identical(match(cut$scientific$attempt_id, usage$attempt_id), c(1L, 1L))
  expect_identical(usage$request_uid, "request-1")
  expect_identical(usage$submission_id, "submission-1")
  expect_identical(usage$observation_id, "observation-1")
  expect_identical(usage$input_tokens, 25)
  expect_identical(usage$output_tokens, 0)
  expect_identical(usage$reported_cost, NA_character_)
  expect_true(usage$screened_response_available)
  expect_false(usage$full_response_available)
  expect_false(usage$visible_output_available)
  totals <- pairwise_request_usage_summary(usage)
  expect_identical(totals$n_attempts, 1L)
  expect_identical(totals$tokens$known_total, c(25, 0, 25, NA, NA, NA))
  expect_equal(totals$tokens$n_attempts_reporting, c(1, 1, 1, 0, 0, 0))
  expect_equal(totals$charge_coverage$n_attempts_missing, c(1, 1))

  joined <- merge(usage, cut$scientific[c("attempt_id", "pair_uid")], by = "attempt_id")
  expect_equal(nrow(joined), 2L)
  expect_error(pairwise_request_usage_summary(joined),
               "duplicate physical attempt.*unjoined.*one saved cut",
               class = "pairwisellm_invalid_spec")
  unidentified <- joined
  unidentified$run_id[2L] <- NA_character_
  expect_error(pairwise_request_usage_summary(unidentified),
               "Every row needs a run_id and attempt_id.*unjoined",
               class = "pairwisellm_invalid_spec")
  expect_error(pairwise_request_usage_summary(usage[setdiff(names(usage), "attempt_id")]),
               "Every row needs a run_id and attempt_id",
               class = "pairwisellm_invalid_spec")

  p$selected_usage$attempt_id <- "another-attempt"
  p$retained_kind <- "original"
  p$original_response <- list(sha256 = strrep("a", 64L), byte_length = 12L)
  p$retained_response <- c(p$original_response, list(relative_path = "original.json"))
  cut$audit$physical[[1L]] <- p
  usage <- pairwise_request_usage(cut)
  expect_identical(usage$attempt_id, "attempt-1")
  expect_identical(usage$output_tokens, NA_real_)
  expect_false(usage$screened_response_available)
  expect_true(usage$full_response_available)
  cut$audit$physical[[1L]]$retained_response$relative_path <- NULL
  expect_false(pairwise_request_usage(cut)$full_response_available)
  cut$audit$physical <- list()
  expect_identical(pairwise_request_usage(cut), usage[0, ])
  empty <- pairwise_request_usage_summary(pairwise_request_usage(cut))
  expect_identical(empty$n_attempts, 0L)
  expect_true(all(is.na(empty$tokens$known_total)))
  expect_equal(empty$tokens$n_attempts_missing, rep(0, 6L))
  expect_equal(nrow(empty$reported_charges), 0L)
  expect_equal(nrow(empty$estimated_charges), 0L)
})

test_that("expanded grouped crosswalks are rejected before querying a run", {
  pairs <- p2_decisions_fixture()$pairs
  pairs$source_presentation_id <- "001"
  expect_error(import_pairwise_decisions_results(pairs),
    "pre-dispatch record binding the complete expanded R schedule",
    class = "pairwisellm_unverified_decisions_import")
})

test_that("Decisions joins use exact identity independently of row and answer order", {
  d <- p2_decisions_seal_rows(p2_decisions_fixture())
  d$questions <- rev(d$questions)
  result <- p2_decisions_map(d, 2:1)
  expect_identical(result$scientific$status, rep("accepted", 2L))
  expect_true(result$cut_complete)
  expect_identical(result$model$pair_uid, c("0001", "0002"))
  expect_identical(build_bt_data(result$model)$result, c(0, 0))
  expect_identical(result$scientific$confidence, c(0, 0))
  expect_identical(result$scientific$p_first, c(.25, .25))

  for (field in c("attempt_id", "request_uid", "task_id", "pair_uid", "trait_id",
                  "presented_order", "winner_id")) {
    bad <- d
    bad$rows[[1L]][[field]] <- if (field == "presented_order") list("001", "002") else "wrong"
    x <- p2_decisions_map(bad)
    expect_false(x$cut_complete, info = field)
    expect_identical(x$model$pair_uid, "0002", info = field)
    expect_identical(x$scientific$status, c("unresolved", "accepted"), info = field)
  }
  bad <- d
  bad$questions[[1L]]$identity$correlation_id <- "other-physical-request"
  expect_identical(p2_decisions_map(bad)$model$pair_uid, "0001")
  bad <- d
  bad$questions[[1L]]$answer$key <- bad$questions[[2L]]$answer$key
  expect_identical(p2_decisions_map(bad)$model$pair_uid, "0001")
  bad <- d
  bad$questions[[1L]]$answer$answer_ordinals <- bad$questions[[2L]]$answer$answer_ordinals
  expect_equal(nrow(p2_decisions_map(bad)$model), 0)
  bad <- d
  bad$schedule$wires[[1L]]$presented_order <- list("001", "002")
  expect_identical(p2_decisions_map(bad)$model$pair_uid, "0002")
  unknown <- d
  unknown$rows[[3L]] <- utils::modifyList(d$rows[[1L]],
    list(attempt_id = "unknown", task_id = "unknown", pair_uid = "unknown"))
  got <- p2_decisions_map(unknown)
  expect_identical(got$scientific$status, rep("accepted", 2L))
  expect_identical(got$audit$results$disposition[3L], "unknown_question")
  expect_false(got$cut_complete)

  dup <- p2_decisions_map(d, c(1L, 2L, 1L))
  expect_identical(dup$scientific$status, c("duplicate_attempt", "accepted"))
  expect_identical(dup$model$pair_uid, "0002")
  expect_false(dup$cut_complete)
  partial <- p2_decisions_map(d, 2L)
  expect_identical(partial$scientific$status, c("unresolved", "accepted"))
  expect_true("missing_result" %in% partial$audit$questions$disposition)
  expect_false(partial$cut_complete)
  pending <- d
  pending$questions[[2L]][c("status", "normalized_result_sha256", "answer")] <- NULL
  pending <- p2_decisions_map(pending, 2L)
  expect_true("pending" %in% pending$audit$questions$disposition)
  expect_false(pending$cut_complete)
  empty <- d
  empty$questions <- empty$physical <- empty$rows <- list()
  expect_identical(p2_decisions_map(empty)$scientific$status, c("missing", "missing"))
  expect_equal(nrow(p2_decisions_map(empty)$model), 0)
  expect_false(p2_decisions_map(empty)$cut_complete)
})

test_that("coverage counts Decisions outcomes against the original scientific schedule", {
  d <- p2_decisions_seal_rows(p2_decisions_fixture())
  as_import <- function(x) {
    x$mapping_version <- 1L
    x$provenance <- list(source = list(role = "pair",
      raw_sha256 = pairwise_batch_schedule_commitment(d$schedule$wires)$sha256),
      manifest = list(totals = list(logical_tasks = nrow(d$pairs))))
    x
  }
  partial <- as_import(p2_decisions_map(d, 2L))
  coverage <- pairwise_coverage(d$pairs, partial, condition = "Decisions")
  expect_identical(sum(coverage$comparisons$planned), 2L)
  expect_identical(sum(coverage$comparisons$admitted), 1L)
  expect_identical(coverage$gaps$pair_uid, "0001")
  expect_identical(coverage$gaps$presentation, "reversed")
  expect_identical(coverage$gaps$condition, "Decisions")
  expect_identical(sum(pairwise_coverage(d$pairs, as_import(p2_decisions_map(d)))$comparisons$admitted), 2L)
  expect_identical(sum(pairwise_coverage(d$pairs, as_import(p2_decisions_map(d, integer())))$comparisons$admitted), 0L)
  expect_error(pairwise_coverage(d$pairs[2:1, ], partial), "original schedule")
  truncated <- partial
  truncated$scientific <- truncated$scientific[2L, , drop = FALSE]
  expect_error(pairwise_coverage(d$pairs[2L, , drop = FALSE], truncated), "original schedule")
  partial$model$better_id <- "002"
  expect_error(pairwise_coverage(d$pairs, partial), "consistent scientific and model views")
})

test_that("a Decision requires a supplied Choice, two probabilities and independent confidence", {
  for (field in c("winner_id", "confidence", "p_left", "p_right", "tie", "allow_ties", "p_tie")) {
    d <- p2_decisions_fixture()
    d$rows[[1L]][field] <- list(switch(field, tie = TRUE, allow_ties = TRUE, p_tie = 0.2, NULL))
    got <- p2_decisions_map(p2_decisions_seal_rows(d))
    expect_identical(got$model$pair_uid, "0002", info = field)
    expected <- if (field == "confidence") "invalid_confidence" else "unresolved"
    expect_identical(got$scientific$status[1L], expected, info = field)
  }
  for (state in c("omitted", "null", "unknown")) {
    d <- p2_decisions_fixture()
    d$rows[[1L]][c("winner_id", "p_left", "p_right", "confidence")] <- rep(list(NULL), 4L)
    d$rows[[1L]]$status <- d$questions[[1L]]$status <- "invalid"
    d$rows[[1L]]$error_kind <- "invalid_output"
    d$physical[[1L]]$validation$members[[1L]]$failure <- "invalid_output"
    d$questions[[1L]]$answer$choice_evidence <- list(choice_evidence_version = 1L,
      winner_id = "001", probabilities = list(.51, .49), confidence = NULL, confidence_state = state)
    got <- p2_decisions_map(p2_decisions_seal_rows(d))
    expect_identical(got$model$pair_uid, "0002")
    if (state == "unknown") {
      expect_false(got$cut_complete)
      expect_identical(got$scientific$status[1L], "unresolved")
    } else {
      expect_true(got$cut_complete)
      expect_identical(got$scientific$status[1L], "invalid_confidence")
      evidence <- got$audit$questions$evidence[[1L]]
      expect_identical(evidence$winner_id, "001")
      expect_identical(c(evidence$p_left, evidence$p_right), c(.49, .51))
      expect_identical(c(evidence$p_first, evidence$p_second), c(.51, .49))
      expect_identical(evidence$confidence, NA_real_)
      expect_identical(evidence$confidence_state, state)
    }
  }
})

p2_jev_decisions_fixture <- function() {
  d <- p2_decisions_fixture()
  d$source$requested_model <- "jev-1.14.0"
  d$pairs <- d$pairs[1L, ]
  d$schedule <- pairwiseLLM:::pairwise_decisions_schedule(d$pairs)
  row <- d$rows[[1L]]
  q <- d$questions[[1L]]
  p <- d$physical[[1L]]
  row$provider <- "typesafe"
  row$endpoint <- "systemone"
  row$model <- q$requested_model <- d$source$requested_model
  p$physical_provenance_version <- 3L
  p$complete_response_evidence$protocol <- "typesafe-systemone-production-v1"
  p$complete_response_evidence$acceptance_evidence_version <- 3L
  p$complete_response_evidence$http_status <- 200L
  q$answer$answer_ordinals <- list(0L)
  p$validation$members <- list(q$answer)
  d$rows <- list(row)
  d$physical <- list(p)
  d$questions <- list(q)
  p2_decisions_seal_rows(d)
}

test_that("complete Jev Choices match the physical answer ordinal, regardless of foreign keys", {
  for (ordinal in 0:1) {
    d <- p2_jev_decisions_fixture()
    d$physical[[1L]]$validation$unexpected_members <- 1L
    d$physical[[1L]]$validation$members[[1L]]$answer_ordinals <- list(ordinal)
    d$questions[[1L]]$answer$answer_ordinals <- list(ordinal)
    got <- p2_decisions_map(d, jev = TRUE)
    expect_true(got$cut_complete)
    expect_identical(got$audit$questions$record, d$questions)
    expect_identical(got$audit$physical, d$physical)
    expect_identical(got$model$pair_uid, "0001")
    expect_identical(got$model$better_id, "001")
    expect_identical(got$model$question_key, d$questions[[1L]]$question$key)
    expect_identical(build_bt_data(got$model)$result, 0)

    d$questions[[1L]]$answer$answer_ordinals <- list(1L - ordinal)
    mismatched <- p2_decisions_map(d, jev = TRUE)
    expect_false(mismatched$cut_complete)
    expect_identical(mismatched$audit$questions$disposition, "malformed")
    expect_equal(nrow(mismatched$model), 0L)
  }
})

test_that("Jev retains failed Choice only from a matching single-question response", {
  d <- p2_jev_decisions_fixture()
  d$rows[[1L]][c("winner_id", "p_left", "p_right", "confidence")] <- rep(list(NULL), 4L)
  d$rows[[1L]]$status <- d$questions[[1L]]$status <- "invalid"
  d$rows[[1L]]$error_kind <- "invalid_output"
  d$physical[[1L]]$validation$members[[1L]]$failure <- "invalid_output"
  d$questions[[1L]]$answer$choice_evidence <- list(schema_version = 1L, choice_evidence_version = 1L,
    winner_id = "001", probabilities = list(.8, .2), confidence = NULL, confidence_state = "omitted")
  d <- p2_decisions_seal_rows(d)

  got <- p2_decisions_map(d, jev = TRUE)
  expect_true(got$cut_complete)
  expect_equal(nrow(got$model), 0L)
  expect_identical(got$audit$questions$disposition, "invalid_confidence")
  audit <- got$audit$questions$evidence[[1L]]
  expect_identical(audit$winner_id, "001")
  expect_identical(c(audit$p_first, audit$p_second, audit$p_left, audit$p_right), c(.8, .2, .2, .8))
  expect_identical(audit$confidence_state, "omitted")
  expect_identical(audit$confidence, NA_real_)

  for (state in c("omitted", "null")) {
    wide <- d
    wide$questions[[1L]]$answer$choice_evidence$probabilities <- list(.6, .4001)
    wide$questions[[1L]]$answer$choice_evidence$confidence_state <- state
    got <- p2_decisions_map(wide, jev = TRUE)
    expect_true(got$cut_complete)
    expect_equal(nrow(got$model), 0L)
    expect_identical(got$audit$results$record, wide$rows)
    expect_identical(got$audit$questions$disposition, "invalid_probabilities")
    audit <- got$audit$questions$evidence[[1L]]
    expect_identical(audit$winner_id, "001")
    expect_identical(c(audit$p_first, audit$p_second, audit$p_left, audit$p_right),
                     c(.6, .4001, .4001, .6))
    expect_identical(audit$confidence_state, state)
    expect_identical(audit$confidence, NA_real_)
  }

  wrong_route <- d
  wrong_route$rows[[1L]]$endpoint <- "decisions"
  wrong_protocol <- d
  wrong_protocol$physical[[1L]]$complete_response_evidence$protocol <- "openai-decisions-production-v1"
  wrong_version <- d
  wrong_version$questions[[1L]]$answer$choice_evidence$choice_evidence_version <- 2L
  wrong_question <- d
  wrong_question$questions[[1L]]$answer$key <- "other-question"
  nonzero_evidence <- d
  nonzero_evidence$physical[[1L]]$validation$members[[1L]]$answer_ordinals <- list(1L)
  nonzero_evidence$questions[[1L]]$answer$answer_ordinals <- list(1L)
  for (bad in list(wrong_route, wrong_protocol, wrong_version, wrong_question, nonzero_evidence)) {
    got <- p2_decisions_map(p2_decisions_seal_rows(bad), jev = TRUE)
    expect_false(got$cut_complete)
    expect_equal(nrow(got$model), 0L)
    expect_identical(got$audit$questions$disposition,
      if (identical(bad, wrong_route)) "identity_mismatch" else "malformed")
  }
  d$questions[[1L]]$answer$choice_evidence <- NULL
  got <- p2_decisions_map(d, jev = TRUE)
  expect_true(got$cut_complete)
  expect_equal(nrow(got$model), 0L)
  expect_identical(got$audit$questions$evidence[[1L]]$winner_id, NA_character_)
  expect_identical(got$audit$questions$disposition, "invalid")
})

test_that("invalid Decisions outcomes need matching observation IDs for terminal coverage", {
  d <- p2_decisions_fixture()
  for (i in seq_along(d$rows)) {
    d$rows[[i]][c("winner_id", "p_left", "p_right", "confidence")] <- rep(list(NULL), 4L)
    d$rows[[i]]$status <- d$questions[[i]]$status <- "invalid"
    d$rows[[i]]$error_kind <- "invalid_output"
    answer <- d$questions[[i]]$answer
    answer$answer_ordinals <- list()
    answer$answer_type <- "unavailable"
    d$questions[[i]]$answer <- answer
    d$physical[[1L]]$validation$members[[i]] <- c(answer, list(failure = "invalid_output"))
  }
  d$physical[[1L]]$validation$recognizable <- FALSE
  d <- p2_decisions_seal_rows(d)
  observed <- p2_decisions_map(d)
  expect_true(observed$cut_complete)
  expect_identical(observed$scientific$status, rep("invalid", 2L))
  expect_equal(nrow(observed$model), 0L)

  for (id in list(NULL, "")) {
    bad <- d
    bad$physical[[1L]]$observation_id <- id
    for (i in seq_along(bad$questions)) bad$questions[[i]]$observation_id <- id
    got <- p2_decisions_map(bad)
    expect_false(got$cut_complete)
    expect_identical(got$scientific$status, rep("unresolved", 2L))
    expect_identical(got$audit$results$disposition, rep("malformed", 2L))
    expect_equal(nrow(got$model), 0L)
  }
  d$questions[[1L]]$observation_id <- "other-observation"
  expect_false(p2_decisions_map(d)$cut_complete)
})

test_that("only matching recorded Decisions submission failures cover errored results without observations", {
  d <- p2_decisions_fixture()
  p <- d$physical[[1L]]
  p[c("observation_id", "complete_response_evidence", "validation")] <- rep(list(NULL), 3L)
  p$state <- "confirmed_not_submitted"
  p$invocation_evidence <- "known"
  p$usage_selection <- "revision"
  ids <- c("run_id", "request_uid", "attempt_id", "submission_id")
  usage <- c(list(schema_version = 1L, observation_kind = "invocation", observation_id = NULL,
                  definitive_failure_id = "failure-1"), p$identity[ids])
  p$selected_usage <- usage
  d$physical[[1L]] <- p
  for (i in seq_along(d$rows)) {
    d$questions[[i]][c("observation_id", "answer")] <- NULL
    d$rows[[i]][c("winner_id", "p_left", "p_right", "confidence")] <- rep(list(NULL), 4L)
    d$rows[[i]]$status <- d$questions[[i]]$status <- "errored"
    d$rows[[i]]$error_kind <- "transport_not_submitted"
  }
  d <- p2_decisions_seal_rows(d)
  got <- p2_decisions_map(d)
  expect_true(got$cut_complete)
  expect_identical(got$scientific$status, rep("errored", 2L))
  expect_equal(nrow(got$model), 0L)

  prepared <- utils::modifyList(p, list(state = "prepared", invocation_evidence = "not_started"))
  cases <- list(prepared = utils::modifyList(prepared, list(selected_usage = NULL)),
    prepared_with_stale_proof = prepared,
    unknown = utils::modifyList(p, list(invocation_evidence = "unknown")),
    missing_usage = utils::modifyList(p, list(selected_usage = NULL)),
    missing_failure = utils::modifyList(p, list(selected_usage = list(definitive_failure_id = NULL))),
    wrong_kind = utils::modifyList(p, list(selected_usage = list(observation_kind = "response"))),
    wrong_observation = utils::modifyList(p, list(selected_usage = list(observation_id = "other"))))
  for (field in ids) {
    bad <- p
    bad$selected_usage[[field]] <- "other"
    cases[[field]] <- bad
  }
  for (name in names(cases)) {
    d$physical[[1L]] <- cases[[name]]
    got <- p2_decisions_map(d)
    expect_false(got$cut_complete, info = name)
    expect_identical(got$scientific$status, rep("unresolved", 2L), info = name)
    expect_equal(nrow(got$model), 0L, info = name)
    expect_identical(got$audit$results$disposition, rep("malformed", 2L), info = name)
  }
})

test_that("Decisions companion bytes and normalized evidence hashes are verified", {
  digest <- pairwiseLLM:::pairwise_decisions_result_hash
  # Independent SHA-256 of the canonical envelope, retaining exact numeric tokens and UTF-8.
  line <- enc2utf8('{"p_left": 0.75, "ID": "caf\u00e9, [002]: \\"a\\"", "orders": ["002", "001"], "p_tie": null}')
  expect_identical(digest(line), "293b6dcfd153f48cab7eb26b7a8473ef2da97a2456781ad8849ecb4faae6ecc5")
  expect_false(identical(digest(sub("0.75", "0.76", line, fixed = TRUE)), digest(line)))
  expect_identical(digest('{"a":1,"a":1}'), NA_character_)

  path <- withr::local_tempfile()
  bytes <- charToRaw('{"key":"001"}\n')
  writeBin(bytes, path)
  artifact <- list(sha256 = paste0(openssl::sha256(bytes)), byte_length = length(bytes))
  read <- function(rows) pairwiseLLM:::pairwise_decisions_lines(path, artifact, rows, function() {
    pairwiseLLM:::pairwise_decisions_error("fixture bytes")
  })
  expect_identical(read(1L), '{"key":"001"}')
  expect_error(read(2L), class = "pairwisellm_unverified_decisions_import")
  writeBin(charToRaw('{"key":"002"}\n'), path)
  expect_error(read(1L), class = "pairwisellm_unverified_decisions_import")
  writeBin(bytes[-length(bytes)], path)
  expect_error(read(1L), class = "pairwisellm_unverified_decisions_import")
})

test_that("multiple successful Decisions attempts stay in audit and block selection", {
  d <- p2_decisions_fixture()
  p <- d$physical[[1L]]
  q <- d$questions[[1L]]
  row <- d$rows[[1L]]
  ids <- list(attempt_id = "retry-attempt", request_uid = "retry-request",
              submission_id = "retry-submission", correlation_id = "retry-correlation")
  p$identity <- utils::modifyList(p$identity, ids)
  p$observation_id <- "retry-observation"
  q$parent_commitment_sha256 <- p$commitment_sha256
  p$commitment_sha256 <- strrep("c", 64L)
  p$validation$commitment_sha256 <- p$commitment_sha256
  p$complete_response_evidence <- utils::modifyList(p$complete_response_evidence, ids)
  p$validation$identity <- c(p$identity, list(observation_id = p$observation_id))
  p$validation$correlation_id <- p$identity$correlation_id
  p$validation$members <- p$validation$members[1L]
  q$identity <- p$identity
  q$observation_id <- p$observation_id
  q$answer$answer_ordinals <- p$validation$members[[1L]]$answer_ordinals <- list(0L)
  row[intersect(names(row), names(ids))] <- ids[intersect(names(row), names(ids))]
  d$rows[[3L]] <- row
  d$questions[[3L]] <- q
  d$physical[[2L]] <- p
  d <- p2_decisions_seal_rows(d)
  selection <- p2_decisions_map(d, c(3L, 1L, 2L))
  expect_identical(selection$scientific$status, c("conflict", "accepted"))
  expect_true(selection$cut_complete)
  expect_identical(selection$model$pair_uid, "0002")
  expect_identical(selection$audit$results$disposition,
                   c("unresolved_success", "unresolved_success", "selected"))

  d$rows[[1L]]$status <- d$questions[[1L]]$status <- "invalid"
  d$questions[[1L]]$answer <- NULL
  d <- p2_decisions_seal_rows(d)
  expect_identical(p2_decisions_map(d)$scientific$status, rep("accepted", 2L))
  d$questions[[3L]]$parent_commitment_sha256 <- strrep("d", 64L)
  broken_retry <- p2_decisions_map(d)
  expect_identical(broken_retry$scientific$status, c("conflict", "accepted"))
  expect_false(broken_retry$cut_complete)
})
