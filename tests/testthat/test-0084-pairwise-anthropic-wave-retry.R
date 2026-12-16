p4_anthropic_wave_retry_case <- function(uncertain = FALSE) {
  folder <- withr::local_tempdir(pattern = "Anthropic wave retry ")
  fixture <- p4_anthropic_fixture(folder, "claude-sonnet-5-5",
    console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_WAVE_RETRY"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_WAVE_RETRY_SOURCE"),
    occurrences = 9L)
  console <- fixture$console
  pairs <- fixture$pairs
  store <- file.path(folder, "store")
  settings <- list(original_wave_requests = 3L, first_result = "errored",
                   expire_positions_by_job = list("1" = c(1L, 2L), "2" = list(1L), "3" = list(1L)))
  jsonlite::write_json(settings, file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
  fixture$drive("wave-settings")
  prepared <- prepare_pairwise_batch(fixture$spec, pairs, "001", store, console,
    backend_pin = "anthropic_comparative_expiration_retry")
  expect_identical(prepared$reference$backend, pairwiseLLM:::read_backend_pin()$anthropic_comparative_wave_retry)
  expect_length(prepared$reference$original_shards, 3L)

  state <- list(ref = prepared$reference, pairs = pairs, selection = pairs$pair_uid[c(3L, 5L, 8L)])
  saved <- file.path(folder, "saved.rds")
  answer <- file.path(folder, "answer.rds")
  key <- "synthetic-anthropic-carrier-alpha-key"
  wrong_key <- "synthetic-anthropic-replaced-key"
  fresh <- function(code, credential = NA_character_) {
    saveRDS(state, saved)
    result <- processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "-e", paste("library(pairwiseLLM); a <- commandArgs(TRUE);",
        "s <- readRDS(a[1L]); console <- a[2L]; result <- tryCatch({", code,
        "}, error = identity); saveRDS(result, a[3L])"), saved, console, answer),
      env = c(fixture$env, if (!is.na(credential)) c(ANTHROPIC_API_KEY = credential)),
      timeout = 90000L, error_on_status = FALSE)
    if (result$status != 0L) stop(result$stderr)
    readRDS(answer)
  }
  value <- function(result) {
    if (inherits(result, "error")) stop(result)
    result
  }
  posts <- function() Filter(function(row) row[1L] == "POST", fixture$events())
  transport <- function() Filter(function(row) row[1L] %in% c("GET", "POST"), fixture$events())
  publish <- function() value(fresh(paste(
    "cut <- import_pairwise_batch_results(s$pairs, reference = s$ref, executable = console);",
    "verify_pairwise_batch_result_cut(s$ref, cut$provenance$manifest$bundle_id, console)")))
  reopen <- function() value(fresh(paste(
    "import_pairwise_batch_results(s$pairs, reference = s$ref, result_cut = s$cut, executable = console)")))
  collect <- function(advance = FALSE, credential = key) fresh(paste0(
    "collect_pairwise_batch(s$ref, console, pairs = s$pairs, progress = FALSE, wait_seconds = 5, ",
    "advance_waves = ", advance, ")"), credential)
  retry <- function(options = ", pair_uids = s$selection", credential = key) fresh(paste0(
    "retry_pairwise_batch(s$ref, s$cut, executable = console", options, ")"), credential)

  value(fresh("submit_pairwise_batch(s$ref, console, s$pairs)", key))
  if (!uncertain) {
    state$cut <- publish()
    before <- transport()
    expect_s3_class(retry(), "pairwisellm_backend_command_error")
    expect_identical(transport(), before)
    expect_length(posts(), 1L)
  }
  value(collect(advance = TRUE))
  state$cut <- original_cut <- publish()
  before <- transport()
  original <- reopen()
  eligibility <- value(retry(", inspect = TRUE", NA_character_))
  states <- stats::setNames(eligibility$reason, eligibility$pair_uid)
  expect_identical(unname(states[pairs$pair_uid]), c("other_provider_outcome", "verified_expiration",
    "verified_expiration", "successful", "verified_expiration", "successful",
    "successful", "verified_expiration", "successful"))
  selected <- match(state$selection, eligibility$pair_uid)
  expect_length(unique(eligibility$shard_id[selected]), 3L)
  expect_length(unique(eligibility$submission_id[selected]), 3L)
  expect_identical(eligibility$dispatch_ready, eligibility$eligible)
  expect_length(posts(), 3L)

  if (!uncertain) {
    expect_match(conditionMessage(retry("")), "Select fewer request UIDs")
    expect_match(conditionMessage(retry(", pair_uids = s$pairs$pair_uid[c(2L, 4L)]")), "verified expiration")
    expect_match(conditionMessage(retry(", pair_uids = s$pairs$pair_uid[1L]")), "verified expiration")
    expect_match(conditionMessage(retry(credential = wrong_key)), "original ANTHROPIC_API_KEY")
    proofs <- value(fresh("recover_pairwise_batch_receipt(s$ref, console)"))$create_proofs
    expect_length(proofs, 3L)
    receipt <- list.files(store, paste0("^", proofs[[2L]]$acceptance$submission_id, "[.]json$"),
                          recursive = TRUE, full.names = TRUE)
    receipt <- receipt[basename(dirname(receipt)) == "operations"]
    expect_length(receipt, 1L)
    detached <- paste0(receipt, ".detached")
    stopifnot(file.rename(receipt, detached))
    denied <- tryCatch(retry(), finally = stopifnot(file.rename(detached, receipt)))
    expect_s3_class(denied, "error")
    expect_identical(transport(), before)
  }

  writeLines(if (uncertain) "lost_ack" else "after_ordinary_create_binding", fixture$fault)
  interrupted <- retry()
  unlink(fixture$fault)
  expect_length(posts(), 4L)
  before <- transport()
  replay <- value(retry(", pair_uids = rev(s$selection)"))
  expect_identical(replay$retry_id, interrupted$retry_id)
  expect_identical(transport(), before)
  if (uncertain) {
    expect_identical(interrupted$exit_status, 3L)
    expect_identical(replay$exit_status, 3L)
    expect_null(replay$data$create_receipt)
    expect_true(replay$data$batch$recovery_required)
    expect_s3_class(retry(", pair_uids = s$selection[1L]"), "pairwisellm_backend_command_error")
    expect_identical(value(collect())$data$batch$accepted_jobs, 3L)
    expect_identical(reopen(), original)
  } else {
    expect_s3_class(interrupted, "pairwisellm_batch_retry_response_lost")
    expect_identical(replay$data$create_receipt$remote_id, "msgbatch_4")
    expect_identical(replay$data$eligible_requests, 4L)
    expect_identical(replay$data$retried_requests, 3L)
    expect_match(conditionMessage(collect(credential = wrong_key)), "original ANTHROPIC_API_KEY")
    body <- function(job) jsonlite::parse_json(fixture$drive(paste0("body-", job)))$requests
    original_wire <- unlist(lapply(seq_len(3L), body), recursive = FALSE)
    child_wire <- body(4L)
    wire_ids <- function(rows) vapply(rows, `[[`, "", "custom_id")
    parents <- match(eligibility$member_key[selected], wire_ids(original_wire))
    expect_identical(lapply(child_wire, `[[`, "params"), lapply(original_wire[parents], `[[`, "params"))
    expect_false(any(wire_ids(child_wire) %in% wire_ids(original_wire)))

    expect_identical(value(collect())$data$batch$accepted_jobs, 4L)
    expect_identical(value(fresh("pairwise_batch_status(s$ref, console)"))$data$batch$accepted_jobs, 4L)
    expect_identical(value(retry())$data$successful_requests, 3L)
    state$cut <- publish()
    cumulative <- reopen()
    expect_match(conditionMessage(retry(", inspect = TRUE", NA_character_)), "only original attempts")
    state$cut <- original_cut
    expect_identical(reopen(), original)
    expect_true(any(value(retry(", inspect = TRUE", NA_character_))$reason == "retry_slot_used"))

    fields <- c("pair_uid", "pair_id", "trait_id", "task_id", "request_uid", "original_order", "presented_order")
    children <- Filter(function(link) link$attempt_number == 2L, cumulative$crosswalk)
    uid <- function(rows) vapply(rows, `[[`, "", "pair_uid")
    expect_setequal(uid(children), state$selection)
    parent_rows <- original$crosswalk[match(uid(children), uid(original$crosswalk))]
    expect_identical(lapply(children, `[`, fields), lapply(parent_rows, `[`, fields))
    expect_identical(cumulative$scientific[names(pairs)], tibble::as_tibble(pairs))
    won <- match(state$selection, cumulative$scientific$pair_uid)
    expected_winners <- vapply(children[match(state$selection, uid(children))],
                               function(link) link$presented_order[[1L]], "")
    expect_identical(cumulative$scientific$winner_id[won], expected_winners)
    expect_identical(cumulative$scientific$winner_pos[won], rep(1L, 3L))
    retained <- original$scientific$status == "accepted"
    expect_identical(cumulative$scientific[retained, ], original$scientific[retained, ])
    expect_equal(nrow(build_bt_data(cumulative$model)), 7L)
    expect_false(cumulative$provenance$scientific_complete)

    old_usage <- pairwise_request_usage(original)
    usage <- pairwise_request_usage(cumulative)
    expect_equal(nrow(old_usage), 9L)
    expect_equal(nrow(usage), 12L)
    expect_setequal(usage$attempt_id, vapply(cumulative$crosswalk, `[[`, "", "attempt_id"))
    expect_false(anyDuplicated(usage$observation_id) > 0L)
    expect_false(anyDuplicated(usage$attempt_id) > 0L)
    expect_identical(unique(old_usage$bundle_id), original_cut$bundle_id)
    expect_identical(unique(usage$bundle_id), cumulative$provenance$manifest$bundle_id)
    expect_false(identical(unique(usage$bundle_id), unique(old_usage$bundle_id)))
    physical_fields <- setdiff(names(old_usage), "bundle_id")
    expect_identical(usage[match(old_usage$attempt_id, usage$attempt_id), physical_fields],
                     old_usage[physical_fields])
    expect_equal(sum(usage$input_tokens, na.rm = TRUE), 49)
    expect_equal(sum(is.na(usage$input_tokens)), 5)
    expect_true(all(is.na(usage$reported_cost)))
  }
  expect_length(posts(), 4L)
  expect_false(file.exists(file.path(folder, "forbidden-io")))
}

test_that("Anthropic retries a bounded occurrence subset from settled original jobs", {
  p4_anthropic_wave_retry_case()
})

test_that("Anthropic wave retry does not resend an uncertain follow-up across R sessions", {
  p4_anthropic_wave_retry_case(uncertain = TRUE)
})
