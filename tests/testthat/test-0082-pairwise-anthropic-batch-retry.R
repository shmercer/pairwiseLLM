p4_anthropic_retry_case <- function(case, build = "RETRY") {
  folder <- withr::local_tempdir(pattern = "Anthropic retry ")
  role <- "anthropic_comparative_expiration_retry"
  model <- if (case == "selected") "claude-sonnet-5-5" else "claude-haiku-5-5"
  fixture <- p4_anthropic_fixture(folder, model,
    console = Sys.getenv(paste0("PAIRWISELLM_TEST_ANTHROPIC_", build)),
    source = Sys.getenv(paste0("PAIRWISELLM_TEST_ANTHROPIC_", build, "_SOURCE")),
    occurrences = if (case == "selected") 6L else 3L)
  pairs <- fixture$pairs
  spec <- fixture$spec
  if (case == "selected") {
    spec$capture <- "minimal"
    spec$generation <- pairwise_generation(max_output_tokens = 1024L, effort = "medium",
                                           reasoning_mode = "adaptive")
  }
  selected <- case == "selected"
  expiration <- if (selected) c(2L, 3L, 5L) else c(2L, 3L)
  jsonlite::write_json(list(expire_original_positions = expiration - 1L,
    first_result = if (selected) "errored" else "succeeded"),
    file.path(folder, "retry-settings.json"), auto_unbox = TRUE)
  fixture$drive("retry-settings")
  console <- fixture$console
  store <- file.path(folder, "store")
  prepared <- prepare_pairwise_batch(spec, pairs, "001", store, console, backend_pin = role)
  ref <- prepared$reference
  state <- list(ref = ref, pairs = pairs)
  saved <- file.path(folder, "saved.rds")
  answer <- file.path(folder, "answer.rds")
  key <- "synthetic-anthropic-carrier-alpha-key"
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
  value <- function(x) {
    if (inherits(x, "error")) stop(x)
    x
  }
  posts <- function() Filter(function(row) row[1L] == "POST", fixture$events())
  transport <- function() Filter(function(row) row[1L] %in% c("GET", "POST"), fixture$events())
  collect <- function(extra = "") fresh(paste0(
    "collect_pairwise_batch(s$ref, console, credential = 'ordinary', ",
    "pairs = s$pairs, create_proof = s$proof, progress = FALSE", extra, ")"), key)
  publish <- function() value(fresh(paste(
    "cut <- import_pairwise_batch_results(s$pairs, s$ref$run_id, s$ref$store,",
    "s$ref$source_manifest_sha256, console);",
    "verify_pairwise_batch_result_cut(s$ref, cut$provenance$manifest$bundle_id, console)")))
  reopen <- function() value(fresh(paste("import_pairwise_batch_results(s$pairs,",
    "executable = console, reference = s$ref, result_cut = s$cut)")))
  retry <- function(options = "", credential = key) fresh(paste0(
    "retry_pairwise_batch(s$ref, s$cut, executable = console", options, ")"), credential)
  inspect <- function() value(retry(", inspect = TRUE", NA_character_))

  submitted <- value(fresh("submit_pairwise_batch(s$ref, console, s$pairs)", key))
  expect_identical(submitted$data$create_receipt$remote_id, "msgbatch_1")
  state$proof <- value(fresh("recover_pairwise_batch_receipt(s$ref, console)"))
  expect_identical(state$proof, submitted$data$create_proof)
  if (case == "all") {
    value(collect(", max_result_rows = 2L"))
    state$cut <- publish()
    partial <- inspect()
    expect_true("original_source_unverified" %in% partial$reason)
    expect_true("missing_member_evidence" %in% partial$reason)
    expect_false(any(partial$dispatch_ready))
    expect_match(conditionMessage(retry()), "verified expiration")
    expect_length(posts(), 1L)
  }

  value(collect())
  state$cut <- original_cut <- publish()
  before <- fixture$events()
  evidence <- inspect()
  original <- reopen()
  expect_identical(fixture$events(), before)
  expect_setequal(evidence$pair_uid[evidence$dispatch_ready], pairs$pair_uid[expiration])
  expect_identical(evidence$dispatch_ready, evidence$eligible)
  expect_identical(sum(evidence$reason == "other_provider_outcome"), as.integer(selected))
  expect_length(posts(), 1L)
  state$selection <- pairs$pair_uid[expiration[1:2]]
  state$ineligible <- c(state$selection[1L], pairs$pair_uid[1L])
  before <- transport()
  expect_match(conditionMessage(retry(", pair_uids = s$ineligible")), "verified expiration")
  expect_match(conditionMessage(retry(credential = "synthetic-anthropic-replaced-key")),
               "original ANTHROPIC_API_KEY")
  expect_match(conditionMessage(retry(paste0(", create_proof = ",
    "list(create_proof_sha256 = strrep('0', 64))"))), "Anthropic create proof")
  expect_identical(transport(), before)

  args <- if (selected) ", pair_uids = s$selection, create_proof = s$proof" else ""
  if (case == "uncertain") {
    writeLines("lost_ack", fixture$fault)
    pending <- value(retry(args))
    unlink(fixture$fault)
    expect_identical(pending$exit_status, 3L)
    expect_null(pending$data$create_receipt)
    expect_true(pending$data$batch$recovery_required)
    resumed <- value(retry(args))
    expect_identical(resumed$retry_id, pending$retry_id)
    expect_identical(resumed$exit_status, 3L)
    expect_null(resumed$data$create_receipt)
    expect_identical(value(collect())$data$batch$accepted_jobs, 1L)
    expect_length(posts(), 2L)
    expect_identical(reopen(), original)
    expect_false(file.exists(file.path(folder, "forbidden-io")))
    return(invisible(NULL))
  }

  writeLines("after_anthropic_retry_attempts", fixture$fault)
  lost <- retry(args)
  expect_s3_class(lost, "pairwisellm_batch_retry_response_lost")
  unlink(fixture$fault)
  value(collect())
  expect_length(posts(), 1L)
  writeLines("after_ordinary_create_binding", fixture$fault)
  expect_s3_class(retry(args), "pairwisellm_batch_retry_response_lost")
  unlink(fixture$fault)
  accepted <- value(retry(if (selected) ", pair_uids = rev(s$selection)" else args))
  expect_identical(accepted$retry_id, lost$retry_id)
  expect_identical(accepted$data$create_receipt$remote_id, "msgbatch_2")
  expect_identical(accepted$data$create_proof_sha256, state$proof$create_proof_sha256)
  expect_identical(accepted$data$eligible_requests, length(expiration))
  expect_identical(accepted$data$selected_requests, 2L)
  expect_identical(accepted$data$retried_requests, 2L)
  expect_length(posts(), 2L)
  original_wire <- jsonlite::parse_json(fixture$drive("body"))$requests
  retry_wire <- jsonlite::parse_json(fixture$drive("retry-body"))$requests
  expect_identical(lapply(retry_wire, `[[`, "params"),
                   lapply(original_wire[expiration[1:2]], `[[`, "params"))
  expect_false(any(vapply(retry_wire, `[[`, "", "custom_id") %in%
    vapply(original_wire, `[[`, "", "custom_id")))
  fixture$drive("retry-usage")
  completed <- value(collect())
  expect_identical(completed$data$batch$accepted_jobs, 2L)
  expect_identical(completed$data$create_proof_sha256, state$proof$create_proof_sha256)
  state$cut <- publish()
  final <- reopen()
  status <- value(fresh("pairwise_batch_status(s$ref, console)"))
  expect_identical(status$data$batch$accepted_jobs, 2L)
  expect_match(conditionMessage(retry(", inspect = TRUE", NA_character_)), "only original attempts")
  state$cut <- original_cut
  expect_identical(reopen(), original)
  expect_true(any(inspect()$reason == "retry_slot_used"))
  expect_identical(value(retry(args))$data$successful_requests, 2L)
  expect_match(conditionMessage(retry(", pair_uids = s$selection[1L]")), "retry slot")
  expect_length(posts(), 2L)
  expect_false(file.exists(file.path(folder, "forbidden-io")))

  retained <- original$scientific$status == "accepted"
  expect_identical(final$scientific[retained, ], original$scientific[retained, ])
  expect_identical(final$scientific[names(pairs)], tibble::as_tibble(pairs))
  expect_identical(final$scientific$winner_id[expiration[1:2]], c("002", "001"))
  expect_identical(final$scientific$winner_pos[expiration[1:2]], c(1L, 1L))
  expect_identical(final$provenance$scientific_complete, !selected)
  expect_equal(nrow(build_bt_data(final$model)), sum(retained) + 2L)
  if (!selected) {
    expect_identical(build_bt_data(final$model), tibble::tibble(
      object1 = c("001", "002", "001"), object2 = c("002", "001", "002"),
      result = c(1, 1, 1)))
  } else {
    expect_identical(final$scientific$status[c(1L, 5L)], rep("errored", 2L))
  }
  ids <- function(rows) vapply(rows, `[[`, "", "request_uid")
  linked <- Filter(function(row) row$attempt_number == 2L, final$crosswalk)
  parents <- original$crosswalk[match(ids(linked), ids(original$crosswalk))]
  fields <- c("pair_uid", "pair_id", "task_id", "request_uid", "original_order", "presented_order")
  expect_identical(lapply(linked, `[`, fields), lapply(parents, `[`, fields))
  expect_setequal(vapply(linked, `[[`, "", "pair_uid"), state$selection)
  usage <- pairwise_request_usage(final)
  expect_equal(nrow(usage), nrow(pairs) + 2L)
  expect_false(anyDuplicated(usage$observation_id) > 0L)
  expect_identical(sum(is.na(usage$input_tokens)), length(expiration) + as.integer(selected))
  expect_identical(sum(usage$cache_read_tokens %in% 0), 2L)
  expect_true(all(is.na(usage$cache_read_tokens[is.na(usage$input_tokens)])))
  expect_true(all(is.na(usage$reported_cost)))
}

test_that("ordinary Anthropic retry can recover all expirations and reopen fit-ready science", {
  p4_anthropic_retry_case("all")
})

test_that("ordinary Anthropic retry accepts a canonical occurrence subset only once", {
  p4_anthropic_retry_case("selected")
})

test_that("ordinary Anthropic retry preserves uncertain acceptance across R sessions", {
  p4_anthropic_retry_case("uncertain")
})

test_that("the wave retry console preserves the ordinary single-job proof and retry workflow", {
  p4_anthropic_retry_case("all", "WAVE_RETRY")
})
