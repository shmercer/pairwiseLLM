p4_anthropic_partitioned_retry_case <- function(lost_ack = FALSE, timed = FALSE) {
  folder <- withr::local_tempdir(pattern = "Anthropic partitioned retry ")
  portable_console <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_PORTABLE_RETRY")
  portable <- !timed && nzchar(portable_console)
  pin <- if (timed) "anthropic_comparative_retry_wait" else if (portable) {
    "anthropic_comparative_portable_retry"
  } else "anthropic_comparative_partitioned_retry"
  env <- if (timed) "PAIRWISELLM_TEST_ANTHROPIC_RETRY_WAIT" else if (portable) {
    "PAIRWISELLM_TEST_ANTHROPIC_PORTABLE_RETRY"
  } else "PAIRWISELLM_TEST_ANTHROPIC_PARTITIONED_RETRY"
  fixture <- p4_anthropic_fixture(folder, "claude-sonnet-5-5",
    console = Sys.getenv(env), source = Sys.getenv(paste0(env, "_SOURCE")),
    occurrences = 9L)
  if (portable || timed) file.create(file.path(folder, "portable-retry"))
  settings <- list(original_wave_requests = 3L,
    expire_positions_by_job = list("1" = c(1L, 2L), "2" = c(0L, 2L), "3" = c(0L, 1L, 2L)))
  set_status <- function(status_by_job) {
    if (is.null(status_by_job)) status_by_job <- list("6" = "ended")
    settings$status_by_job <- status_by_job
    jsonlite::write_json(settings, file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
    fixture$drive("wave-settings")
  }
  set_status(NULL)

  saved <- file.path(folder, "saved.rds")
  answer <- file.path(folder, "answer.rds")
  state <- list(spec = fixture$spec, pairs = fixture$pairs, store = file.path(folder, "store"), pin = pin)
  fresh <- function(code, credential = NULL, allow_error = FALSE) {
    saveRDS(state, saved)
    processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "-e", paste("library(pairwiseLLM); a <- commandArgs(TRUE);",
        "s <- readRDS(a[1L]); console <- a[2L]; result <- tryCatch({", code,
        "}, error = identity); stopifnot(!length(list.files(tempdir(), '^pairwise-retry-')));",
        "saveRDS(result, a[3L])"), saved, fixture$console, answer),
      env = c(fixture$env, credential), timeout = 90000L)
    result <- readRDS(answer)
    if (inherits(result, "error") && !allow_error) stop(result)
    result
  }
  key <- c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key")
  posts <- function() Filter(function(row) row[1L] == "POST", fixture$events())
  collect <- function(advance = FALSE) fresh(paste0(
    "collect_pairwise_batch(s$ref, console, pairs = s$pairs, progress = FALSE, ",
    "wait_seconds = ", if (advance) 20L else 5L, ", advance_waves = ", advance, ")"), key)
  retry <- function(selection = "s$selection", credential = key, allow_error = FALSE,
                    wait = FALSE) fresh(paste0(
    "retry_pairwise_batch(s$ref, s$original, pair_uids = ", selection, ", executable = console",
    if (wait) ", wait_seconds = 5", ")"), credential, allow_error)
  publish <- function() fresh(paste(
    "cut <- import_pairwise_batch_results(s$pairs, s$ref$run_id, s$ref$store,",
    "  s$ref$source_manifest_sha256, executable = console,",
    "  backend_pin = s$pin);",
    "verify_pairwise_batch_result_cut(s$ref, cut$provenance$manifest$bundle_id, console)"))
  reopen <- function(cut) fresh(paste0(
    "import_pairwise_batch_results(s$pairs, reference = s$ref, result_cut = s$", cut,
    ", executable = console)"))

  state$ref <- fresh(paste(
    "prepare_pairwise_batch(s$spec, s$pairs, '001', s$store, console,",
    "  backend_pin = s$pin)$reference"))
  expect_identical(state$ref$backend, pairwiseLLM:::read_backend_pin()[[pin]])
  expect_length(state$ref$original_shards, 3L)
  fresh("submit_pairwise_batch(s$ref, console, s$pairs)", key)
  expect_identical(collect(advance = TRUE)$data$batch$accepted_jobs, 3L)
  expect_length(posts(), 3L)
  state$original <- publish()
  original <- reopen("original")
  eligible <- fresh("retry_pairwise_batch(s$ref, s$original, inspect = TRUE, executable = console)")
  state$selection <- eligible$pair_uid[eligible$dispatch_ready]
  expect_length(state$selection, 7L)
  denied <- retry(credential = c(ANTHROPIC_API_KEY = "synthetic-anthropic-replaced-key"), allow_error = TRUE)
  expect_match(conditionMessage(denied), "original ANTHROPIC_API_KEY")
  expect_length(posts(), 3L)

  timed_first <- retry(wait = TRUE, allow_error = TRUE)
  expect_match(conditionMessage(timed_first), if (timed) "requires the registered multi-job selection"
               else "retry wait pin")
  expect_length(posts(), 3L)
  if (timed) {
    writeLines("after_ordinary_create_binding", fixture$fault)
    interrupted <- retry(allow_error = TRUE)
    unlink(fixture$fault)
    expect_s3_class(interrupted, "pairwisellm_batch_retry_response_lost")
    expect_length(posts(), 4L)
    denied <- retry("s$selection[-1L]", wait = TRUE, allow_error = TRUE)
    expect_match(conditionMessage(denied), "slot already belongs to a different retry command")
    omit <- file.path(folder, "omit-retry-selector")
    file.create(omit)
    denied <- retry("NULL", wait = TRUE, allow_error = TRUE)
    unlink(omit)
    expect_match(conditionMessage(denied), "slot already belongs to a different retry command")
    transport <- function() Filter(function(row) row[1L] %in% c("POST", "GET"), fixture$events())
    events <- transport()
    denied <- retry(credential = c(ANTHROPIC_API_KEY = "synthetic-anthropic-replaced-key"),
                    wait = TRUE, allow_error = TRUE)
    expect_match(conditionMessage(denied), "original ANTHROPIC_API_KEY")
    expect_identical(transport(), events)
    set_status(list("4" = "in_progress"))
    first <- retry(wait = TRUE)
    expect_identical(first$retry_id, interrupted$retry_id)
    expect_match(first$next_action, "wait_seconds")
  } else {
    first <- retry()
    expect_match(first$next_action, "same original cut and selection")
  }
  expect_identical(first$exit_status, 3L)
  expect_length(first$data$retry_shard_ids, 3L)
  expect_identical(first$data$retried_requests, 3L)
  expect_identical(first$data$create_receipt$remote_id, "msgbatch_4")
  expect_length(posts(), 4L)
  pending <- retry("rev(s$selection)", wait = timed)
  expect_identical(pending$retry_id, first$retry_id)
  expect_identical(pending$data$create_receipt, first$data$create_receipt)
  expect_length(posts(), 4L)
  if (timed) set_status(list("5" = "in_progress", "6" = "in_progress"))
  collect()
  state$partial <- publish()
  partial <- reopen("partial")
  partial_usage <- pairwise_request_usage(partial)
  observed_attempts <- !is.na(partial_usage$observation_id)
  expect_equal(sum(observed_attempts), 12L)
  expect_equal(sum(!observed_attempts), 4L)
  expect_true(all(is.na(partial_usage$input_tokens[!observed_attempts])))
  expect_length(posts(), 4L)

  if (lost_ack || !timed) {
    writeLines(if (lost_ack) "lost_ack" else "after_ordinary_create_binding", fixture$fault)
    later <- retry(allow_error = TRUE)
    unlink(fixture$fault)
  } else {
    later <- retry(wait = TRUE)
    expect_identical(later$exit_status, 3L)
    expect_identical(later$data$retried_requests, 6L)
  }
  expect_length(posts(), 5L)
  changed <- retry("s$selection[-1L]", allow_error = TRUE)
  expect_match(conditionMessage(changed), "slot already belongs to a different retry command")
  expect_length(posts(), 5L)
  if (lost_ack) {
    expect_identical(later$exit_status, 3L)
    expect_identical(later$data$retried_requests, 3L)
    expect_null(later$data$create_receipt)
    expect_gt(later$unresolved_operations, 0L)
    expect_match(later$next_action, "unresolved operations")
    expect_identical(collect()$data$batch$accepted_jobs, 4L)
    held <- retry(wait = timed)
    expect_identical(held$data$retry_shard_ids, first$data$retry_shard_ids)
    expect_identical(held$exit_status, 3L)
    expect_gt(held$unresolved_operations, 0L)
    status <- fresh("pairwise_batch_status(s$ref, console)")
    expect_identical(status$data$batch$jobs, 6L)
    expect_identical(status$data$batch$accepted_jobs, 4L)
    expect_identical(reopen("original"), original)
    expect_identical(reopen("partial"), partial)
    expect_length(posts(), 5L)
    return(invisible(NULL))
  }

  if (timed) {
    set_status(list("6" = "in_progress"))
    expect_identical(collect()$data$batch$accepted_jobs, 5L)
    expect_length(posts(), 5L)
    pending <- retry(wait = TRUE)
    expect_identical(pending$data$retried_requests, 7L)
    expect_identical(pending$data$successful_requests, 6L)
    expect_identical(pending$status, "partial")
    expect_identical(pending$exit_status, 3L)
    expect_length(posts(), 6L)
    set_status(NULL)
  } else {
    expect_s3_class(later, "pairwisellm_batch_retry_response_lost")
    expect_identical(later$retry_id, first$retry_id)
    expect_identical(collect()$data$batch$accepted_jobs, 5L)
    expect_length(posts(), 5L)
  }
  final <- retry(wait = timed)
  expect_identical(final$retry_id, first$retry_id)
  expect_identical(final$data$retry_shard_ids, first$data$retry_shard_ids)
  expect_identical(final$exit_status, 0L)
  expect_identical(final$data$create_receipt$remote_id, "msgbatch_6")
  expect_identical(final$data$retried_requests, 7L)
  expect_length(posts(), 6L)
  collect()
  expect_identical(retry(wait = timed)$data$successful_requests, 7L)
  state$cumulative <- publish()
  cumulative <- reopen("cumulative")
  expect_identical(reopen("original"), original)
  expect_identical(reopen("partial"), partial)
  expect_length(posts(), 6L)
  expect_true(cumulative$provenance$scientific_complete)
  expect_equal(nrow(build_bt_data(cumulative$model)), 9L)
  for (cut in list(original, partial, cumulative)) {
    coverage <- pairwise_batch_coverage(state$pairs, cut)
    expect_equal(sum(coverage$comparisons$planned), 9L)
    expect_equal(sum(coverage$comparisons$admitted), nrow(cut$model))
    expect_equal(nrow(coverage$gaps), 9L - nrow(cut$model))
  }
  expect_equal(nrow(original$model), 2L)
  expect_equal(nrow(partial$model), 5L)

  uid <- function(rows) vapply(rows, `[[`, "", "pair_uid")
  children <- Filter(function(link) link$attempt_number == 2L, cumulative$crosswalk)
  expect_setequal(uid(children), state$selection)
  parents <- original$crosswalk[match(uid(children), uid(original$crosswalk))]
  fields <- c("pair_uid", "pair_id", "trait_id", "task_id", "request_uid", "original_order", "presented_order")
  expect_identical(lapply(children, `[`, fields), lapply(parents, `[`, fields))
  expect_identical(sort(as.integer(table(vapply(children, `[[`, "", "shard_id")))), c(1L, 3L, 3L))
  observed <- cumulative$scientific
  expect_identical(observed[names(state$pairs)], tibble::as_tibble(state$pairs))
  retained <- original$scientific$status == "accepted"
  expect_identical(observed[retained, ], original$scientific[retained, ])
  expect_identical(observed$winner_id, vapply(state$pairs$presented_order, `[[`, "", 1L))
  expect_identical(observed$winner_pos, rep(1L, 9L))

  body <- function(job) jsonlite::parse_json(fixture$drive(paste0("body-", job)))$requests
  original_wire <- unlist(lapply(1:3, body), recursive = FALSE)
  retry_wire <- unlist(lapply(4:6, body), recursive = FALSE)
  wire_ids <- function(rows) vapply(rows, `[[`, "", "custom_id")
  original_selected <- match(eligible$member_key[eligible$dispatch_ready], wire_ids(original_wire))
  expect_identical(lapply(retry_wire, `[[`, "params"), lapply(original_wire[original_selected], `[[`, "params"))
  expect_length(unique(wire_ids(c(original_wire, retry_wire))), 16L)

  old_usage <- pairwise_request_usage(original)
  usage <- pairwise_request_usage(cumulative)
  expect_equal(nrow(old_usage), 9L)
  expect_equal(nrow(usage), 16L)
  expect_length(unique(usage$observation_id), 16L)
  expect_setequal(usage$attempt_id, vapply(cumulative$crosswalk, `[[`, "", "attempt_id"))
  physical_fields <- setdiff(names(old_usage), "bundle_id")
  expect_identical(usage[match(old_usage$attempt_id, usage$attempt_id), physical_fields],
                   old_usage[physical_fields])
  expect_equal(sum(usage$input_tokens, na.rm = TRUE), 63)
  expect_equal(sum(is.na(usage$input_tokens)), 7)
  expect_true(all(is.na(usage$reported_cost)))
  expect_length(posts(), 6L)
}

test_that("Anthropic collects and reopens a partitioned retry with one saved selection", {
  p4_anthropic_partitioned_retry_case()
})

test_that("Anthropic holds the next retry partition after a later lost acknowledgment", {
  p4_anthropic_partitioned_retry_case(lost_ack = TRUE)
})

test_that("Anthropic timed retry reopens a registered selection and waits through terminal collection", {
  p4_anthropic_partitioned_retry_case(timed = TRUE)
})

test_that("Anthropic timed retry holds an uncertain create without another send", {
  p4_anthropic_partitioned_retry_case(lost_ack = TRUE, timed = TRUE)
})

test_that("the installed Anthropic study saves a selection before restarting a retry", {
  for (expire in c(FALSE, TRUE)) {
    folder <- withr::local_tempdir(pattern = "installed Anthropic example ")
    fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5",
      console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_PARTITIONED_RETRY"),
      source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_PARTITIONED_RETRY_SOURCE"))
    if (expire) {
      settings <- list(original_wave_requests = 2L,
        expire_positions_by_job = list("1" = c(0L, 1L), "2" = list(0L)))
      jsonlite::write_json(settings, file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
      fixture$drive("wave-settings")
    }
    original_jobs <- if (expire) 2L else 1L
    answer <- file.path(folder, "answer.rds")
    key <- c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key")
    posts <- function() length(Filter(function(event) event[1L] == "POST", fixture$events()))

    fresh <- function(code, credential = NULL) {
      processx::run(file.path(R.home("bin"), "Rscript"),
        c("--vanilla", "-e", paste(
          "args <- commandArgs(TRUE);",
          "source(system.file('examples', 'anthropic-comparative', 'study.R', package = 'pairwiseLLM'));",
          "study_dir <- args[[1L]]; saveRDS(tryCatch({", code, "}, error = identity), args[[2L]])"),
          file.path(folder, "study"), answer),
        env = c(fixture$env, PAIRWISELLM_BACKEND = fixture$console, credential),
        timeout = 90000L)
      readRDS(answer)
    }

    expect_null(fresh("NULL"))
    expect_identical(posts(), 0L)
    prepared <- fresh("prepare_study(); study_status()")
    if (inherits(prepared, "error")) stop(prepared)
    expect_identical(prepared$batch$jobs, original_jobs)
    expect_length(prepared$original_jobs, if (expire) 2L else 0L)
    expect_identical(posts(), 0L)
    expect_s3_class(fresh("snapshot_study('original')"), "error")
    expect_false(inherits(fresh("submit_study()", key), "error"))
    if (expire) {
      advanced <- fresh("advance_study()", key)
      if (inherits(advanced, "error")) stop(advanced)
    }
    original_cut <- fresh("snapshot_study('original', collect_study())", key)
    if (inherits(original_cut, "error")) stop(original_cut)
    expect_identical(posts(), original_jobs)
    original <- fresh("report_study('original')")
    expect_true(is.list(original) && !inherits(original, "error"))
    expect_equal(nrow(original$usage), 3L)

    inspected <- fresh(paste(
      "rows <- inspect_retries(); ready <- rows$pair_uid[rows$eligible & rows$dispatch_ready];",
      "list(rows = rows, selection =",
      if (expire) "save_retry_selection(ready[c(1L, 3L)]))" else "save_retry_selection(ready))"))
    if (inherits(inspected, "error")) stop(inspected)
    expect_setequal(inspected$rows$pair_uid, c("001", "002", "003"))
    expect_identical(sum(inspected$rows$dispatch_ready), if (expire) 3L else 0L)
    saved <- inspected$selection
    expect_length(saved$pair_uids, if (expire) 2L else 0L)
    expect_identical(saved$original_cut, original$cut)
    expect_s3_class(fresh("save_retry_selection(character())"), "error")
    expect_identical(posts(), original_jobs)
    if (!expire) {
      expect_null(fresh("retry_study()"))
      expect_identical(posts(), original_jobs)
      next
    }

    lock <- file.path(folder, "study", "retry.lock")
    dir.create(lock)
    expect_match(conditionMessage(fresh("retry_study()", key)), "reserve this study")
    unlink(lock, recursive = TRUE)
    expect_identical(posts(), 2L)
    writeLines("after_ordinary_create_binding", fixture$fault)
    interrupted <- fresh("retry_study()", key)
    unlink(fixture$fault)
    expect_s3_class(interrupted, "pairwisellm_batch_retry_response_lost")
    expect_identical(posts(), 3L)
    accepted <- fresh(paste(
      "inspect_retries <- function() stop('unexpected eligibility reselection');",
      "retry_study()"), key)
    expect_identical(accepted$exit_status, 0L)
    expect_identical(posts(), 3L)
    partial <- fresh("snapshot_study('partial'); report_study('partial')")
    if (inherits(partial, "error")) stop(partial)
    expect_false(identical(partial$cut, original$cut))
    final_cut <- fresh("snapshot_study('final', collect_study())", key)
    if (inherits(final_cut, "error")) stop(final_cut)
    final <- fresh("report_study('final')")
    expect_equal(nrow(final$usage), 5L)
    expect_setequal(final$scientific$pair_uid[final$scientific$status == "accepted"], saved$pair_uids)
    expect_s3_class(fresh("snapshot_study('final')"), "error")
    expect_s3_class(fresh("snapshot_study('partial')"), "error")
    expect_s3_class(fresh("snapshot_study('original')"), "error")
    expect_identical(fresh("report_study('final')"), final)
    expect_identical(fresh("report_study('original')"), original)
    expect_identical(fresh("report_study('partial')"), partial)
    expect_identical(posts(), 3L)
  }
})
