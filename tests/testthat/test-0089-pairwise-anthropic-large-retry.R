test_that("large Anthropic export errors identify the supported named cut scopes", {
  folder <- withr::local_tempdir(pattern = "Anthropic export scope ")
  fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5",
    console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT_SOURCE"))
  jsonlite::write_json(list(original_wave_requests = 2L),
    file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
  fixture$drive("wave-settings")
  scopes <- c(anthropic_comparative_large_input_waves = "original",
              anthropic_comparative_large_input_retry = "original or cumulative")
  destination <- file.path(folder, "export")
  for (role in names(scopes)) {
    ref <- prepare_pairwise_batch(fixture$spec, fixture$pairs, "001", file.path(folder, role),
                                  fixture$console, backend_pin = role)$reference
    expect_error(
      import_pairwise_batch_results(fixture$pairs, reference = ref, research_dir = destination,
                                    executable = fixture$console),
      paste("supply a verified named JudgmentLLM #276", scopes[[role]], "cut for research export"),
      class = "pairwisellm_invalid_spec"
    )
  }
  expect_false(dir.exists(destination))
  expect_length(fixture$events(), 0L)
})

p4_anthropic_large_retry_case <- function(lost_ack = FALSE) {
  folder <- withr::local_tempdir(pattern = "Anthropic large retry ")
  model <- if (lost_ack) "claude-sonnet-5-5" else "claude-haiku-5-5"
  study <- p4_study_spec(folder, model)
  text <- strrep('Synthetic café "quoted". ', 50000L)
  unlink(study$spec$input)
  write_pairwise_responses(data.frame(item_id = c("001", "002"), text = c(text, paste0(text, "End."))),
                           study$spec$input)
  fixture <- p4_anthropic_fixture(folder, model, study = study, occurrences = 4L,
    console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT_SOURCE"))
  file.create(file.path(folder, "portable-retry"))
  set_status <- function(values = list("3" = "ended")) {
    jsonlite::write_json(list(original_wave_requests = 2L,
      expire_positions_by_job = list("1" = list(1L), "2" = list(0L)), status_by_job = values),
      file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
    fixture$drive("wave-settings")
  }
  set_status(list("2" = "in_progress"))

  saved <- file.path(folder, "saved.rds")
  answer <- file.path(folder, "answer.rds")
  state <- list(spec = fixture$spec, pairs = fixture$pairs, store = file.path(folder, "store"))
  fresh <- function(code, key = NULL, allow_error = FALSE) {
    saveRDS(state, saved)
    processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", paste(
      "library(pairwiseLLM); a <- commandArgs(TRUE); s <- readRDS(a[1L]);",
      "options(pairwisellm.backend = a[2L]); x <- tryCatch({", code, "}, error = identity);",
      "stopifnot(!length(list.files(tempdir(), '^pairwise-retry-'))); saveRDS(x, a[3L])"),
      saved, fixture$console, answer), env = c(fixture$env, if (!is.null(key)) c(ANTHROPIC_API_KEY = key)),
      timeout = 90000L)
    value <- readRDS(answer)
    if (inherits(value, "error") && !allow_error) stop(value)
    value
  }
  key <- "synthetic-anthropic-carrier-alpha-key"
  posts <- function() Filter(function(row) row[1L] == "POST", fixture$events())
  collect <- function(advance = FALSE) fresh(sprintf(
    "collect_pairwise_batch(s$ref, pairs = s$pairs, wait_seconds = %d, advance_waves = %s, progress = FALSE)",
    if (advance) 5L else 3L, advance), key)
  publish <- function() fresh(
    "import_pairwise_batch_results(s$pairs, reference = s$ref)$provenance$manifest$bundle_id")
  verify <- function(id, cumulative = FALSE, allow_error = FALSE) fresh(sprintf(
    "verify_pairwise_batch_result_cut(s$ref, '%s', include_retries = %s)", id, cumulative),
    allow_error = allow_error)
  retry <- function(selection = "s$selection", key = "synthetic-anthropic-carrier-alpha-key",
                    cut = "s$original", extra = "") fresh(sprintf(
    "retry_pairwise_batch(s$ref, %s, pair_uids = %s%s)", cut, selection, extra), key, allow_error = TRUE)
  reopen <- function(cut, extra = "") fresh(sprintf(
    "import_pairwise_batch_results(s$pairs, reference = s$ref, result_cut = s$%s%s)", cut, extra),
    allow_error = TRUE)

  state$ref <- fresh("prepare_pairwise_batch(s$spec, s$pairs, '001', s$store,
    backend_pin = 'anthropic_comparative_large_input_retry')$reference")
  expect_length(state$ref$original_shards, 2L)
  fresh("submit_pairwise_batch(s$ref, pairs = s$pairs)", key)
  expect_identical(collect(TRUE)$exit_status, 3L)
  state$early <- verify(publish())
  expect_length(posts(), 2L)
  expect_s3_class(retry("s$pairs$pair_uid[2L]", cut = "s$early"), "pairwisellm_invalid_spec")
  expect_length(posts(), 2L)

  set_status()
  expect_identical(collect()$exit_status, 0L)
  proofs <- fresh("recover_pairwise_batch_receipt(s$ref)")
  state$original <- verify(publish())
  original <- reopen("original")
  expect_s3_class(verify(state$original$bundle_id, TRUE, TRUE), "pairwisellm_unverified_batch_import")
  eligibility <- fresh("retry_pairwise_batch(s$ref, s$original, inspect = TRUE)")
  expect_setequal(eligibility$pair_uid[eligibility$dispatch_ready], state$pairs$pair_uid[c(2L, 3L)])
  state$selection <- state$pairs$pair_uid[2L]
  before <- fixture$events()
  expect_match(conditionMessage(retry("NULL")), "explicit saved selection")
  expect_match(conditionMessage(retry(extra = ", wait_seconds = 5")), "retry wait pin")
  expect_match(conditionMessage(retry("s$pairs$pair_uid[1L]")), "verified original expirations")
  expect_identical(fixture$events(), before)
  expect_match(conditionMessage(retry(key = "synthetic-anthropic-replaced-key")), "original ANTHROPIC_API_KEY")
  expect_length(posts(), 2L)

  writeLines(if (lost_ack) "lost_ack" else "after_ordinary_create_binding", fixture$fault)
  interrupted <- retry()
  unlink(fixture$fault)
  expect_length(posts(), 3L)
  expect_match(conditionMessage(retry("s$pairs$pair_uid[3L]")), "different retry command")
  if (lost_ack) {
    expect_identical(interrupted$exit_status, 3L)
    expect_gt(interrupted$unresolved_operations, 0L)
    held <- retry()
    expect_identical(held$retry_id, interrupted$retry_id)
    expect_gt(held$unresolved_operations, 0L)
    expect_identical(collect()$data$batch$accepted_jobs, 2L)
  } else {
    expect_s3_class(interrupted, "pairwisellm_batch_retry_response_lost")
    expect_identical(collect()$data$batch$accepted_jobs, 3L)
    replay <- retry()
    expect_identical(replay$retry_id, interrupted$retry_id)
    expect_identical(replay$data$successful_requests, 1L)
  }
  expect_identical(fresh("recover_pairwise_batch_receipt(s$ref)"), proofs)
  combined <- publish()
  state$cumulative <- verify(combined, TRUE)
  expect_identical(state$cumulative$scope, "cumulative")
  expect_false(identical(state$original$bundle_id, combined))
  before <- fixture$events()
  expect_s3_class(verify(combined, FALSE, TRUE), "pairwisellm_unverified_batch_import")
  expect_match(conditionMessage(retry(cut = "s$cumulative")), "saved original-only")
  destination <- file.path(folder, "rejected-export")
  state$forged <- state$cumulative
  state$forged$scope <- "original"
  expect_s3_class(reopen("forged", paste0(", research_dir = ", deparse(destination))),
                  "pairwisellm_unverified_batch_import")
  expect_false(dir.exists(destination))
  cumulative <- reopen("cumulative")
  expect_identical(reopen("original"), original)
  expect_identical(fixture$events(), before)

  original_wire <- lapply(1:2, function(i) fixture$drive(paste0("body-", i)))
  expect_true(all(nchar(unlist(original_wire), type = "bytes") > 4194304L))
  bodies <- lapply(c(original_wire, list(fixture$drive("body-3"))),
                   function(x) jsonlite::parse_json(x)$requests)
  expect_length(bodies[[3L]], 1L)
  expect_identical(bodies[[3L]][[1L]]$params, bodies[[1L]][[2L]]$params)
  expect_false(identical(bodies[[3L]][[1L]]$custom_id, bodies[[1L]][[2L]]$custom_id))

  child <- Filter(function(x) identical(x$attempt_number, 2L), cumulative$crosswalk)
  expect_length(child, 1L)
  expect_identical(child[[1L]]$pair_uid, state$selection)
  parent <- Filter(function(x) identical(x$pair_uid, state$selection), original$crosswalk)[[1L]]
  fields <- c("pair_uid", "pair_id", "task_id", "request_uid", "original_order", "presented_order")
  expect_identical(child[[1L]][fields], parent[fields])
  expect_false(identical(child[[1L]]$attempt_id, parent$attempt_id))
  expect_identical(cumulative$scientific[names(state$pairs)], tibble::as_tibble(state$pairs))
  expect_identical(cumulative$scientific[c(1L, 4L), ], original$scientific[c(1L, 4L), ])
  expect_identical(cumulative$scientific$winner_id[2L], if (lost_ack) NA_character_ else "002")
  expect_identical(cumulative$scientific$winner_pos[2L], if (lost_ack) NA_integer_ else 1L)
  expect_true(all(is.na(cumulative$scientific$p_left)))
  coverage <- pairwise_batch_coverage(state$pairs, cumulative)
  expect_equal(sum(coverage$comparisons$admitted), if (lost_ack) 2L else 3L)

  old_usage <- pairwise_request_usage(original)
  usage <- pairwise_request_usage(cumulative)
  expect_equal(nrow(usage), 5L)
  expect_length(stats::na.omit(usage$observation_id), if (lost_ack) 4L else 5L)
  expect_identical(anyDuplicated(stats::na.omit(usage$observation_id)), 0L)
  fields <- setdiff(names(old_usage), "bundle_id")
  expect_identical(usage[match(old_usage$attempt_id, usage$attempt_id), fields], old_usage[fields])
  expect_true(all(is.na(usage$reported_cost)))
  expect_length(posts(), 3L)
  message(model, " original bytes ", paste(nchar(unlist(original_wire), type = "bytes"), collapse = ", "),
          " original cut ", state$original$bundle_id, " cumulative cut ", combined)
}

test_that("large Haiku waves recover one selected retry with its retained receipt", {
  p4_anthropic_large_retry_case()
})

test_that("large Sonnet waves hold one retry after a lost acknowledgment", {
  p4_anthropic_large_retry_case(lost_ack = TRUE)
})
