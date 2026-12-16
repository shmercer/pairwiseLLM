p4_verified_anthropic_wait <- function(folder, settings,
                                       frame = parent.frame()) {
  fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5",
    console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_VERIFIED_WAIT"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_VERIFIED_WAIT_SOURCE"))
  jsonlite::write_json(c(list(original_wave_requests = 2L), settings),
    file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
  fixture$drive("wave-settings")

  withr::local_envvar(c(ANTHROPIC_API_KEY = NA_character_), .local_envir = frame)
  ref <- prepare_pairwise_batch(fixture$spec, fixture$pairs, "001",
    file.path(folder, "store"), fixture$console)$reference
  expect_identical(ref$backend$commit, "bfbae282adcc241f8da35a77daf842f523513ac6")
  expect_length(ref$original_shards, 2L)

  saved <- file.path(folder, "saved.rds")
  answer <- file.path(folder, "answer.rds")
  state <- list(ref = ref, pairs = fixture$pairs)
  fresh <- function(code, key = NULL, allow_error = FALSE) {
    saveRDS(state, saved)
    result <- processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "-e", paste("library(pairwiseLLM); a <- commandArgs(TRUE);",
        "s <- readRDS(a[1L]); console <- a[2L];",
        "result <- tryCatch({", code, "}, error = identity); saveRDS(result, a[3L])"),
        saved, fixture$console, answer),
      env = c(fixture$env, if (!is.null(key)) c(ANTHROPIC_API_KEY = key)),
      timeout = 90000L)
    value <- readRDS(answer)
    if (inherits(value, "error") && !allow_error) stop(value)
    list(value = value, progress = result$stderr)
  }
  original_key <- "synthetic-anthropic-carrier-alpha-key"
  collect <- function(options = "", key = original_key, allow_error = FALSE) {
    fresh(paste0("collect_pairwise_batch(s$ref, console, pairs = s$pairs", options, ")"),
      key, allow_error)
  }
  submit <- function() fresh("submit_pairwise_batch(s$ref, console, s$pairs)", original_key)$value
  status <- function() fresh("pairwise_batch_status(s$ref, console)")$value
  proofs <- function() fresh("recover_pairwise_batch_receipt(s$ref, console)")$value$create_proofs
  seal <- function() {
    fresh(paste(
      "result <- import_pairwise_batch_results(s$pairs, reference = s$ref, executable = console);",
      "cut <- verify_pairwise_batch_result_cut(s$ref, result$provenance$manifest$bundle_id, console);",
      "list(result = result, cut = cut)"))$value
  }
  reopen <- function(published) {
    state$cut <<- published$cut
    opened <- fresh(paste("import_pairwise_batch_results(s$pairs, reference = s$ref,",
      "result_cut = s$cut, executable = console)"))$value
    fields <- c("audit", "crosswalk", "scientific", "model")
    expect_identical(opened[fields], published$result[fields])
    expect_identical(opened$provenance$manifest, published$result$provenance$manifest)
  }
  posts <- function() Filter(function(row) row[1L] == "POST", fixture$events())
  transport <- function() Filter(function(row) row[1L] %in% c("POST", "GET"), fixture$events())
  expect_no_external_io <- function() expect_false(file.exists(file.path(folder, "forbidden-io")))
  list(ref = ref, pairs = fixture$pairs, fault = fixture$fault, key = original_key,
    fresh = fresh, collect = collect, submit = submit, status = status, proofs = proofs,
    seal = seal, reopen = reopen, posts = posts, transport = transport,
    expect_no_external_io = expect_no_external_io)
}

test_that("verified wait advances after submit and retains receipts across an interruption", {
  folder <- withr::local_tempdir()
  run <- p4_verified_anthropic_wait(folder, list(first_result = "expired"))
  advance <- ", wait_seconds = 8, advance_waves = TRUE"
  denied <- run$collect(advance, allow_error = TRUE)$value
  expect_match(conditionMessage(denied), "submit the original run first")
  expect_length(run$transport(), 0L)
  expect_identical(run$collect()$value$exit_status, 3L)
  expect_length(run$posts(), 0L)

  run$submit()
  first <- run$proofs()[[1L]]
  expect_identical(first$acceptance$create_receipt$remote_id, "msgbatch_1")
  expect_identical(run$collect()$value$exit_status, 3L)
  expect_identical(run$collect(", wait_seconds = 1")$value$exit_status, 3L)
  expect_length(run$posts(), 1L)
  partial <- run$seal()

  transport <- run$transport()
  denied <- run$collect(advance, key = "synthetic-anthropic-replaced-key", allow_error = TRUE)$value
  expect_match(conditionMessage(denied), "original ANTHROPIC_API_KEY")
  denied <- run$fresh(paste("collect_pairwise_batch(s$ref, console,",
    "pairs = s$pairs[3:1, ], advance_waves = TRUE)"), run$key, allow_error = TRUE)$value
  expect_match(conditionMessage(denied), "schedule")
  expect_identical(run$transport(), transport)

  writeLines("after_ordinary_create_binding", run$fault)
  interrupted <- run$collect(advance, allow_error = TRUE)$value
  unlink(run$fault)
  expect_s3_class(interrupted, "pairwisellm_batch_wave_wait_response_lost")
  expect_identical(interrupted$reference, run$ref)
  expect_length(run$posts(), 2L)
  recovered <- run$proofs()
  expect_identical(recovered[[1L]], first)
  expect_identical(recovered[[2L]]$acceptance$create_receipt$remote_id, "msgbatch_2")

  replay <- run$collect(paste0(advance, ", progress = TRUE"))
  expect_identical(replay$value$exit_status, 0L)
  expect_identical(replay$value$reference, run$ref)
  expect_match(replay$progress, "Collection started")
  expect_match(replay$progress, "Collection settled")
  expect_identical(run$proofs(), recovered)
  expect_identical(run$collect(advance)$value$exit_status, 0L)
  expect_length(run$posts(), 2L)

  transport <- run$transport()
  run$reopen(partial)
  settled <- run$seal()
  run$reopen(settled)
  expect_identical(settled$result$scientific[names(run$pairs)], tibble::as_tibble(run$pairs))
  expect_identical(settled$result$scientific$status, c("errored", "accepted", "accepted"))
  expect_identical(settled$result$scientific$winner_id, c(NA_character_, "002", "001"))
  expect_equal(nrow(build_bt_data(settled$result$model)), 2L)
  usage <- pairwise_request_usage(settled$result)
  expect_length(unique(usage$observation_id), 3L)
  expect_identical(run$transport(), transport)

  eligible <- run$fresh("retry_pairwise_batch(s$ref, s$cut, inspect = TRUE, executable = console)")$value
  expect_identical(eligible$pair_uid[eligible$dispatch_ready], run$pairs$pair_uid[1L])
  expect_length(run$posts(), 2L)
  file.create(file.path(folder, "portable-retry"))
  retry <- run$fresh(paste("retry_pairwise_batch(s$ref, s$cut,",
    "pair_uids = s$pairs$pair_uid[1L], executable = console)"), run$key)$value
  expect_identical(retry$data$create_receipt$remote_id, "msgbatch_3")
  expect_length(run$posts(), 3L)
  expect_identical(run$collect(", wait_seconds = 5")$value$exit_status, 0L)
  expect_length(run$posts(), 3L)
  run$expect_no_external_io()
})

test_that("missing original release evidence holds the next wave", {
  run <- p4_verified_anthropic_wait(withr::local_tempdir(), list(missing = TRUE))
  run$submit()
  held <- run$collect(", wait_seconds = 3, advance_waves = TRUE")$value
  expect_identical(held$exit_status, 3L)
  expect_true("original_wave_release_unverified" %in% held$data$collection$codes)
  expect_identical(run$status()$data$original_jobs[[2L]]$state, "capacity_waiting")
  expect_length(run$proofs(), 1L)
  partial <- run$seal()
  run$reopen(partial)
  expect_length(run$posts(), 1L)
  run$expect_no_external_io()
})

test_that("an original create with uncertain acceptance holds across public continuation calls", {
  run <- p4_verified_anthropic_wait(withr::local_tempdir(), list())
  writeLines("after_ordinary_create_binding", run$fault)
  submit_lost <- run$fresh("submit_pairwise_batch(s$ref, console, s$pairs)",
    run$key, allow_error = TRUE)$value
  expect_s3_class(submit_lost, "pairwisellm_batch_submit_response_lost")
  expect_length(run$proofs(), 1L)
  expect_length(run$posts(), 1L)

  advance <- ", wait_seconds = 5, advance_waves = TRUE"
  writeLines("after_batch_forward", run$fault)
  interrupted <- run$collect(advance, allow_error = TRUE)$value
  unlink(run$fault)
  expect_s3_class(interrupted, "pairwisellm_batch_wave_wait_response_lost")
  expect_length(run$posts(), 2L)
  expect_identical(run$status()$data$original_jobs[[2L]]$state, "acceptance_uncertain")
  expect_length(run$proofs(), 1L)
  expect_identical(run$submit()$exit_status, 3L)
  resumed <- run$fresh("resume_pairwise_batch(s$ref, console, s$pairs)", run$key)$value
  expect_identical(resumed$exit_status, 3L)
  expect_identical(run$collect()$value$exit_status, 3L)
  expect_identical(run$collect(advance)$value$exit_status, 3L)
  expect_length(run$posts(), 2L)
  run$expect_no_external_io()
})
