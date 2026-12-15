p4_anthropic_wave_fixture <- function(folder, occurrences = 3L) {
  p4_anthropic_fixture(folder, "claude-haiku-5-5",
    console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_WAVES"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_WAVES_SOURCE"),
    occurrences = occurrences)
}

test_that("Anthropic original jobs share one saved run across collection and fresh R sessions", {
  folder <- withr::local_tempdir(pattern = "Anthropic original waves ")
  fixture <- p4_anthropic_wave_fixture(folder)
  pairs <- fixture$pairs
  console <- fixture$console
  store <- file.path(folder, "store")
  role <- "anthropic_comparative_original_waves"
  key <- "synthetic-anthropic-carrier-alpha-key"
  withr::local_envvar(c(ANTHROPIC_API_KEY = NA_character_, PAIRWISELLM_BACKEND = console))
  settings <- file.path(folder, "wave-settings.json")
  jsonlite::write_json(list(original_wave_requests = 2L, first_result = "errored"),
    settings, auto_unbox = TRUE)
  fixture$drive("wave-settings")

  state <- list(pairs = pairs)
  saved <- file.path(folder, "saved.rds")
  answer <- file.path(folder, "answer.rds")
  fresh <- function(code, credential = NA_character_) {
    saveRDS(state, saved)
    result <- processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "-e", paste("library(pairwiseLLM); a <- commandArgs(TRUE);",
        "s <- readRDS(a[1L]); options(pairwisellm.backend = a[2L]);",
        "result <- tryCatch({", code, "}, error = identity); saveRDS(result, a[3L])"),
        saved, console, answer),
      env = c(fixture$env, if (!is.na(credential)) c(ANTHROPIC_API_KEY = credential)),
      timeout = 90000L, error_on_status = FALSE)
    if (result$status != 0L) stop(result$stderr)
    list(value = readRDS(answer), progress = result$stderr)
  }
  value <- function(result) {
    if (inherits(result$value, "error")) stop(result$value)
    result$value
  }
  posts <- function() Filter(function(row) row[1L] == "POST", fixture$events())
  transport <- function() Filter(function(row) row[1L] %in% c("GET", "POST"), fixture$events())
  states <- function(x) vapply(x$data$original_jobs, `[[`, "", "state")
  collect <- function(extra = "", credential = key) fresh(paste0(
    "collect_pairwise_batch(s$ref, pairs = s$pairs, wait_seconds = 5, ", extra, ")"), credential)
  resume <- function(credential = key) fresh("resume_pairwise_batch(s$ref, pairs = s$pairs)", credential)
  status <- function() value(fresh("pairwise_batch_status(s$ref)"))
  import <- function() value(fresh("import_pairwise_batch_results(s$pairs, reference = s$ref)"))
  proof <- function() value(fresh("recover_pairwise_batch_receipt(s$ref)"))

  spec <- fixture$spec
  minimal <- spec
  minimal$capture <- "minimal"
  expect_error(prepare_pairwise_batch(minimal, pairs, "001", store), "full capture")
  expect_false(dir.exists(store))
  prepared <- prepare_pairwise_batch(spec, pairs, "001", store)
  state$ref <- ref <- prepared$reference
  expect_identical(ref$backend, pairwiseLLM:::read_backend_pin()[[role]])
  expect_identical(states(prepared), c("ready", "capacity_waiting"))

  writeLines("after_ordinary_create_binding", fixture$fault)
  lost <- fresh("submit_pairwise_batch(s$ref, pairs = s$pairs)", key)$value
  expect_s3_class(lost, "pairwisellm_batch_submit_response_lost")
  expect_identical(lost$reference, ref)
  unlink(fixture$fault)
  expect_length(posts(), 1L)

  before <- fixture$events()
  snapshot <- function() {
    files <- sort(list.files(store, recursive = TRUE, all.files = TRUE))
    setNames(vapply(file.path(store, files), p2_manifest_sha, ""), files)
  }
  bytes <- snapshot()
  expect_true(file.create(file.path(folder, "recovery-only")))
  recovered <- proof()
  expect_identical(value(fresh("recover_pairwise_batch_receipt(s$ref)", key)), recovered)
  unlink(file.path(folder, "recovery-only"))
  expect_identical(fixture$events(), before)
  expect_identical(snapshot(), bytes)
  expect_identical(recovered$reference, ref)
  expect_length(recovered$create_proofs, 1L)
  first <- recovered$create_proofs[[1L]]
  expect_identical(first$acceptance$create_receipt$remote_id, "msgbatch_1")
  reopened <- status()
  expect_identical(first$create_proof_sha256, reopened$data$original_jobs[[1L]]$create_proof_sha256)
  expect_identical(states(reopened), c("accepted", "capacity_waiting"))

  writeLines("after_batch_cursor", fixture$fault)
  interrupted <- collect("progress = FALSE")$value
  expect_s3_class(interrupted, "pairwisellm_batch_collection_response_lost")
  expect_identical(interrupted$reference, ref)
  unlink(fixture$fault)
  expect_length(posts(), 1L)
  interrupted_cut <- import()
  expect_equal(nrow(build_bt_data(interrupted_cut$model)), 1L)
  partial <- collect("progress = TRUE")
  expect_identical(value(partial)$exit_status, 3L)
  expect_match(partial$progress, "1 waiting for capacity")
  expect_identical(states(value(partial)), c("accepted", "capacity_waiting"))
  expect_length(posts(), 1L)
  partial_cut <- import()
  expect_identical(partial_cut$scientific[names(pairs)], tibble::as_tibble(pairs))
  expect_equal(nrow(build_bt_data(partial_cut$model)), 1L)
  state$cut <- value(fresh(paste0(
    "verify_pairwise_batch_result_cut(s$ref, '", partial_cut$provenance$manifest$bundle_id, "')")))
  read_cut <- function() value(fresh(
    "import_pairwise_batch_results(s$pairs, reference = s$ref, result_cut = s$cut)"))
  old <- read_cut()

  before <- transport()
  wrong <- "synthetic-anthropic-replaced-key"
  expect_match(conditionMessage(resume(wrong)$value), "original ANTHROPIC_API_KEY")
  expect_match(conditionMessage(collect("advance_waves = TRUE", wrong)$value), "original ANTHROPIC_API_KEY")
  expect_identical(transport(), before)
  expect_error(retry_pairwise_batch(ref, state$cut, executable = console), "expiration_retry")

  expect_identical(value(resume())$exit_status, 3L)
  expect_length(posts(), 2L)
  fixture$drive("wave-usage")
  final <- value(collect("advance_waves = TRUE"))
  expect_identical(final$reference, ref)
  expect_identical(final$exit_status, 0L)
  expect_identical(states(final), rep("accepted", 2L))
  expect_identical(final$data$original_jobs[[1L]]$acceptance, first$acceptance)
  expect_identical(vapply(proof()$create_proofs, function(x) x$acceptance$create_receipt$remote_id, ""),
                   c("msgbatch_1", "msgbatch_2"))

  result <- import()
  expect_identical(result$scientific[names(pairs)], tibble::as_tibble(pairs))
  expect_identical(result$scientific$status, c("errored", "accepted", "accepted"))
  expect_identical(result$scientific$winner_id, c(NA_character_, "002", "001"))
  expect_identical(result$scientific$winner_pos, c(NA_integer_, 1L, 1L))
  expect_identical(build_bt_data(result$model), tibble::tibble(
    object1 = c("002", "001"), object2 = c("001", "002"), result = c(1, 1)))
  usage <- pairwise_request_usage(result)
  expect_equal(nrow(usage), 3L)
  expect_false(anyDuplicated(usage$observation_id) > 0L)
  expect_identical(sort(usage$input_tokens, na.last = TRUE), c(7, 7, NA_real_))
  expect_equal(sum(usage$output_tokens, na.rm = TRUE), 6)
  expect_identical(sum(usage$cache_read_tokens %in% 0), 1L)
  expect_equal(sum(is.na(usage$cache_read_tokens)), 2L)
  expect_true(all(is.na(usage$reported_cost)))

  before <- fixture$events()
  expect_identical(read_cut(), old)
  state$cut <- value(fresh(paste0(
    "verify_pairwise_batch_result_cut(s$ref, '", result$provenance$manifest$bundle_id, "')")))
  named_final <- read_cut()
  expect_identical(named_final$scientific, result$scientific)
  expect_identical(pairwise_request_usage(named_final), usage)
  expect_identical(fixture$events(), before)
  expect_identical(value(resume())$exit_status, 0L)
  expect_length(posts(), 2L)
  expect_false(file.exists(file.path(folder, "forbidden-io")))
})

test_that("explicit Anthropic wait may advance originals and uncertain creates hold capacity", {
  for (uncertain in c(FALSE, TRUE)) {
    folder <- withr::local_tempdir(pattern = "Anthropic wave wait ")
    fixture <- p4_anthropic_wave_fixture(folder)
    pairs <- fixture$pairs
    console <- fixture$console
    withr::local_envvar(c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key"))
    jsonlite::write_json(list(original_wave_requests = 2L),
      file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
    fixture$drive("wave-settings")
    ref <- prepare_pairwise_batch(fixture$spec, pairs, "001", file.path(folder, "store"), console,
      backend_pin = "anthropic_comparative_original_waves")$reference
    submit_pairwise_batch(ref, console, pairs)
    count_posts <- function() sum(vapply(fixture$events(), function(row) row[1L] == "POST", FALSE))
    collect <- function(advance = FALSE) collect_pairwise_batch(ref, console, pairs = pairs,
      wait_seconds = 5, advance_waves = advance)
    expect_identical(collect()$exit_status, 3L)
    expect_equal(count_posts(), 1L)
    if (uncertain) {
      writeLines("after_batch_forward", fixture$fault)
      expect_error(collect(TRUE), class = "pairwisellm_batch_wave_wait_response_lost")
      unlink(fixture$fault)
      expect_identical(collect(TRUE)$exit_status, 3L)
      expect_identical(resume_pairwise_batch(ref, console, pairs)$exit_status, 3L)
      expect_identical(submit_pairwise_batch(ref, console, pairs)$exit_status, 3L)
    } else {
      expect_identical(collect(TRUE)$exit_status, 0L)
    }
    expect_equal(count_posts(), 2L)
    reopened <- pairwise_batch_status(ref, console)
    expect_identical(reopened$data$original_jobs[[2L]]$state,
                     if (uncertain) "acceptance_uncertain" else "accepted")
    expect_false(file.exists(file.path(folder, "forbidden-io")))
  }
})

test_that("the shared Anthropic build keeps the single-job contract and partitions at its default", {
  folder <- withr::local_tempdir(pattern = "Anthropic default partition ")
  fixture <- p4_anthropic_wave_fixture(folder, occurrences = 28L)
  console <- fixture$console
  withr::local_envvar(c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key"))
  prepared <- prepare_pairwise_batch(fixture$spec, fixture$pairs, "001",
    file.path(folder, "large"), console)
  expect_identical(prepared$data$batch$jobs, 2L)
  expect_identical(prepared$data$batch$accepted_jobs, 0L)
  expect_identical(prepared$data$batch$missing_members, 28L)

  pairs <- fixture$pairs[seq_len(3L), ]
  spec <- fixture$spec
  spec$pairs <- file.path(folder, "single.jsonl")
  write_pairwise_pairs(pairs, spec$pairs)
  ref <- prepare_pairwise_batch(spec, pairs, "002", file.path(folder, "single"), console)$reference
  submitted <- submit_pairwise_batch(ref, console, pairs)
  expect_identical(submitted$data$create_proof$acceptance$create_receipt$remote_id, "msgbatch_1")
  expect_identical(recover_pairwise_batch_receipt(ref, console), submitted$data$create_proof)
  expect_identical(collect_pairwise_batch(ref, console, pairs = pairs, wait_seconds = 5)$exit_status, 0L)
})
