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

test_that("expanded Anthropic seals enforce the original job and result-source bounds", {
  verify <- pairwiseLLM:::pairwise_verify_anthropic_batch_scope
  role <- "anthropic_comparative_expanded_waves"
  seal <- list(capture = "full", batch_shard_count = 1L, batch_member_count = 130L,
    ordinary_partition = list(schema_version = 1L, max_requests = 512L, max_input_bytes = 4194304L,
                              max_result_source_bytes = 33554432L))
  expect_invisible(verify(seal, role))
  expect_error(verify(seal, "anthropic_comparative_original_waves"), "sealed ordinary Anthropic")
  for (bad in list(
    utils::modifyList(seal, list(batch_shard_count = 33L, batch_member_count = 130L)),
    utils::modifyList(seal, list(batch_member_count = 513L)),
    utils::modifyList(seal, list(ordinary_partition = list(max_requests = 513L))),
    utils::modifyList(seal, list(ordinary_partition = list(max_input_bytes = 4194305L))),
    utils::modifyList(seal, list(ordinary_partition = list(max_result_source_bytes = 33554433L))),
    utils::modifyList(seal, list(ordinary_partition = list(max_result_source_bytes = 33554431L))),
    utils::modifyList(seal, list(ordinary_partition = list(max_result_source_bytes = NULL)))
  )) {
    expect_error(verify(bad, role), "sealed ordinary Anthropic")
  }
})

test_that("expanded Anthropic one-job cuts reopen with original occurrences and physical usage", {
  folder <- withr::local_tempdir(pattern = "Anthropic expanded originals ")
  study <- p4_study_spec(folder, "claude-haiku-5-5")
  groups <- split(study$pairs, study$pairs$trait_id)
  study$pairs <- do.call(rbind, lapply(groups, function(group) {
    repeats <- group[rep(3L, 7L), ]
    repeats$pair_uid <- paste0(group$pair_uid[1L], "-repeat-", seq_len(nrow(repeats)))
    repeats$repetition_index <- seq_len(nrow(repeats)) + 1L
    rbind(group, repeats)
  }))
  n <- nrow(study$pairs)
  fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5", study = study,
    occurrences = n, console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_EXPANDED"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_EXPANDED_SOURCE"))
  pairs <- fixture$pairs
  console <- fixture$console
  role <- "anthropic_comparative_expanded_waves"
  old_console <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_WAVES")
  old_source <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_WAVES_SOURCE")
  skip_if(!all(nzchar(c(old_console, old_source))), "Supply the historical #258 differential control.")
  old <- fixture$wrap(old_console, old_source, "synthetic historical Anthropic console")
  withr::local_envvar(c(ANTHROPIC_API_KEY = NA_character_, PAIRWISELLM_BACKEND = console))
  # Select the fixture's wave path without overriding the installed limits.
  writeLines("{}", file.path(folder, "wave-settings.json"))
  historical <- prepare_pairwise_batch(fixture$spec, pairs, "001", file.path(folder, "old"), old)
  expect_gt(historical$data$batch$jobs, 1L)

  store <- file.path(folder, "expanded")
  prepared <- prepare_pairwise_batch(fixture$spec, pairs, "001", store)
  ref <- prepared$reference
  expect_identical(ref$backend, pairwiseLLM:::read_backend_pin()[[role]])
  expect_identical(prepared$data$batch$jobs, 1L)
  expect_identical(prepared$data$batch$missing_members, n)
  expect_length(ref$original_shards, 1L)
  expect_identical(vapply(prepared$crosswalk, `[[`, "", "pair_uid"), pairs$pair_uid)
  expect_error(recover_pairwise_batch_receipt(ref), "accepted original Anthropic create proof")
  expect_length(fixture$events(), 0L)

  key <- "synthetic-anthropic-carrier-alpha-key"
  submitted <- withr::with_envvar(c(ANTHROPIC_API_KEY = key),
    submit_pairwise_batch(ref, pairs = pairs))
  proof <- recover_pairwise_batch_receipt(ref)
  expect_identical(proof$reference, ref)
  expect_identical(proof$create_proofs[[1L]]$acceptance, submitted$data$original_jobs[[1L]]$acceptance)
  expect_identical(proof$create_proofs[[1L]]$acceptance$create_receipt$remote_id, "msgbatch_1")

  receipt <- file.path(ref$store, "pairwise-batch.json")
  original <- readLines(receipt)
  wrong <- ref
  wrong$original_shards <- list("unsealed-shard")
  jsonlite::write_json(wrong, receipt, auto_unbox = TRUE)
  expect_error(recover_pairwise_batch_receipt(wrong), "original Anthropic create proof")
  writeLines(original, receipt)
  changed <- pairs
  changed$pair_uid[n] <- "other-occurrence"
  before <- fixture$events()
  controls <- file.path(folder, "collect-controls.jsonl")
  expect_true(file.create(controls))
  expect_error(collect_pairwise_batch(ref, pairs = changed), class = "pairwisellm_unverified_batch_import")
  expect_error(collect_pairwise_batch(ref, pairs = pairs, max_result_rows = 514L), "at most 513")
  expect_identical(fixture$events(), before)

  collected <- withr::with_envvar(c(ANTHROPIC_API_KEY = key),
    collect_pairwise_batch(ref, pairs = pairs, wait_seconds = 20))
  expect_identical(collected$exit_status, 0L)
  expect_identical(collected$data$batch$missing_members, 0L)
  expect_identical(collected$data$original_jobs[[1L]]$acceptance, proof$create_proofs[[1L]]$acceptance)
  withr::with_envvar(c(ANTHROPIC_API_KEY = key), {
    expect_identical(collect_pairwise_batch(ref, pairs = pairs, max_result_rows = 513L)$exit_status, 0L)
    expect_identical(submit_pairwise_batch(ref, pairs = pairs)$exit_status, 0L)
  })
  expect_identical(lapply(readLines(controls), jsonlite::parse_json),
                   list(list(), list("--max-result-rows")))
  before <- fixture$events()
  expect_equal(sum(vapply(before, function(row) row[1L] == "POST", FALSE)), 1L)
  result <- import_pairwise_batch_results(pairs, reference = ref)
  cut <- verify_pairwise_batch_result_cut(ref, result$provenance$manifest$bundle_id)
  saved <- file.path(folder, "saved.rds")
  answer <- file.path(folder, "reopened.rds")
  saveRDS(list(pairs = pairs, ref = ref, cut = cut), saved)
  process <- processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "-e", paste("library(pairwiseLLM); a <- commandArgs(TRUE);",
      "stopifnot(!nzchar(Sys.getenv('ANTHROPIC_API_KEY')));",
      "s <- readRDS(a[1L]); options(pairwisellm.backend = a[2L]);",
      "opened <- import_pairwise_batch_results(s$pairs, reference = s$ref, result_cut = s$cut);",
      "saveRDS(list(scientific = opened$scientific, usage = pairwise_request_usage(opened)), a[3L])"),
      saved, console, answer), env = fixture$env, timeout = 90000L)
  expect_identical(process$status, 0L)
  reopened <- readRDS(answer)
  expect_identical(reopened$scientific, result$scientific)
  expect_identical(reopened$scientific[names(pairs)], tibble::as_tibble(pairs))
  expect_identical(reopened$scientific$status, rep("accepted", n))
  expect_identical(reopened$scientific$winner_id, vapply(pairs$presented_order, `[[`, "", 1L))
  expect_identical(reopened$scientific$winner_pos, rep(1L, n))
  expect_identical(reopened$usage, pairwise_request_usage(result))
  expect_equal(nrow(reopened$usage), n)
  expect_identical(anyDuplicated(reopened$usage$observation_id), 0L)
  expect_equal(sum(reopened$usage$input_tokens), n * 7)
  expect_equal(sum(reopened$usage$output_tokens), n * 3)
  expect_identical(fixture$events(), before)
  expect_false(file.exists(file.path(folder, "forbidden-io")))
})

test_that("the large-input role preserves the request cap and rejects combined audit counts", {
  verify <- pairwiseLLM:::pairwise_verify_anthropic_batch_scope
  verify_cut <- pairwiseLLM:::pairwise_verify_anthropic_original_cut
  role <- "anthropic_comparative_large_input_waves"
  seal <- list(capture = "full", batch_shard_count = 1L, batch_member_count = 512L,
    ordinary_partition = list(schema_version = 1L, max_requests = 512L, max_input_bytes = 33554432L,
                              max_result_source_bytes = 33554432L))
  expect_invisible(verify(seal, role))
  expect_error(verify(seal, "anthropic_comparative_expanded_waves"), "sealed ordinary Anthropic")
  for (limits in list(list(max_requests = 513L), list(max_input_bytes = 33554433L))) {
    expect_error(verify(utils::modifyList(seal, list(ordinary_partition = limits)), role),
                 "sealed ordinary Anthropic")
  }
  audit <- list(files = list(list(name = "jobs.jsonl", rows = 1L),
                             list(name = "members.jsonl", rows = 512L)))
  expect_invisible(verify_cut(audit, seal))
  audit$files[[1L]]$rows <- 2L
  expect_error(verify_cut(audit, seal), "original Anthropic jobs and members")
  audit$files[[1L]]$rows <- 1L
  audit$files[[2L]]$rows <- 513L
  expect_error(verify_cut(audit, seal), "original Anthropic jobs and members")
})

test_that("32 MiB Anthropic original cuts reopen above the historical POST limit", {
  folder <- withr::local_tempdir(pattern = "Anthropic large input originals ")
  study <- p4_study_spec(folder, "claude-haiku-5-5")
  text <- strrep('Synthetic café "quoted". ', 50000L)
  unlink(study$spec$input)
  write_pairwise_responses(data.frame(item_id = c("001", "002"), text = c(text, paste0(text, "End."))),
                           study$spec$input)
  fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5", study = study,
    occurrences = 4L, console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT_SOURCE"))
  withr::local_envvar(c(ANTHROPIC_API_KEY = NA_character_, PAIRWISELLM_BACKEND = fixture$console))
  jsonlite::write_json(list(original_wave_requests = 2L, first_result = "errored"),
    file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
  fixture$drive("wave-settings")
  pairs <- fixture$pairs
  prepared <- prepare_pairwise_batch(study$spec, pairs, "001", file.path(folder, "store"))
  ref <- prepared$reference
  pin <- pairwiseLLM:::read_backend_pin()
  expect_identical(ref$backend, pin$anthropic_comparative_large_input_waves)
  expect_length(ref$original_shards, 2L)
  expect_length(fixture$events(), 0L)

  saved <- file.path(folder, "saved.rds")
  answer <- file.path(folder, "answer.rds")
  state <- list(ref = ref, pairs = pairs)
  empty_home <- file.path(folder, "empty-home")
  dir.create(empty_home)
  fresh_env <- fixture$env
  fresh_env[["HOME"]] <- empty_home
  fresh <- function(code, key = NULL) {
    saveRDS(state, saved)
    processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "-e", paste(
        "library(pairwiseLLM); a <- commandArgs(TRUE); s <- readRDS(a[1L]);",
        "options(pairwisellm.backend = a[2L]); saveRDS({", code, "}, a[3L])"),
        saved, fixture$console, answer),
      env = c(fresh_env, if (!is.null(key)) c(ANTHROPIC_API_KEY = key)),
      timeout = 90000L)
    readRDS(answer)
  }
  posts <- function() Filter(function(row) row[1L] == "POST", fixture$events())
  key <- "synthetic-anthropic-carrier-alpha-key"
  writeLines("after_ordinary_create_binding", fixture$fault)
  lost <- fresh("tryCatch(submit_pairwise_batch(s$ref, pairs = s$pairs), error = identity)", key)
  unlink(fixture$fault)
  expect_s3_class(lost, "pairwisellm_batch_submit_response_lost")
  expect_length(posts(), 1L)
  before <- fixture$events()
  recovered <- fresh("stopifnot(!nzchar(Sys.getenv('ANTHROPIC_API_KEY')));
                      recover_pairwise_batch_receipt(s$ref)")
  expect_identical(recovered$reference, ref)
  expect_identical(recovered$create_proofs[[1L]]$acceptance$create_receipt$remote_id, "msgbatch_1")
  expect_identical(fixture$events(), before)

  collect <- function(advance) fresh(sprintf(
    "collect_pairwise_batch(s$ref, pairs = s$pairs, wait_seconds = %d, advance_waves = %s)",
    if (advance) 20L else 3L, advance), key)
  expect_identical(collect(FALSE)$exit_status, 3L)
  expect_length(posts(), 1L)
  named <- function() {
    x <- import_pairwise_batch_results(pairs, reference = ref)
    verify_pairwise_batch_result_cut(ref, x$provenance$manifest$bundle_id)
  }
  state$partial <- named()
  expect_error(retry_pairwise_batch(ref, state$partial), "expiration retry")
  expect_identical(collect(TRUE)$exit_status, 0L)
  expect_length(posts(), 2L)
  state$settled <- named()
  expect_false(identical(state$partial$bundle_id, state$settled$bundle_id))
  ledger <- jsonlite::fromJSON(fixture$drive("original-post-summary"), simplifyVector = FALSE)
  expect_true(all(vapply(ledger, function(x) x$bytes > 4194304L && x$bytes <= 33554432L, FALSE)))
  request_ids <- unlist(lapply(ledger, `[[`, "custom_ids"))
  expect_length(request_ids, 4L)
  expect_identical(anyDuplicated(request_ids), 0L)
  message("Synthetic original POST evidence ", jsonlite::toJSON(ledger, auto_unbox = TRUE))
  message("Run ", ref$run_id, " seal ", ref$source_manifest_sha256,
          " cuts ", state$partial$bundle_id, " ", state$settled$bundle_id)

  before <- fixture$events()
  cuts <- fresh("
    stopifnot(!nzchar(Sys.getenv('ANTHROPIC_API_KEY')), !nzchar(Sys.getenv('OPENAI_API_KEY')));
    lapply(list(s$partial, s$settled), function(cut) {
      x <- import_pairwise_batch_results(s$pairs, reference = s$ref, result_cut = cut);
      list(scientific = x$scientific, coverage = pairwise_batch_coverage(s$pairs, x),
           usage = pairwise_request_usage(x))
    })")
  expect_identical(fixture$events(), before)
  expect_false(file.exists(file.path(folder, "forbidden-io")))
  for (i in seq_along(cuts)) {
    x <- cuts[[i]]
    expect_identical(x$scientific[names(pairs)], tibble::as_tibble(pairs))
    expect_equal(sum(x$coverage$comparisons$planned), 4)
    expect_equal(sum(x$coverage$comparisons$admitted), c(1, 3)[[i]])
    observed <- stats::na.omit(x$usage$observation_id)
    expect_length(observed, c(2L, 4L)[[i]])
    expect_identical(anyDuplicated(observed), 0L)
    usage <- pairwise_request_usage_summary(x$usage)
    expect_equal(usage$n_attempts, 4)
    input <- usage$tokens[usage$tokens$counter == "input_tokens", ]
    expect_equal(input$known_total, c(7, 21)[[i]])
    expect_equal(input$n_attempts_reporting, c(1, 3)[[i]])
  }
  expect_identical(cuts[[2L]]$scientific$status, c("errored", rep("accepted", 3L)))
  expect_identical(cuts[[2L]]$scientific$winner_id, c(NA_character_, "002", "001", "001"))
  expect_identical(cuts[[2L]]$scientific$winner_pos, c(NA_integer_, rep(1L, 3L)))
  expect_identical(cuts[[1L]]$coverage$comparisons$presentation,
                   rep(c("original", "reversed"), 2L))
  expect_equal(cuts[[1L]]$coverage$comparisons$admitted, c(0, 1, 0, 0))
  expect_equal(cuts[[2L]]$coverage$comparisons$admitted, c(1, 1, 1, 0))
  expect_true(all(stats::na.omit(cuts[[1L]]$usage$observation_id) %in% cuts[[2L]]$usage$observation_id))
  expect_identical(cuts[[2L]]$coverage$gaps$pair_uid, pairs$pair_uid[1L])

  directory <- file.path(ref$store, "runs", paste0(openssl::sha256(charToRaw(ref$run_id))))
  audits <- file.path(directory, "batch", "audits")
  original <- jsonlite::read_json(file.path(audits, paste0(state$settled$bundle_id, ".json")))
  combined <- original
  combined$bundle_id <- strrep("c", 64L)
  job_file <- which(vapply(combined$files, function(x) identical(x$name, "jobs.jsonl"), FALSE))
  combined$files[[job_file]]$rows <- 3L
  jsonlite::write_json(combined, file.path(audits, paste0(combined$bundle_id, ".json")),
                       auto_unbox = TRUE, null = "null")
  # The elevated job count is enough to reject this candidate locally. The
  # unrelated ID gives no assurance that an audit was ever registered.
  expect_error(verify_pairwise_batch_result_cut(ref, combined$bundle_id,
               executable = file.path(folder, "unused-console")), "original Anthropic jobs and members")
  expect_identical(fixture$events(), before)
})

test_that("the sealed Anthropic envelope wins over missing and substituted R receipts", {
  previous <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_PREVIOUS")
  skip_if(!nzchar(previous), "Supply the reviewed #274 console for command interception.")
  folder <- withr::local_tempdir(pattern = "Anthropic reader preflight ")
  fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5",
    console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT_SOURCE"))
  jsonlite::write_json(list(original_wave_requests = 2L),
    file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
  fixture$drive("wave-settings")
  pairs <- fixture$pairs
  ref <- prepare_pairwise_batch(fixture$spec, pairs, "001", file.path(folder, "store"),
                                fixture$console)$reference
  receipt_path <- file.path(ref$store, "pairwise-batch.json")
  pin <- pairwiseLLM:::read_backend_pin()
  expect_identical(ref$backend, pin$anthropic_comparative_large_input_waves)
  directory <- file.path(ref$store, "runs", paste0(openssl::sha256(charToRaw(ref$run_id))))
  preparation <- jsonlite::read_json(file.path(directory, "manifest.json"))
  expect_identical(preparation$ordinary_partition$max_input_bytes, 33554432L)

  log <- file.path(folder, "commands")
  interceptor <- function(console, name) {
    path <- file.path(folder, name)
    writeLines(c("#!/bin/sh",
      sprintf("printf '%%s\\n' \"$*\" >> %s", shQuote(log)),
      sprintf('case "$1" in --version|installed-identity) exec %s "$@";; esac', shQuote(console)),
      "exit 97"), path)
    Sys.chmod(path, "0700")
    path
  }
  old <- interceptor(previous, "previous-console")
  current <- interceptor(fixture$console, "current-console")
  coordinate <- function(...) import_pairwise_batch_results(pairs, ref$run_id, ref$store,
    ref$source_manifest_sha256, executable = old, ...)
  write_ref <- function(x) jsonlite::write_json(x, receipt_path, auto_unbox = TRUE, null = "null")
  unlink(receipt_path)
  expect_error(coordinate(), "saved JudgmentLLM #276 original-wave reference")

  openai <- ref
  openai$kind <- pairwiseLLM:::pairwise_native_batch_routes$openai$kind
  openai$backend <- pin$openai_comparative_expanded_waves
  openai$original_shards <- NULL
  write_ref(openai)
  expect_error(coordinate(backend_pin = "openai_comparative_expanded_waves"),
               "saved JudgmentLLM #276 original-wave reference")

  anthro <- ref
  anthro$backend <- pin$anthropic_comparative_retry_wait_274
  write_ref(anthro)
  expect_error(coordinate(backend_pin = "anthropic_comparative_retry_wait_274"),
               "saved JudgmentLLM #276 original-wave reference")
  bundle_id <- strrep("a", 64L)
  cut <- list(kind = "pairwise_batch_result_cut", schema_version = 1L, run_id = ref$run_id,
              store = ref$store, source_manifest_sha256 = ref$source_manifest_sha256,
              bundle_id = bundle_id, audit_manifest_sha256 = strrep("b", 64L),
              reader = pairwiseLLM:::probe_backend_identity(previous)$data,
              crosswalk_store = NULL)
  expect_error(verify_pairwise_batch_result_cut(anthro, bundle_id, old),
               "saved JudgmentLLM #276 original-wave reference")
  destination <- file.path(folder, "research")
  expect_error(import_pairwise_batch_results(pairs, executable = old, reference = anthro, result_cut = cut),
               "saved JudgmentLLM #276 original-wave reference")
  expect_error(import_pairwise_batch_results(pairs, executable = old, reference = anthro,
               result_cut = cut, research_dir = destination), "saved JudgmentLLM #276 original-wave reference")
  expect_error(retry_pairwise_batch(anthro, cut, inspect = TRUE, executable = old),
               "saved JudgmentLLM #276 original-wave reference")
  expect_error(retry_pairwise_batch(anthro, cut, executable = old),
               "saved JudgmentLLM #276 original-wave reference")

  write_ref(ref)
  expect_error(coordinate(), "saved JudgmentLLM #276 original-wave reference")
  expect_error(retry_pairwise_batch(ref, cut, inspect = TRUE, executable = current), "original waves only")
  expect_error(retry_pairwise_batch(ref, cut, executable = current), "original waves only")
  expect_error(import_pairwise_batch_results(pairs, executable = current, reference = ref,
               research_dir = destination), "verified named JudgmentLLM #276 original cut")

  # Lower the on-disk envelope without replacing the original seal. A forged
  # smaller limit must not let even the coordinate reader select another pin.
  preparation$ordinary_partition$max_input_bytes <- 4194304L
  jsonlite::write_json(preparation, file.path(directory, "manifest.json"), auto_unbox = TRUE)
  expect_error(import_pairwise_batch_results(pairs, executable = current, reference = ref),
               "audit cut and preparation seal", class = "pairwisellm_unverified_batch_import")
  unlink(receipt_path)
  expect_error(coordinate(), "audit cut and preparation seal",
               class = "pairwisellm_unverified_batch_import")
  expect_false(dir.exists(destination))
  expect_false(file.exists(log))
  expect_length(fixture$events(), 0L)
})

test_that("a combined Anthropic provenance response stops before cut crosswalk publication", {
  folder <- withr::local_tempdir(pattern = "Anthropic provenance scope ")
  fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5",
    console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT_SOURCE"))
  jsonlite::write_json(list(original_wave_requests = 2L),
    file.path(folder, "wave-settings.json"), auto_unbox = TRUE)
  fixture$drive("wave-settings")
  pairs <- fixture$pairs
  ref <- prepare_pairwise_batch(fixture$spec, pairs, "001", file.path(folder, "store"),
                                fixture$console)$reference

  query <- pairwiseLLM:::pairwise_batch_query
  pin <- pairwiseLLM:::read_backend_pin()
  backend <- pairwiseLLM:::pairwise_check_anthropic_batch_backend(fixture$console, pin, ref)$backend
  original <- query(backend, c("results", "provenance"),
                    pairwiseLLM:::pairwise_native_batch_args(ref), ref$run_id)
  expect_identical(original$data$manifest$schema_version, 3L)
  response <- original
  calls <- character()
  local_mocked_bindings(
    pairwise_batch_query = function(backend, command, args, ...) {
      name <- paste(command, collapse = " ")
      if (any(startsWith(args, "--bundle-id="))) name <- paste(name, "for cut")
      calls <<- c(calls, name)
      if (identical(name, "results provenance")) return(response)
      if (!name %in% c("batch status", "batch crosswalk")) stop("unexpected command: ", name)
      query(backend, command, args, ...)
    },
    pairwise_batch_jsonl = function(...) stop("unexpected audit import"),
    pairwise_batch_publish_research = function(...) stop("unexpected research export"),
    .package = "pairwiseLLM"
  )
  for (file in c("jobs.jsonl", "members.jsonl")) {
    response <- original
    files <- response$data$manifest$files
    index <- which(vapply(files, function(entry) identical(entry$name, file), FALSE))
    response$data$manifest$files[[index]]$rows <- files[[index]]$rows + 1L
    calls <- character()
    expect_error(import_pairwise_batch_results(pairs, reference = ref, executable = fixture$console),
                 "original Anthropic jobs and members")
    expect_identical(calls, c("batch status", "batch crosswalk", "results provenance"))
  }
  response <- original
  response$data$manifest$schema_version <- 2L
  calls <- character()
  expect_error(import_pairwise_batch_results(pairs, reference = ref, executable = fixture$console),
               "V3 Anthropic original cut")
  expect_identical(calls, c("batch status", "batch crosswalk", "results provenance"))
  expect_length(fixture$events(), 0L)
})

test_that("the #280 seal extends only the original Anthropic envelope", {
  verify <- pairwiseLLM:::pairwise_verify_anthropic_batch_scope
  role <- "anthropic_comparative_original_waves_640"
  seal <- list(capture = "full", batch_shard_count = 2L, batch_member_count = 641L,
    ordinary_partition = list(schema_version = 1L, max_requests = 640L, max_input_bytes = 33554432L,
                              max_result_source_bytes = 41943040L))
  expect_invisible(verify(seal, role))
  for (limits in list(list(max_requests = 641L), list(max_input_bytes = 33554433L),
                     list(max_result_source_bytes = 41943039L),
                     list(max_result_source_bytes = 41943041L))) {
    expect_error(verify(utils::modifyList(seal, list(ordinary_partition = limits)), role),
                 "sealed ordinary Anthropic")
  }
  for (old_role in c("anthropic_comparative_large_input_waves",
                     "anthropic_comparative_large_input_retry")) {
    expect_error(verify(seal, old_role), "sealed ordinary Anthropic")
  }
  expect_error(verify(utils::modifyList(seal, list(capture = "minimal")), role), "full-capture")
})

test_that("installed #280 splits 641 physical comparisons and reopens original cuts", {
  folder <- withr::local_tempdir(pattern = "Anthropic 640 originals ")
  study <- p4_study_spec(folder, "claude-haiku-5-5")
  count <- 641L
  first <- study$pairs[1:2, ]
  study$pairs <- first[rep(1:2, length.out = count), ]
  study$pairs$pair_uid <- sprintf("synthetic-%04d", seq_len(count))
  study$pairs$source_pair_uid <- c(NA_character_, rep(study$pairs$pair_uid[1L], count - 1L))
  study$pairs$repetition_index <- seq_len(count) - 1L
  fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5", study = study,
    occurrences = count, console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_ORIGINAL_640"),
    source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_ORIGINAL_640_SOURCE"))
  # Activate the wave fixture with the installed wheel's actual count and byte limits.
  writeLines("{}", file.path(folder, "wave-settings.json"))
  withr::local_envvar(c(ANTHROPIC_API_KEY = NA_character_))
  console <- fixture$console
  pairs <- fixture$pairs
  pin <- pairwiseLLM:::read_backend_pin()
  prepared <- prepare_pairwise_batch(fixture$spec, pairs, "001", file.path(folder, "store"), console)
  ref <- prepared$reference
  expect_identical(ref$backend, pin$anthropic_comparative_original_waves_640)
  expect_length(ref$original_shards, 2L)
  shards <- vapply(prepared$crosswalk, `[[`, "", "shard_id")
  expect_identical(shards, rep(unlist(ref$original_shards), c(640L, 1L)))
  directory <- file.path(ref$store, "runs", paste0(openssl::sha256(charToRaw(ref$run_id))))
  manifest <- jsonlite::read_json(file.path(directory, "manifest.json"))
  expected_partition <- list(schema_version = 1L, max_requests = 640L,
    max_input_bytes = 33554432L, max_result_source_bytes = 41943040L)
  expect_identical(manifest$ordinary_partition[names(expected_partition)], expected_partition)
  old <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT")
  if (nzchar(old)) {
    expect_error(pairwise_batch_status(ref, old), "Wrong JudgmentLLM build")
  }
  expect_length(fixture$events(), 0L)

  saved <- file.path(folder, "saved.rds")
  answer <- file.path(folder, "answer.rds")
  state <- list(ref = ref, pairs = pairs)
  key <- "synthetic-anthropic-carrier-alpha-key"
  fresh <- function(code, credential = NULL) {
    saveRDS(state, saved)
    processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "-e", paste(
        "library(pairwiseLLM); a <- commandArgs(TRUE); s <- readRDS(a[1L]);",
        "options(pairwisellm.backend = a[2L]);",
        "saveRDS(tryCatch({", code, "}, error = identity), a[3L])"),
        saved, console, answer),
      env = c(fixture$env, if (!is.null(credential)) c(ANTHROPIC_API_KEY = credential)),
      timeout = 210000L)
    readRDS(answer)
  }
  posts <- function() Filter(function(row) row[1L] == "POST", fixture$events())
  writeLines("after_ordinary_create_binding", fixture$fault)
  expect_s3_class(fresh("submit_pairwise_batch(s$ref, pairs = s$pairs)", key),
                  "pairwisellm_batch_submit_response_lost")
  unlink(fixture$fault)
  expect_length(posts(), 1L)
  before <- fixture$events()
  proof <- fresh("recover_pairwise_batch_receipt(s$ref)")
  expect_identical(proof$reference, ref)
  expect_length(proof$create_proofs, 1L)
  expect_identical(proof$create_proofs[[1L]]$acceptance$shard_id, ref$original_shards[[1L]])
  expect_identical(fixture$events(), before)

  writeLines("after_batch_cursor", fixture$fault)
  expect_s3_class(fresh("collect_pairwise_batch(s$ref, pairs = s$pairs, wait_seconds = 20)", key),
                  "pairwisellm_batch_collection_response_lost")
  unlink(fixture$fault)
  collect <- function(advance) fresh(sprintf(
    paste0("collect_pairwise_batch(s$ref, pairs = s$pairs, wait_seconds = %d, ",
           "advance_waves = %s, progress = FALSE)"), if (advance) 150L else 5L, advance), key)
  partial <- collect(FALSE)
  expect_identical(partial$exit_status, 3L)
  partial_admitted <- count - partial$data$batch$missing_members
  expect_gte(partial_admitted, 1L)
  expect_lte(partial_admitted, 640L)
  expect_length(posts(), 1L)
  named <- function() {
    imported <- import_pairwise_batch_results(pairs, reference = ref, executable = console)
    verify_pairwise_batch_result_cut(ref, imported$provenance$manifest$bundle_id, console)
  }
  state$partial <- named()

  # Even a version/identity probe would execute this marker.
  sentinel <- file.path(folder, "unexpected console")
  marker <- file.path(folder, "console ran")
  writeLines(c("#!/bin/sh", paste("touch", shQuote(marker)), "exit 97"), sentinel)
  Sys.chmod(sentinel, "0700")
  expect_error(retry_pairwise_batch(ref, state$partial, executable = sentinel), "at most 512")
  expect_error(retry_pairwise_batch(ref, state$partial, executable = sentinel, inspect = TRUE),
               "at most 512")
  expect_error(verify_pairwise_batch_result_cut(ref, state$partial$bundle_id, sentinel,
               include_retries = TRUE), "include_retries")
  expect_error(import_pairwise_batch_results(pairs, reference = ref, executable = sentinel,
               research_dir = file.path(folder, "unnamed")), "verified named JudgmentLLM #280")
  expect_false(file.exists(marker))

  expect_identical(collect(TRUE)$exit_status, 0L)
  expect_length(posts(), 2L)
  state$settled <- named()
  expect_false(identical(state$settled$bundle_id, state$partial$bundle_id))
  ledger <- jsonlite::parse_json(fixture$drive("original-post-summary"))
  expect_identical(lengths(lapply(ledger, `[[`, "custom_ids")), c(640L, 1L))
  expect_true(all(vapply(ledger, `[[`, 0L, "bytes") <= 33554432L))
  expect_length(unique(unlist(lapply(ledger, `[[`, "custom_ids"))), count)

  before <- fixture$events()
  cuts <- fresh("
    stopifnot(!nzchar(Sys.getenv('ANTHROPIC_API_KEY')));
    lapply(list(s$partial, s$settled), function(cut) {
      x <- import_pairwise_batch_results(s$pairs, reference = s$ref, result_cut = cut);
      list(scientific = x$scientific, coverage = pairwise_batch_coverage(s$pairs, x),
           usage = pairwise_request_usage(x))
    })")
  if (inherits(cuts, "error")) stop(cuts)
  expect_identical(fixture$events(), before)
  expect_false(file.exists(file.path(folder, "forbidden-io")))
  for (i in seq_along(cuts)) {
    x <- cuts[[i]]
    admitted <- c(partial_admitted, count)[[i]]
    expect_identical(x$scientific[names(pairs)], tibble::as_tibble(pairs))
    accepted <- which(x$scientific$status == "accepted")
    expect_length(accepted, admitted)
    expect_identical(x$scientific$winner_id[accepted],
                     vapply(pairs$presented_order[accepted], `[[`, "", 1L))
    expect_identical(x$scientific$winner_pos[accepted], rep(1L, admitted))
    expect_equal(sum(x$coverage$comparisons$planned), count)
    expect_equal(sum(x$coverage$comparisons$admitted), admitted)
    expect_identical(x$coverage$comparisons$presentation, c("original", "reversed"))
    reversed <- pairs$is_reversal[accepted]
    expect_equal(x$coverage$comparisons$admitted, c(sum(!reversed), sum(reversed)))
    expect_equal(nrow(x$usage), count)
    expect_length(unique(stats::na.omit(x$usage$observation_id)), admitted)
    expect_equal(sum(x$usage$input_tokens, na.rm = TRUE), 7 * admitted)
    expect_equal(sum(x$usage$output_tokens, na.rm = TRUE), 3 * admitted)
  }
  observed <- stats::na.omit(cuts[[1L]]$usage$observation_id)
  expect_true(all(observed %in% cuts[[2L]]$usage$observation_id))
})
