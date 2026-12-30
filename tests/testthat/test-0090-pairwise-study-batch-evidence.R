test_that("the merged Batch planner preserves default targets and large optional envelopes", {
  console <- Sys.getenv("PAIRWISELLM_TEST_STUDY_BATCH")
  skip_if(!nzchar(console), "Use the verified common study Batch console.")
  withr::local_options(list(pairwisellm.backend = console))
  study <- new.env()
  sys.source(system.file("examples", "study-handoff", "native-batch.R", package = "pairwiseLLM",
                         mustWork = TRUE), envir = study)
  root <- withr::local_tempdir()
  summarize <- function(name, ...) {
    prepared <- study$prepare_native_comparisons(file.path(root, name), "openai", ...)
    status <- pairwise_batch_status(prepared$reference)
    expect_length(prepared$pairs$pair_uid, 4L)
    expect_identical(status$data$batch$accepted_jobs, 0L)
    status$data$openai_capacity
  }
  defaults <- summarize("defaults")
  overridden <- summarize("larger", max_job_requests = 25000L, max_job_input_bytes = 134217728L)
  expect_identical(defaults$requested_requests, 5000L)
  expect_identical(defaults$requested_input_bytes, 33554432L)
  expect_identical(overridden$requested_requests, 25000L)
  expect_identical(overridden$requested_input_bytes, 134217728L)
  expect_lte(overridden$request_ceiling_at_token_floor, overridden$max_requests)
})

test_that("study OpenAI and Anthropic named verification only opens an existing crosswalk", {
  store <- withr::local_tempdir()
  bundle_id <- strrep("a", 64L)
  seal <- strrep("b", 64L)
  provider <- "openai"
  queried <- list()
  local_mocked_bindings(
    pairwise_verify_native_batch_reference = function(reference, executable = NULL, deadline = NULL) reference,
    pairwise_is_study_batch = function(...) TRUE,
    pairwise_study_batch_backend = function(...) list(backend = list(),
      pin = list(named_batch_audit_verification_version = 1L, package_payload_sha256 = seal),
      identity = list(named_batch_audit_verification = list(schema_version = 1L,
        audit_schema_versions = list(2L, 3L)))),
    pairwise_batch_source_manifest = function(...) list(manifest = list(
      generation = list(provider = provider), batch_member_count = 3L)),
    pairwise_verify_native_batch_manifest = function(...) invisible(NULL),
    pairwise_batch_query = function(backend, command, ...) {
      queried[[length(queried) + 1L]] <<- command
      stop("The named cut has no existing crosswalk.")
    }
  )
  for (route in c("openai", "anthropic")) {
    provider <- route
    ref <- list(store = store, run_id = "original-run", source_manifest_sha256 = seal)
    expect_error(verify_pairwise_batch_result_cut(ref, bundle_id), "no existing crosswalk")
  }
  expect_identical(queried, rep(list(c("batch", "result-cut")), 2L))
  expect_length(list.files(store, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("the installed reader leaves a missing named crosswalk absent", {
  console <- Sys.getenv("PAIRWISELLM_TEST_STUDY_BATCH")
  skip_if(!nzchar(console), "Use the verified common study Batch console.")
  withr::local_options(list(pairwisellm.backend = console))
  study <- new.env()
  sys.source(system.file("examples", "study-handoff", "native-batch.R", package = "pairwiseLLM",
                         mustWork = TRUE), envir = study)
  root <- withr::local_tempdir()
  backend <- pairwisellm_backend()
  for (provider in c("openai", "anthropic")) {
    prepared <- study$prepare_native_comparisons(file.path(root, provider), provider)
    ref <- prepared$reference
    report <- pairwise_batch_query(backend, c("results", "provenance"),
      pairwise_native_batch_args(ref), ref$run_id)
    bundle_id <- report$data$manifest$bundle_id
    published <- pairwise_open_study_cut(ref, console, bundle_id, prepare_crosswalk = TRUE)
    expect_true(file.remove(published$crosswalk_path))
    files <- function() list.files(ref$store, all.files = TRUE, recursive = TRUE, no.. = TRUE)
    before <- files()
    expect_error(verify_pairwise_batch_result_cut(ref, bundle_id), class = "pairwisellm_backend_command_error")
    expect_identical(files(), before)
    pairwise_open_study_cut(ref, console, bundle_id, prepare_crosswalk = TRUE)
    after <- files()
    expect_identical(verify_pairwise_batch_result_cut(ref, bundle_id), published$reference)
    expect_identical(files(), after)
  }
})

test_that("installed Gemini named verification and import require the retained external crosswalk", {
  console <- Sys.getenv("PAIRWISELLM_TEST_STUDY_BATCH")
  skip_if(!nzchar(console), "Use the verified common study Batch console.")
  withr::local_options(list(pairwisellm.backend = console))
  study <- new.env()
  sys.source(system.file("examples", "study-handoff", "native-batch.R", package = "pairwiseLLM",
                         mustWork = TRUE), envir = study)
  root <- withr::local_tempdir()
  external <- withr::local_tempdir()
  prepared <- study$prepare_native_comparisons(file.path(root, "gemini"), "gemini")
  ref <- prepared$reference
  backend <- pairwisellm_backend()
  report <- pairwise_batch_query(backend, c("results", "provenance"),
    pairwise_native_batch_args(ref), ref$run_id)
  bundle_id <- report$data$manifest$bundle_id
  verify <- function() verify_pairwise_batch_result_cut(ref, bundle_id, crosswalk_store = external)
  files <- function() list.files(external, all.files = TRUE, recursive = TRUE, no.. = TRUE)
  expect_error(verify_pairwise_batch_result_cut(ref, bundle_id, crosswalk_store = dirname(ref$store)),
               class = "pairwisellm_invalid_spec")
  expect_error(verify(), class = "pairwisellm_unverified_batch_import")
  expect_length(files(), 0L)
  published <- pairwise_open_study_cut(ref, console, bundle_id, crosswalk_store = external,
                                       prepare_crosswalk = TRUE)
  expect_identical(verify(), published$reference)
  reopen <- function() import_pairwise_batch_results(prepared$pairs, reference = ref,
                                                     result_cut = published$reference)
  expect_identical(reopen()$scientific$pair_uid, prepared$pairs$pair_uid)
  path <- published$crosswalk_path
  writeLines("corrupted", path)
  expect_error(reopen(), class = "pairwisellm_unverified_batch_import")
  expect_identical(readLines(path), "corrupted")
  expect_true(file.remove(path))
  expect_error(reopen(), class = "pairwisellm_unverified_batch_import")
  expect_length(files(), 0L)
})

test_that("OpenAI absence requires both verified result sources to be closed", {
  key <- strrep("a", 64L)
  submission <- "job-submission"
  output <- strrep("b", 64L)
  error <- strrep("c", 64L)
  fact <- function(kind, record, entity_id = key) list(schema_version = 1L, kind = kind,
    record = record, entity_id = entity_id, receipt_sha256 = key)
  ready <- function(role, id, job = submission) list(record_type = "openai_batch_ready_v1",
    submission_id = job, source_id = id, role = role)
  eof <- function(id, job = submission) fact("cursor", list(submission_id = job,
    source_id = id, exhausted = TRUE))
  output_ready <- ready("output", output)
  error_ready <- ready("error", error)
  terminal <- fact("status", list(submission_id = submission, state = "completed"))
  link <- list(attempt_id = "attempt-1", request_uid = "request-1", pair_uid = "pair-1",
    member_key = key, shard_id = "shard-1", attempt_number = 1L, task_id = "task-1")
  fixture <- list(crosswalk = list(link), audit = list(members = list(list(preparation = link, result_ids = list())),
    jobs = list(list(preparation = list(shard_id = link$shard_id), submission_id = submission)),
    results = tibble::tibble(attempt_id = character(), disposition = character(), record = list())),
    provenance = list(manifest = list(schema_version = 2L, cut = list(fact_high_water_mark = 10L))))
  outcome <- function(...) {
    controls <- list(terminal, fact("cursor", output_ready), eof(output), ...)
    fixture$audit$controls <- Map(function(row, i) c(row, list(fact_seq = i)),
                                 controls, seq_along(controls))
    pairwise_study_attempt_outcomes(fixture, list(), tempdir())$outcome
  }
  expect_identical(outcome(fact("cursor", error_ready), eof(error)), "missing_result")
  expect_identical(outcome(fact("cursor", list(record_type = "openai_batch_absent_v1", ready = error_ready))),
                   "missing_result")
  expect_identical(outcome(fact("cursor", error_ready)), "incomplete_collection")
  expect_identical(outcome(fact("cursor", error_ready), eof(error, "another-job")), "incomplete_collection")
  expect_identical(outcome(fact("cursor", error_ready), eof(error),
    fact("withheld", list(code = "unsafe_evidence"), paste0(error, ":0"))), "incomplete_collection")
  conflict <- list(schema_version = 1L, code = "conflicting_terminal")
  expect_identical(outcome(fact("cursor", error_ready), eof(error),
    fact("conflict", conflict, submission)), "unresolved")
  expect_identical(outcome(fact("cursor", error_ready), eof(error),
    fact("conflict", conflict, "another-job")), "missing_result")
  fixture$audit$members[[1L]]$result_ids <- list("result-1")
  fixture$audit$results <- tibble::tibble(attempt_id = link$attempt_id,
    disposition = "selected", record = list(list(status = "ok")))
  expect_identical(outcome(fact("cursor", error_ready), eof(error),
    fact("conflict", conflict, submission)), "successful")
})

test_that("Anthropic absence is unverified when the exhausted source has a withheld position", {
  key <- strrep("a", 64)
  submission <- strrep("b", 64)
  source <- strrep("c", 64)
  fact <- function(n, entity, kind, record) {
    list(schema_version = 1L, fact_seq = n, entity_id = entity,
      kind = kind, receipt_sha256 = key, record = record)
  }
  link <- list(attempt_id = "attempt-1", request_uid = "request-1", pair_uid = "pair-1",
    member_key = key, shard_id = "shard-1", attempt_number = 1L, task_id = "task-1")
  job <- list(preparation = list(shard_id = link$shard_id))
  fixture <- list(crosswalk = list(link), audit = list(
    members = list(list(preparation = link, result_ids = list())), jobs = list(job),
    controls = list(), results = tibble::tibble(attempt_id = character(),
      disposition = character(), record = list())),
    provenance = list(manifest = list(schema_version = 3L, cut = list(fact_high_water_mark = 4L))))
  send <- list(list(shard_id = link$shard_id, kind = "create", outcome = "unresolved"))
  expect_identical(pairwise_study_attempt_outcomes(fixture, send, tempdir())$outcome,
    "uncertain_acceptance")
  send[[1L]]$outcome <- "not_accepted"
  expect_identical(pairwise_study_attempt_outcomes(fixture, send, tempdir())$outcome, "pending")

  fixture$audit$jobs[[1L]]$submission_id <- submission
  fixture$audit$controls <- list(
    fact(1L, submission, "status", list(submission_id = submission, state = "completed")),
    fact(2L, source, "cursor", list(submission_id = submission, source_id = source, exhausted = TRUE))
  )
  expect_identical(pairwise_study_attempt_outcomes(fixture, list(), tempdir())$outcome, "missing_result")

  withheld <- list(schema_version = 1L, code = "unsafe_evidence")
  fixture$audit$controls[[3L]] <- fact(3L, paste0(source, ":0"), "withheld", withheld)
  expect_identical(pairwise_study_attempt_outcomes(fixture, list(), tempdir())$outcome, "incomplete_collection")
  fixture$audit$controls[[3L]]$entity_id <- paste0(strrep("d", 64), ":0")
  expect_identical(pairwise_study_attempt_outcomes(fixture, list(), tempdir())$outcome, "missing_result")
})

test_that("Anthropic cancellation codes require matching evidence kind and member", {
  key <- strrep("a", 64)
  link <- list(member_key = key)
  evidence <- list(kind = "confirmed_cancellation", member_key = key,
    usage = list(provider = "anthropic"), provider_result = "canceled")
  code <- function() pairwise_study_provider_code(evidence, link, tempdir())
  expect_identical(code(), "canceled")
  evidence$kind <- "provider_error"
  expect_identical(code(), NA_character_)
  evidence$provider_result <- "expired"
  expect_identical(code(), "expired")
  evidence$member_key <- strrep("b", 64)
  expect_identical(code(), NA_character_)
})

test_that("original-only recovery binds retained and projected totals across pages", {
  code <- "original_wave_create_recovery_required"
  report <- list(status = "partial", data = list(
    batch = list(jobs = 2L, accepted_jobs = 0L, recovery_required = TRUE),
    original_jobs = list(list(acceptance = list(submission_id = "retained"))),
    anthropic_capacity = list(original_job_count = 2L, accepted_original_jobs = 1L),
    collection = list(codes = list(code))))
  check <- function(x = report) pairwise_study_original_audit(NULL, NULL, x)
  expect_null(check())
  missing_code <- report
  missing_code$data$collection$codes <- list()
  expect_error(check(missing_code), "owned original Anthropic")
  inconsistent <- report
  inconsistent$data$batch$recovery_required <- FALSE
  expect_error(check(inconsistent), "owned original Anthropic")
  inconsistent <- report
  inconsistent$status <- "ok"
  expect_error(check(inconsistent), "owned original Anthropic")
  inconsistent <- report
  inconsistent$data$original_audit <- list(bundle_id = "earlier")
  expect_error(check(inconsistent), "owned original Anthropic")

  # All retained acceptances may sit on another page.
  report$data$original_jobs <- list(list(state = "capacity_waiting"))
  expect_null(check())
  inconsistent <- report
  inconsistent$data$anthropic_capacity$accepted_original_jobs <- 2L
  expect_error(check(inconsistent), "owned original Anthropic")
  inconsistent <- report
  inconsistent$data$batch$accepted_jobs <- 1L
  expect_error(check(inconsistent), "owned original Anthropic")
})

test_that("the original-only cut matches the owned audit digest and every visible receipt", {
  bundle <- strrep("a", 64)
  digest <- strrep("b", 64)
  cut <- list(scope = "original", bundle_id = bundle)
  audited <- list(
    list(shard_id = "shard-1", submission_id = "submission-1", remote_id = "accepted-1"),
    list(shard_id = "shard-2", submission_id = "submission-2", remote_id = "accepted-2"))
  local_mocked_bindings(
    pairwise_open_study_cut = function(ref, executable, bundle_id, digest, prepare_crosswalk, ...) {
      expect_identical(bundle_id, bundle)
      expect_identical(digest, strrep("b", 64))
      expect_true(prepare_crosswalk)
      list(reference = cut)
    },
    pairwise_batch_jsonl = function(...) audited
  )
  proof <- list(submission_id = "submission-1", create_receipt = list(remote_id = "accepted-1"))
  report <- list(status = "ok", data = list(
    batch = list(jobs = 2L, accepted_jobs = 2L),
    original_jobs = list(list(shard_id = "shard-1", acceptance = proof)),
    anthropic_capacity = list(original_job_count = 2L, accepted_original_jobs = 2L),
    original_audit = list(schema_version = 1L, bundle_id = bundle, audit_manifest_sha256 = digest)))
  verify <- function() pairwise_study_original_audit(NULL, list(executable = "backend"), report)
  expect_identical(verify(), cut)
  audited[[1L]]$remote_id <- "substituted"
  expect_error(verify(), "owned original Anthropic")
})

test_that("Gemini candidate output limits do not suppress verified outcomes", {
  ref <- list(kind = pairwise_native_batch_routes$gemini$kind, store = tempdir(), run_id = "run-1")
  cut <- list(scope = "original")
  outcomes <- tibble::tibble(pair_uid = "pair-1", attempt_number = 1L, request_uid = "req-1",
    attempt_id = "attempt-1", submission_id = "job-1", job_error_code = NA_integer_,
    outcome = "terminal_failure", provider_code = "13")
  local_mocked_bindings(
    pairwise_verify_native_batch_reference = function(reference, executable = NULL, deadline = NULL) reference,
    pairwise_is_study_batch = function(...) TRUE,
    import_pairwise_batch_results = function(...) {
      list(result_cut = cut, scientific = tibble::tibble(pair_uid = "pair-1"),
        model = tibble::tibble(pair_uid = character()))
    },
    pairwise_batch_jsonl = function(...) list(),
    pairwise_study_attempt_outcomes = function(...) outcomes,
    pairwise_batch_query = function(backend, command, args, ...) {
      expect_identical(args, c("--bundle-id=bundle", "--inspect"))
      stop(errorCondition("bounded output", class = "pairwisellm_backend_output_limit", stream = "stdout"))
    },
    retry_pairwise_batch = function(...) pairwise_study_gemini_retry_inspection(
      NULL, "--bundle-id=bundle", ref, cut, list(), 5)
  )
  report <- inspect_pairwise_batch(NULL, ref)
  expect_identical(report$attempts$outcome, "terminal_failure")
  expect_identical(report$attempts$provider_code, "13")
  expect_false(report$attempts$retry_eligible)
  expect_true(is.na(report$attempts$retry_candidate))
  expect_identical(report$attempts$retry_reason, "backend_inspection_output_limit")
  expect_false(report$comparisons$admitted)
})

test_that("screened terminal evidence adds diagnostics without changing occurrence outcomes", {
  ref <- list(kind = pairwise_native_batch_routes$gemini$kind, store = withr::local_tempdir(),
    run_id = "001", backend = list(terminal_outcomes_version = 1L))
  cut <- list(scope = "original")
  links <- lapply(1:5, function(i) list(attempt_id = paste0("attempt-", i),
    request_uid = paste0("request-00", i), member_key = strrep(as.character(i), 64L)))
  links[[5L]]$request_uid <- links[[3L]]$request_uid
  attempts <- tibble::tibble(pair_uid = c("forward", "reverse", "repeat", "pending", "repeat"),
    attempt_number = c(1L, 1L, 1L, 1L, 2L), request_uid = vapply(links, `[[`, "", "request_uid"),
    attempt_id = vapply(links, `[[`, "", "attempt_id"),
    submission_id = c(rep("job-1", 3L), NA_character_, "job-2"), job_error_code = NA_integer_,
    outcome = c("terminal_failure", "terminal_failure", "unresolved", "pending", "successful"))
  diagnostic <- function(i, code, label) c(links[[i]], list(outcome = "provider_error",
    provider_code = code, provider_message = NULL, provider_reason = NULL, judgmentllm_diagnostic = label))
  evidence <- list(provider = "gemini", rows = list(diagnostic(2L, 14L, "UNAVAILABLE (14)"),
    diagnostic(1L, 13L, "INTERNAL (13)")))
  local_mocked_bindings(
    pairwise_verify_native_batch_reference = function(reference, executable = NULL, deadline = NULL) reference,
    pairwise_is_study_batch = function(...) TRUE,
    import_pairwise_batch_results = function(...) list(result_cut = cut, crosswalk = links,
      scientific = tibble::tibble(pair_uid = attempts$pair_uid[1:4], status = c("errored", "errored", "unresolved", "missing")),
      model = tibble::tibble(pair_uid = "repeat")),
    pairwise_batch_jsonl = function(...) list(),
    pairwise_study_attempt_outcomes = function(..., legacy_codes) {
      expect_false(legacy_codes)
      attempts
    },
    pairwise_study_batch_backend = function(...) list(backend = list()),
    pairwise_read_terminal_outcomes = function(...) evidence,
    retry_pairwise_batch = function(reference, cut, inspect, ...) {
      expect_true(inspect)
      list(request_uid = attempts$request_uid[1:2], provider_code = c(15L, 16L),
        reason = rep("provider_candidate", 2), eligible = rep(TRUE, 2), dispatch_ready = rep(FALSE, 2))
    }
  )
  inspected <- inspect_pairwise_batch(NULL, ref)
  expect_identical(inspected$attempts$pair_uid, attempts$pair_uid)
  expect_identical(inspected$attempts$outcome, attempts$outcome)
  expect_identical(inspected$attempts$provider_code, c(13L, 14L, rep(NA_integer_, 3L)))
  expect_identical(inspected$attempts$judgmentllm_diagnostic,
    c("INTERNAL (13)", "UNAVAILABLE (14)", rep(NA_character_, 3L)))
  expect_true(all(is.na(inspected$attempts$provider_message)))
  expect_identical(inspected$comparisons$status, c("errored", "errored", "unresolved", "missing"))
  expect_identical(inspected$comparisons$latest_attempt_id, attempts$attempt_id[c(1, 2, 5, 4)])
  expect_true(all(inspected$attempts$retry_eligible == FALSE))

  expect_identical(pairwise_join_terminal_outcomes(attempts, links,
    list(provider = "gemini", rows = list()))$provider_code, rep(NA_integer_, 5L))
  for (field in c("member_key", "request_uid", "attempt_id")) {
    changed <- evidence
    changed$rows[[1L]][[field]] <- "unrelated"
    expect_error(pairwise_join_terminal_outcomes(attempts, links, changed), "outcome identities")
  }
  changed <- evidence
  changed$rows <- c(changed$rows, changed$rows[1L])
  expect_error(pairwise_join_terminal_outcomes(attempts, links, changed), "outcome identities")
  changed$rows <- list(diagnostic(5L, 13L, "INTERNAL (13)"))
  expect_error(pairwise_join_terminal_outcomes(attempts, links, changed), "outcome identities")
})

test_that("the terminal reader binds the exact named cut before reading screened JSONL", {
  ref <- list(run_id = "001", store = withr::local_tempdir(), source_manifest_sha256 = strrep("a", 64L))
  cut <- list(bundle_id = strrep("b", 64L), audit_manifest_sha256 = strrep("c", 64L))
  manifest <- list(run_id = ref$run_id, bundle_id = cut$bundle_id, schema_version = 5L,
    cut = list(schema_version = 1L, source_manifest_sha256 = ref$source_manifest_sha256,
               result_high_water_mark = 3L))
  provider <- "gemini"
  row <- list(schema_version = 1L, request_uid = "request-001", attempt_id = "attempt-002",
    member_key = strrep("d", 64L), outcome = "provider_error", provider_code = 13L,
    provider_reason = NULL, provider_message = NULL, judgmentllm_diagnostic = "INTERNAL (13)")
  rows <- list(row)
  edit <- function(x) x
  corrupt <- FALSE
  exit_status <- 0L
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    expect_identical(head(args, 2L), c("batch", "terminal-outcomes"))
    args <- args[-(1:2)]
    expect_identical(args[-length(args)], c(pairwise_native_batch_args(ref),
      paste0("--source-manifest-sha256=", ref$source_manifest_sha256),
      paste0("--bundle-id=", cut$bundle_id), paste0("--audit-manifest-sha256=", cut$audit_manifest_sha256)))
    destination <- sub("^--destination=", "", tail(args, 1L))
    expect_true(dir.exists(destination))
    expect_false(startsWith(destination, paste0(ref$store, "/")))
    bytes <- charToRaw(paste(vapply(rows, pairwise_jsonl_line, ""), collapse = ""))
    digest <- paste0(openssl::sha256(bytes))
    relative <- paste0("objects/", substr(digest, 1L, 2L), "/", digest)
    path <- paste0(destination, "/", relative)
    dir.create(dirname(path), recursive = TRUE)
    if (corrupt) bytes[2L] <- charToRaw(" ")
    writeBin(bytes, path)
    report <- list(schema_version = read_backend_pin()$schemas$control_envelope,
      command = "batch", status = "ok", run_id = ref$run_id, run_status = NULL, error = NULL,
      artifacts = list(terminal_outcomes = path), data = list(
      terminal_outcomes_version = 1L, row_schema = "batch-terminal-outcome-v1", provider = provider,
      bundle_id = cut$bundle_id, audit_manifest_sha256 = cut$audit_manifest_sha256, cut = manifest$cut,
      row_count = length(rows), file = list(schema_version = 1L, media_type = "application/x-ndjson",
        sha256 = digest, relative_path = relative, byte_length = length(bytes))))
    list(status = exit_status, stdout = pairwise_jsonl_line(edit(report)))
  })
  read <- function() pairwise_read_terminal_outcomes(list(), ref, cut, manifest)
  expect_identical(read()$rows, rows)
  exit_status <- 1L
  expect_error(read(), class = "pairwisellm_backend_command_error")
  exit_status <- 0L
  edit <- function(report) {
    report$run_id <- "002"
    report
  }
  expect_error(read(), "run identity")
  for (field in c("terminal_outcomes_version", "bundle_id", "audit_manifest_sha256", "row_count")) {
    edit <- function(report) {
      report$data[[field]] <- "different"
      report
    }
    expect_error(read(), "screened terminal outcomes")
  }
  edit <- function(report) {
    report$data$cut$result_high_water_mark <- 4L
    report
  }
  expect_error(read(), "screened terminal outcomes")
  for (field in c("relative_path", "byte_length")) {
    edit <- function(report) {
      report$data$file[[field]] <- if (field == "byte_length") 10L else "elsewhere"
      report
    }
    expect_error(read(), "screened terminal outcomes")
  }
  edit <- identity
  corrupt <- TRUE
  expect_error(read(), "screened terminal outcomes")
  corrupt <- FALSE
  rows <- list()
  expect_identical(read()$rows, list())
  rows <- list(row)
  rows[[1L]]$provider_code <- "13"
  expect_error(read(), "screened terminal outcomes")
  rows[[1L]]$provider_code <- "batch_expired"
  rows[[1L]]["judgmentllm_diagnostic"] <- list(NULL)
  manifest$schema_version <- 2L
  provider <- "openai"
  expect_identical(read()$rows[[1L]]$provider_code, "batch_expired")
  rows[[1L]]$provider_code <- "api_error"
  rows[[1L]]$provider_reason <- "errored"
  manifest$schema_version <- 3L
  provider <- "anthropic"
  expect_identical(read()$rows[[1L]]$provider_reason, "errored")
  rows[[1L]]$provider_reason <- list("errored")
  expect_error(read(), "screened terminal outcomes")
  rows[[1L]]$provider_reason <- "errored"
  rows[[1L]]$provider_message <- "provider text"
  expect_error(read(), "screened terminal outcomes")
})

test_that("common OpenAI and Messages previews verify offline cache metadata", {
  console <- Sys.getenv("PAIRWISELLM_TEST_STUDY_BATCH")
  skip_if(!nzchar(console), "Use the verified common study console and pinned provider SDKs.")
  withr::local_options(list(pairwisellm.backend = console))
  root <- withr::local_tempdir()
  criteria <- data.frame(trait_id = "01", name = "Evidence", description = "Prefer concrete support.")
  essays <- write_pairwise_responses(data.frame(item_id = c("001", "007"),
    text = c("Keep the park for children.", "The town needs another open space.")),
    file.path(root, "writing.jsonl"))
  pairs <- make_pairwise_batch_schedule(data.frame(ID1 = "001", ID2 = "007"), criteria,
                                       repetitions = 2L, include_reversals = TRUE)
  schedule <- write_pairwise_pairs(pairs, file.path(root, "pairs.jsonl"))
  for (provider in c("openai", "anthropic")) {
    route <- switch(provider, openai = c("responses", "gpt-6-luna", "openai.responses.text.format"),
      anthropic = c("messages", "claude-haiku-5-5", "anthropic.messages.output_config.format"))
    spec <- pairwise_spec(provider, route[1], route[2], essays, criteria, pairs = schedule,
      prompt = pairwise_prompt(preset = "pairwise_forced_choice", structured_output = "native",
        native_mechanism = route[3], cache_breakpoints = list(list(after = "output_instructions"))),
      generation = pairwise_generation(max_output_tokens = 2048L),
      execution = pairwise_execution(mode = "batch_native", grouping = "independent",
        explanations = FALSE, cache_policy = "explicit"), allow_ties = FALSE, capture = "full")
    preview <- preview_pairwise(spec, pairs$pair_uid[[2L]], prepared = TRUE)
    entry <- preview$data$requests[[1L]]
    expect_identical(preview$data$availability, "exact")
    expect_identical(entry$cache$qualification, "offline_candidate")
    expect_identical(entry$batch_choice$original_order, as.list(pairs$original_order[[2L]]))
    expect_identical(entry$batch_choice$presented_order, as.list(pairs$presented_order[[2L]]))
    expect_identical(entry$cache$prefixes[[1L]]$matching_requests, 4L)
    prepared <- prepare_pairwise_batch(spec, pairs, "explicit", file.path(root, provider),
                                       max_job_requests = 2L)
    expect_identical(prepared$data$batch$accepted_jobs, 0L)
    expect_identical(prepared$data$batch$jobs, 2L)
    reopened <- pairwise_batch_status(prepared$reference)
    expect_identical(reopened$data$source_manifest_sha256, prepared$reference$source_manifest_sha256)
    expect_error(submit_pairwise_batch(prepared$reference), "Provider operations require separate qualification")

    spec$execution$cache_policy <- "off"
    spec$prompt$cache_breakpoints <- NULL
    ordinary <- preview_pairwise(spec, pairs$pair_uid[[2L]], prepared = TRUE)
    ordinary_entry <- ordinary$data$requests[[1L]]
    expect_null(ordinary_entry$cache)
    expect_identical(ordinary_entry$body, jsonlite::parse_json(ordinary_entry$payload_text))
    if (provider == "openai") {
      expect_identical(ordinary_entry$body$prompt_cache_options, list(mode = "explicit"))
      expect_null(ordinary_entry$body$input[[1L]]$content[[1L]]$prompt_cache_breakpoint)
    }
    expect_identical(ordinary_entry$batch_choice$presented_order, as.list(pairs$presented_order[[2L]]))
  }
})


test_that("a terminal Gemini job without a File remains distinct from member failure or an uncertain send", {
  ids <- c("job-failed", "job-cancelled", "job-source", "job-running", "job-unknown")
  key <- strrep("a", 64L)
  link <- function(id, i) list(attempt_id = paste0("attempt-", i), request_uid = paste0("request-", i),
    pair_uid = paste0("pair-", i), member_key = paste0(key, i), shard_id = id,
    attempt_number = 1L, task_id = paste0("task-", i))
  links <- Map(link, ids, seq_along(ids))
  jobs <- lapply(ids, function(id) list(preparation = list(shard_id = id),
    submission_id = if (id != "job-unknown") id))
  fact <- function(i, state, output = NULL, code = NULL) list(schema_version = 1L, fact_seq = i,
    kind = "status", entity_id = ids[[i]], receipt_sha256 = key,
    record = list(record_type = "gemini_study_batch_job_v1", submission_id = ids[[i]],
                  state = state, output_file_id = output, error_code = code))
  fixture <- list(crosswalk = links, audit = list(
    members = lapply(links, function(x) list(preparation = x, result_ids = list())),
    jobs = jobs,
    controls = list(fact(1L, "failed", code = 13L), fact(2L, "cancelled"),
                    fact(3L, "failed", "output-file"), fact(4L, "running")),
    results = tibble::tibble(attempt_id = character(), disposition = character(), record = list())),
    provenance = list(manifest = list(schema_version = 5L, cut = list(fact_high_water_mark = 4L))))
  sends <- list(list(shard_id = "job-unknown", kind = "create", outcome = "unresolved"))
  report <- pairwise_study_attempt_outcomes(fixture, sends, tempdir())
  expect_identical(report$outcome, c("terminal_job_failure", "terminal_job_failure",
    "incomplete_collection", "pending", "uncertain_acceptance"))
  expect_identical(report$job_error_code, c(13L, rep(NA_integer_, 4L)))
  expect_true(all(is.na(report$normalized_outcome)))
  for (invalid in list("13", 0L, 17L)) {
    fixture$audit$controls[[1L]] <- fact(1L, "failed", code = invalid)
    expect_error(pairwise_study_attempt_outcomes(fixture, sends, tempdir()),
                 "Gemini Batch Job error code", class = "pairwisellm_unverified_batch_import")
  }
})

test_that("comparative Batch inspection separates failed jobs, member results and unresolved attempts", {
  criteria <- data.frame(trait_id = "01", name = "Evidence", description = "Prefer a specific reason.")
  pairs <- make_pairwise_batch_schedule(data.frame(ID1 = "001", ID2 = "007"), criteria,
                                       repetitions = 4L, include_reversals = TRUE)
  schedule <- pairwise_batch_schedule(pairs)
  seal <- strrep("a", 64L)
  commitment <- pairwise_batch_schedule_commitment(schedule)
  ref <- list(kind = pairwise_native_batch_routes$gemini$kind, store = withr::local_tempdir(),
    run_id = "gemini-mixed", source_manifest_sha256 = seal, schedule_sha256 = commitment$sha256,
    backend = read_backend_pin()$managed_study_backend)
  cut <- c(list(kind = "pairwise_batch_result_cut", schema_version = 1L, scope = "original",
    bundle_id = strrep("b", 64L), audit_manifest_sha256 = strrep("c", 64L), reader = ref$backend,
    crosswalk_store = NULL), ref[c("run_id", "store", "source_manifest_sha256")])
  shards <- c("failed", "failed", "results", "results", "pending", "incomplete", "uncertain", "disputed")
  make_link <- function(pair, i) c(pair[c("pair_uid", "pair_id", "trait_id", "original_order", "presented_order")],
    list(task_id = paste0("task-", i), request_uid = paste0("request-", i), attempt_id = paste0("attempt-", i),
      attempt_number = 1L, member_key = strrep(i, 64L), shard_id = shards[[i]]))
  links <- Map(make_link, schedule, seq_along(schedule))
  members <- lapply(seq_along(links), function(i) {
    list(preparation = c(links[[i]], list(run_id = ref$run_id)),
         result_ids = if (i %in% 3:4) list(i - 2L) else list())
  })
  submission <- function(shard) paste0("submission-", shard)
  jobs <- lapply(unique(shards), function(shard) {
    list(preparation = list(shard_id = shard, run_id = ref$run_id),
         submission_id = if (!shard %in% c("pending", "uncertain")) submission(shard))
  })
  fact <- function(i, shard, kind, record) list(schema_version = 1L, fact_seq = i,
    kind = kind, entity_id = submission(shard), receipt_sha256 = seal, record = record)
  status <- function(i, shard, state, code = NULL) fact(i, shard, "status",
    list(record_type = "gemini_study_batch_job_v1", submission_id = submission(shard),
         state = state, error_code = code, output_file = if (state == "completed") paste0("files/", shard)))
  controls <- list(status(1L, "failed", "failed", 1L), status(2L, "results", "completed"),
    status(3L, "incomplete", "completed"), status(4L, "disputed", "cancelled", 14L),
    fact(5L, "disputed", "conflict", list(schema_version = 1L, code = "conflicting_terminal")))
  row <- function(i, state, winner = NULL) c(schedule[[i]], links[[i]][c("task_id", "request_uid", "attempt_id")],
    list(task_kind = "pairwise", run_id = ref$run_id, manifest_sha256 = seal, mode = "batch_native",
         status = state, winner_id = winner, tie = FALSE, allow_ties = FALSE))
  audit_files <- list("jobs.jsonl" = jobs, "members.jsonl" = members, "controls.jsonl" = controls,
    "results.jsonl" = list(row(3L, "complete", "001"), row(4L, "errored")),
    "operations.jsonl" = list(list(intent = list(shard_id = "uncertain", kind = "create"),
                                   receipt = list(outcome = "unresolved"))))
  source <- list(native_comparative = TRUE, execution = list(cache_policy = "off"),
    sources = list(list(role = "pair", schema_version = 1L, format = "jsonl", record_count = length(schedule),
      raw_sha256 = commitment$sha256, byte_length = commitment$byte_length)))
  crosswalk <- list(crosswalk_version = 1L, presentation_version = 2L,
                    source_manifest_sha256 = seal, rows = links)
  backend <- list(executable = "offline-fixture", schemas = list(batch_crosswalk = 1L, normalized_result = 1L))
  inspected <- 0L
  opened <- list(reference = cut, crosswalk_rows = crosswalk, backend = backend,
    bundle = list(run_directory = ref$store,
      manifest = list(schema_version = 5L, cut = list(result_high_water_mark = 2L, fact_high_water_mark = 5L))))
  local_mocked_bindings(
    pairwise_read_native_batch_ref = function(...) ref,
    pairwise_study_batch_backend = function(...) list(backend = backend),
    pairwise_publish_study_cut = function(..., open_cut = FALSE) {
      if (open_cut) opened else cut
    },
    pairwise_open_batch_result_cut = function(...) opened,
    pairwise_batch_source_manifest = function(...) list(manifest = source),
    pairwise_verify_native_batch_manifest = function(...) invisible(NULL),
    pairwise_verify_native_batch_crosswalk = function(...) invisible(NULL),
    pairwise_batch_jsonl = function(bundle, name, research_path = NULL, project = identity, ...) {
      lapply(audit_files[[name]], project)
    },
    pairwise_read_terminal_outcomes = function(...) list(provider = "gemini", rows = list(c(
      links[[4L]][c("attempt_id", "request_uid", "member_key")],
      list(outcome = "provider_error", provider_code = 13L)))),
    run_backend_process = function(executable, args, ...) {
      expect_identical(args, "--capabilities")
      list(status = 0L, stdout = '["batch-retry-request-uid-file-v1"]')
    },
    pairwise_study_gemini_retry_inspection = function(...) {
      inspected <<- inspected + 1L
      tibble::tibble(request_uid = "request-4", reason = "provider_candidate", eligible = TRUE, dispatch_ready = FALSE)
    }
  )
  ordinary <- import_pairwise_batch_results(pairs, reference = ref, result_cut = cut, progress = FALSE)
  expect_identical(inspected, 0L)
  expect_identical(ordinary$scientific$status[1:4], c("missing", "missing", "accepted", "errored"))
  expect_message(report <- inspect_pairwise_batch(pairs, ref, quiet = FALSE),
                 "Terminal jobs without verified member outcomes total 1 and affect 2 physical attempts", fixed = TRUE)
  expect_identical(report$result_cut, cut)
  expect_identical(report$attempts$outcome, c("terminal_job_failure", "terminal_job_failure", "successful",
    "terminal_failure", "pending", "incomplete_collection", "uncertain_acceptance", "unresolved"))
  expect_identical(report$attempts$job_error_code, c(1L, 1L, rep(NA_integer_, 6L)))
  expect_identical(report$attempts$provider_code, c(rep(NA_integer_, 3L), 13L, rep(NA_integer_, 4L)))
  expect_true(all(is.na(report$attempts$normalized_outcome[1:2])))
  expect_true(all(is.na(report$attempts$retry_candidate[1:2])))
  expect_true(report$attempts$retry_candidate[[4L]])
  expect_false(any(report$attempts$retry_eligible))
  expect_identical(report$attempts$retry_reason[1:2], rep("job_failed_without_verified_member_outcome", 2L))
  expect_identical(report$attempts$retry_reason[[4L]], "provider_qualification_required")
  expect_identical(report$comparisons$job_error_code, report$attempts$job_error_code)
  expect_identical(report$comparisons$status[1:4], c("missing", "missing", "accepted", "errored"))
  expect_identical(report$comparisons$winner_id, c(NA_character_, NA_character_, "001", rep(NA_character_, 5L)))
  expect_identical(report$comparisons$admitted, seq_len(8L) == 3L)
  expect_identical(as.list(report$counts), list(physical_attempts = 8L, successful = 1L, failed = 1L,
    terminal_job_failures = 1L, terminal_job_affected_attempts = 2L, unresolved = 4L, pending = 1L,
    incomplete_collection = 1L, missing_result = 0L, uncertain_acceptance = 1L,
    unverified_or_disputed = 1L, retry_eligible = 0L, eligibility_unavailable = 0L))
  expect_error(retry_pairwise_batch(ref, cut, pair_uids = pairs$pair_uid[[1L]]),
               "Gemini Developer retry dispatch awaits provider qualification", class = "pairwisellm_invalid_spec")
  expect_identical(inspected, 1L)
})

test_that("managed store checks preserve the backend's local storage diagnostic", {
  store <- withr::local_tempdir()
  reply <- list(schema_version = 1L, command = "runs", status = "error",
    run_id = NULL, run_status = NULL, artifacts = stats::setNames(list(), character()),
    data = stats::setNames(list(), character()),
    error = list(category = "unsupported_capability", message = "", retryable = FALSE))
  operation <- "init"
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    expect_identical(args, c("runs", operation, paste0("--store=", store), "--json"))
    list(status = 2L, stdout = pairwise_encode_json(reply), stderr = "Private subprocess output")
  })
  check <- function() pairwise_check_managed_storage(list(executable = "fixture"), store, operation)
  for (operation in c("init", "storage")) {
    reply$command <- if (operation == "init") "runs" else "runs storage"
    for (volume in c("ext4 with barriers", "APFS", "fixed NTFS")) {
      reply$error$message <- paste(
        "Choose a private writable directory owned by your account on local", volume,
        "for active run storage. Use the original run directory when recovering existing execution.")
      error <- expect_error(check(), class = "pairwisellm_managed_storage_unsupported")
      expect_identical(conditionMessage(error), reply$error$message)
      expect_s3_class(error, "pairwisellm_backend_command_error")
      expect_identical(error$store, store)
      expect_identical(error$category, "unsupported_capability")
      expect_false(error$retryable)
    }
  }
  reply$error$category <- "validation"
  error <- expect_error(check(), class = "pairwisellm_backend_command_error")
  expect_false(inherits(error, "pairwisellm_managed_storage_unsupported"))
  expect_identical(conditionMessage(error), "JudgmentLLM runs storage failed during offline processing.")
})
