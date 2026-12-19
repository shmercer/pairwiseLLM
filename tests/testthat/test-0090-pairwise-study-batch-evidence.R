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
    pairwise_open_study_cut = function(ref, executable, bundle_id, digest, prepare_crosswalk) {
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
    attempt_id = "attempt-1", outcome = "terminal_failure", provider_code = "13")
  local_mocked_bindings(
    pairwise_verify_native_batch_reference = identity,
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
