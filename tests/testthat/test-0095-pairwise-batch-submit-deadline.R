test_that("Gemini study Batch submit uses one elapsed deadline through the receipt", {
  now <- 100
  stage <- "verification"
  calls <- 0L
  pin <- list(managed_study_backend = list(managed_installation_version = 1L))
  reference <- list(kind = pairwise_native_batch_routes$gemini$kind,
    backend = pin$managed_study_backend, source_manifest_sha256 = strrep("a", 64),
    store = "/synthetic-store", run_id = "synthetic-gemini")
  backend <- list(executable = "synthetic-console", managed = list())
  manifest <- list(generation = list(provider = "gemini"), capture = "full",
                   execution = list(cache_policy = "explicit"))
  local_mocked_bindings(read_backend_pin = function() pin,
    pairwise_elapsed_clock = function() now,
    pairwise_verify_native_batch_reference = function(ref, executable, deadline) {
      expect_equal(deadline$at, 105)
      now <<- 101
      ref
    },
    pairwise_study_batch_backend = function(executable, pin, ref, execution_deadline) {
      expect_equal(execution_deadline$at, 105)
      expect_equal(pairwise_check_execution_deadline(execution_deadline), 4)
      now <<- 102
      list(backend = backend, pin = ref$backend)
    },
    pairwise_study_batch_target = function(ref, backend, execution_deadline, ...) {
      expect_equal(pairwise_check_execution_deadline(execution_deadline), 3)
      now <<- 103
      list(args = pairwise_native_batch_args(ref), manifest = manifest)
    },
    pairwise_ordinary_backend_features = function(backend, execution_deadline) {
      expect_equal(pairwise_check_execution_deadline(execution_deadline), 2)
      now <<- if (stage == "verification") 105 else 104
      "gemini-explicit-cache-batch"
    },
    pairwise_gemini_batch_env = function() c(GOOGLE_API_KEY = "synthetic"),
    pairwise_run_backend_operation = function(reference, executable, args, timeout,
                                               execution_deadline, ...) {
      calls <<- calls + 1L
      expect_identical(args[1:2], c("batch", "submit"))
      expect_equal(as.numeric(args[match("--deadline-seconds", args) + 1L]), 1)
      expect_equal(execution_deadline$at, 105)
      expect_identical(execution_deadline$reference, reference)
      if (stage %in% c("prelaunch", "collecting")) {
        now <<- 105
        pairwise_check_execution_deadline(execution_deadline, process_started = stage == "collecting")
      }
      list(status = 0L)
    },
    pairwise_native_batch_control = function(...) {
      if (stage == "receipt") now <<- 105
      list(status = "ok", run_status = "submitted", data = list(batch = list()))
    })

  submit <- function(next_stage) {
    stage <<- next_stage
    now <<- 100
    submit_pairwise_batch(reference, deadline_seconds = 5, progress = FALSE)
  }
  expired <- expect_error(submit("verification"), class = "pairwisellm_backend_timeout")
  expect_identical(expired$reference, reference)
  expect_identical(calls, 0L)

  expired <- expect_error(submit("prelaunch"), class = "pairwisellm_backend_timeout")
  expect_identical(expired$reference, reference)
  expect_identical(calls, 1L)

  for (stage in c("collecting", "receipt")) {
    lost <- expect_error(submit(stage), class = "pairwisellm_batch_study_response_lost")
    expect_identical(lost$reference, reference)
    expect_identical(lost$action, "submit")
  }
  expect_identical(submit("verified")$status, "ok")
  expect_identical(calls, 4L)
})

test_that("managed collection keeps poll budgets separate from local verification", {
  backend <- list(executable = "synthetic-console", managed = list(verified = TRUE))
  manifest <- list(generation = list(provider = "gemini"), capture = "full",
                   execution = list(cache_policy = "off"))
  reference <- list(store = "/synthetic-store", run_id = "original",
                    source_manifest_sha256 = strrep("a", 64))
  operations <- list()
  cut <- list(bundle_id = strrep("b", 64))
  local_mocked_bindings(
    pairwise_study_batch_backend = function(...) list(backend = backend, pin = list()),
    pairwise_study_batch_target = function(...) list(manifest = manifest, args = "--json"),
    pairwise_gemini_batch_env = function() c(GOOGLE_API_KEY = "synthetic"),
    pairwise_batch_key = function(...) "synthetic",
    pairwise_run_backend_operation = function(reference, executable, args, timeout,
                                               execution_deadline, ...) {
      expect_identical(timeout, Inf)
      expect_null(execution_deadline)
      operations[[length(operations) + 1L]] <<- args
      list(status = 0L)
    },
    pairwise_native_batch_control = function(...) list(status = "ok", run_status = "completed",
      data = list(batch = list(accepted_jobs = 1L, jobs = 1L, missing_members = 0L))),
    pairwise_publish_study_cut = function(ref, backend, execution_deadline, ...) {
      expect_null(execution_deadline)
      cut
    },
    pairwise_study_original_audit = function(...) cut
  )
  expect_identical(pairwise_study_batch_control(reference, NULL, "collect", progress = FALSE)$result_cut, cut)
  expect_identical(pairwise_study_batch_control(reference, NULL, "collect", wait_seconds = 90,
    poll_interval_seconds = 60, deadline_seconds = 15, progress = FALSE)$result_cut, cut)
  expect_false("--wait" %in% operations[[1L]])
  expect_identical(operations[[2L]][match("--wait", operations[[2L]]) + 0:6],
    c("--wait", "--wait-seconds", "90.0", "--poll-interval-seconds", "60.0", "--deadline-seconds", "15.0"))
  expect_error(pairwise_study_batch_control(reference, NULL, "collect", wait_seconds = 90,
    advance_waves = TRUE, original_only = TRUE, progress = FALSE),
    "use original-only collection without wave advancement")
  expect_length(operations, 2L)
  manifest$generation$provider <- "anthropic"
  expect_identical(pairwise_study_batch_control(reference, NULL, "collect", wait_seconds = 90,
    advance_waves = TRUE, original_only = TRUE, progress = FALSE)$result_cut, cut)
  expect_true(all(c("--original-only", "--advance-waves") %in% operations[[3L]]))
})

test_that("the public submit deadline rejects out-of-scope routes and invalid budgets", {
  pin <- list(comparative_study_batch = list(package_payload_sha256 = "historical"))
  reference <- list(kind = pairwise_native_batch_routes$gemini$kind, backend = pin$comparative_study_batch)
  local_mocked_bindings(read_backend_pin = function() pin,
    pairwise_verify_native_batch_reference = function(reference, executable, deadline) reference,
    pairwise_study_batch_control = function(...) stop("Unexpected Batch operation"))
  for (seconds in list(0, -1, 86401, Inf, "30")) {
    expect_error(submit_pairwise_batch(reference, deadline_seconds = seconds),
                 "Invalid pairwise deadline_seconds")
  }
  expect_error(submit_pairwise_batch(reference, deadline_seconds = 30), "managed native Batch reference")
  reference$kind <- pairwise_native_batch_routes$openai$kind
  expect_error(submit_pairwise_batch(reference, deadline_seconds = 30), "managed native Batch reference")
})

test_that("managed OpenAI and Anthropic submit pass the elapsed budget to Batch control", {
  pin <- list(managed_study_backend = list(managed_installation_version = 1L))
  local_mocked_bindings(read_backend_pin = function() pin,
    pairwise_elapsed_clock = function() 100,
    pairwise_verify_native_batch_reference = function(reference, executable, deadline) {
      expect_equal(deadline$at, 112)
      reference
    },
    pairwise_study_batch_control = function(ref, executable, action, pairs, progress, execution_deadline) {
      expect_identical(action, "submit")
      expect_identical(execution_deadline$reference, ref)
      expect_equal(execution_deadline$at, 112)
      list(status = "ok", reference = ref)
    })
  for (provider in c("openai", "anthropic")) {
    reference <- list(kind = pairwise_native_batch_routes[[provider]]$kind,
      backend = pin$managed_study_backend)
    result <- submit_pairwise_batch(reference, deadline_seconds = 12, progress = FALSE)
    expect_identical(result$reference, reference)
    expect_identical(result$status, "ok")
  }
})
