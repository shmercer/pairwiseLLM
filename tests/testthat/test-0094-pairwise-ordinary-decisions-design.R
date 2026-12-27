test_that("a typed Decisions design stages the fixed order without public file inputs", {
  root <- withr::local_tempdir()
  responses <- data.frame(item_id = c("010", "001"), text = c("First.", "Second."))
  criteria <- data.frame(trait_id = c("020", "003"), name = c("Support", "Clarity"),
    description = c("Compare support.", "Compare clarity."))
  design <- make_pairwise_decisions_design(data.frame(ID1 = "010", ID2 = "001"),
    repetitions = 2L, include_reversals = TRUE)
  spec <- pairwise_spec("openai", "decisions", "gpt-6-luna", responses, criteria,
    pair_presentations = design,
    execution = pairwise_execution(mode = "live", explanations = FALSE,
      request_grouping = list(mode = "auto", max_questions_per_request = 2L)))

  expect_length(list.files(root), 0L)
  material <- pairwise_decisions_data_spec(spec, root, root)
  wire <- pairwise_spec_wire(material$spec)
  expect_identical(wire$model, "gpt-6-luna")
  expect_identical(wire$execution$request_grouping$mode, "auto")
  saved <- pairwise_read_decisions_schedule(material$schedule_file)
  expect_identical(saved$left_item_id, rep("010", 8L))
  expect_identical(saved$right_item_id, rep("001", 8L))
  expect_identical(saved$trait_id, rep(c("020", "003"), 4L))
  expect_identical(saved$repetition_index, rep(0:1, each = 4L))
  expect_identical(saved$is_reversal, rep(c(FALSE, FALSE, TRUE, TRUE), 2L))
  expect_identical(saved$presented_order[[3L]], c("001", "010"))
})

test_that("a compatible model identifier can retain its settings without a study entry", {
  wire <- pairwise_spec_wire(pairwise_spec("openai", "responses", "new-compatible-model",
    "responses.jsonl",
    data.frame(trait_id = "a", name = "A", description = "Compare the two."),
    pairs = "pairs.jsonl",
    prompt = pairwise_prompt(structured_output = "native",
      native_mechanism = "openai.responses.text.format",
      cache_breakpoints = list(list(after = "assessment"))),
    generation = pairwise_generation(max_output_tokens = 3072L),
    execution = pairwise_execution(mode = "batch_native", cache_policy = "explicit")))
  expect_identical(wire$model, "new-compatible-model")
  expect_identical(wire$generation$max_output_tokens, 3072L)
  expect_error(pairwise_native_batch_check_spec(wire, study = TRUE), "supported comparative model")
  expect_identical(pairwise_native_batch_check_spec(wire, study = TRUE, ordinary = TRUE)$endpoint,
    "responses")
})

test_that("managed Decisions streams verify companions over the historical per-file cap", {
  root <- withr::local_tempdir()
  path <- file.path(root, "companion")
  payload <- strrep("a", 1024L * 1024L * 2L)
  ids <- seq_len(9L)
  writeLines(vapply(ids, function(id) sprintf('{"id":%d,"payload":"%s"}', id, payload), ""), path,
             useBytes = TRUE)
  con <- file(path, "rb")
  sha <- paste0(openssl::sha256(con))
  close(con)
  relative <- pairwise_decisions_object_path(sha)
  object <- file.path(root, relative)
  dir.create(dirname(object), recursive = TRUE)
  expect_true(file.rename(path, object))
  bytes <- file.info(object)$size
  expect_gt(bytes, 16 * 1024^2)
  artifact <- list(schema_version = 1L, byte_length = bytes, sha256 = sha,
    relative_path = relative, media_type = "application/x-ndjson")
  companion <- list(schema_version = 1L, name = "occurrences.jsonl", artifact = artifact,
                    rows = length(ids))
  cut <- list(directory = root, managed_stream = TRUE, manifest = list(files = list(companion)),
    read_bytes = function(...) stop("managed companions must stream"))
  expect_identical(vapply(pairwise_decisions_companion(cut, "occurrences.jsonl"), `[[`, 0L, "id"), ids)
  cat("\n", file = object, append = TRUE)
  expect_error(pairwise_decisions_companion(cut, "occurrences.jsonl"), class = "pairwisellm_unverified_decisions_import")
})

test_that("Gemini resource usage is optional and separate from physical token counters", {
  resource <- list(usage_version = 1L, create_intents = 2L, confirmed_resources = 1L,
    unresolved_creates = 1L, rejected_creates = 0L, resources_with_usage = 1L,
    confirmed_prefix_tokens = 2000L, estimated_storage_token_seconds = 7200000L,
    actual_charge_usd = NULL)
  expect_true(pairwise_valid_gemini_cache_usage(resource, "gemini"))
  reconciled <- resource
  reconciled$unsent_creates <- 1L
  reconciled$schema_version <- 1L
  expect_true(pairwise_valid_gemini_cache_usage(reconciled, "gemini"))
  expect_false(pairwise_valid_gemini_cache_usage(utils::modifyList(reconciled, list(schema_version = 2L)),
    "gemini"))
  reconciled$unsent_creates <- -1L
  expect_false(pairwise_valid_gemini_cache_usage(reconciled, "gemini"))
  expect_false(pairwise_valid_gemini_cache_usage(resource, "openai"))
  resource$confirmed_resources <- -1L
  expect_false(pairwise_valid_gemini_cache_usage(resource, "gemini"))
})

test_that("a Gemini creation limit is explicit, positive and forwarded as an integer", {
  prompt <- pairwise_prompt(structured_output = "native",
    native_mechanism = "gemini.generate_content.response_json_schema",
    cache_breakpoints = list(list(after = "assessment")),
    gemini_cache_ttl_seconds = 900, gemini_cache_max_creates = 2)
  spec <- pairwise_spec("gemini", "models.generate_content", "compatible-model",
    "responses.jsonl", data.frame(trait_id = "a", name = "A", description = "Compare."),
    pairs = "pairs.jsonl", prompt = prompt, execution = pairwise_execution(cache_policy = "explicit"))
  expect_identical(pairwise_spec_wire(spec)$prompt$gemini_cache_max_creates, 2L)
  expect_error(pairwise_prompt(gemini_cache_max_creates = 0L), "gemini_cache_max_creates")
  spec$execution <- pairwise_execution(cache_policy = "off")
  expect_error(pairwise_spec_wire(spec), "cache_policy")
})

test_that("managed PATH discovery skips an incompatible console without changing explicit selection", {
  withr::local_options(list(pairwisellm.backend = NULL))
  withr::local_envvar(c(PAIRWISELLM_BACKEND = NA_character_))
  local_mocked_bindings(pairwise_backend_path_candidates = function() c("older", "compatible"),
                        resolve_backend_file = identity, judgment_automatic_console = function(path, candidates) path)
  probed <- character()
  check <- function(path) {
    probed <<- c(probed, path)
    if (identical(path, "older")) {
      stop(errorCondition("Select a compatible runtime", class = "pairwisellm_managed_backend_unavailable"))
    }
    path
  }
  expect_identical(pairwise_discover_managed_backend(NULL, check), "compatible")
  expect_identical(probed, c("older", "compatible"))
  probed <- character()
  expect_error(pairwise_discover_managed_backend("older", check), "compatible runtime")
  expect_identical(probed, "older")
})

test_that("managed discovery prefers the current build and reopens with the exact G fallback", {
  withr::local_options(list(pairwisellm.backend = NULL))
  withr::local_envvar(c(PAIRWISELLM_BACKEND = NA_character_))
  pin <- stats::setNames(list(list(package_payload_sha256 = "current"),
    list(package_payload_sha256 = "exact")),
    c(pairwise_managed_backend_role, "managed_study_backend_package_g"))
  candidates <- c("exact", "current")
  local_mocked_bindings(read_backend_pin = function() pin,
    pairwise_backend_path_candidates = function() candidates, resolve_backend_file = identity,
    judgment_automatic_console = function(path, candidates) path,
    pairwise_check_backend_identity = function(executable, pin, role, purpose, error_class, ...) {
      available <- vapply(pin[role], `[[`, "", "package_payload_sha256")
      if (!executable %in% available) {
        stop(errorCondition("Wrong JudgmentLLM build", class = paste0(error_class, "_build_mismatch")))
      }
      list(backend = list(executable = executable, managed = list(package_payload_sha256 = executable)))
    })
  expect_identical(pairwisellm_backend(managed = TRUE)$executable, "current")
  expect_identical(pairwise_current_managed_backend(NULL, payload = "exact")$executable, "exact")
  expect_identical(pairwisellm_backend("exact", managed = TRUE)$executable, "exact")
  candidates <- "exact"
  expect_identical(pairwisellm_backend(managed = TRUE)$executable, "exact")
  expect_error(pairwise_current_managed_backend(NULL, payload = "current"), "Wrong JudgmentLLM build")
})

test_that("Gemini uses the version-one installed provider cache feature names", {
  expect_identical(pairwise_ordinary_cache_feature("gemini", "live"), "gemini-explicit-cache-live")
  expect_identical(pairwise_ordinary_cache_feature("gemini", "batch"), "gemini-explicit-cache-batch")
})

test_that("typed Decisions preparation and start share the same elapsed deadline", {
  now <- 100
  spec <- structure(list(pair_presentations = structure(list(), class = "pairwise_decisions_design")),
                    class = "pairwise_spec")
  local_mocked_bindings(pairwise_elapsed_clock = function() now,
    pairwise_prepare_decisions_data = function(spec, run_id, store, reference, executable, progress, deadline) {
      expect_equal(deadline$at, 105)
      now <<- 104
      list(saved_reference = "saved.json")
    },
    pairwise_start_bound_decisions = function(reference, executable, recover, progress, deadline) {
      expect_equal(deadline$at, 105)
      expect_equal(pairwise_check_execution_deadline(deadline), 1)
      expect_identical(deadline$reference, reference)
      list(run_status = "completed")
    })
  expect_identical(run_pairwise_decisions(spec, timeout = 5)$saved_reference, "saved.json")
})

test_that("bound Decisions deadline exhaustion during verification blocks the initial start", {
  skip_if_not_installed("filelock")
  now <- 100
  store <- withr::local_tempdir()
  path <- file.path(store, "run.json")
  ref <- list(store = store, run_id = "bound", schema_version = 5L,
              source_manifest_sha256 = strrep("a", 64))
  withr::local_envvar(c(OPENAI_API_KEY = "synthetic-bound-deadline"))
  local_mocked_bindings(pairwise_elapsed_clock = function() now,
    pairwise_decisions_read_run_ref = function(reference) ref,
    pairwise_decisions_run_provider = function(ref) "openai",
    pairwise_managed_decisions_reference = function(...) TRUE,
    pairwise_decisions_run_backend = function(ref, executable, deadline) {
      expect_equal(pairwise_check_execution_deadline(deadline), 2)
      now <<- 101
      list(managed = list())
    },
    pairwise_decisions_run_target = function(ref, backend, execution_deadline) {
      expect_equal(pairwise_check_execution_deadline(execution_deadline), 1)
      list(status = list(data = list(preparation = list())))
    },
    pairwise_decisions_unstarted = function(target) TRUE,
    pairwise_decisions_run_cut = function(ref, target, deadline, wait_callback = NULL) { now <<- 102 },
    pairwise_decisions_launch = function(...) stop("Attempted launch after deadline"))
  failure <- expect_error(start_pairwise_decisions_run(path, timeout = 2, progress = FALSE),
                          class = "pairwisellm_backend_timeout")
  expect_identical(failure$reference, path)
  expect_false(pairwise_decisions_start_requested(ref))
})

test_that("the bound Decisions lock waits only for the remaining caller budget", {
  now <- 100
  wait_ms <- NULL
  ref <- list(store = tempdir(), run_id = "deadline-lock")
  local_mocked_bindings(pairwise_elapsed_clock = function() now,
    pairwise_decisions_lock_start = function(path, timeout) {
      wait_ms <<- timeout
      now <<- 102
      NULL
    })
  deadline <- pairwise_execution_deadline(2, "saved.json")
  now <- 101.5
  expect_error(pairwise_decisions_acquire_start_lock(ref, deadline), class = "pairwisellm_backend_timeout")
  expect_identical(wait_ms, 500L)
})

test_that("implicit discovery refuses a writable legacy launcher", {
  skip_on_os("windows")
  # macOS may spell the session temp path through the /var alias.
  directory <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  Sys.chmod(directory, "0700")
  launcher <- file.path(directory, "judgmentllm")
  writeLines("#!/bin/sh", launcher)
  Sys.chmod(launcher, "0700", use_umask = FALSE)
  expect_true(judgment_trusted_legacy(launcher))
  Sys.chmod(launcher, "0777", use_umask = FALSE)
  expect_false(judgment_trusted_legacy(launcher))
})
