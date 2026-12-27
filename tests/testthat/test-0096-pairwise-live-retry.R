test_that("managed comparison retry keeps inspection and outcome offline", {
  catalog <- withr::local_tempdir()
  intent <- list(run_id = "007", store = catalog, provider = "openai",
                 managed_live_retry = TRUE)
  calls <- list()
  selectors <- list()
  selection <- c("001", "002")
  operation_id <- "live-retry-v1-selector-saved"
  members <- lapply(selection, function(uid) list(pair_uid = uid))
  withr::local_envvar(OPENAI_API_KEY = "synthetic-unused-key")
  local_mocked_bindings(
    pairwise_read_original_live = function(...) intent,
    pairwise_original_live_backend = function(...) list(executable = "fixture"),
    pairwise_original_live_status = function(...) NULL,
    run_backend_process = function(executable, args, openai_key, managed_live_retry, ...) {
      expect_identical(executable, "fixture")
      expect_true(all(c("runs", "live-retry", "--run=007", paste0("--store=", catalog)) %in% args))
      fields <- function(flag) args[match(flag, args) + 1L]
      calls[[length(calls) + 1L]] <<- list(args = args, credential = managed_live_retry)
      expect_identical(openai_key, if (managed_live_retry) "synthetic-unused-key")
      if ("--selection-file" %in% args) {
        selectors[[length(selectors) + 1L]] <<-
          lapply(readLines(fields("--selection-file")), jsonlite::parse_json)
      }
      data <- if ("--inspect" %in% args) {
        list(counts = list(eligible_pacing = list(physical = 2L, scientific = 4L)),
             requests = list(list(members = members)),
             cursor = if (!"--cursor" %in% args) "second-page")
      } else {
        list(operation = list(operation_id = operation_id))
      }
      stdout <- paste0('{"schema_version":1,"command":"runs live-retry","status":"ok",',
                       '"run_id":"007","run_status":null,"error":null,"artifacts":{},',
                       '"data":', jsonlite::toJSON(data, auto_unbox = TRUE, null = "null"), '}')
      list(status = 0L, stdout = stdout)
    }
  )

  first <- retry_pairwise_live("saved", inspect = TRUE, page_size = 1L, progress = FALSE)
  second <- retry_pairwise_live("saved", inspect = TRUE, page_size = 1L,
                                 cursor = first$cursor, progress = FALSE)
  expect_identical(first$cursor, "second-page")
  expect_null(second$cursor)
  expect_identical(first$counts, second$counts)
  expect_length(first$requests, 1L)
  expect_identical(first$counts$eligible_pacing$physical, 2L)
  expect_true(any(calls[[1]]$args == "--page-size"))
  expect_true(any(calls[[2]]$args == "second-page"))

  retry_pairwise_live("saved", selection = selection, progress = FALSE)
  path <- file.path(catalog, "selection.jsonl")
  writeLines(c('{"pair_uid":"001"}', '{"pair_uid":"002"}'), path)
  retry_pairwise_live("saved", action = "new", selection_file = path, progress = FALSE)
  retry_pairwise_live("saved", action = "resume", progress = FALSE)
  outcome <- retry_pairwise_live("saved", action = "outcome", operation_id = operation_id,
                                  progress = FALSE)
  expect_identical(outcome$operation$operation_id, operation_id)
  expect_identical(selectors, rep(list(members), 2L))
  expect_identical(vapply(calls, `[[`, FALSE, "credential"),
                   c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE))
  for (i in 3:6) {
    expect_true(paste0("--action=", c("retry", "new", "resume", "outcome")[[i - 2L]]) %in% calls[[i]]$args)
  }
  expect_true(any(calls[[6]]$args == operation_id))
})

test_that("invalid and original-only comparison retry requests cannot dispatch", {
  local_mocked_bindings(
    pairwise_read_original_live = function(...) list(managed_live_retry = FALSE),
    pairwise_original_live_backend = function(...) stop("Unexpected backend discovery."),
    run_backend_process = function(...) stop("Unexpected command.")
  )
  for (action in c("new", "resume", "outcome")) {
    expect_error(retry_pairwise_live("saved", inspect = TRUE, action = action),
                 "inspect requires the default retry action")
  }
  expect_error(retry_pairwise_live("saved", selection = character()),
               "supply a character vector of occurrence IDs")
  expect_error(retry_pairwise_live("saved", selection = 1L),
               "supply a character vector of occurrence IDs")
  expect_error(retry_pairwise_live("saved", selection_file = "select.jsonl", action = "resume"),
               "use a selector only")
  expect_error(retry_pairwise_live("saved", cursor = "cursor"), "only when inspecting")
  expect_error(retry_pairwise_live("saved", operation_id = "id"), "only when reading an outcome")
  expect_error(retry_pairwise_live("saved", inspect = TRUE), "original continuation only")
})

test_that("comparison retry selector staging consumes the caller deadline", {
  elapsed <- 0
  serialize <- jsonlite::stream_out
  local_mocked_bindings(
    stream_out = function(...) {
      serialize(...)
      elapsed <<- 0.35
    },
    .package = "jsonlite"
  )
  local_mocked_bindings(
    pairwise_elapsed_clock = function() elapsed,
    pairwise_read_original_live = function(...) stop("Unexpected reference lookup."),
    run_backend_process = function(...) stop("Unexpected advancement.")
  )
  expect_error(
    retry_pairwise_live("saved", selection = "001", timeout = 0.10),
    class = "pairwisellm_backend_timeout"
  )
})

test_that("a malformed neighbor does not hide a verified interrupted generative run", {
  project <- withr::local_tempdir()
  project <- normalizePath(project, winslash = "/")
  store <- file.path(project, "study")
  dir.create(store)
  reference <- file.path(project, "comparison.json")
  seal <- strrep("a", 64L)
  config <- paste0(reference, ".config.json")
  proof <- paste0(reference, ".seal.json")
  write_pairwise_wire(list(), config)
  intent <- list(reference_version = 1L, reference = reference, run_id = "007", store = store,
    managed_live_retry = TRUE, configuration_file_sha256 = pairwise_decisions_file_sha(config),
    backend_payload_sha256 = strrep("b", 64L), provider = "openai", endpoint = "responses",
    mode = "bulk_live", model = strrep("m", 8200L))
  write_pairwise_wire(intent, reference)
  write_pairwise_wire(list(intent = intent, source_manifest_sha256 = seal), proof)
  malformed <- file.path(project, "malformed.json")
  writeLines('"not a saved run object"', malformed)
  write_pairwise_wire(list(), paste0(malformed, ".config.json"))
  write_pairwise_wire(list(), paste0(malformed, ".seal.json"))
  pairwise_record_run_interruption(c(intent, list(source_manifest_sha256 = seal)))
  calls <- 0L
  original <- c(intent[c("reference_version", "run_id", "store", "mode",
                         "managed_live_retry", "configuration_file_sha256")],
                list(source_manifest_sha256 = seal))
  reply <- list(run_id = intent$run_id, run_status = "running", artifacts = list(store = store),
    data = c(intent[c("provider", "endpoint", "model")], list(task_kind = "pairwise",
      generative_run = original, planned_tasks = 1L, completed_tasks = 0L, unresolved_submissions = 0L)))
  local_mocked_bindings(
    pairwisellm_backend = function(...) list(executable = "fixture"),
    pairwise_original_live_backend = function(...) list(executable = "fixture"),
    pairwise_batch_query = function(backend, command, args, run_id, ...) {
      expect_identical(command, c("runs", "status"))
      expect_identical(args, pairwise_native_batch_args(intent))
      expect_identical(run_id, intent$run_id)
      calls <<- calls + 1L
      reply
    },
    run_backend_process = function(...) stop("Unexpected process.")
  )
  row <- list_pairwise_runs(project, backend = "fixture")
  expect_identical(row$location, reference)
  expect_identical(row$verification, "verified")
  expect_identical(row$run_id, "007")
  expect_true(row$interrupted)
  expect_false(row$provider_outcome_unresolved)
  expect_identical(calls, 1L)

  expect_identical(unlink(proof), 0L)
  reply$run_status <- "submitted"
  row <- list_pairwise_runs(project, backend = "fixture")
  expect_identical(row$verification, "verified")
  expect_identical(row$run_id, "007")
  expect_match(row$detail, "Original preparation found", fixed = TRUE)
  expect_false(file.exists(proof))

  mismatch <- original
  mismatch$configuration_file_sha256 <- strrep("c", 64L)
  for (evidence in list(mismatch, NULL)) {
    reply$data$generative_run <- evidence
    expect_identical(list_pairwise_runs(project, backend = "fixture")$verification, "unverifiable")
    expect_false(file.exists(proof))
  }
  expect_identical(calls, 4L)
})
