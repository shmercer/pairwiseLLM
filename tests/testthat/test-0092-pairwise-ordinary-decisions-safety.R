ordinary_decisions_fixture <- function(envir = parent.frame()) {
  console <- Sys.getenv("PAIRWISELLM_TEST_STUDY_DECISIONS", unset = Sys.getenv("PAIRWISELLM_TEST_STUDY_BATCH"))
  skip_if(!nzchar(console), "Use the verified common study console.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  withr::local_options(list(pairwisellm.backend = console), .local_envir = envir)
  root <- withr::local_tempdir(.local_envir = envir)
  example <- new.env()
  sys.source(system.file("examples", "study-handoff", "synthetic-study.R", package = "pairwiseLLM",
                         mustWork = TRUE), envir = example)
  folder <- file.path(root, "study")
  invisible(capture.output(study <- example$prepare_synthetic_study(folder)))
  store <- file.path(folder, "store")
  dir.create(store)
  config <- file.path(folder, "config.json")
  write_pairwise_spec(study$spec, config)
  reference <- file.path(folder, "writing.decisions-run.json")
  intent <- list(kind = "pairwise_ordinary_decisions_run", schema_version = 1L,
    run_id = "writing-study", store = store, reference = reference, model = "offline-decisions",
    config_sha256 = pairwise_decisions_file_sha(config),
    backend_payload_sha256 = read_backend_pin()$comparative_study_batch$package_payload_sha256)
  list(root = root, folder = folder, store = store, config = config, console = console,
       reference = reference, intent = intent, study = study, example = example)
}

test_that("the installed managed example reopens its export and reuses the original catalog", {
  executable <- Sys.getenv("PACKAGE_E_MANAGED_TEST_CONSOLE")
  skip_if(!nzchar(executable), "Use the exact installed managed console.")
  withr::local_options(list(pairwisellm.backend = executable))
  # The mock uses a standalone managed store under a private test parent.
  root <- tempfile(tmpdir = path.expand("~"))
  stopifnot(dir.create(root, mode = "0700"))
  withr::defer(unlink(root, recursive = TRUE))
  folder <- file.path(root, "study")
  example <- new.env()
  sys.source(system.file("examples", "study-handoff", "synthetic-study.R", package = "pairwiseLLM",
                         mustWork = TRUE), envir = example)
  invisible(capture.output(cut <- example$run_synthetic_study(folder, progress = FALSE)))
  digest <- cut$provenance$handoff_sha256
  invisible(capture.output(reopened <- example$reopen_synthetic_study(folder, digest)))
  expect_identical(reopened$scientific, cut$scientific)
  reference <- file.path(folder, "writing.decisions-run.json")
  expect_identical(stop_pairwise_decisions_run(reference)$run_status, "completed")

  store <- file.path(folder, "store")
  other_study <- file.path(root, "other-inputs")
  invisible(capture.output(input <- example$prepare_synthetic_study(other_study)))
  other_ref <- file.path(root, "other.decisions-run.json")
  second <- run_pairwise_decisions(input$spec, "other-study", store, other_ref, progress = FALSE)
  expect_identical(second$run_status, "completed")
  expect_false(identical(second$reference$source_manifest_sha256, cut$provenance$source_manifest_sha256))
  # The example moves the detached handoff into its archive. Its saved
  # digest verifies those bytes, but the new path has no publication binding.
  unbound <- expect_error(recover_pairwise_decisions_result_cut(reference = reference,
    destination = cut$provenance$destination), class = "pairwisellm_backend_command_error")
  expect_identical(unbound$category, "not_found")
  recovered <- recover_pairwise_decisions_result_cut(reference = reference,
    destination = cut$provenance$destination, handoff_sha256 = digest)
  expect_identical(recovered$provenance$handoff_sha256, digest)
  expect_identical(recovered$scientific, cut$scientific)
  usage <- pairwise_request_usage(cut)
  expect_equal(nrow(usage), 8L)
  expect_false(anyDuplicated(usage$attempt_id) > 0L)
  expect_identical(pairwise_request_usage(recovered), usage)
  reserved <- file.path(root, "reserved")
  published <- publish_pairwise_decisions_result_cut(reference = reference, destination = reserved)
  bound <- recover_pairwise_decisions_result_cut(reference = reference, destination = reserved)
  expect_identical(bound$provenance$handoff_sha256, published$provenance$handoff_sha256)
  expect_identical(bound$scientific, cut$scientific)
  expect_identical(pairwise_request_usage(bound), usage)
  if (.Platform$OS.type == "unix") {
    shared <- file.path(root, "shared-export")
    expect_true(dir.create(shared))
    expect_true(Sys.chmod(shared, "0775", use_umask = FALSE))
    refused <- expect_error(publish_pairwise_decisions_result_cut(reference = reference, destination = shared),
                            class = "pairwisellm_backend_command_error")
    expect_identical(refused$category, "validation")
    expect_match(conditionMessage(refused), "Keep the original run and receipt", fixed = TRUE)
    expect_equal(as.integer(file.info(shared)$mode), as.integer(as.octmode("0775")))
    expect_length(list.files(shared, all.files = TRUE, no.. = TRUE), 0L)
  }
  wrong <- file.path(root, "wrong-handoff")
  publish_pairwise_decisions_result_cut(reference = other_ref, destination = wrong)
  expect_error(recover_pairwise_decisions_result_cut(reference = reference, destination = wrong))
  lost <- expect_error(publish_pairwise_decisions_result_cut(reference = reference, destination = wrong),
                       class = "pairwisellm_decisions_publication_incomplete")
  expect_match(lost$cut_id, "^[a-f0-9]{64}$")
  expect_identical(lost$reference, reference)
  expect_identical(lost$destination, wrong)
  regenerated <- publish_pairwise_decisions_result_cut(reference = reference,
    destination = file.path(root, "regenerated"), cut_id = lost$cut_id)
  expect_identical(regenerated$scientific, cut$scientific)

  fault_console <- Sys.getenv("PACKAGE_G_PUBLICATION_FAILURE_CONSOLE")
  if (nzchar(fault_console)) {
    shortage <- file.path(root, "storage-shortage")
    error <- expect_error(publish_pairwise_decisions_result_cut(reference = reference,
      executable = fault_console, destination = shortage),
      class = "pairwisellm_decisions_publication_incomplete")
    expect_s3_class(error, "pairwisellm_backend_command_error")
    expect_identical(error$reference, reference)
    expect_identical(error$run_id, "writing-study")
    expect_identical(error$store, store)
    expect_identical(error$destination, shortage)
    expect_match(error$cut_id, "^[a-f0-9]{64}$")
    expect_identical(error$exit_status, 1L)
    expect_identical(error$storage_failure$cut_id, error$cut_id)
    expect_identical(error$storage_failure$phase, "publishing a managed Decisions cut")
    expect_identical(error$storage_failure$location, shortage)
    expect_match(conditionMessage(error), error$cut_id, fixed = TRUE)
    expect_false(file.exists(file.path(shortage, "handoff.json")))
    restored <- publish_pairwise_decisions_result_cut(reference = error$reference,
      destination = error$destination, cut_id = error$cut_id)
    repeated <- publish_pairwise_decisions_result_cut(reference = error$reference,
      destination = error$destination, cut_id = error$cut_id)
    expect_identical(repeated$provenance$handoff_sha256, restored$provenance$handoff_sha256)
    expect_identical(pairwise_decisions_file_sha(file.path(shortage, "handoff.json")),
                     restored$provenance$handoff_sha256)
    expect_identical(restored$scientific, cut$scientific)
    expect_identical(pairwise_request_usage(restored), pairwise_request_usage(cut))
  }
})

test_that("a previous reviewed backend remains ineligible for new sealed synthetic work", {
  previous <- Sys.getenv("PAIRWISELLM_TEST_PREVIOUS_STUDY_DECISIONS")
  skip_if(!nzchar(previous), "Use the previous reviewed common study console as well.")
  x <- ordinary_decisions_fixture()
  pin <- read_backend_pin()
  x$intent$backend_payload_sha256 <- pin$comparative_study_batch_7669a86$package_payload_sha256
  backend <- pairwise_ordinary_decisions_backend(previous, x$intent)$backend
  expect_identical(pairwise_study_batch_backend(previous, pin,
    ref = list(backend = pin$comparative_study_batch_7669a86))$pin, pin$comparative_study_batch_7669a86)
  args <- pairwise_native_batch_args(x$intent)
  identity <- pairwise_batch_query(backend, c("runs", "prepare-identity"), args, x$intent$run_id)
  expect_error(pairwise_batch_query(backend, c("runs", "prepare"), c(args,
    paste0("--config=", x$config), paste0("--preparation-identity=", identity$data$preparation_identity),
    "--expect-provider=mock", "--expect-endpoint=synthetic",
    paste0("--expect-config-sha256=", x$intent$config_sha256)), x$intent$run_id),
    class = "pairwisellm_backend_command_error")
  listed <- pairwise_batch_query(backend, c("runs", "list"), c(paste0("--store=", x$store), "--json"), NULL)
  expect_length(listed$data$runs, 0L)

  expect_error(run_pairwise_decisions(x$study$spec, x$intent$run_id, x$store, x$reference,
    executable = previous), class = "pairwisellm_batch_backend_build_mismatch")
  expect_false(file.exists(x$reference))
  local_mocked_bindings(run_backend_process = function(...) stop("Unexpected backend invocation"))
  write_pairwise_wire(x$intent, x$reference)
  write_pairwise_wire(x$intent, paste0(x$reference, ".interrupted"))
  expect_error(resume_pairwise_decisions_run(x$reference),
               class = "pairwisellm_decisions_original_seal_required")
  expect_error(recover_pairwise_decisions_run(x$reference),
               class = "pairwisellm_decisions_original_seal_required")
})

test_that("the original archived seal verifies exact retained schedule bytes and blocks replacement", {
  x <- ordinary_decisions_fixture()
  withr::local_options(list(pairwisellm.backend = x$console))
  # Simulate an archive created before sealed R launch was required. The backend
  # owns this test's mock-only receipts. Its original seal is saved out of band.
  pairs_path <- file.path(x$folder, "pairs.jsonl")
  rows <- lapply(readLines(pairs_path), jsonlite::parse_json)
  rows <- lapply(rows, function(row) {
    row$original_order <- NULL
    row
  })
  writeLines(vapply(rows, function(row) {
    paste0("  ", jsonlite::toJSON(row, auto_unbox = TRUE, null = "null"))
  }, ""), pairs_path)
  raw <- pairwise_decisions_file_sha(pairs_path)
  write_pairwise_wire(x$intent, x$reference)
  backend <- pairwise_ordinary_decisions_backend(x$console)$backend
  args <- pairwise_native_batch_args(x$intent)
  saved <- pairwise_batch_query(backend, "run", c(args, paste0("--config=", x$config)), x$intent$run_id)
  seal <- saved$data$saved_run$source_manifest_sha256
  expect_match(seal, "^[a-f0-9]{64}$")
  expect_error(pairwise_decisions_status(x$reference), class = "pairwisellm_decisions_original_seal_required")
  expect_error(publish_pairwise_decisions_result_cut(reference = x$reference),
               class = "pairwisellm_decisions_original_seal_required")
  discovered <- list_pairwise_runs(x$folder)
  expect_identical(discovered$verification, "unverifiable")
  expect_match(discovered$detail, "independently saved original seal")
  recovered <- recover_pairwise_decisions_run(x$reference, source_manifest_sha256 = seal)
  cut <- publish_pairwise_decisions_result_cut(reference = x$reference, source_manifest_sha256 = seal)
  digest <- cut$provenance$handoff_sha256
  expect_identical(cut$provenance$source$raw_sha256, raw)
  expect_false(identical(raw, cut$provenance$source$normalized_schedule_sha256))
  expect_identical(cut$scientific$original_order, x$study$schedule$original_order)
  expect_identical(cut$scientific$presented_order, x$study$schedule$presented_order)
  expect_identical(cut$model$better_id, vapply(cut$scientific$presented_order, `[[`, "", 2L))
  expect_equal(nrow(cut$scientific), 8L)
  expect_equal(nrow(cut$model), 8L)
  expect_equal(pairwise_request_usage_summary(pairwise_request_usage(cut))$n_attempts, 8L)
  coverage <- pairwise_coverage(recovered$pairs, cut)
  expect_equal(sum(coverage$comparisons$planned), 8)
  expect_identical(import_pairwise_decisions_result_cut(x$reference, digest)$model, cut$model)
  expect_error(import_pairwise_decisions_result_cut(x$reference, strrep("0", 64L)))
  receipt_path <- file.path(pairwise_decisions_run_directory(x$store, x$intent$run_id),
                            pairwise_decisions_object_path(digest))
  receipt <- readBin(receipt_path, "raw", n = file.size(receipt_path))
  writeBin(c(receipt, charToRaw(" ")), receipt_path)
  expect_error(import_pairwise_decisions_result_cut(x$reference, digest))
  writeBin(receipt, receipt_path)

  old <- file.path(x$root, "original-store")
  expect_true(file.rename(x$store, old))
  dir.create(x$store)
  essays <- file.path(x$folder, "writing.jsonl")
  previous <- readLines(essays)
  writeLines(sub("footbridge", "rail station", previous, fixed = TRUE), essays)
  replacement <- pairwise_batch_query(backend, "run", c(args, paste0("--config=", x$config)), x$intent$run_id)
  expect_false(identical(replacement$data$saved_run$source_manifest_sha256, seal))
  expect_identical(pairwise_decisions_file_sha(x$config), x$intent$config_sha256)
  expect_error(pairwise_decisions_status(x$reference, source_manifest_sha256 = seal),
               class = "pairwisellm_unverified_decisions_run")
  expect_error(publish_pairwise_decisions_result_cut(reference = x$reference, source_manifest_sha256 = seal),
               class = "pairwisellm_unverified_decisions_run")
  expect_error(import_pairwise_decisions_result_cut(x$reference, digest))
  expect_error(resume_pairwise_decisions_run(x$reference),
               class = "pairwisellm_decisions_original_seal_required")
  expect_identical(pairwise_batch_query(backend, c("runs", "status"), args, x$intent$run_id)$data$attempts, 8L)
})

test_that("a post-seal synthetic interruption cannot authorize an R continuation", {
  x <- ordinary_decisions_fixture()
  withr::local_options(list(pairwisellm.backend = x$console))
  write_pairwise_wire(x$intent, x$reference)
  marker <- file.path(x$root, "pre-forward")
  writeLines(c(
    "import asyncio, os",
    "from pathlib import Path",
    "from judgmentllm.providers.decisions_mock import MockDecisionsAdapter",
    "from judgmentllm.providers.protocol import ProviderInvocationCancelled",
    "async def before_forward(self, *args, **kwargs):",
    "    Path(os.environ['TEST_DECISIONS_MARKER']).touch()",
    "    try:",
    "        await asyncio.sleep(120)",
    "    except asyncio.CancelledError:",
    "        raise ProviderInvocationCancelled(invoked=False)",
    "MockDecisionsAdapter.submit = before_forward"
  ), file.path(x$root, "sitecustomize.py"))
  args <- pairwise_native_batch_args(x$intent)
  child <- processx::process$new(x$console, c("run", args, paste0("--config=", x$config)),
    stdout = "|", stderr = "|",
    env = c(backend_process_env(), PYTHONPATH = x$root, TEST_DECISIONS_MARKER = marker))
  on.exit(if (child$is_alive()) child$kill())
  deadline <- Sys.time() + 25
  while (!file.exists(marker) && child$is_alive() && Sys.time() < deadline) Sys.sleep(.02)
  expect_true(file.exists(marker))
  backend <- pairwise_ordinary_decisions_backend(x$console)$backend
  before <- pairwise_batch_query(backend, c("runs", "status"), args, x$intent$run_id)
  seal <- before$data$saved_run$source_manifest_sha256
  child$signal(2L)
  child$wait(timeout = 20000)
  expect_identical(child$get_exit_status(), 130L)
  expect_error(resume_pairwise_decisions_run(x$reference),
               class = "pairwisellm_decisions_original_seal_required")
  status <- pairwise_decisions_status(x$reference, source_manifest_sha256 = seal)
  expect_identical(status$data$decisions$known_invocations, 0L)
  expect_identical(status$data$attempts, before$data$attempts)
  partial <- publish_pairwise_decisions_result_cut(reference = x$reference, source_manifest_sha256 = seal)
  expect_equal(nrow(partial$scientific), 8L)
  expect_equal(nrow(partial$model), 0L)
})

sealed_synthetic_fixture <- function() {
  skip_if_not(identical(read_backend_pin()$comparative_study_batch$sealed_synthetic_decisions_version, 1L),
              "Use the reviewed common build with sealed synthetic support.")
  ordinary_decisions_fixture(parent.frame())
}

test_that("installed synthetic start uses the locally saved seal and retains the original cut", {
  x <- sealed_synthetic_fixture()
  folder <- file.path(x$root, "guide")
  reference <- file.path(folder, "writing.decisions-run.json")
  original <- pairwiseLLM:::run_backend_process
  starts <- 0L
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    if (identical(head(args, 2L), c("runs", "start"))) {
      starts <<- starts + 1L
      intent <- pairwise_read_ordinary_decisions(reference)
      seal <- pairwise_saved_ordinary_decisions_seal(intent)
      expect_true(paste0("--preparation-seal=", seal) %in% args)
      status <- pairwise_decisions_status(reference, executable = executable)
      expect_identical(status$data$decisions$known_invocations, 0L)
      expect_identical(status$data$decisions$invocation_unknown, 0L)
    }
    original(executable, args, ...)
  })
  invisible(capture.output(cut <- x$example$run_synthetic_study(folder, progress = FALSE)))
  status <- pairwise_decisions_status(reference)
  expect_identical(status$run_status, "completed")
  expect_identical(status$data$decisions$known_invocations, 8L)
  expect_identical(list_pairwise_runs(folder, backend = x$console)$verification, "verified")
  reopened <- recover_pairwise_decisions_run(reference, executable = x$console)
  continued <- resume_pairwise_decisions_run(reference, executable = x$console, progress = FALSE)
  expect_identical(continued$reference, status$reference)
  expect_identical(reopened$status$reference, status$reference)
  expect_identical(starts, 1L)
  expect_identical(continued$data$decisions$known_invocations, 8L)
  expect_identical(continued$data$retry_operations, 0L)
  expect_identical(cut$provenance$source_manifest_sha256, status$reference$source_manifest_sha256)
  expect_identical(cut$scientific$original_order, x$study$schedule$original_order)
  expect_identical(cut$scientific$presented_order, x$study$schedule$presented_order)
  expect_identical(cut$scientific$pair_uid, x$study$schedule$pair_uid)
  expect_identical(cut$model$better_id, vapply(cut$scientific$presented_order, `[[`, "", 2L))
  expect_identical(pairwise_request_usage_summary(pairwise_request_usage(cut))$n_attempts, 8L)
  for (criterion in c("support", "clarity")) {
    expected <- cut$model[cut$model$trait_id == criterion, , drop = FALSE]
    expect_equal(nrow(expected), 4L)
    expect_identical(x$example$synthetic_bt_data(cut, criterion), build_bt_data(expected))
  }
  expect_error(x$example$synthetic_bt_data(cut, c("support", "clarity")), "one criterion")
})

test_that("CSV schedules cannot acquire an R seal or start an ordinary synthetic run", {
  x <- sealed_synthetic_fixture()
  csv <- file.path(x$folder, "quoted.csv")
  schedule <- x$study$schedule[c("pair_id", "pair_uid", "left_item_id", "right_item_id", "trait_id",
    "presented_order", "source_pair_uid", "reversal_group", "repetition_index", "is_reversal")]
  schedule$presented_order <- vapply(schedule$presented_order, jsonlite::toJSON, "")
  schedule$is_reversal <- tolower(as.character(schedule$is_reversal))
  utils::write.csv(schedule, csv, na = "", row.names = FALSE, eol = "\r\n")
  spec <- x$study$spec
  spec$pairs <- csv
  original <- pairwiseLLM:::run_backend_process
  commands <- character()
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    commands <<- c(commands, paste(head(args, 2L), collapse = " "))
    original(executable, args, ...)
  })
  instructions <- "write_pairwise_pairs"
  expect_error(run_pairwise_decisions(spec, x$intent$run_id, x$store, x$reference, progress = FALSE),
               instructions, class = "pairwisellm_invalid_spec")
  expect_false(file.exists(x$reference))
  expect_false(file.exists(pairwise_ordinary_decisions_config_path(x$reference)))
  expect_length(commands, 0L)

  # The backend can prepare CSV. Simulate a saved preparation from the earlier
  # integration candidate and check recovery and continuation independently.
  backend <- pairwise_sealed_synthetic_backend(x$console)$backend
  intent <- x$intent
  intent$schema_version <- 2L
  config <- pairwise_ordinary_decisions_config_path(intent$reference)
  write_pairwise_spec(spec, config)
  intent$config_sha256 <- pairwise_decisions_file_sha(config)
  identity <- pairwise_decisions_run_query(backend, intent, c("runs", "prepare-identity"))
  intent$preparation_identity <- identity$data$preparation_identity
  write_pairwise_wire(intent, intent$reference)
  prepared <- pairwise_decisions_run_query(backend, intent, c("runs", "prepare"),
    c(paste0("--config=", config), paste0("--preparation-identity=", intent$preparation_identity),
      "--expect-provider=mock", "--expect-endpoint=synthetic",
      paste0("--expect-config-sha256=", intent$config_sha256)))
  seal <- pairwise_decisions_preparation_seal(prepared, intent, backend)
  expect_error(recover_pairwise_decisions_run(intent$reference), instructions,
               class = "pairwisellm_invalid_spec")
  sidecar <- pairwise_ordinary_decisions_seal_path(intent)
  expect_false(file.exists(sidecar))
  write_pairwise_wire(list(intent = intent, source_manifest_sha256 = seal), sidecar)
  expect_error(resume_pairwise_decisions_run(intent$reference, progress = FALSE), instructions,
               class = "pairwisellm_invalid_spec")
  expect_error(publish_pairwise_decisions_result_cut(reference = intent$reference), instructions,
               class = "pairwisellm_invalid_spec")
  status <- pairwise_decisions_status(intent$reference)
  expect_identical(status$data$decisions$known_invocations, 0L)
  expect_identical(status$data$decisions$invocation_unknown, 0L)
  expect_false(any(commands %in% c("runs start", "results publish-decisions")))
})

test_that("unterminated JSONL schedules recover without forwarding and retain exact bytes", {
  x <- sealed_synthetic_fixture()
  original <- pairwiseLLM:::run_backend_process
  starts <- 0L
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    if (identical(head(args, 2L), c("runs", "start"))) starts <<- starts + 1L
    result <- original(executable, args, ...)
    if (identical(head(args, 2L), c("runs", "prepare"))) result$stdout <- ""
    result
  })
  rows <- readLines(file.path(x$folder, "pairs.jsonl"))
  jsonl <- file.path(x$folder, "unterminated.jsonl")
  writeBin(charToRaw(paste(paste0("  ", rows), collapse = "\r\n")), jsonl)
  spec <- x$study$spec
  spec$pairs <- jsonl
  ref <- x$reference
  expect_error(run_pairwise_decisions(spec, x$intent$run_id, x$store, ref, progress = FALSE),
    class = "pairwisellm_decisions_prepare_response_lost")
  expect_false(file.exists(paste0(ref, ".seal.json")))
  recovered <- recover_pairwise_decisions_run(ref)
  expect_identical(recovered$status$data$decisions$known_invocations, 0L)
  expect_identical(recovered$status$data$decisions$invocation_unknown, 0L)
  expect_identical(starts, 0L)
  continued <- resume_pairwise_decisions_run(ref, progress = FALSE)
  expect_identical(continued$reference, recovered$status$reference)
  expect_identical(continued$data$retry_operations, 0L)
  expect_identical(starts, 1L)
  cut <- publish_pairwise_decisions_result_cut(reference = ref)
  reopened <- import_pairwise_decisions_result_cut(ref, cut$provenance$handoff_sha256)
  expect_identical(reopened$provenance$source$raw_sha256, pairwise_decisions_file_sha(jsonl))
  for (field in c("pair_uid", "original_order", "presented_order", "repetition_index")) {
    expect_identical(reopened$scientific[[field]], x$study$schedule[[field]])
  }
  expect_identical(reopened$model$better_id, vapply(reopened$scientific$presented_order, `[[`, "", 2L))
  expect_identical(pairwise_request_usage_summary(pairwise_request_usage(reopened))$n_attempts, 8L)
  expect_identical(starts, 1L)
})

test_that("a lost prepare reply can be recovered without starting the original", {
  x <- sealed_synthetic_fixture()
  original <- pairwiseLLM:::run_backend_process
  phase <- "before-prepare"
  starts <- 0L
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    prepare <- identical(head(args, 2L), c("runs", "prepare"))
    if (prepare && phase == "before-prepare") {
      backend_process_error("Test timeout before prepare", "pairwisellm_backend_timeout")
    }
    if (identical(head(args, 2L), c("runs", "start"))) starts <<- starts + 1L
    result <- original(executable, args, ...)
    if (prepare && phase == "after-prepare") result$stdout <- ""
    result
  })
  absent <- file.path(x$folder, "absent.decisions-run.json")
  expect_error(run_pairwise_decisions(x$study$spec, "absent", x$store, absent,
                                     executable = x$console, progress = FALSE),
               class = "pairwisellm_decisions_prepare_response_lost")
  expect_error(recover_pairwise_decisions_run(absent, executable = x$console))
  expect_false(file.exists(paste0(absent, ".seal.json")))

  phase <- "after-prepare"
  expect_error(run_pairwise_decisions(x$study$spec, x$intent$run_id, x$store, x$reference,
                                     executable = x$console, progress = FALSE),
               class = "pairwisellm_decisions_prepare_response_lost")
  expect_false(file.exists(paste0(x$reference, ".seal.json")))
  expect_error(resume_pairwise_decisions_run(x$reference, executable = x$console, progress = FALSE),
               class = "pairwisellm_decisions_original_seal_required")
  listed <- list_pairwise_runs(x$folder, backend = x$console)
  expect_identical(listed$verification[listed$location == x$reference], "unverifiable")
  expect_identical(starts, 0L)

  recovered <- recover_pairwise_decisions_run(x$reference, executable = x$console)
  seal <- recovered$status$reference$source_manifest_sha256
  expect_identical(recovered$status$data$decisions$known_invocations, 0L)
  expect_identical(recovered$status$data$decisions$invocation_unknown, 0L)
  expect_identical(starts, 0L)
  expect_identical(pairwise_saved_ordinary_decisions_seal(pairwise_read_ordinary_decisions(x$reference)), seal)
  continued <- resume_pairwise_decisions_run(x$reference, executable = x$console, progress = FALSE)
  expect_identical(continued$run_status, "completed")
  expect_identical(continued$reference, recovered$status$reference)
  expect_identical(continued$data$decisions$known_invocations, 8L)
  expect_identical(starts, 1L)

  # The backend also binds file generation. Exercise an edited config on a
  # separate preparation instead of restoring bytes and reusing that source.
  edited <- file.path(x$folder, "edited.decisions-run.json")
  expect_error(run_pairwise_decisions(x$study$spec, "edited", x$store, edited,
                                     executable = x$console, progress = FALSE),
               class = "pairwisellm_decisions_prepare_response_lost")
  recover_pairwise_decisions_run(edited, executable = x$console)
  config <- pairwise_ordinary_decisions_config_path(edited)
  bytes <- readBin(config, "raw", n = file.size(config))
  writeBin(c(bytes, charToRaw(" ")), config)
  expect_error(resume_pairwise_decisions_run(edited, executable = x$console, progress = FALSE),
               class = "pairwisellm_unverified_decisions_run")
  expect_identical(starts, 1L)
})
