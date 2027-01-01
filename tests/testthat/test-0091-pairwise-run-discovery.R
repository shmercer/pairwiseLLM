test_that("only independent legacy Batch receipts can reopen if project storage is unavailable", {
  store <- pairwise_base_dir(withr::local_tempdir())
  receipt <- file.path(store, "pairwise-batch.json")
  file.create(file.path(store, "authority.sqlite3"))
  pin <- read_backend_pin()
  ref <- list(kind = pairwise_native_batch_routes$openai$kind, schema_version = 1L,
    backend = pin$managed_study_backend_h_release, run_id = "original",
    store = store, source_manifest_sha256 = strrep("a", 64L),
    schedule_sha256 = strrep("b", 64L), crosswalk_sha256 = strrep("c", 64L))
  write_pairwise_wire(ref, receipt)
  code <- "project_authority_unavailable"
  local_mocked_bindings(pairwise_project_location = function(...) {
    stop(errorCondition("Private project storage is unavailable.",
      class = "pairwisellm_project_storage_error", code = code))
  })
  expect_identical(pairwise_verify_native_batch_reference(receipt), ref)
  expect_identical(pairwise_verify_native_batch_reference(ref), ref)

  dir.create(file.path(store, ".judgmentllm-project-v1"))
  expect_error(pairwise_verify_native_batch_reference(store), class = "pairwisellm_project_storage_error")
  unlink(file.path(store, ".judgmentllm-project-v1"), recursive = TRUE)

  modern <- ref
  modern$backend <- pin$managed_project_storage_candidate
  unlink(receipt)
  write_pairwise_wire(modern, receipt)
  expect_error(pairwise_verify_native_batch_reference(store), class = "pairwisellm_project_storage_error")
  unlink(receipt)
  write_pairwise_wire(ref, receipt)

  code <- "project_binding_conflict"
  expect_error(pairwise_verify_native_batch_reference(store), class = "pairwisellm_project_storage_error")
})

test_that("empty projects and unreadable or malformed records do not require a console", {
  project <- pairwise_base_dir(withr::local_tempdir())
  missing_console <- file.path(project, "missing-console")
  empty <- list_pairwise_runs(project, backend = missing_console)
  expect_identical(nrow(empty), 0L)
  expect_named(empty, c("saved_original", "recovery_path", "authority_bytes",
    "location", "verification", "status", "run_id", "provider", "model",
    "mode", "created_at", "planned_tasks", "completed_tasks", "interrupted",
    "provider_outcome_unresolved", "detail"))

  malformed <- file.path(project, "malformed")
  dir.create(malformed)
  writeLines("{", file.path(malformed, "pairwise-batch.json"))
  unreadable <- file.path(project, "unreadable")
  dir.create(unreadable)
  dir.create(file.path(unreadable, "pairwise-batch.json"))
  discovered <- list_pairwise_runs(project, backend = missing_console)
  expect_named(discovered, names(empty))
  expect_identical(discovered$verification, c("invalid_record", "unreadable"))
  expect_true(all(is.na(discovered$status)))

  if (.Platform$OS.type != "windows") {
    inaccessible <- file.path(project, "inaccessible")
    dir.create(inaccessible)
    writeLines("{}", file.path(inaccessible, "pairwise-batch.json"))
    withr::defer(Sys.chmod(inaccessible, "0700"))
    Sys.chmod(inaccessible, "0000")
    if (file.access(inaccessible, mode = 5L) != 0L) {
      expect_no_warning(records <- list_pairwise_runs(project, backend = missing_console))
      expect_identical(records$verification[records$location == inaccessible], "unreadable")
    }
  }
})

test_that("saved Batch controls references retain the exact historical backend role", {
  pin <- read_backend_pin()
  role <- "managed_project_storage_batch_controls"
  payload <- "6d331f973b358e9b4f7f947382e88cef4cf6d241dc9ca33bfefe06d02f448315"
  original <- list(backend = pin[[role]])
  expect_identical(original$backend$package_payload_sha256, payload)
  expect_identical(pairwise_saved_study_batch_role(original, pin), role)
  expect_identical(pairwise_saved_backend_roles(pin, payload), role)
  expect_false(role %in% pairwise_saved_backend_roles(pin, NULL))
  expect_true(pairwise_managed_saved_cut_payload(payload))
})

test_that("saved run discovery reports retained local interruptions independently of unresolved sends", {
  project <- pairwise_base_dir(withr::local_tempdir())
  listing_path <- project
  outside <- pairwise_base_dir(withr::local_tempdir())
  if (.Platform$OS.type == "unix") {
    listing_path <- file.path(outside, "project-alias")
    expect_true(file.symlink(project, listing_path))
    expect_true(file.symlink(outside, file.path(project, "external-alias")))
  }
  batch_store <- file.path(project, "batch")
  decisions_store <- file.path(project, "decisions")
  dir.create(batch_store)
  dir.create(decisions_store)
  make_ref <- function(store, run_id, seal, kind) {
    list(kind = kind, store = store, run_id = run_id, source_manifest_sha256 = strrep(seal, 64L))
  }
  batch_ref <- make_ref(batch_store, "batch-run", "a", "pairwise_openai_responses_batch")
  decisions_ref <- make_ref(decisions_store, "decisions-run", "b", "pairwise_grouped_decisions_preparation")
  pairwiseLLM:::write_pairwise_wire(batch_ref, file.path(batch_store, "pairwise-batch.json"))
  pairwiseLLM:::write_pairwise_wire(decisions_ref, file.path(project, "decisions.json.prepare.json"))
  pairwiseLLM:::write_pairwise_wire(decisions_ref, file.path(project, "duplicate.json.prepare.json"))
  status <- function(ref, mode) list(reference = ref, mode = mode, report = list(
    run_id = ref$run_id, run_status = "partial", data = list(provider = "openai", model = "gpt-6-luna",
      batch = list(unresolved_operations = 1L), submission_certainty = list(unknown = 1L))))
  exit <- 3L
  launches <- 0L
  local_mocked_bindings(
    pairwisellm_backend = function(...) list(executable = "console"),
    pairwise_saved_batch_status = function(...) status(batch_ref, "batch_native"),
    pairwise_saved_decisions_status = function(...) status(decisions_ref, "live"),
    run_backend_process = function(...) {
      launches <<- launches + 1L
      if (is.null(exit)) signalCondition(structure(list(message = "Test interrupt"),
        class = c("interrupt", "condition")))
      list(status = exit, stdout = "")
    }
  )
  expect_identical(pairwise_run_backend_operation(batch_ref, "console")$status, 3L)
  before <- list_pairwise_runs(listing_path)
  expect_identical(before$verification, rep("verified", 2L))
  expect_setequal(before$run_id, c(batch_ref$run_id, decisions_ref$run_id))
  expect_true(all(is.na(before$interrupted)))
  expect_true(all(before$provider_outcome_unresolved))
  exit <- 130L
  expect_identical(pairwise_run_backend_operation(batch_ref, "console")$status, 130L)
  exit <- NULL
  interrupted <- tryCatch(pairwise_run_backend_operation(decisions_ref, "console"), interrupt = identity)
  expect_s3_class(interrupted, "interrupt")

  # Discovery reads the records in a separate call without changing run state.
  after <- list_pairwise_runs(listing_path)
  expect_identical(after$interrupted, c(TRUE, TRUE))
  expect_identical(after$provider_outcome_unresolved, before$provider_outcome_unresolved)
  expect_identical(after$status, before$status)
  expected <- after$run_id == decisions_ref$run_id
  expected[!expected] <- NA
  marker <- pairwise_run_interruption_path(batch_ref)
  if (.Platform$OS.type == "unix") {
    outside_marker <- file.path(outside, "marker.json")
    expect_true(file.rename(marker, outside_marker))
    expect_true(file.symlink(outside_marker, marker))
    outside_before <- readLines(outside_marker)
    linked <- list_pairwise_runs(listing_path)
    expect_identical(linked$interrupted, expected)
    expect_true(file.remove(marker))
    expect_identical(readLines(outside_marker), outside_before)
  }
  writeLines('{"kind":"pairwise_local_interruption"}', marker)
  tampered <- list_pairwise_runs(listing_path)
  expect_identical(tampered$interrupted, expected)

  external <- make_ref(outside, "outside-run", "c", decisions_ref$kind)
  pairwiseLLM:::write_pairwise_wire(external, file.path(project, "outside.json.prepare.json"))
  if (.Platform$OS.type == "unix") {
    alias_ref <- decisions_ref
    alias_ref$store <- file.path(listing_path, "decisions")
    pairwiseLLM:::write_pairwise_wire(alias_ref, file.path(project, "aliased.json.prepare.json"))
  }
  contained <- list_pairwise_runs(listing_path)
  expect_identical(contained$run_id[contained$verification == "verified"], before$run_id)
  expect_identical(contained$verification[basename(contained$location) == "outside.json"], "location_mismatch")
  if (.Platform$OS.type == "unix") {
    expect_identical(contained$verification[basename(contained$location) == "aliased.json"], "location_mismatch")
  }
  expect_identical(launches, 3L)
})

test_that("installed discovery distinguishes original Batch stores and relocated copies", {
  console <- Sys.getenv("PAIRWISELLM_TEST_STUDY_BATCH")
  skip_if(!nzchar(console), "Use the verified common study Batch console.")
  project <- pairwise_base_dir(withr::local_tempdir())
  helper <- system.file("examples", "study-handoff", "native-batch.R", package = "pairwiseLLM",
                        mustWork = TRUE)
  example <- new.env()
  sys.source(helper, envir = example)
  withr::local_options(list(pairwisellm.backend = console))
  first <- example$prepare_native_comparisons(file.path(project, "first"), "openai")
  second <- example$prepare_native_comparisons(file.path(project, "second"), "gemini")

  copy_dir <- file.path(project, "copied")
  dir.create(copy_dir)
  expect_true(file.copy(first$reference$store, copy_dir, recursive = TRUE))
  listing_path <- project
  if (.Platform$OS.type == "unix") {
    expect_true(file.symlink(first$reference$store, file.path(project, "alias")))
    listing_path <- file.path(withr::local_tempdir(), "project-alias")
    expect_true(file.symlink(project, listing_path))
  }
  expected_locations <- c(first$reference$store, second$reference$store)
  records <- list_pairwise_runs(listing_path)
  verified <- records[records$verification == "verified", ]
  expect_setequal(verified$location, expected_locations)
  expect_identical(verified$run_id, rep("writing-study", 2L))
  expect_identical(verified$mode, rep("batch_native", 2L))
  expect_true(all(verified$planned_tasks == 4))
  expect_true(all(verified$completed_tasks == 0))
  expect_true(all(nzchar(verified$created_at)))
  expect_false(any(verified$provider_outcome_unresolved))
  expect_identical(records$verification[records$location == file.path(copy_dir, "store")],
                   "location_mismatch")
  expect_true(all(is.na(records$status[records$verification != "verified"])))

  reference_status <- pairwise_batch_status(first$reference)
  expect_identical(reference_status$run_status, verified$status[verified$location == first$reference$store])
  backend <- pairwisellm_backend(console)
  for (original in list(first, second)) {
    ref <- original$reference
    store <- ref$store
    crosswalk <- pairwise_batch_file_crosswalk(backend, pairwise_native_batch_args(ref), ref$run_id,
      pairwise_batch_run_directory(store, ref$run_id), ref$source_manifest_sha256)
    expect_true(file.remove(crosswalk$path))
    files <- function() list.files(store, all.files = TRUE, recursive = TRUE, no.. = TRUE)
    ref_path <- file.path(store, "pairwise-batch.json")
    ref_bytes <- readBin(ref_path, "raw", file.size(ref_path))
    before <- files()
    for (field in c("schedule_sha256", "crosswalk_sha256")) {
      altered <- ref
      altered[[field]] <- strrep("0", 64L)
      writeLines(pairwise_jsonl_line(altered), ref_path)
      record <- list_pairwise_runs(store, backend = console)
      expect_identical(record$verification, "unverifiable")
      expect_true(is.na(record$status))
      expect_identical(files(), before)
    }
    writeBin(ref_bytes, ref_path)
    expect_identical(list_pairwise_runs(store, backend = console)$verification, "verified")
    expect_identical(files(), before)
    expect_false(file.exists(crosswalk$path))
  }
  moved <- file.path(project, "moved")
  expect_true(file.rename(file.path(project, "first"), moved))
  reopened <- list_pairwise_runs(project, backend = console)
  expect_identical(reopened$verification[reopened$location == file.path(moved, "store")],
                   "location_mismatch")
  expect_identical(reopened$location[reopened$verification == "verified"], second$reference$store)
  result <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", paste(
    "args <- commandArgs(TRUE); runs <- pairwiseLLM::list_pairwise_runs(args[[1L]], args[[2L]]);",
    "stopifnot(identical(runs$model[runs$verification == 'verified'], 'gemini-3.5-flash-lite'))"
  ), project, console), error_on_status = FALSE)
  expect_identical(result$status, 0L, info = result$stderr)
})

test_that("the installed synthetic study script plans and previews with ordinary public calls", {
  console <- Sys.getenv("PAIRWISELLM_TEST_STUDY_BATCH")
  skip_if(!nzchar(console), "Use the verified common study Batch console.")
  withr::local_options(list(pairwisellm.backend = console))
  example <- new.env()
  script <- system.file("examples", "study-handoff", "synthetic-study.R", package = "pairwiseLLM",
                        mustWork = TRUE)
  sys.source(script, envir = example)
  folder <- file.path(withr::local_tempdir(), "synthetic-study")
  expect_false(dir.exists(folder))
  output <- capture.output(study <- example$prepare_synthetic_study(folder))
  expect_true(any(grepl("footbridge", output, fixed = TRUE)))
  expect_identical(study$plan$provider, "mock")
  expect_identical(study$plan$orientation, c(forward = 4L, reversed = 4L))
  expect_identical(study$plan$intentional_repeats, 4L)
  expect_identical(study$plan$requests, 8L)
  expect_null(study$plan$estimated_cost)
  expect_identical(study$schedule$presented_order[[1L]], c("001", "007"))
  expect_identical(study$preview$pair_uid, study$schedule$pair_uid[[1L]])
  expect_false(file.exists(file.path(folder, "registry.sqlite3")))
})
