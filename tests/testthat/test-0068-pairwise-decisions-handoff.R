test_that("the Linux retained reader accepts only bounded regular files", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if(!nzchar(Sys.getenv("PAIRWISELLM_TEST_DECISIONS_RESULT_READER")),
          "Run with the installed comparative Decisions qualification.")
  folder <- normalizePath(withr::local_tempdir())
  read <- pairwiseLLM:::pairwise_decisions_retained_bytes
  regular <- file.path(folder, "regular")
  bytes <- charToRaw("result\r\n")
  writeBin(bytes, regular)
  expect_identical(read(regular, length(bytes)), bytes)
  expect_null(read(regular, length(bytes) - 1L))
  empty <- file.path(folder, "empty")
  expect_true(file.create(empty))
  expect_identical(read(empty, 0L), raw())
  linked_file <- file.path(folder, "linked-file")
  linked_dir <- file.path(folder, "linked-dir")
  expect_true(file.symlink(regular, linked_file))
  expect_true(file.symlink(folder, linked_dir))
  expect_null(read(linked_file, length(bytes)))
  expect_null(read(file.path(linked_dir, basename(regular)), length(bytes)))
  expect_null(read(folder, 8192L))
  expect_null(read("/dev/null", 8192L))
  fifo <- file.path(folder, "fifo")
  processx::run("mkfifo", fifo)
  expect_null(read(fifo, 8192L))
})

test_that("a fresh session imports the exact published grouped Decisions cuts offline", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_DECISIONS_RESULT_READER")
  skip_if(!nzchar(executable), "Run with the verified comparative Decisions result reader.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  producer <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM", executable)
  folder <- normalizePath(withr::local_tempdir())
  fixture <- normalizePath(test_path("fixtures", "compare-decisions-350"))
  bound <- p3_bound_fixture(folder, fixture)
  store <- bound$store
  reference <- file.path(folder, "run.json")
  run_id <- "001"
  prepared <- prepare_pairwise_decisions_run(bound$config, run_id, store, bound$saved$schedule_file,
                                             reference, producer)
  ref <- prepared$status$reference
  publish <- function(console = executable) {
    result <- processx::run(console, c("results", "publish-decisions", paste0("--run=", run_id),
                                         paste0("--store=", store), "--json"))
    jsonlite::parse_json(result$stdout)
  }
  zero <- publish()
  external_console <- Sys.getenv("PAIRWISELLM_TEST_DECISIONS_EXTERNAL_CUT")
  if (nzchar(external_console)) external_zero <- publish(external_console)
  partial_path <- file.path(folder, "partial.json")
  forwards <- file.path(folder, "forwards")
  env <- pairwiseLLM:::backend_process_env
  started <- withr::with_envvar(c(OPENAI_API_KEY = "inert-bound-sdk-placeholder"),
    with_mocked_bindings(start_pairwise_decisions_run(reference, producer),
      backend_process_env = function() c(env(), PYTHONPATH = fixture, PAIRWISE_DECISIONS_BOUND = "1",
        PAIRWISE_DECISIONS_MODE = "sched1_partial", PAIRWISE_DECISIONS_RECEIPTS = forwards,
        PAIRWISE_DECISIONS_CUT_STORE = store, PAIRWISE_DECISIONS_PARTIAL_HANDOFF = partial_path,
        PAIRWISE_DECISIONS_HANDOFF_EXECUTABLE = executable),
      .package = "pairwiseLLM"))
  expect_identical(started$exit_status, 3L)
  partial <- jsonlite::read_json(partial_path)
  full <- publish()
  if (nzchar(external_console)) {
    external_full <- publish(external_console)
    parent <- file.path(folder, "reserved-exports")
    dir.create(parent, mode = "0700")
    destination <- file.path(parent, "selected")
    alternate <- file.path(parent, "later")
    directory <- pairwiseLLM:::pairwise_decisions_run_directory(store, run_id)
    original_digest <- materialize_pairwise_external_fixture(external_zero, directory, destination)
    later_digest <- materialize_pairwise_external_fixture(external_full, directory, alternate)
    expect_false(identical(original_digest, later_digest))

    recover <- function(digest, name) {
      recover_pairwise_decisions_result_cut(run_id, store, ref$source_manifest_sha256,
        bound$saved$schedule_file, destination, file.path(folder, name),
        handoff_sha256 = digest, executable = external_console)
    }
    earlier_cut <- recover(original_digest, "earlier.json")
    expect_identical(earlier_cut$provenance$manifest$result_high_water_mark, 0L)

    parked <- file.path(parent, "original")
    expect_true(file.rename(destination, parked))
    expect_true(Sys.chmod(parent, "0777"))
    expect_true(file.rename(alternate, destination))
    expect_error(with_mocked_bindings(recover(NULL, "would-substitute.json"),
      pairwise_external_decisions_reader = function(...) stop("the console must not run"),
      .package = "pairwiseLLM"), "trusted cut directory")
    expect_false(file.exists(file.path(folder, "would-substitute.json")))
    expect_identical(p2_manifest_sha(file.path(parked, "handoff.json")), original_digest)
    expect_error(recover(original_digest, "wrong-original.json"), class = "pairwisellm_backend_command_error")
    later_cut <- recover(later_digest, "later.json")
    expect_identical(later_cut$provenance$manifest$result_high_water_mark, 12L)
    expect_identical(later_cut$provenance$handoff_sha256, later_digest)
    expect_identical(later_cut$audit$occurrences, earlier_cut$audit$occurrences)
  }
  pins <- vapply(list(zero, partial, full), function(x) x$data$handoff_sha256, "")
  expect_length(unique(pins), 3L)
  expect_identical(readLines(forwards), rep(c("sched1_partial 2", "sched1_partial 1"), 4L))
  pairs <- bound$inputs$pairs
  legacy <- import_pairwise_decisions_results(pairs, run_id, store, ref$source_manifest_sha256,
    producer, bound$saved$schedule_file)
  unlink(c(bound$config, bound$inputs$responses, bound$saved$pair_presentations))

  inventory <- function() {
    paths <- list.files(store, all.files = TRUE, recursive = TRUE, full.names = TRUE)
    setNames(vapply(paths, function(path) {
      con <- file(path, "rb")
      on.exit(close(con))
      paste0(openssl::sha256(con))
    }, ""), paths)
  }
  before <- inventory()
  files <- names(before)
  directories <- list.dirs(store)
  registry <- file.path(store, "registry.sqlite3")
  references <- file.path(folder, c("zero-cut.json", "partial-cut.json", "settled-cut.json"))
  child <- function() {
    library(pairwiseLLM)
    args <- commandArgs(TRUE)
    stopifnot(!nzchar(Sys.getenv("OPENAI_API_KEY")), Sys.getpid() != as.integer(args[5L]))
    run <- pairwiseLLM:::run_backend_process
    testthat::local_mocked_bindings(run_backend_process = function(executable, args, ...) {
      if (identical(args[[1L]], "--read-retained")) {
        stopifnot(identical(executable, pairwiseLLM:::backend_exec_helper()), length(args) == 3L)
      } else {
        stopifnot(paste(head(args, 2L), collapse = " ") %in%
          c("--version", "installed-identity --json", "results open-decisions"))
      }
      stopifnot(is.null(list(...)[["openai_key"]]))
      run(executable, args, ...)
    }, .package = "pairwiseLLM")
    saveRDS(lapply(args[2:4], import_pairwise_decisions_result_cut), args[1L])
  }
  script <- file.path(folder, "reopen.R")
  result <- file.path(folder, "cuts.rds")
  writeLines(c("local(", deparse(body(child)), ")"), script)
  entries <- c(directories, files)
  modes <- file.info(entries)$mode
  bound_cuts <- tryCatch({
    Sys.chmod(files, "0400")
    Sys.chmod(directories, "0500")
    Sys.chmod(registry, "0000")
    if (Sys.info()[["effective_user"]] != "root") {
      expect_true(all(file.access(entries, 2L) != 0L))
      expect_true(file.access(registry, 4L) != 0L)
    }
    selected <- withr::with_options(list(pairwisellm.backend = executable),
      lapply(seq_along(references), function(i) {
        import_pairwise_decisions_result_cut(reference, pins[[i]], reference_out = references[[i]])
      }))
    processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", script, result, references, Sys.getpid()),
      env = c("current", OPENAI_API_KEY = "", PAIRWISELLM_BACKEND = executable,
              R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
      timeout = 120)
    selected
  }, finally = Sys.chmod(entries, modes))
  expect_identical(inventory(), before)
  cuts <- readRDS(result)
  expect_identical(cuts, bound_cuts)
  expect_identical(jsonlite::read_json(references[[2L]])$run, ref)
  expect_identical(vapply(cuts, function(x) x$provenance$handoff_sha256, ""), pins)
  expect_true(all(vapply(cuts, function(x) is.null(x$provenance$run_status), TRUE)))
  expect_identical(vapply(cuts, function(x) x$provenance$manifest$result_high_water_mark, 0L),
                   c(0L, 2L, 12L))
  expect_identical(vapply(cuts, function(x) x$provenance$cut_complete, TRUE), c(FALSE, FALSE, TRUE))
  statuses <- rep(c("choice_probability_mismatch", "accepted", "invalid_confidence"), 4L)
  expect_identical(lapply(cuts, function(x) x$scientific$status),
    list(rep("unresolved", 12L), c(statuses[1:2], rep("unresolved", 10L)), statuses))
  for (cut in cuts) {
    expect_identical(cut$audit$occurrences, legacy$audit$occurrences)
    expect_identical(cut$scientific$pair_uid, pairs$pair_uid)
    expect_identical(cut$scientific$presented_order, pairs$presented_order)
    expect_identical(cut$scientific$original_order, legacy$scientific$original_order)
    expect_identical(cut$scientific$repetition_index, pairs$repetition_index)
  }
  usage <- lapply(cuts, function(x) Filter(Negate(is.null), lapply(x$audit$physical, `[[`, "selected_usage")))
  expect_identical(lengths(usage), c(0L, 1L, 8L))
  expect_identical(vapply(usage, function(x) sum(vapply(x, `[[`, 0L, "input_tokens")), 0L),
                   c(0L, 120L, 960L))
  settled_usage <- pairwise_request_usage(cuts[[3L]])
  expect_equal(nrow(settled_usage), 8L)
  expect_identical(sum(settled_usage$input_tokens), 960)
  expect_true(all(!is.na(match(cuts[[3L]]$audit$questions$attempt_id, settled_usage$attempt_id))))
  expect_identical(cuts[[3L]]$audit, legacy$audit)
  expect_identical(cuts[[3L]]$model, legacy$model)
  expect_identical(cuts[[3L]]$scientific[names(legacy$scientific)], legacy$scientific)
  expect_identical(build_bt_data(cuts[[2L]]$model), build_bt_data(legacy$model)[1L, ])
  expect_identical(build_bt_data(cuts[[3L]]$model), build_bt_data(legacy$model))
  accepted <- cuts[[3L]]$scientific[statuses == "accepted", ]
  expect_identical(accepted$confidence, rep(.83, 4L))
  expect_identical(accepted$p_first, accepted$p_second)
  expect_identical(accepted$p_first, rep(.5, 4L))

  reopen <- function(pin = pins[[2L]], path = reference) {
    import_pairwise_decisions_result_cut(path, pin, executable)
  }
  expect_error(import_pairwise_decisions_result_cut(reference, executable = executable), "handoff_sha256")
  expect_identical(reopen(), cuts[[2L]])
  expect_identical(reopen(path = references[[2L]]), cuts[[2L]])
  expect_error(reopen(pins[[3L]], references[[2L]]), "saved result reference")
  saved <- jsonlite::read_json(references[[2L]])
  stale_cut <- saved
  stale_cut$handoff_sha256 <- pins[[3L]]
  wrong <- file.path(folder, "wrong-cut.json")
  jsonlite::write_json(stale_cut, wrong, auto_unbox = TRUE)
  reopen_saved <- function(path) import_pairwise_decisions_result_cut(path, executable = executable)
  expect_error(reopen_saved(wrong), "bundle ID in the saved result reference")
  stale_cut <- saved
  stale_cut$run$configuration_sha256 <- strrep("0", 64L)
  jsonlite::write_json(stale_cut, wrong, auto_unbox = TRUE)
  expect_error(reopen_saved(wrong), "saved settings and schedule seals")
  stale_cut <- saved
  stale_cut$schema_version <- 2L
  jsonlite::write_json(stale_cut, wrong, auto_unbox = TRUE)
  expect_error(reopen_saved(wrong), "saved result reference")
  linked <- file.path(folder, "linked-cut.json")
  expect_true(file.symlink(references[[2L]], linked))
  expect_error(reopen_saved(linked), "manifest bytes")

  save_cut <- function(destination, pin = pins[[2L]]) {
    import_pairwise_decisions_result_cut(reference, pin, executable, reference_out = destination)
  }
  expect_error(save_cut(references[[2L]], pins[[3L]]), class = "pairwisellm_file_write_failed")
  expect_identical(jsonlite::read_json(references[[2L]]), saved)
  expect_error(save_cut(file.path(store, "cut.json")), "outside the original execution store")
  store_alias <- file.path(folder, "store-alias")
  expect_true(file.symlink(store, store_alias))
  expect_error(save_cut(file.path(store_alias, "cut.json")), "outside the original execution store")
  unverified <- file.path(folder, "unverified.json")
  expect_error(save_cut(unverified, strrep("0", 64L)), class = "pairwisellm_backend_command_error")
  expect_false(file.exists(unverified))

  expect_error(reopen("bad"), class = "pairwisellm_invalid_spec")
  expect_error(reopen(strrep("0", 64L)), class = "pairwisellm_backend_command_error")
  other_reader <- Sys.getenv("PAIRWISELLM_TEST_BATCH_RESULT_READER")
  if (nzchar(other_reader)) {
    expect_error(import_pairwise_decisions_result_cut(reference, pins[[2L]], other_reader),
                 class = "pairwisellm_decisions_backend_build_mismatch")
  }
  bad <- file.path(folder, "stale.json")
  stale <- ref
  stale$source_manifest_sha256 <- strrep("0", 64L)
  jsonlite::write_json(stale, bad, auto_unbox = TRUE)
  expect_error(reopen(path = bad), "saved result handoff")
  stale <- ref
  stale$configuration_sha256 <- strrep("0", 64L)
  jsonlite::write_json(stale, bad, auto_unbox = TRUE)
  expect_error(reopen(path = bad), "saved settings and schedule seals")
  stale <- ref
  stale$preparation_identity <- "different-preparation"
  jsonlite::write_json(stale, bad, auto_unbox = TRUE)
  expect_error(reopen(path = bad), "sealed preparation identity")
  stale <- ref
  stale$schema_version <- 2L
  stale$preparation_identity <- NULL
  jsonlite::write_json(stale, bad, auto_unbox = TRUE)
  expect_identical(reopen(path = bad), cuts[[2L]])
  legacy_result_ref <- file.path(folder, "result-from-legacy.json")
  expect_identical(import_pairwise_decisions_result_cut(bad, pins[[2L]], executable,
    reference_out = legacy_result_ref), cuts[[2L]])
  expect_identical(reopen_saved(legacy_result_ref), cuts[[2L]])
  # The legacy writer accepts bare references larger than the saved-cut cap.
  # Pad a genuine run reference and verify the same handoff and scientific cut.
  padded <- file.path(folder, "large-bare-run.json")
  writeLines(c(strrep(" ", 16384L), readLines(bad)), padded)
  expect_gt(file.size(padded), 16384)
  expect_identical(reopen(path = padded), cuts[[2L]])
  writeLines(c(strrep(" ", 16384L), readLines(legacy_result_ref)), padded)
  expect_error(reopen_saved(padded), "saved result reference size")
  replacement <- file.path(folder, "replacement")
  dir.create(replacement)
  expect_true(file.copy(store, replacement, recursive = TRUE))
  stale <- ref
  stale$store <- file.path(replacement, basename(store))
  jsonlite::write_json(stale, bad, auto_unbox = TRUE)
  expect_error(reopen(path = bad), class = "pairwisellm_backend_command_error")

  with_bad_bytes <- function(path, code) {
    bytes <- readBin(path, "raw", n = file.size(path))
    on.exit(writeBin(bytes, path))
    writeBin(c(bytes, as.raw(10L)), path)
    force(code)
  }
  with_bad_bytes(ref$schedule_file, expect_error(reopen(), "schedule commitment"))
  with_bad_bytes(partial$artifacts$handoff, expect_error(reopen(), class = "pairwisellm_backend_command_error"))
  canonical <- cuts[[2L]]$provenance$canonical_export$files[[1L]]
  run_dir <- dirname(dirname(cuts[[2L]]$provenance$manifest_path))
  canonical_path <- file.path(run_dir, canonical$relative_path)
  # Replace the result bytes after the genuine CLI attests to the cut.
  canonical_bytes <- readBin(canonical_path, "raw", n = file.size(canonical_path))
  run <- pairwiseLLM:::run_backend_process
  reject_after_open <- function(change) {
    with_mocked_bindings(expect_error(save_cut(unverified), "canonical result export"),
      run_backend_process = function(executable, args, ...) {
        result <- run(executable, args, ...)
        if (identical(head(args, 2L), c("results", "open-decisions"))) change()
        result
      }, .package = "pairwiseLLM")
  }
  tryCatch(reject_after_open(function() writeBin(c(canonical_bytes, as.raw(10L)), canonical_path)),
           finally = writeBin(canonical_bytes, canonical_path))
  outside <- file.path(folder, "outside-results")
  writeBin(canonical_bytes, outside)
  tryCatch(reject_after_open(function() {
    unlink(canonical_path)
    expect_true(file.symlink(outside, canonical_path))
  }), finally = {
    unlink(canonical_path)
    writeBin(canonical_bytes, canonical_path)
  })
  expect_false(file.exists(unverified))
  expect_identical(inventory(), before)
  expect_identical(readLines(forwards), rep(c("sched1_partial 2", "sched1_partial 1"), 4L))
})
