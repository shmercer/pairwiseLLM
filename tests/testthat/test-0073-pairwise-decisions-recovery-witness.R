test_that("genuine #206 lost-reply recovery reopens the selected cut and refuses substitution", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_DECISIONS_EXTERNAL_CUT")
  skip_if(!nzchar(executable), "Run with the verified JudgmentLLM #206 console.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if(identical(Sys.info()[["effective_user"]], "root"), "Use an ordinary non-root Linux user.")
  python <- Sys.which("python3")
  skip_if(!nzchar(python), "Python is required to checkpoint the disposable fixture.")

  witness_root <- Sys.getenv("PAIRWISELLM_TEST_DECISIONS_WITNESS_ROOT")
  root <- if (nzchar(witness_root)) normalizePath(witness_root, mustWork = TRUE) else tempdir()
  folder <- tempfile("p351-recovery-", tmpdir = root)
  stopifnot(dir.create(folder, mode = "0700"))
  folder <- normalizePath(folder)
  withr::defer(unlink(folder, recursive = TRUE, force = TRUE))
  parent <- file.path(folder, "reserved")
  stopifnot(dir.create(parent, mode = "0700"))
  issue <- p3_publication_ancestry_issue(parent, python)

  bound <- p3_bound_fixture(folder, normalizePath(test_path("fixtures", "compare-decisions-350")))
  run_id <- "recovery-witness"
  store <- bound$store
  backend_env <- pairwiseLLM:::backend_process_env()
  runner <- pairwiseLLM:::run_backend_process
  reader <- pairwiseLLM:::pairwise_external_decisions_reader(executable)
  expect_identical(reader$pin$commit, "e795356ca142e2a2c4c3568a31a5443e8c5cae0c")
  cli <- function(command, ..., ok = TRUE) {
    reply <- runner(executable, c(command, paste0("--run=", run_id),
      paste0("--store=", store), ..., "--json"))
    expect_identical(reply$status == 0L, ok)
    jsonlite::parse_json(reply$stdout)
  }
  prepared <- cli(c("runs", "prepare"), paste0("--config=", bound$config))
  seal <- p2_manifest_sha(prepared$artifacts$manifest)
  registry <- file.path(store, "registry.sqlite3")
  quiescent <- function(code) {
    checkpoint <- paste("import sqlite3, sys; db = sqlite3.connect(sys.argv[1]);",
      "assert db.execute('PRAGMA wal_checkpoint(TRUNCATE)').fetchone()[0] == 0; db.close()")
    processx::run(python, c("-I", "-c", checkpoint, registry), env = backend_env)
    expect_false(any(file.exists(paste0(registry, c("-wal", "-shm", "-journal")))))
    paths <- c(registry, store)
    modes <- file.info(paths)$mode
    tryCatch({
      expect_true(all(Sys.chmod(paths, c("0400", "0500"))))
      expect_true(all(file.access(paths, 2L) != 0L))
      force(code)
    }, finally = Sys.chmod(paths, modes))
  }
  destination <- file.path(parent, "selected")
  reference <- file.path(folder, "selected.json")
  publish <- function(destination, reference_out) {
    publish_pairwise_decisions_result_cut(run_id, store, seal, bound$saved$schedule_file,
      destination, reference_out, source_quiescent = TRUE, executable = executable)
  }
  recover <- function(reference_out, digest = NULL) {
    recover_pairwise_decisions_result_cut(run_id, store, seal, bound$saved$schedule_file,
      destination, reference_out, handoff_sha256 = digest, executable = executable)
  }
  receipt <- function(path) {
    path <- file.path(path, "handoff.json")
    list(digest = p2_manifest_sha(path), data = jsonlite::read_json(path))
  }

  if (!is.null(issue)) {
    refused <- quiescent(cli(c("results", "publish-decisions"), paste0("--destination=", destination),
                             "--source-quiescent", ok = FALSE))
    expect_identical(refused$error$category, "validation")
    expect_match(refused$error$message, "ancestors must be controlled by trusted owners")
    expect_false(any(file.exists(destination, reference)))
    reason <- paste(issue, refused$error$message)
    if (nzchar(witness_root)) stop(reason, call. = FALSE)
    skip(reason)
  }

  quiescent(expect_error(with_mocked_bindings(publish(destination, reference),
    run_backend_process = function(exe, args, ...) {
      result <- runner(exe, args, ...)
      if (identical(head(args, 2L), c("results", "publish-decisions"))) {
        if (!identical(result$status, 0L)) stop(result$stdout, result$stderr)
        stop("synthetic lost publication reply")
      }
      result
    }, .package = "pairwiseLLM"), "synthetic lost publication reply"))
  expect_true(dir.exists(destination))
  expect_false(file.exists(reference))
  original <- receipt(destination)
  selected <- recover(reference)
  expect_identical(selected$provenance$handoff_sha256, original$digest)
  marks <- c("result_high_water_mark", "usage_high_water_mark", "event_high_water_mark")
  expect_identical(selected$provenance$manifest[marks], original$data[marks])
  expect_identical(original$data$result_high_water_mark, 0L)

  # A new process discovers the cut from the saved reference alone.
  fresh <- file.path(folder, "reopen.R")
  writeLines(c(
    "library(pairwiseLLM)",
    "args <- commandArgs(TRUE)",
    "stopifnot(Sys.getpid() != as.integer(args[7L]))",
    "cut <- import_pairwise_decisions_result_cut(args[1L], executable = args[2L])",
    "stopifnot(identical(cut$provenance$handoff_sha256, args[3L]),",
    "  identical(cut$provenance$manifest$result_high_water_mark, as.integer(args[4L])),",
    "  identical(cut$provenance$manifest$usage_high_water_mark, as.integer(args[5L])),",
    "  identical(cut$provenance$manifest$event_high_water_mark, as.integer(args[6L])))",
    "cat('P351_RECOVERY_WITNESS_REOPENED\\n')"
  ), fresh)
  child <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", fresh,
    reference, executable, original$digest, unlist(original$data[marks]), Sys.getpid()),
    env = c(backend_env, R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    timeout = 60000L)
  expect_identical(trimws(child$stdout), "P351_RECOVERY_WITNESS_REOPENED")

  # Advance the sealed run locally, without start or any provider operation.
  # Cancellation changes the event watermark and leaves the result mark zero.
  expect_identical(cli(c("runs", "cancel"))$run_status, "cancelled")
  alternate <- file.path(parent, "later")
  later <- quiescent(publish(alternate, file.path(folder, "later.json")))
  expect_gt(later$provenance$manifest$event_high_water_mark, original$data$event_high_water_mark)
  expect_identical(later$provenance$manifest$result_high_water_mark, original$data$result_high_water_mark)
  expect_false(identical(later$provenance$handoff_sha256, original$digest))

  parked <- file.path(parent, "original")
  expect_true(file.rename(destination, parked))
  tryCatch({
    # Make this disposable parent shared-writable even under a restrictive umask.
    expect_true(Sys.chmod(parent, "0777", use_umask = FALSE))
    expect_identical(file.info(parent)$mode, as.octmode("0777"))
    expect_true(file.rename(alternate, destination))
    refused <- file.path(folder, "would-substitute.json")
    expect_error(with_mocked_bindings(recover(refused),
      pairwise_external_decisions_reader = function(...) stop("the reader must not run"),
      .package = "pairwiseLLM"), "trusted cut directory")
    expect_false(file.exists(refused))
    expect_error(recover(refused, original$digest), class = "pairwisellm_backend_command_error")
    explicit <- recover(file.path(folder, "substitute-explicit.json"), later$provenance$handoff_sha256)
    expect_identical(explicit$provenance$manifest[marks], later$provenance$manifest[marks])
    expect_identical(receipt(parked)$digest, original$digest)
  }, finally = {
    expect_true(Sys.chmod(parent, "0700", use_umask = FALSE))
    expect_identical(file.info(parent)$mode, as.octmode("0700"))
  })
  cat(sprintf("P351_RECOVERY_WITNESS digest=%s result=%d usage=%d event=%d later_event=%d\n",
    original$digest, original$data$result_high_water_mark, original$data$usage_high_water_mark,
    original$data$event_high_water_mark, later$provenance$manifest$event_high_water_mark))
})
