test_that("grouped comparative research cuts publish once and reopen without provider execution", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_DECISIONS_EXTERNAL_CUT")
  skip_if(!nzchar(executable), "Run with the verified JudgmentLLM #206 console.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if(identical(Sys.info()[["effective_user"]], "root"), "#206 requires a non-writable source.")
  python <- Sys.which("python3")
  skip_if(!nzchar(python), "Python is required to checkpoint the synthetic SQLite copy.")
  folder <- tempfile()
  dir.create(folder, mode = "0700")
  folder <- normalizePath(folder)
  withr::defer(unlink(folder, recursive = TRUE, force = TRUE))
  probe <- file.path(folder, "ownership-probe")
  dir.create(probe, mode = "0700")
  writeLines("probe", file.path(probe, "handoff.json"))
  skip_if(is.null(pairwiseLLM:::pairwise_read_retained_bytes(c("--read-recovery-receipt", probe), 16384L)),
          "The Linux sandbox cannot establish trusted destination ancestors for #206.")
  openai_fixture <- normalizePath(test_path("fixtures", "compare-decisions-350"))
  gemini_fixture <- normalizePath(test_path("fixtures", "compare-gemini-decisions"))
  inputs <- p2_sched1_inputs(folder, openai_fixture)
  backend_env <- pairwiseLLM:::backend_process_env
  run_process <- pairwiseLLM:::run_backend_process

  inventory <- function(path) {
    files <- list.files(path, recursive = TRUE, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    directories <- list.dirs(path)
    list(files = files, directories = directories,
         metadata = file.info(c(files, directories))[c("size", "mode", "mtime", "ctime")],
         sha256 = vapply(files, p2_manifest_sha, ""))
  }

  for (case in c("openai-partial", "gemini-live", "gemini-bulk_live")) {
    openai <- startsWith(case, "openai")
    mode <- if (identical(case, "gemini-bulk_live")) "bulk_live" else "live"
    root <- file.path(folder, case)
    store <- file.path(root, "store")
    producer_store <- file.path(root, "producer")
    dir.create(root, mode = "0700")
    dir.create(store)
    ledger <- file.path(root, "ledger")
    config <- file.path(root, "config.json")
    schedule <- write_pairwise_decisions_schedule(inputs$pairs, inputs$source, store,
                                                   file.path(root, "schedule.json"))
    write_pairwise_spec(pairwise_spec(if (openai) "openai" else "gemini", "decisions",
      if (openai) "gpt-6-luna" else "gemini-decision-1", inputs$responses, inputs$criteria,
      pair_presentations = schedule$pair_presentations, schema_version = 4L, capture = "minimal",
      execution = pairwise_execution(mode = mode, explanations = FALSE, concurrency = 1L,
        request_grouping = list(mode = "auto", max_questions_per_request = if (openai) 2L else 3L))),
      config)
    fixture_env <- if (openai) {
      c(PYTHONPATH = openai_fixture, OPENAI_API_KEY = "inert-synthetic",
        PAIRWISE_DECISIONS_MODE = "sched1_interrupt", PAIRWISE_DECISIONS_RECEIPTS = ledger,
        PAIRWISE_DECISIONS_TEST_PID = file.path(root, "pid"))
    } else {
      c(PYTHONPATH = gemini_fixture, GOOGLE_API_KEY = "synthetic-gemini-placeholder",
        GOOGLE_GENAI_HTTP_CLIENT = "httpx", PAIRWISE_GEMINI_LEDGER = ledger)
    }
    produced <- processx::run(executable, c("run", paste0("--config=", config),
      paste0("--store=", producer_store), "--json"), timeout = 45000L, error_on_status = FALSE,
      env = c(backend_env(), fixture_env))
    expect_identical(produced$status, if (openai) 130L else 3L, info = produced$stderr)
    run <- jsonlite::parse_json(produced$stdout)
    seal <- p2_manifest_sha(run$artifacts$manifest)
    forwards <- if (openai) c("sched1_interrupt 2", "sched1_interrupt 1") else rep("3", 4L)
    expect_identical(readLines(ledger), forwards)

    # Construct a disposable, checkpointed publication source from the closed
    # synthetic producer. Its permissions are established before it is installed
    # at the selected source path. The producer's files and modes are untouched.
    registry <- "registry.sqlite3"
    sidecars <- paste0(registry, c("-wal", "-shm", "-journal"))
    before <- inventory(producer_store)
    staging <- file.path(root, "staging")
    dir.create(staging)
    expect_true(all(file.copy(list.files(producer_store, full.names = TRUE, all.files = TRUE,
      no.. = TRUE), staging, recursive = TRUE)))
    checkpoint <- paste("import sqlite3, sys; db = sqlite3.connect(sys.argv[1]);",
      "assert db.execute('PRAGMA wal_checkpoint(TRUNCATE)').fetchone()[0] == 0; db.close()")
    processx::run(python, c("-I", "-c", checkpoint, file.path(staging, registry)),
      env = backend_env(), timeout = 10000L)
    expect_false(any(file.exists(file.path(staging, sidecars))))
    publish <- function(destination, reference, quiescent = TRUE, console = executable) {
      publish_pairwise_decisions_result_cut(run$run_id, store, seal, schedule$schedule_file,
        destination, reference, source_quiescent = quiescent, executable = console)
    }
    destination <- file.path(root, "published cut")
    reference <- file.path(root, "published.json")

    expect_identical(unlink(store, recursive = TRUE), 0L)
    expect_true(file.rename(staging, store))
    writable <- inventory(store)
    expect_error(publish(destination, reference), class = "pairwisellm_backend_command_error")
    expect_identical(inventory(store), writable)
    expect_false(any(file.exists(destination, reference)))
    expect_true(file.rename(store, staging))
    # Stage an ineligible sidecar before assembling the eligible source.
    stray <- file.path(staging, sidecars[3L])
    expect_true(file.create(stray))
    expect_true(Sys.chmod(file.path(staging, registry), "0444"))
    expect_true(Sys.chmod(staging, "0555"))
    expect_true(file.rename(staging, store))
    with_sidecar <- inventory(store)
    expect_error(publish(destination, reference), class = "pairwisellm_backend_command_error")
    expect_identical(inventory(store), with_sidecar)
    expect_false(any(file.exists(destination, reference)))
    expect_true(file.rename(store, staging))
    expect_true(Sys.chmod(staging, "0755"))
    unlink(stray)
    expect_true(Sys.chmod(staging, "0555"))
    expect_true(file.rename(staging, store))
    expect_true(all(file.access(c(store, file.path(store, registry)), 2L) != 0L))

    original <- inventory(store)
    expect_error(publish(destination, reference, FALSE), "source_quiescent")
    expect_error(publish(file.path(store, "cut"), reference), "outside the original execution store")
    expect_error(publish(root, reference), "separate")
    expect_error(publish(destination, file.path(store, "reference.json")), "outside the original execution store")
    expect_error(publish(destination, file.path(destination, "reference.json")), "outside the original execution store")
    expect_true(dir.create(destination))
    expect_error(publish(destination, reference), class = "pairwisellm_file_write_failed")
    expect_identical(list.files(destination), character())
    unlink(destination, recursive = TRUE)
    expect_true(file.create(reference))
    expect_error(publish(destination, reference), class = "pairwisellm_file_write_failed")
    expect_identical(readBin(reference, "raw", n = 1L), raw())
    unlink(reference)
    expect_true(file.symlink(root, file.path(folder, paste0(case, "-alias"))))
    aliased <- file.path(folder, paste0(case, "-alias"), "aliased-cut")
    expect_error(publish(aliased, reference), class = "pairwisellm_file_write_failed")
    expect_false(any(file.exists(destination, reference)))

    if (openai) {
      # Simulate losing only the publication reply after a successful rename.
      expect_error(with_mocked_bindings(publish(destination, reference),
        run_backend_process = function(exe, args, ...) {
          result <- run_process(exe, args, ...)
          if (identical(head(args, 2L), c("results", "publish-decisions"))) {
            if (result$status != 0L) stop(result$stdout, result$stderr)
            stop("synthetic lost reply")
          }
          result
        }, .package = "pairwiseLLM"), "synthetic lost reply")
      expect_false(file.exists(reference))
      expect_true(dir.exists(destination))
      cut <- recover_pairwise_decisions_result_cut(run$run_id, store, seal, schedule$schedule_file,
        destination, reference, executable = executable)
    } else {
      cut <- publish(destination, reference)
    }

    expect_identical(inventory(store), original)
    expect_identical(inventory(producer_store), before)
    expect_identical(cut$provenance$source$mode, mode)
    expect_identical(cut$provenance$destination, destination)
    expect_identical(cut$provenance$handoff_sha256, p2_manifest_sha(file.path(destination, "handoff.json")))
    expect_identical(cut$provenance$source_manifest_sha256, seal)
    expect_identical(cut$provenance$manifest$result_high_water_mark, if (openai) 2L else 12L)
    expect_identical(cut$provenance$cut_complete, !openai)
    expect_identical(cut$audit$occurrences$pair_uid, inputs$pairs$pair_uid)
    expect_identical(cut$scientific$presented_order, inputs$pairs$presented_order)
    expect_identical(cut$scientific$repetition_index, inputs$pairs$repetition_index)
    expected <- if (openai) c("choice_probability_mismatch", "accepted", rep("unresolved", 10)) else {
      c(rep("accepted", 6L), rep(c("choice_probability_mismatch", "accepted", "invalid"), 2L))
    }
    expect_identical(cut$scientific$status, expected)
    expect_identical(cut$model$pair_uid, inputs$pairs$pair_uid[expected == "accepted"])
    if (!openai) expect_external_gemini_usage(cut)

    external <- inventory(destination)
    reopen <- function(path = reference, digest = NULL, save = NULL) {
      import_pairwise_decisions_result_cut(path, digest, executable, reference_out = save)
    }
    other <- file.path(root, "other.json")
    expect_error(reopen(digest = strrep("0", 64L)), "saved external result reference")
    expect_error(reopen(save = file.path(destination, "reference.json")), class = "pairwisellm_file_write_failed")
    expect_error(recover_pairwise_decisions_result_cut(run$run_id, store, seal, schedule$schedule_file,
      destination, other, strrep("0", 64L), executable), class = "pairwisellm_backend_command_error")
    expect_false(file.exists(other))
    expect_identical(reopen(save = other), cut)
    expect_error(publish(destination, other), class = "pairwisellm_file_write_failed")
    expect_identical(reopen(other), cut)
    stale <- jsonlite::read_json(reference)
    stale$bundle_id <- strrep("0", 64L)
    wrong <- file.path(root, "wrong.json")
    jsonlite::write_json(stale, wrong, auto_unbox = TRUE)
    expect_error(reopen(wrong), "bundle ID")
    stale$destination <- aliased
    jsonlite::write_json(stale, wrong, auto_unbox = TRUE)
    expect_error(reopen(wrong), class = "pairwisellm_backend_command_error")

    unlink(c(config, schedule$pair_presentations))
    child_code <- function() {
      library(pairwiseLLM)
      args <- commandArgs(TRUE)
      raw <- pairwiseLLM:::run_backend_process
      child_env <- pairwiseLLM:::backend_process_env
      testthat::local_mocked_bindings(backend_process_env = function() {
        c(child_env(), PYTHONPATH = args[[4L]], PAIRWISE_FILE_AUDIT = args[[5L]])
      }, run_backend_process = function(exe, argv, ...) {
        stopifnot(paste(head(argv, 2L), collapse = " ") %in%
          c("--version", "installed-identity --json", "results open-decisions") ||
          identical(argv[[1L]], "--read-retained"), is.null(list(...)[["openai_key"]]))
        raw(exe, argv, ...)
      }, .package = "pairwiseLLM")
      saveRDS(import_pairwise_decisions_result_cut(args[[1L]], executable = args[[2L]]), args[[3L]])
    }
    child <- file.path(root, "reopen.R")
    result <- file.path(root, "reopened.rds")
    writeLines(c("local(", deparse(body(child_code)), ")"), child)
    audit <- file.path(root, "audit")
    dir.create(audit)
    writeLines(c(
      "import os, sys",
      "with open(os.environ['PAIRWISE_FILE_AUDIT'], 'a') as marker:",
      "    print(sys.argv[0], file=marker)",
      "def check(event, args):",
      "    if event == 'sqlite3.connect':",
      "        os._exit(90)",
      "    if event == 'open' and not isinstance(args[0], int):",
      "        if os.path.basename(os.fsdecode(args[0])).startswith('registry.sqlite3'):",
      "            os._exit(91)",
      "sys.addaudithook(check)"
    ), file.path(audit, "sitecustomize.py"))
    marker <- file.path(root, "audit.log")
    processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", child, reference, executable,
      result, audit, marker),
      env = c(backend_env(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
      timeout = 60000L)
    expect_length(readLines(marker), 3L)
    expect_identical(readRDS(result), cut)
    expect_identical(inventory(store), original)
    expect_identical(inventory(destination), external)
    expect_identical(readLines(ledger), forwards)
  }
})
