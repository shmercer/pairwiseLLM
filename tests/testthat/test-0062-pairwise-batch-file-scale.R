test_that("an oversized native Batch crosswalk reopens and imports a nonempty partial cut", {
  fixture <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_FIXTURE")
  skip_if(!nzchar(fixture), "Run the offline file-backed Batch scale check explicitly.")
  executable <- p2_console()
  folder <- withr::local_tempdir(pattern = "file-backed-native-")
  study <- p4_study_spec(folder, "gemini-3.5-flash-lite")
  study$spec$capture <- "minimal"
  # Long synthetic IDs cross the old byte ceiling with fewer prepared requests.
  pairs <- do.call(rbind, lapply(seq_len(10L), function(i) {
    part <- study$pairs
    prefix <- sprintf("%03d-", i)
    children <- !is.na(part$source_pair_uid)
    part$pair_uid <- paste0(prefix, part$pair_uid)
    part$source_pair_uid[children] <- paste0(prefix, part$source_pair_uid[children])
    part$reversal_group <- paste0(prefix, part$reversal_group)
    part$pair_id <- paste0("01-", strrep("p", 22000L))
    part
  }))
  unlink(study$spec$pairs)
  write_pairwise_pairs(pairs, study$spec$pairs)
  config <- NULL
  store <- file.path(folder, "store")
  run_process <- pairwiseLLM:::run_backend_process
  descriptor <- NULL
  control_bytes <- NULL
  write_file <- pairwiseLLM:::pairwise_write_file
  python <- file.path(dirname(executable), "python")
  script <- paste(
    "import runpy, sys",
    "from pathlib import Path",
    "from judgmentllm import native_batch",
    "from judgmentllm.config import load_run_spec",
    "fixture, config, root = sys.argv[1:]",
    "seam = runpy.run_path(fixture)",
    "service = seam['Service'](Path(root))",
    "service.set('pairwise', True)",
    "spec = load_run_spec(config)",
    "service.set('model', 'models/' + spec.model)",
    "def stop_after_first_job(stage, _identity):",
    "    if stage == 'after_batch_operation_commit' and 'create' in service.calls():",
    "        raise OSError('synthetic end of submit')",
    "with seam['installed'](service):",
    "    try:",
    "        submitted = native_batch.submit_batch('001', store=Path(root) / 'store', spec=spec, _fault=stop_after_first_job)",
    "        assert submitted.batch.accepted_jobs == 1",
    "        native_batch.poll_batch('001', store=Path(root) / 'store', spec=spec)",
    "        native_batch.collect_batch('001', store=Path(root) / 'store', spec=spec)",
    "    except Exception as error:",
    "        raise error from error.__context__",
    "assert service.calls().count('create') == 1 and 'media' in service.calls(), service.calls()",
    sep = "\n"
  )
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    if (identical(head(args, 2L), c("batch", "prepare"))) {
      config <<- sub("^--config=", "", args[startsWith(args, "--config=")])
    }
    result <- tryCatch(run_process(executable, args, ...), pairwisellm_backend_timeout = function(e) {
      stop(sprintf("Scale fixture timed out in %s", paste(head(args, 2L), collapse = " ")))
    })
    if (identical(head(args, 2L), c("batch", "crosswalk"))) {
      expect_true("--file" %in% args)
      control_bytes <<- nchar(result$stdout, type = "bytes")
      expect_lt(control_bytes, 4096L)
      descriptor <<- jsonlite::parse_json(result$stdout)$data
    }
    result
  }, pairwise_write_file = function(path, write) {
    result <- write_file(path, write)
    if (identical(basename(path), "pairwise-batch.json")) {
      # Seed the first shard after R publishes the receipt, while the fixture
      # writer can still open the unchanged CLI config. The CLI reads are real.
      seeded <- processx::run(python, c("-IB", "-c", script, fixture, config, folder),
        env = c(pairwiseLLM:::backend_process_env(), HOME = folder), timeout = 60000L,
        error_on_status = FALSE)
      if (seeded$status != 0L) stop(seeded$stderr, call. = FALSE)
    }
    invisible(result)
  }, .package = "pairwiseLLM")
  prepared <- prepare_pairwise_batch(study$spec, pairs, "001", store, executable)
  expect_gt(descriptor$file$byte_length, 8L * 1024L * 1024L)
  expect_identical(descriptor$row_count, nrow(pairs))
  expect_identical(prepared$data$batch$accepted_jobs, 0L)
  ref <- prepared$reference
  original <- file.path(folder, "original.rds")
  saveRDS(list(reference = ref, pairs = pairs), original)
  expect_false(file.exists(config))
  expect_identical(unlink(study$paths), 0L)

  # Read the saved R reference with no original input files in a new process.
  child <- paste(
    "library(pairwiseLLM)",
    "args <- commandArgs(TRUE)",
    "original <- readRDS(args[1L])",
    "ref <- original$reference; pairs <- original$pairs",
    "status <- pairwise_batch_status(ref, args[2L])",
    "cut <- import_pairwise_batch_results(pairs, ref$run_id, ref$store, ref$source_manifest_sha256, args[2L])",
    "stopifnot(identical(status$reference, ref), identical(cut$crosswalk, status$crosswalk),",
    "  identical(vapply(cut$crosswalk, `[[`, '', 'pair_uid'), pairs$pair_uid),",
    "  identical(cut$scientific[names(pairs)], tibble::as_tibble(pairs)),",
    "  cut$provenance$manifest$cut$result_high_water_mark == 16L,",
    "  nrow(cut$audit$results) == 16L, cut$scientific$status[1L] == 'errored',",
    "  all(cut$scientific$status[2:16] == 'accepted'), all(cut$scientific$status[-(1:16)] == 'missing'))",
    "winner <- vapply(pairs$presented_order[2:16], `[[`, '', 1L)",
    "other <- vapply(pairs$presented_order[2:16], `[[`, '', 2L)",
    "stopifnot(identical(cut$model$better_id, winner), identical(cut$model$winner_pos, rep(1L, 15L)),",
    "  identical(build_bt_data(cut$model), tibble::tibble(object1=winner, object2=other, result=rep(1, 15L))))",
    sep = "\n"
  )
  reopened <- processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "-e", child, original, executable),
    env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    timeout = 120000L, error_on_status = FALSE)
  if (reopened$status != 0L) stop(reopened$stderr, call. = FALSE)
  message(sprintf("Verified %d rows in %d file bytes, %d control bytes and a 16-result partial cut.",
                   descriptor$row_count, descriptor$file$byte_length, control_bytes))
})
