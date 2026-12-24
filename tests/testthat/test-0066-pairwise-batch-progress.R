test_that("the progress reader only renders complete, bounded V1 records", {
  consume <- pairwise_batch_progress_reader()
  begun <- paste0('{"schema_version":1,"event":"batch_progress","mode":"extended_wait",',
                  '"stage":"started","elapsed_seconds":0,"wait_seconds":86400.0,"local":null}')
  heartbeat <- sub('"started"', '"heartbeat"', begun, fixed = TRUE)
  heartbeat <- sub('"local":null', paste0('"local":{"prepared_jobs":1,"accepted_jobs":1,',
                                         '"missing_members":0}'), heartbeat, fixed = TRUE)
  broken <- c(
    "synthetic-private-diagnostic",
    sub('"started"', '"synthetic-secret"', begun, fixed = TRUE),
    sub('"started"', '"started\\u0000"', begun, fixed = TRUE),
    sub('"schema_version":1', '"schema_version":1,"schema_version":1', begun, fixed = TRUE),
    sub('"schema_version":1', '"schema_version":2', begun, fixed = TRUE),
    sub('"elapsed_seconds":0', '"elapsed_seconds":2147483648', begun, fixed = TRUE),
    sub('"wait_seconds":86400.0', '"wait_seconds":86401', begun, fixed = TRUE),
    sub('"missing_members":0', '"missing_members":-1', heartbeat, fixed = TRUE),
    sub('"missing_members":0', '"missing_members":0,"private":null', heartbeat, fixed = TRUE),
    paste0(strrep(" ", 512L - nchar(begun)), begun),
    paste(begun, "{}")
  )
  expect_no_message(consume(c(charToRaw(paste0(paste(broken, collapse = "\n"), "\n")),
                              as.raw(c(0, 255, 10)))))
  bytes <- charToRaw(paste0(begun, strrep(" ", 511L - nchar(begun)), "\n"))
  expect_no_message(consume(bytes[1:200]))
  expect_message(consume(bytes[201:512]), "Collection started")
  expect_no_message(consume(charToRaw(paste0(strrep("x", 2048), heartbeat))))
  expect_message(consume(charToRaw(paste0("\n", heartbeat, "\n", begun))),
                 "Still collecting.*members without a local result = 0")
})

test_that("Windows Decisions progress drains separately from the control reply", {
  skip_if_not(.Platform$OS.type == "windows")
  skip_if_not_installed("processx", "3.9.0")
  skip_if_not_installed("fs")
  launcher <- file.path(R.home(), "bin", "Rscript.exe")
  fixture <- tempfile(fileext = ".R")
  withr::defer(unlink(fixture))
  frame <- paste0('{"schema_version":1,"event":"decisions_progress",',
                  '"local":{"planned_requests":2,"observed_responses":1}}')
  writeLines(c(
    'writeLines("private diagnostic", stderr())',
    paste0("writeLines(", sQuote(frame, q = FALSE), ", stderr())"),
    'writeLines("control")'
  ), fixture)
  reply <- NULL
  expect_message(reply <- run_backend_process(launcher, c("--vanilla", fixture),
    stderr_callback = pairwise_ordinary_decisions_progress("fixture")), "^Decisions progress: 1 observed")
  expect_identical(reply$status, 0L)
  expect_match(reply$stdout, "^control\r?\n$")
  expect_identical(reply$stderr, "")
})

test_that("managed Batch preparation has no elapsed cap in progress or quiet mode", {
  backend <- list(executable = "reviewed-console", managed = list(verified = TRUE))
  calls <- list()
  local_mocked_bindings(
    run_backend_process = function(executable, args, timeout, stderr_callback, wait_callback, ...) {
      calls[[length(calls) + 1L]] <<- list(timeout, "--progress-jsonl" %in% args,
                                          is.function(stderr_callback), is.function(wait_callback))
      list(status = 0L, stdout = "synthetic")
    },
    parse_backend_control = function(...) list(run_id = "original", status = "ok")
  )
  for (progress in c(TRUE, FALSE)) {
    report <- if (progress) function(...) NULL
    expect_identical(pairwise_study_batch_prepare(backend, "--json", "original", progress,
                                                  10001L, report)$run_id, "original")
  }
  expect_identical(calls, list(list(Inf, TRUE, TRUE, TRUE), list(Inf, FALSE, FALSE, FALSE)))
})

test_that("installed POSIX transport drains a virtual day and keeps other output limits", {
  skip_if_not(.Platform$OS.type == "unix")
  skip_if_not(nzchar(system.file("exec", .Platform$r_arch, "pairwisellm-exec",
                               package = "pairwiseLLM")))
  skip_if_not_installed("processx", "3.9.0")
  skip_if_not_installed("fs")
  python <- unname(Sys.which("python3"))
  skip_if(!nzchar(python), "Requires Python 3 for the synthetic subprocess.")
  folder <- withr::local_tempdir()
  launcher <- file.path(folder, "virtual-day")
  writeLines(c(paste0("#!", python),
    "import json, sys",
    "mode = sys.argv[1]",
    "if mode == 'stderr':",
    "    sys.stderr.buffer.write(b'x' * (1048576 + 1))",
    "elif mode == 'stdout':",
    "    sys.stdout.buffer.write(b'x' * (1048576 + 1))",
    "else:",
    "    event = dict(schema_version=1, event='batch_progress', mode='extended_wait',",
    "                 wait_seconds=86400.0, stage='heartbeat',",
    "                 local=dict(prepared_jobs=1, accepted_jobs=1, missing_members=0))",
    "    total = 0",
    "    for elapsed in range(10, 86401, 10):",
    "        event['elapsed_seconds'] = elapsed",
    "        frame = json.dumps(event, separators=(',', ':')) + '\\n'",
    "        total += len(frame)",
    "        sys.stderr.write(frame)",
    "    assert total > 1048576",
    "    sys.stderr.buffer.write(b'\\x00synthetic-secret-' + b'x' * 65536 + b'\\n')",
    "    sys.stdout.write('terminal\\n')",
    "    sys.exit(3)"), launcher)
  Sys.chmod(launcher, "0700")
  count <- 0L
  last <- NULL
  reply <- withCallingHandlers(
    run_backend_process(launcher, "progress", stderr_callback = pairwise_batch_progress_reader()),
    message = function(m) {
      count <<- count + 1L
      last <<- conditionMessage(m)
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(count, 8640L)
  expect_match(last, "Still collecting (86400 s)", fixed = TRUE)
  expect_identical(reply, list(status = 3L, stdout = "terminal\n", stderr = ""))
  for (stream in c("stdout", "stderr")) {
    error <- expect_error(
      run_backend_process(launcher, stream, max_output_bytes = 1048576L,
                          stderr_callback = if (stream == "stdout") pairwise_batch_progress_reader()),
      class = "pairwisellm_backend_output_limit"
    )
    expect_identical(error$stream, stream)
  }
})

test_that("the verified ordinary console streams collection of the original receipt", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  console <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY")
  fixture <- Sys.getenv("PAIRWISELLM_TEST_OPENAI_ORDINARY_FIXTURE")
  skip_if(!nzchar(console) || !nzchar(fixture), "Supply the verified #193 console and fixture.")
  skip_if(!nzchar(system.file("tests", package = "pairwiseLLM")) ||
            isTRUE(getOption("pkgload.test")), "Requires installed pairwiseLLM with tests.")
  skip_if(!dir.exists("/proc/self"), "Requires Linux procfs for the child-process assertion.")
  folder <- withr::local_tempdir(pattern = "Batch progress caf\u00e9 ; ")
  python <- file.path(dirname(console), "python")
  driver <- normalizePath(test_path("fixtures", "compare-batch-350", "openai-collection.py"))
  pid_file <- file.path(folder, "collector.pid")
  lost_response <- file.path(folder, "lose-terminal-response")
  env <- c(PATH = Sys.getenv("PATH"), HOME = folder, TMPDIR = tempdir(), LC_ALL = "C.UTF-8",
           R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  drive <- function(action, ...) {
    result <- processx::run(python, c("-IB", driver, action, fixture, folder, ...),
                            env = env, timeout = 60000L, error_on_status = FALSE)
    expect_identical(result$status, 0L, info = result$stderr)
    result$stdout
  }
  events <- function() lapply(jsonlite::parse_json(drive("events")), unlist)
  study <- p4_study_spec(folder)
  pairs <- study$pairs[1:3, ]
  unlink(study$spec$pairs)
  write_pairwise_pairs(pairs, study$spec$pairs)
  prepared <- prepare_pairwise_batch(study$spec, pairs, "001", file.path(folder, "store"), console,
                                     backend_pin = "openai_comparative_ordinary")
  ref <- prepared$reference
  drive("configure-ordinary", prepared$crosswalk[[2L]]$member_key,
        prepared$crosswalk[[3L]]$member_key, "retain-receipt")
  launcher <- file.path(folder, "synthetic console")
  advisory <- paste0('{"schema_version":1,"event":"batch_progress","mode":"collect",',
                     '"stage":"settled","elapsed_seconds":0,"wait_seconds":null,"local":null}')
  writeLines(c("#!/bin/sh",
    'case "$1 $2" in',
    '  "batch submit"|"batch collect") ;;',
    '  *) [ -z "${OPENAI_API_KEY+x}" ] || exit 71 ;;',
    'esac',
    'for arg do',
    '  case "$arg" in',
    '    *synthetic-batch-key*|--openai-*) exit 72 ;;',
    paste('    --progress-jsonl) echo "$$" >', shQuote(pid_file), ';',
          'if [ -f', shQuote(lost_response), ']; then',
          'printf "%s\\n" "private-stderr-sentinel"', shQuote(advisory), '>&2; exit 0; fi ;;'),
    '    --help) [ -z "${OPENAI_API_KEY+x}" ] || exit 73 ;;',
    '  esac',
    'done',
    '[ -z "${DBUS_SESSION_BUS_ADDRESS+x}${OPENAI_PROJECT+x}${ANTHROPIC_API_KEY+x}" ] || exit 74',
    paste("exec env JUDGMENTLLM_TEST_OPENAI_STUDY=1",
          paste(shQuote(c(python, "-IB", fixture, "cli", folder, console)), collapse = " "), '"$@"')
  ), launcher, useBytes = TRUE)
  Sys.chmod(launcher, "0700")
  key <- c(OPENAI_API_KEY = "synthetic-batch-key")
  withr::local_envvar(key)
  submitted <- submit_pairwise_batch(ref, launcher)
  expect_identical(submitted$exit_status, 0L)
  expect_identical(submitted$data$create_receipt$remote_id, "batch_1")
  expect_identical(pairwise_batch_status(ref, console)$data$batch$accepted_jobs, 1L)
  receipts <- list.files(ref$store, pattern = "[.]json$", recursive = TRUE, full.names = TRUE)
  receipts <- receipts[basename(dirname(receipts)) == "operations"]
  expect_length(receipts, 2L)
  hashes <- vapply(receipts, p2_manifest_sha, "")
  ref_file <- file.path(ref$store, "pairwise-batch.json")
  reference_hash <- p2_manifest_sha(ref_file)
  saved <- file.path(folder, "reference.rds")
  saveRDS(ref, saved)

  script <- file.path(folder, "collect.R")
  writeLines(c(
    "args <- commandArgs(TRUE)",
    "library(pairwiseLLM)",
    "ref <- readRDS(args[1L])",
    "phase <- args[3L]",
    "stopifnot(identical(interactive(), phase %in% c('interactive', 'quiet')))",
    "progress <- switch(phase, interrupt = TRUE, quiet = FALSE, NULL)",
    "result <- tryCatch(collect_pairwise_batch(ref, args[2L], credential = 'ordinary',",
    "  wait_seconds = if (phase == 'interactive') 22 else if (phase == 'interrupt') 60 else 1,",
    "  poll_interval_seconds = 37.25, deadline_seconds = 5, progress = progress),",
    "  interrupt = function(e) 'interrupted')",
    "saveRDS(result, args[4L])",
    "quit(save = 'no', status = 0L)"
  ), script)
  observe <- function(phase) {
    output <- tempfile(tmpdir = folder)
    interactive <- phase %in% c("interactive", "quiet")
    args <- c(saved, launcher, phase, output)
    executable <- file.path(R.home("bin"), if (interactive) "R" else "Rscript")
    if (interactive) {
      args <- c("--vanilla", "--interactive", "--no-echo", "--args", args)
    } else {
      args <- c("--vanilla", script, args)
    }
    unlink(pid_file)
    child <- processx::process$new(executable, args, stdin = "|", stdout = "|", stderr = "|",
      env = c(env, key, DBUS_SESSION_BUS_ADDRESS = "unix:path=/synthetic-must-be-filtered",
              OPENAI_PROJECT = "synthetic-must-be-filtered", ANTHROPIC_API_KEY = "synthetic-private"),
      cleanup_tree = TRUE)
    on.exit(child$kill_tree())
    if (interactive) {
      expect_length(child$write_input(sprintf("source(%s)\n", encodeString(script, quote = '"'))), 0L)
    }
    lines <- character()
    showing <- phase %in% c("interactive", "interrupt")
    collector_running <- function(pid) {
      status <- suppressWarnings(tryCatch(readLines(sprintf("/proc/%d/status", pid)),
                                          error = function(e) character()))
      any(grepl("^State:[[:space:]]+[^ZX]", status))
    }
    if (showing) {
      deadline <- proc.time()[["elapsed"]] + 25
      while (child$is_alive() && proc.time()[["elapsed"]] < deadline) {
        child$poll_io(100L)
        lines <- c(lines, child$read_error_lines())
        if (any(startsWith(lines, "Batch: Collection started"))) break
      }
      expect_true(any(startsWith(lines, "Batch: Collection started")), info = paste(lines, collapse = "\n"))
      expect_false(file.exists(output))
      collector <- scan(pid_file, what = integer(), quiet = TRUE)
      expect_true(collector_running(collector))
      if (phase == "interrupt") expect_true(child$signal(2L))
    }
    child$wait(35000L)
    expect_false(child$is_alive())
    lines <- c(lines, child$read_all_error_lines())
    expect_identical(child$get_exit_status(), 0L, info = paste(lines, collapse = "\n"))
    if (showing) {
      expect_true(all(startsWith(lines, "Batch: ")))
      expect_false(collector_running(collector))
    } else {
      expect_length(lines, 0L)
      expect_false(file.exists(pid_file))
    }
    list(result = readRDS(output), messages = lines)
  }
  expect_identical(observe("interrupt")$result, "interrupted")
  before <- length(events())
  visible <- observe("interactive")
  polls <- Filter(function(event) identical(event, c("GET", "/v1/batches/batch_1")),
                  events()[-seq_len(before)])
  expect_length(polls, 1L)
  expect_true(any(startsWith(visible$messages, "Batch: Still collecting")))
  expect_true(any(startsWith(visible$messages, "Batch: Collection wait deadline reached")))
  expect_identical(visible$result$collection_backend, read_backend_pin()$openai_comparative_ordinary)
  expect_identical(visible$result$exit_status, 3L)
  expect_identical(visible$result$data$batch$missing_members, 3L)
  expect_identical(visible$result$reference, ref)
  expect_identical(observe("quiet")$result$exit_status, 3L)
  expect_identical(observe("scripted")$result$exit_status, 3L)

  drive("read-only")
  drive("settle-with-failure", prepared$crosswalk[[3L]]$member_key)
  partial_messages <- capture.output(partial <- collect_pairwise_batch(ref, launcher,
    wait_seconds = 1, max_result_rows = 3L, credential = "ordinary", progress = TRUE), type = "message")
  expect_identical(partial$exit_status, 3L)
  expect_identical(partial$data$batch$missing_members, 0L)
  expect_true(any(startsWith(partial_messages, "Batch: Collection ")))
  settled_messages <- capture.output(settled <- collect_pairwise_batch(ref, launcher,
    credential = "ordinary", progress = TRUE), type = "message")
  expect_true(any(startsWith(settled_messages, "Batch: Collection settled")))
  expect_identical(settled$exit_status, 0L)
  expect_identical(settled$reference, ref)
  cut <- import_pairwise_batch_results(pairs, ref$run_id, ref$store, ref$source_manifest_sha256,
                                       console, backend_pin = "openai_comparative_ordinary")
  expect_identical(cut$crosswalk, prepared$crosswalk)
  expect_identical(cut$audit$jobs[[1L]]$remote_id, submitted$data$create_receipt$remote_id)
  expect_identical(cut$scientific$winner_pos, c(1L, 2L, NA_integer_))
  expect_identical(build_bt_data(cut$model), p2_frozen_binary()[1:2, ])
  expect_true(file.create(lost_response))
  lines <- capture.output(
    expect_error(collect_pairwise_batch(ref, launcher, credential = "ordinary", progress = TRUE),
                 class = "pairwisellm_invalid_backend_control"), type = "message")
  expect_identical(lines, "Batch: Collection settled (0 s).")
  expect_identical(p2_manifest_sha(ref_file), reference_hash)
  expect_identical(vapply(receipts, p2_manifest_sha, ""), hashes)
  expect_identical(Filter(function(event) event[1L] == "POST", events()),
                   list(c("POST", "/v1/files"), c("POST", "/v1/batches")))
  drive("ordinary-privacy")
})

test_that("managed frames show durable invocation and resumed counts", {
  read <- pairwise_batch_progress_reader()
  frame <- paste0('{"schema_version":1,"event":"batch_progress","mode":"extended_wait",',
                  '"stage":"pending","elapsed_seconds":14,"wait_seconds":100,"local":null,',
                  '"collection":{"phase":"processing","expected":100,"saved":25,"new":15,',
                  '"failed":2,"jobs":2,"accepted":1,"ready":1,"source_bytes":1048576,',
                  '"source_total":2097152,"rate":5.0,"eta_seconds":12}}')
  feed <- function(line) read(charToRaw(paste0(line, "\n")))
  expect_message(feed(frame), paste0("provider jobs settled 1/2.*40/100 physical results saved",
    ".*25 already saved, 15 this collection, 2 saved outcomes unsuccessful",
    ".*source 1.00 MiB/2.00 MiB.*5.00 results/s recently.*00:00:14 elapsed.*about 00:00:12 remaining"))
  expect_no_message(feed(sub('"new":15', '"new":-1', frame, fixed = TRUE)))
  expect_no_message(feed(sub('"new":15', '"new":15,"new":15', frame, fixed = TRUE)))
  expect_no_message(feed(sub('"mode":"extended_wait"', '"mode":"prepare"', frame, fixed = TRUE)))
  expect_no_message(feed(sub('"schema_version":1', '"schema_version":1,"schema_version":1',
                             frame, fixed = TRUE)))
})

test_that("managed Batch progress uses the already verified console", {
  local_mocked_bindings(run_backend_process = function(...) stop("Unexpected CLI help probe"))
  expect_true(pairwise_batch_progress_enabled(TRUE, "verified-console", managed = TRUE))
  expect_false(pairwise_batch_progress_enabled(FALSE, "verified-console", managed = TRUE))
  if (!interactive()) {
    expect_false(pairwise_batch_progress_enabled(NULL, "verified-console", managed = TRUE))
  }
})

test_that("local audit progress is quiet when disabled and throttles record counts", {
  expect_null(pairwise_batch_read_progress(FALSE))
  now <- 0
  progress <- pairwise_batch_read_progress(TRUE, clock = function() c(elapsed = now))
  expect_message(progress("Opening verified evidence"), "Batch | Opening verified evidence.", fixed = TRUE)
  expect_message(progress("Parsing", 1024, 2050), "1024/2050 records", fixed = TRUE)
  now <- 14
  expect_no_message(progress("Parsing", 2048, 2050))
  now <- 15
  expect_message(progress("Parsing", 2048, 2050), "2048/2050 records", fixed = TRUE)
  expect_message(progress("Assembling comparisons"), "Batch | Assembling comparisons.", fixed = TRUE)
})

test_that("a waiting phase emits a heartbeat before the child returns", {
  skip_if(.Platform$OS.type == "unix" &&
    !nzchar(system.file("exec", .Platform$r_arch, "pairwisellm-exec", package = "pairwiseLLM")))
  launcher <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  expect_true(file.exists(launcher))
  script <- withr::local_tempfile(fileext = ".R")
  marker <- withr::local_tempfile()
  frame <- '{"schema_version":1,"event":"decisions_progress","run_id":"saved","local":{"observed_responses":0,"planned_requests":1}}'
  writeLines(c(paste0("writeLines(", sQuote(frame, q = FALSE), ", stderr())"),
               "flush(stderr())", "Sys.sleep(1)", "stopifnot(file.create(commandArgs(TRUE)[[1L]]))",
               "cat('complete\n')"), script)
  now <- 0
  report <- pairwise_operation_progress(TRUE, "Batch", clock = function() c(elapsed = now))
  expect_message(report("Waiting for the provider"), "Waiting for the provider")
  heartbeat_before_return <- FALSE
  decisions_before_return <- FALSE
  output <- withCallingHandlers(
    run_backend_process(launcher, c("--vanilla", script, marker), timeout = 10,
      stderr_callback = pairwise_ordinary_decisions_progress("saved"),
      wait_callback = function() {
        now <<- 15
        report()
      }),
    message = function(event) {
      if (grepl("15 s elapsed", conditionMessage(event), fixed = TRUE)) {
        heartbeat_before_return <<- !file.exists(marker)
      }
      if (grepl("0 observed responses", conditionMessage(event), fixed = TRUE)) {
        decisions_before_return <<- !file.exists(marker)
      }
      invokeRestart("muffleMessage")
    }
  )
  expect_true(heartbeat_before_return)
  expect_true(decisions_before_return)
  expect_match(output$stdout, "^complete\\r?\\n$")
  expect_identical(output$status, 0L)
})
