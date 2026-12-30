run_backend_information <- function(executable, args, timeout = 5, max_output_bytes = 4096L,
                                    execution_deadline = NULL) {
  run <- function(command, limit, bytes) {
    run_backend_process(executable, command, timeout = limit, max_output_bytes = bytes,
                        execution_deadline = execution_deadline)
  }
  pairwise_check_execution_deadline(execution_deadline)
  response <- judgment_backend_information(executable, args, timeout, max_output_bytes, run)
  pairwise_check_execution_deadline(execution_deadline)
  response %||% run(args, timeout, max_output_bytes)
}

backend_process_env <- function() {
  env <- c(
    PATH = Sys.getenv("PATH"), TMPDIR = tempdir(),
    PYTHONNOUSERSITE = "1", PYTHONUTF8 = "1", PYTHONDONTWRITEBYTECODE = "1"
  )
  if (.Platform$OS.type == "windows") {
    env[["PATH"]] <- file.path(Sys.getenv("SystemRoot"), "System32")
    env <- c(env, SystemRoot = Sys.getenv("SystemRoot"), TEMP = tempdir())
  }
  env
}

backend_process_error <- function(message, class, ...) {
  stop(errorCondition(message, class = c(class, "pairwisellm_backend_process_error"), ...))
}

pairwise_elapsed_clock <- function() proc.time()[["elapsed"]]

pairwise_execution_deadline <- function(timeout, reference = NULL) {
  if (is.null(timeout)) return(NULL)
  pairwise_live_timeout(timeout)
  list(at = pairwise_elapsed_clock() + timeout, timeout = timeout, reference = reference)
}

pairwise_check_execution_deadline <- function(deadline, process_started = FALSE) {
  if (is.null(deadline)) return(invisible(NULL))
  remaining <- deadline$at - pairwise_elapsed_clock()
  if (remaining <= 0) backend_process_error(
    "The execution deadline ended. Check the saved preparation before starting or continuing.",
    c("pairwisellm_backend_timeout", "pairwisellm_execution_deadline"),
    reference = deadline$reference, process_started = process_started)
  invisible(remaining)
}

# Retain an observed interrupt for discovery while leaving the transport's
# exit status and interrupt handling unchanged.
pairwise_run_backend_operation <- function(reference, ...) {
  if (is.null(reference)) return(run_backend_process(...))
  retain <- function() suspendInterrupts(pairwise_record_run_interruption(reference))
  result <- withCallingHandlers(run_backend_process(...), interrupt = function(e) retain())
  if (isTRUE(result$status %in% c(130L, -2L))) retain()
  result
}

# Separate arbitrarily fragmented stderr reads into bounded LF-terminated lines.
backend_stderr_line_reader <- function(render, max_bytes) {
  pending <- raw()
  discarding <- FALSE
  function(bytes) {
    start <- 1L
    for (end in c(which(bytes == as.raw(10L)), length(bytes) + 1L)) {
      size <- end - start
      if (!discarding && size > 0L) {
        discarding <<- length(pending) + size > max_bytes
        pending <<- if (discarding) raw() else c(pending, bytes[seq.int(start, end - 1L)])
      }
      if (end <= length(bytes)) {
        if (!discarding && length(pending)) render(pending)
        pending <<- raw()
        discarding <<- FALSE
      }
      start <- end + 1L
    }
    invisible(NULL)
  }
}

# The pinned Jev backend accepts only non-space printable ASCII.
pairwise_typesafe_start_key_valid <- function(key) {
  pairwise_string(key) && grepl("\\A[!-~]+\\z", key, perl = TRUE, useBytes = TRUE)
}

# Internal transport for a resolved executable. Keep output private to callers
# and preserve nonzero exits (including partial results) for the CLI layer.
# A transport failure exposes only a package diagnostic, never partial output.
# The child receives a complete allowlisted environment.
run_backend_process <- function(executable, args, timeout = 30, max_output_bytes = 1048576L,
                                max_stdout_bytes = max_output_bytes, openai_key = NULL,
                                openai_batch_keyring = FALSE, stderr_callback = NULL,
                                gemini_env = character(), anthropic_key = NULL, typesafe_key = NULL,
                                anthropic_wave = FALSE, generative_live = FALSE,
                                wait_callback = NULL, execution_deadline = NULL,
                                managed_batch_retry = FALSE, managed_live_retry = FALSE,
                                managed_batch_cancel = FALSE) {
  pairwise_check_execution_deadline(execution_deadline)
  require_backend_package("fs")
  require_backend_package("processx", "3.9.0")
  stopifnot(is.character(args), !anyNA(args),
            is.numeric(timeout), length(timeout) == 1L, !is.na(timeout), timeout > 0)
  managed_retry <- isTRUE(managed_batch_retry) && identical(args[1:2], c("batch", "retry")) &&
    sum(startsWith(args, "--run=")) == 1L && sum(startsWith(args, "--store=")) == 1L &&
    sum(args %in% paste0("--action=", c("retry", "new", "resume"))) == 1L &&
    "--json" %in% args && !any(c("--inspect", "--action=outcome") %in% args) &&
    !any(startsWith(args, "--config") | startsWith(args, "--bundle-id") |
         startsWith(args, "--retry-id") | startsWith(args, "--expected-create-proof-sha256"))
  live_retry <- isTRUE(managed_live_retry) && identical(args[1:2], c("runs", "live-retry")) &&
    sum(startsWith(args, "--run=")) == 1L && sum(startsWith(args, "--store=")) == 1L &&
    sum(args %in% paste0("--action=", c("retry", "new", "resume"))) == 1L &&
    "--json" %in% args && !any(c("--inspect", "--action=outcome") %in% args) &&
    !any(startsWith(args, "--config") | startsWith(args, "--bundle-id"))
  managed_cancel <- isTRUE(managed_batch_cancel) && identical(args[1:2], c("batch", "cancel")) &&
    sum(startsWith(args, "--run=")) == 1L && sum(startsWith(args, "--store=")) == 1L &&
    sum(grepl("^--expected-seal=[0-9a-f]{64}$", args)) == 1L && "--json" %in% args &&
    all(grepl("^--(run=|store=|expected-seal=|deadline-seconds=|json$)", args[-(1:2)]))
  if (!is.null(openai_key) || !is.null(anthropic_key)) {
    operation <- paste(args[1:2], collapse = " ")
    retry <- identical(operation, "batch retry") && !"--inspect" %in% args &&
      sum(grepl("^--retry-id=[0-9a-f]{64}$", args)) == 1L &&
      sum(grepl("^--bundle-id=[0-9a-f]{64}$", args)) == 1L
  }
  if (!is.null(openai_key)) {
    stopifnot(managed_cancel || managed_retry || live_retry || retry || operation %in% c("runs start", "batch submit", "batch collect", "batch resume"),
              !any(startsWith(args, "--openai-keyring-seal")),
              !any(startsWith(args, "--openai-study-seal")),
              pairwise_string(openai_key), nzchar(openai_key))
  }
  if (openai_batch_keyring) {
    stopifnot(identical(args[1:2], c("batch", "collect")), is.null(openai_key),
              any(grepl("^--openai-keyring-seal=[0-9a-f]{64}$", args)))
  }
  if (!is.null(anthropic_key)) {
    proof_args <- sum(grepl("^--expected-create-proof-sha256=[0-9a-f]{64}$", args))
    # The wave callers verify the saved partition before requesting a key.
    wave <- isTRUE(anthropic_wave) && operation %in% c("batch collect", "batch resume") &&
      proof_args == 0L && "--json" %in% args &&
      sum(startsWith(args, "--run=")) == 1L && sum(startsWith(args, "--store=")) == 1L
    original <- isTRUE(generative_live) && identical(operation, "runs start") &&
      sum(grepl("^--preparation-seal=[0-9a-f]{64}$", args)) == 1L
    stopifnot(managed_cancel || managed_retry || live_retry || identical(operation, "batch submit") || wave || original ||
                ((retry || identical(operation, "batch collect")) && proof_args == 1L),
              !any(startsWith(args, "--anthropic-study-seal")),
              is.null(openai_key), !openai_batch_keyring, !length(gemini_env),
              pairwise_string(anthropic_key), nzchar(anthropic_key))
  }
  if (length(gemini_env)) {
    stopifnot(is.null(openai_key), is.null(anthropic_key), !openai_batch_keyring,
              (managed_retry || live_retry || (identical(args[1:2], c("runs", "start")) &&
                any(grepl("^--preparation-seal=[0-9a-f]{64}$", args))) ||
               (identical(args[1], "batch") && args[2] %in% c("submit", "collect", "resume") &&
                any(grepl("^--gemini-developer-seal=[0-9a-f]{64}$", args)))),
              is.character(gemini_env), !anyNA(gemini_env), !anyDuplicated(names(gemini_env)),
              !is.null(names(gemini_env)),
              all(names(gemini_env) %in% c("GOOGLE_API_KEY", "GEMINI_API_KEY")))
  }
  if (!is.null(typesafe_key)) {
    seal <- args[startsWith(args, "--preparation-seal=")]
    stopifnot(identical(args[1:2], c("runs", "start")),
              length(seal) == 1L, grepl("^--preparation-seal=[0-9a-f]{64}$", seal),
              is.null(openai_key), is.null(anthropic_key), !openai_batch_keyring,
              !length(gemini_env), pairwise_typesafe_start_key_valid(typesafe_key))
  }
  limits <- list(stdout = max_stdout_bytes, stderr = max_output_bytes)
  for (limit in limits) {
    stopifnot(is.numeric(limit), length(limit) == 1L, is.finite(limit),
              limit >= 1, limit < .Machine$integer.max, limit == floor(limit))
  }
  deadline <- min(proc.time()[["elapsed"]] + timeout, execution_deadline$at %||% Inf)
  launch_error <- function() {
    backend_process_error(
      paste0("Could not start JudgmentLLM. Check the executable and its ",
             "installation in the reviewed backend environment."),
      "pairwisellm_backend_launch_failed"
    )
  }
  requested <- executable
  executable <- resolve_backend_file(executable)
  if (is.null(executable) || !backend_launcher_format(executable) ||
      !judgment_verify_process_launch(requested, executable)) launch_error()
  unix <- .Platform$OS.type == "unix"
  stopifnot(is.null(stderr_callback) || is.function(stderr_callback),
            is.null(wait_callback) || is.function(wait_callback))
  command <- executable
  if (unix) {
    command <- backend_exec_helper()
    if (is.null(command)) {
      backend_process_error(
        "The POSIX launch helper is missing or incompatible. Reinstall pairwiseLLM.",
        "pairwisellm_backend_launch_failed"
      )
    }
    args <- c(executable, args)
    # processx translates strings to the native encoding on Unix. Pass the
    # original bytes so an ASCII locale cannot rewrite UTF-8 arguments.
    Encoding(command) <- "bytes"
    Encoding(args) <- "bytes"
  }
  process <- NULL
  stderr_pipe <- NULL
  completed <- FALSE
  on.exit(suspendInterrupts({
    if (!is.null(process)) {
      suppressWarnings(try(process$kill(grace = 0), silent = TRUE))
      if (!completed) {
        # Also look for marked descendants when the original child already exited.
        suppressWarnings(try(process$kill_tree(), silent = TRUE))
      }
    }
    if (!is.null(stderr_pipe)) {
      for (end in stderr_pipe) suppressWarnings(try(close(end), silent = TRUE))
    }
  }))
  suspendInterrupts({
    regular <- tryCatch(backend_file_is_executable(executable),
                        warning = function(w) FALSE, error = function(e) FALSE)
    if (!regular) launch_error()
    env <- backend_process_env()
    if (!is.null(openai_key)) env["OPENAI_API_KEY"] <- openai_key
    if (!is.null(anthropic_key)) env["ANTHROPIC_API_KEY"] <- anthropic_key
    if (!is.null(typesafe_key)) env["TYPESAFE_API_KEY"] <- typesafe_key
    if (length(gemini_env)) env[names(gemini_env)] <- gemini_env
    if (openai_batch_keyring) {
      address <- Sys.getenv("DBUS_SESSION_BUS_ADDRESS", unset = NA_character_)
      if (!is.na(address)) env["DBUS_SESSION_BUS_ADDRESS"] <- address
    }
    # Windows polling can decode buffered bytes before the first raw read.
    # processx's "|" uses a socket on POSIX. Batch progress requires a pipe.
    if (unix && !is.null(stderr_callback)) {
      stderr_pipe <- tryCatch(suppressWarnings(processx::conn_create_proc_pipepair("binary")),
                              error = function(e) launch_error())
    }
    pairwise_check_execution_deadline(execution_deadline)
    process <- tryCatch(
      suppressWarnings({
        processx::process$new(
          command, args, env = env, stdout = "|",
          stderr = if (is.null(stderr_pipe)) "|" else stderr_pipe[[1L]], encoding = "binary",
          poll_connection = if (unix) TRUE else NULL,
          cleanup = TRUE, cleanup_tree = TRUE, windows_hide_window = TRUE
        )
      }),
      error = function(e) launch_error()
    )
    if (!is.null(stderr_pipe)) close(stderr_pipe[[1L]])
  })
  result <- tryCatch(
    suppressWarnings({
      if (unix && !backend_exec_started(process, deadline)) launch_error()
      collect_backend_output(process, deadline, limits, stderr_callback,
                             if (!is.null(stderr_pipe)) stderr_pipe[[2L]], wait_callback)
    }),
    error = function(e) {
      pairwise_check_execution_deadline(execution_deadline, process_started = TRUE)
      if (inherits(e, "pairwisellm_backend_process_error")) stop(e)
      backend_process_error("Could not collect JudgmentLLM process output.",
                            "pairwisellm_backend_io_failed")
    }
  )
  completed <- TRUE
  result
}

backend_exec_helper <- function() {
  path <- system.file("exec", .Platform$r_arch, "pairwisellm-exec", package = "pairwiseLLM")
  tryCatch({
    if (!nzchar(path) || !backend_file_is_executable(path)) return(NULL)
    record <- paste0(path, ".identity")
    if (!isTRUE(fs::file_info(record, fail = FALSE, follow = FALSE)$type == "file")) {
      return(NULL)
    }
    # Only pass the package-built binary to processx. Reject a foreign or
    # damaged installation before processx could try to interpret that file.
    expected <- readLines(record, n = 3L)
    actual <- c(R.version$platform, unname(tools::md5sum(path)))
    if (!anyNA(actual) && identical(expected, actual)) path
  }, warning = function(w) NULL, error = function(e) NULL)
}

backend_exec_started <- function(process, deadline) {
  channel <- process$get_poll_connection()
  status <- raw()
  while (processx::conn_is_incomplete(channel)) {
    remaining <- deadline - proc.time()[["elapsed"]]
    if (remaining <= 0) {
      backend_process_error("The JudgmentLLM process timed out.",
                            "pairwisellm_backend_timeout")
    }
    processx::poll(list(channel), ceiling(min(remaining * 1000, 100)))
    status <- c(status, processx::conn_read_bytes(channel, 2L - length(status)))
    if (length(status) >= 2L) return(FALSE)
  }
  identical(status, as.raw(1L))
}

backend_launcher_format <- function(executable) {
  if (.Platform$OS.type == "windows") {
    return(grepl("\\.exe$", executable, ignore.case = TRUE))
  }
  # This screen rejects obvious format mismatches before the direct OS launch.
  header <- tryCatch(
    suppressWarnings(readBin(executable, "raw", 256L)), error = function(e) raw()
  )
  if (length(header) < 4L) return(FALSE)
  magic <- paste0(header[1:4], collapse = "")
  if (magic %in% c("7f454c46", "feedface", "cefaedfe", "feedfacf", "cffaedfe",
                   "cafebabe", "bebafeca", "cafebabf", "bfbafeca")) return(TRUE)
  if (!identical(header[1:2], charToRaw("#!"))) return(FALSE)
  end <- match(as.raw(10L), header, nomatch = length(header) + 1L)
  if (end > 256L) return(FALSE)
  line <- header[seq_len(end - 1L)]
  !any(line == as.raw(0L)) &&
    grepl("^#![ \t]*/[^ \t\r]+", rawToChar(line), useBytes = TRUE)
}

collect_backend_output <- function(process, deadline, limits, stderr_callback = NULL,
                                   stderr_pipe = NULL, wait_callback = NULL) {
  channels <- list(stdout = process$get_output_connection(),
                   stderr = if (is.null(stderr_pipe)) process$get_error_connection() else stderr_pipe)
  reads <- list(stdout = process$read_output_bytes, stderr = process$read_error_bytes)
  if (!is.null(stderr_pipe)) {
    reads$stderr <- function(n) processx::conn_read_bytes(stderr_pipe, n)
  }
  chunks <- list(stdout = list(), stderr = list())
  sizes <- c(stdout = 0L, stderr = 0L)

  repeat {
    open <- vapply(channels, processx::conn_is_incomplete, logical(1))
    pipes_open <- any(open)
    if (!pipes_open && !process$is_alive()) break
    remaining <- deadline - proc.time()[["elapsed"]]
    if (remaining <= 0) {
      backend_process_error("The JudgmentLLM process timed out.",
                            "pairwisellm_backend_timeout")
    }
    if (!is.null(wait_callback)) wait_callback()
    wait_ms <- ceiling(min(remaining * 1000, 100))
    if (!pipes_open) {
      process$wait(wait_ms)
      next
    }
    # The completed launch handshake can keep process-wide polling ready.
    # Poll only streams that can still deliver bytes or EOF.
    ready <- processx::poll(channels[open], wait_ms)
    for (stream in names(ready)[vapply(ready, identical, logical(1), "ready")]) {
      drain <- stream == "stderr" && !is.null(stderr_callback)
      limit <- limits[[stream]]
      size <- if (drain) 8192L else min(8192L, limit + 1L - sizes[[stream]])
      bytes <- reads[[stream]](size)
      if (!length(bytes)) next
      if (drain) {
        stderr_callback(bytes)
        next
      }
      sizes[[stream]] <- sizes[[stream]] + length(bytes)
      if (sizes[[stream]] > limit) {
        backend_process_error("JudgmentLLM exceeded its process output limit.",
                              "pairwisellm_backend_output_limit", stream = stream)
      }
      chunks[[stream]][[length(chunks[[stream]]) + 1L]] <- bytes
    }
  }
  output <- lapply(chunks, function(parts) {
    bytes <- do.call(c, parts)
    if (!length(bytes)) return("")
    string <- if (!any(bytes == as.raw(0L))) rawToChar(bytes)
    if (is.null(string) || !validUTF8(string)) {
      backend_process_error(
        "JudgmentLLM returned non-text output. Check the selected executable and installation.",
        "pairwisellm_backend_output_invalid"
      )
    }
    Encoding(string) <- "UTF-8"
    string
  })
  c(list(status = process$get_exit_status()), output)
}
