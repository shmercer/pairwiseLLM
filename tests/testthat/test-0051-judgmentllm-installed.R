installed_judgmentllm_console <- function() {
  console <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(console), "Run the opt-in installed JudgmentLLM check.")
  console
}

test_that("the installed console is found through every discovery source", {
  console <- installed_judgmentllm_console()
  directory <- dirname(console)
  absolute <- normalizePath(console, winslash = "/", mustWork = TRUE)
  withr::local_options(pairwisellm.backend = "./bad-option")
  withr::local_envvar(PAIRWISELLM_BACKEND = "./bad-environment")
  backend <- pairwiseLLM::pairwisellm_backend
  pin <- pairwiseLLM:::read_backend_pin()
  expected <- list(executable = absolute, version = pin$backend$version, schemas = pin$schemas)
  expect_identical(backend(console), expected)
  if (Sys.info()[["sysname"]] == "Linux") {
    expect_true(any(charToRaw(directory) > as.raw(127L)))
    tagged <- console
    Encoding(tagged) <- "UTF-8"
    expect_identical(backend(tagged), expected)

    link <- file.path(withr::local_tempdir(), "judgmentllm-link-caf\u00e9")
    Encoding(link) <- "unknown"
    expect_true(file.symlink(console, link))
    expect_identical(backend(link), expected)

    latin1 <- iconv(link, from = "UTF-8", to = "latin1")
    expect_identical(Encoding(latin1), "latin1")
    expect_identical(backend(latin1), expected)

    raw_link <- latin1
    Encoding(raw_link) <- "unknown"
    expect_true(file.symlink(console, raw_link))
    Encoding(raw_link) <- "bytes"
    expect_identical(backend(raw_link), expected)
  }
  withr::local_dir(directory)
  expect_identical(backend(file.path(".", basename(console))), expected)
  withr::local_options(pairwisellm.backend = console)
  expect_identical(backend(), expected)

  withr::local_options(pairwisellm.backend = NULL)
  withr::local_envvar(c(PAIRWISELLM_BACKEND = console, PATH = directory))
  expect_identical(backend(), expected)
  withr::local_envvar(PAIRWISELLM_BACKEND = "./missing-console")
  expect_error(backend(), class = "pairwisellm_backend_not_found")
  withr::local_envvar(PAIRWISELLM_BACKEND = "")
  expect_identical(backend(), expected)
})

test_that("the installed console returns public control results and private errors separately", {
  backend <- pairwiseLLM::pairwisellm_backend(installed_judgmentllm_console())
  run <- pairwiseLLM:::run_backend_process
  parse_control <- pairwiseLLM:::parse_backend_control
  directory <- withr::local_tempdir()
  withr::local_dir(directory)
  store <- "missing store ; & literal-private-store-sentinel"

  listed <- run(backend$executable, c("runs", "list", "--store", store, "--json"))
  expect_identical(listed$status, 0L)
  expect_identical(listed$stderr, "")
  expect_identical(parse_control(listed$stdout, "runs list")$data$runs, list())
  expect_false(dir.exists(store))

  missing <- run(backend$executable, c("runs", "status", "--store", store, "--run", "001", "--json"))
  expect_identical(missing$status, 2L)
  expect_identical(parse_control(missing$stdout, "runs status")$error$category, "not_found")
  diagnostic <- jsonlite::parse_json(missing$stderr)
  expect_identical(diagnostic$schema_version, backend$schemas$stderr_event)
  expect_identical(diagnostic$category, "not_found")
  expect_false(any(grepl("literal-private-store-sentinel", c(missing$stdout, missing$stderr),
                         fixed = TRUE)))
  expect_error(run(backend$executable, c("runs", "list", "--store", store, "--json"),
                   max_output_bytes = 16L), class = "pairwisellm_backend_output_limit")
})

test_that("transport bounds both streams and keeps arguments and errors literal", {
  console <- installed_judgmentllm_console()
  python <- file.path(dirname(console), if (.Platform$OS.type == "windows") "python.exe" else "python")
  fixture <- normalizePath(test_path("fixtures", "judgmentllm-349", "process.py"), winslash = "/")
  run <- function(args, ...) pairwiseLLM:::run_backend_process(python, c(fixture, args), ...)
  withr::local_envvar(c(OPENAI_API_KEY = "synthetic-parent-sentinel", PYTHONPATH = dirname(fixture)))

  tokens <- c("a path ; & with spaces", 'a"quote', "trailing\\", "", "caf\u00e9")
  recorded <- run(c("argv", tokens))
  expect_identical(recorded$status, 3L)
  expect_identical(recorded$stderr, "diagnostic \u00e9\r\n")
  payload <- jsonlite::parse_json(recorded$stdout)
  expect_identical(unlist(payload$args), tokens)
  expect_null(payload$sentinel)
  expect_null(payload$pythonpath)

  for (stream in c("stdout", "stderr")) {
    exact <- run(c("output", stream, "8192"), max_output_bytes = 8192L)
    expect_equal(nchar(exact[[stream]], type = "bytes"), 8192)
    error <- expect_error(run(c("output", stream, "8193"), max_output_bytes = 8192L),
                          class = "pairwisellm_backend_output_limit")
    expect_identical(error$stream, stream)
  }
  for (encoding in c("00", "ff")) {
    expect_error(run(c("invalid", encoding)), class = "pairwisellm_backend_output_invalid")
  }
  error <- expect_error(run("timeout", timeout = 1),
                        class = "pairwisellm_backend_timeout")
  expect_null(error$call)
  expect_false(grepl("private-timeout-sentinel", conditionMessage(error), fixed = TRUE))
})

test_that("a quiet backend waits on its output streams", {
  skip_if_not_installed("fs")
  skip_if_not_installed("processx", "3.9.0")
  polled_process <- FALSE
  polled_stream <- FALSE
  poll <- processx::poll
  local_mocked_bindings(poll = function(processes, ms) {
    polled_process <<- polled_process || any(vapply(processes, inherits, logical(1), "process"))
    polled_stream <<- polled_stream || any(names(processes) %in% c("stdout", "stderr"))
    poll(processes, ms)
  }, .package = "processx")
  executable <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  result <- pairwiseLLM:::run_backend_process(executable,
    c("--vanilla", "-e", "Sys.sleep(0.2); cat('ready')"))
  expect_identical(result, list(status = 0L, stdout = "ready", stderr = ""))
  expect_true(polled_stream)
  expect_false(polled_process)
})

test_that("POSIX launch rejection cannot fall back to a shell", {
  installed_judgmentllm_console()
  skip_on_os("windows")
  directory <- withr::local_tempdir()
  withr::local_dir(directory)
  writeLines(c("\177ELF", "touch should-not-run"), "invalid executable")
  Sys.chmod("invalid executable", mode = "0755")
  expect_error(pairwiseLLM::pairwisellm_backend("./invalid executable"),
               class = "pairwisellm_backend_launch_failed")
  expect_false(file.exists("should-not-run"))
})

test_that("version probe failures keep child output out of diagnostics", {
  installed_judgmentllm_console()
  skip_on_os("windows")
  directory <- withr::local_tempdir()
  console <- file.path(directory, "version probe")
  writeLines(c("#!/bin/sh", "echo private-version-stdout", "echo private-version-stderr >&2",
               "exit 2"), console)
  Sys.chmod(console, mode = "0755")
  error <- expect_error(pairwiseLLM::pairwisellm_backend(console),
                        class = "pairwisellm_backend_version_failed")
  expect_identical(error$status, 2L)
  expect_null(error$call)
  expect_false(grepl("private-version", conditionMessage(error), fixed = TRUE))
})

test_that("Linux timeout cleanup reaches a child after the process leader exits", {
  console <- installed_judgmentllm_console()
  skip_if(Sys.info()[["sysname"]] != "Linux", "This check uses Linux process state.")
  python <- file.path(dirname(console), "python")
  fixture <- normalizePath(test_path("fixtures", "judgmentllm-349", "process.py"))
  pid_file <- file.path(withr::local_tempdir(), "child-pid")
  expect_error(
    pairwiseLLM:::run_backend_process(python, c(fixture, "descendant", pid_file), timeout = 2),
    class = "pairwisellm_backend_timeout"
  )
  pid <- readLines(pid_file)
  expect_match(pid, "^[0-9]+$")
  running <- function() {
    status <- tryCatch(suppressWarnings(readLines(file.path("/proc", pid, "status"))),
                       error = function(e) character())
    length(status) > 0L && !any(grepl("^State:\\s+Z", status))
  }
  deadline <- proc.time()[["elapsed"]] + 2
  while (running() && proc.time()[["elapsed"]] < deadline) Sys.sleep(0.02)
  expect_false(running())
})

test_that("setup reports version compatibility for the installed base console", {
  console <- installed_judgmentllm_console()
  pin <- pairwiseLLM:::read_backend_pin()
  report <- pairwiseLLM::check_setup(executable = console, quiet = TRUE, details = TRUE)
  expect_identical(report$backend$status, "available")
  expect_identical(report$backend$version, pin$backend$version)
  expect_identical(report$build$status, "unavailable")
  expect_match(report$build$message, "version check only")
  expect_null(report$build$package_payload_sha256)
  expect_null(report$build$roles)
})

test_that("public setup reports keep opaque console values private", {
  skip_on_os("windows")
  skip_if_not_installed("fs")
  skip_if_not_installed("processx", "3.9.0")
  console <- file.path(withr::local_tempdir(), "setup console")
  pin <- pairwiseLLM:::read_backend_pin()
  opaque <- "0.1.0a3+private-version-sentinel"
  conventional <- "0.1.0rc2"
  fingerprint <- strrep("9f", 32L)
  diagnostic <- "raw-console-diagnostic-sentinel"
  installed_identity <- jsonlite::toJSON(list(
    schema_version = pin$schemas$control_envelope,
    command = "installed-identity", status = "ok", run_id = NULL, run_status = NULL,
    artifacts = stats::setNames(list(), character()),
    data = list(
      installed_identity_version = pin$openai_comparative_ordinary$installed_identity_version,
      package_version = pin$backend$version, package_payload_sha256 = fingerprint
    ),
    error = NULL
  ), auto_unbox = TRUE, null = "null")

  for (version in c(opaque, conventional, pin$backend$version)) {
    writeLines(c(
      "#!/bin/sh",
      paste("echo", shQuote(diagnostic), ">&2"),
      'case "$*" in',
      paste("--version) echo", shQuote(paste("judgmentllm", version)), ";;"),
      paste("'installed-identity --json') echo", shQuote(installed_identity), ";;"),
      "*) exit 2 ;;",
      "esac"
    ), console)
    Sys.chmod(console, mode = "0755")

    stdout <- capture.output(messages <- capture_messages({
      report <- if (interactive()) {
        pairwiseLLM::check_setup(executable = console)
      } else {
        pairwiseLLM::check_setup(executable = console, quiet = FALSE)
      }
    }))
    expect_length(stdout, 0L)
    expect_silent(quiet <- withVisible(pairwiseLLM::check_setup(executable = console, quiet = TRUE)))
    expect_false(quiet$visible)
    expect_identical(report, quiet$value)
    for (private in c(opaque, fingerprint, diagnostic)) {
      expect_false(any(grepl(private, c(messages, capture.output(dput(quiet$value))), fixed = TRUE)))
    }

    if (identical(version, pin$backend$version)) {
      expect_identical(report$backend$status, "available")
      expect_identical(report$build$status, "unrecognized")
    } else {
      expect_identical(report$backend$status, "incompatible")
      expect_identical(report$build$status, "not_checked")
      expect_match(report$backend$message, pin$backend$version, fixed = TRUE)
      expect_identical(report$backend$version, if (identical(version, conventional)) conventional)
      if (identical(version, conventional)) {
        expect_true(any(grepl(conventional, messages, fixed = TRUE)))
      }
    }
  }
})

test_that("generic console discovery supports both reviewed release versions", {
  versions <- pairwise_supported_backend_versions(read_backend_pin())
  expect_identical(versions, c("0.1.0a4", "0.1.0a3"))
  expect_identical(check_backend_version("judgmentllm 0.1.0a3\n", versions), "0.1.0a3")
  expect_identical(check_backend_version("judgmentllm 0.1.0a4\n", versions), "0.1.0a4")
  expect_error(check_backend_version("judgmentllm 0.1.0a5\n", versions),
               class = "pairwisellm_unsupported_backend_version")
})
