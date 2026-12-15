p4_anthropic_fixture <- function(folder, model,
                                  console = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_ORDINARY"),
                                  source = Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_SOURCE"),
                                  study = p4_study_spec(folder, model), occurrences = 3L) {
  skip_if(!all(nzchar(c(console, source))), "Supply the verified Anthropic console and source archive.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if(!nzchar(system.file("tests", package = "pairwiseLLM")) ||
            isTRUE(getOption("pkgload.test")), "Requires installed pairwiseLLM with tests.")

  python <- file.path(dirname(console), "python")
  driver <- normalizePath(test_path("fixtures", "compare-batch-350", "anthropic-collection.py"))
  launch <- function(action) c(python, "-IB", driver, action, source, folder)
  wrap <- function(console, source, name) {
    wrapper <- file.path(folder, name)
    python <- file.path(dirname(console), "python")
    command <- c(python, "-IB", driver, "console", source, folder, console)
    writeLines(c("#!/bin/sh",
      paste("exec", paste(shQuote(command), collapse = " "), '"$@"')), wrapper, useBytes = TRUE)
    Sys.chmod(wrapper, "0700")
    wrapper
  }
  wrapper <- wrap(console, source, "synthetic Anthropic console")
  env <- c(PATH = Sys.getenv("PATH"), HOME = folder, TMPDIR = tempdir(), LC_ALL = "C.UTF-8",
           R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  drive <- function(action) {
    result <- processx::run(python, launch(action)[-1L], env = env, timeout = 60000L)
    invisible(result$stdout)
  }
  pairs <- study$pairs[seq_len(occurrences), ]
  unlink(study$spec$pairs)
  write_pairwise_pairs(pairs, study$spec$pairs)
  drive("configure")
  list(console = wrapper, wrap = wrap, spec = study$spec, pairs = pairs, env = env, drive = drive,
       events = function() lapply(jsonlite::parse_json(drive("events")), unlist),
       fault = file.path(folder, "fault"))
}
