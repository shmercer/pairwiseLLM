test_that("a Batch audit companion above 64 MiB replays offline after relocation", {
  skip_if(Sys.getenv("PAIRWISELLM_TEST_LARGE_RESEARCH") != "true",
          "Run the opt-in large research export check.")
  skip_if_not_installed("processx")
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder, edit = function(audit) {
    audit$controls <- p2_research_controls(66L, strrep("x", 1024L * 1024L))
    audit
  })
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
                        .package = "pairwiseLLM")
  original <- file.path(folder, "export")
  elapsed <- system.time(imported <- fixture$import(original, include_audit = FALSE))
  controls <- file.path(original, "controls.jsonl")
  size <- file.size(controls)
  expect_gt(size, 64L * 1024L * 1024L)
  expect_lt(size, 67L * 1024L * 1024L)
  manifest <- jsonlite::read_json(file.path(original, "manifest.json"))
  entry <- manifest$provenance$manifest$files[[4L]]
  expect_identical(manifest$schema_version, 2L)
  expect_identical(entry$rows, 66L)
  expect_equal(entry$artifact$byte_length, size)
  expect_identical(entry$artifact$sha256, p2_manifest_sha(controls))
  seal <- imported$research_export$manifest_sha256
  imported$provenance[c("store", "manifest_path")] <- NULL
  imported$research_export <- NULL
  imported$bt_data <- p2_frozen_binary()
  expected <- file.path(folder, "expected.rds")
  saveRDS(imported, expected)
  expect_identical(unlink(fixture$store, recursive = TRUE), 0L)
  expect_false(dir.exists(fixture$store))
  moved <- file.path(folder, "moved")
  expect_true(file.rename(original, moved))

  child <- paste(
    "library(pairwiseLLM)",
    "args <- commandArgs(TRUE)",
    "stopifnot(!dir.exists(args[4L]))",
    "replay <- function() replay_pairwise_batch_results(args[1L], args[2L], include_audit = FALSE)",
    "elapsed <- system.time(saved <- replay())",
    "stopifnot(identical(saved, readRDS(args[3L])))",
    "cat(sprintf('Fresh relocated replay took %.2f s.\\n', elapsed[['elapsed']]))",
    "if (file.exists('/proc/self/status'))",
    "  cat(grep('^VmHWM:', readLines('/proc/self/status'), value = TRUE), '\\n')",
    "controls <- file.path(args[1L], 'controls.jsonl')",
    "con <- file(controls, 'r+b')",
    "invisible(seek(con, file.size(controls) - 2, rw = 'write'))",
    "writeBin(charToRaw('x'), con)",
    "close(con)",
    "failure <- tryCatch(replay(), pairwisellm_unverified_batch_research = identity)",
    "stopifnot(inherits(failure, 'pairwisellm_unverified_batch_research'),",
    "  grepl('controls.jsonl', conditionMessage(failure), fixed = TRUE))",
    sep = "\n"
  )
  relocated <- processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "-e", child, moved, seal, expected, fixture$store),
    env = c(HOME = folder, PATH = Sys.getenv("PATH"), LC_ALL = Sys.getlocale("LC_CTYPE"),
            R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    timeout = 120000L)
  expect_identical(relocated$status, 0L)
  message(sprintf("Verified %.0f companion bytes in %d rows. Import took %.2f s.\n%s",
                  size, entry$rows, elapsed[["elapsed"]], relocated$stdout))
})
