p2_check_relocated_research <- function(imported, store, folder, member, error_part) {
  seal <- imported$research_export$manifest_sha256
  original <- imported$research_export$path
  imported$provenance[c("store", "manifest_path")] <- NULL
  imported$research_export <- NULL
  imported$bt_data <- p2_frozen_binary()
  expected <- file.path(folder, "expected.rds")
  saveRDS(imported, expected)
  expect_identical(unlink(store, recursive = TRUE), 0L)
  expect_false(dir.exists(store))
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
    "member <- file.path(args[1L], args[5L])",
    "con <- file(member, 'r+b')",
    "offset <- file.size(member) - 2",
    "invisible(seek(con, offset, rw = 'read'))",
    "byte <- readBin(con, 'raw', n = 1L)",
    "invisible(seek(con, offset, rw = 'write'))",
    "writeBin(as.raw(bitwXor(as.integer(byte), 1L)), con)",
    "close(con)",
    "failure <- tryCatch(replay(), pairwisellm_unverified_batch_research = identity)",
    "stopifnot(inherits(failure, 'pairwisellm_unverified_batch_research'),",
    "  grepl(args[6L], conditionMessage(failure), fixed = TRUE))",
    sep = "\n"
  )
  relocated <- processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "-e", child, moved, seal, expected, store, member, error_part),
    env = c(HOME = folder, PATH = Sys.getenv("PATH"), LC_ALL = Sys.getlocale("LC_CTYPE"),
            R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    timeout = 120000L)
  expect_identical(relocated$status, 0L)
  relocated$stdout
}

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
  replay <- p2_check_relocated_research(imported, fixture$store, folder, "controls.jsonl", "controls.jsonl")
  message(sprintf("Verified %.0f companion bytes in %d rows. Import took %.2f s.\n%s",
                  size, entry$rows, elapsed[["elapsed"]], replay))
})

test_that("a Batch result snapshot above 64 MiB replays from bounded pages without its store", {
  skip_if(Sys.getenv("PAIRWISELLM_TEST_LARGE_SNAPSHOT") != "true",
          "Run the opt-in large result snapshot check.")
  skip_if_not_installed("processx")
  folder <- withr::local_tempdir()
  input <- p2_synthetic_mapping()
  # The pending members exercise the byte boundary using long synthetic
  # schedule IDs. The first four occurrences still provide the v1.6.0 oracle.
  n <- 3500L
  extra <- input$pairs[rep(1L, n), ]
  extra$pair_uid <- sprintf("pending-%04d", seq_len(n))
  extra$pair_id <- strrep("p", 9900L)
  input$pairs <- rbind(input$pairs, extra)
  input$links <- c(input$links, lapply(seq_len(n), function(i) {
    row <- input$links[[1L]]
    row[c("pair_uid", "pair_id", "task_id", "request_uid", "attempt_id", "member_key")] <-
      list(extra$pair_uid[i], extra$pair_id[i], paste0("task-pending-", i),
           paste0("request-pending-", i), paste0("attempt-pending-", i), sprintf("%064d", i))
    row
  }))
  input$members <- c(input$members, rep(list(list(result_ids = list())), n))
  fixture <- p2_research_fixture(folder, input = input)
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
                        .package = "pairwiseLLM")
  original <- file.path(folder, "export")
  elapsed <- system.time(imported <- fixture$import(original, include_audit = FALSE))
  snapshot <- file.path(original, "scientific.rds")
  manifest <- jsonlite::read_json(file.path(original, "manifest.json"))
  size <- file.size(snapshot)
  expect_gt(size, 64L * 1024L * 1024L)
  expect_identical(manifest$schema_version, 3L)
  expect_equal(manifest$snapshot$byte_length, size)
  expect_identical(manifest$snapshot$sha256, p2_manifest_sha(snapshot))
  expect_identical(manifest$snapshot$rows, list(crosswalk = n + 5L, result_audit = 5L,
    scientific = n + 4L, model = 3L, bt_data = 3L))
  expect_true(all(file.size(list.files(original, pattern = "[.]jsonl$", full.names = TRUE)) <
                  64L * 1024L * 1024L))
  expect_identical(build_bt_data(imported$model), p2_frozen_binary())
  expect_identical(imported$scientific$status, c(rep("accepted", 3L), rep("missing", n + 1L)))
  rss <- if (file.exists("/proc/self/status")) {
    grep("^VmHWM:", readLines("/proc/self/status"), value = TRUE)
  } else ""
  replay <- p2_check_relocated_research(imported, fixture$store, folder, "scientific.rds", "snapshot")
  message(sprintf("Verified %.0f snapshot bytes over %d occurrences. Import took %.2f s. %s\n%s",
                  size, nrow(imported$scientific), elapsed[["elapsed"]], rss, replay))
})
