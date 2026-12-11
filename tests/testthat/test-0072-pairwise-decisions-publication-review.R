test_that("reference overlap detects inbound backing aliases of either protected directory", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  compiler <- Sys.which("cc")
  skip_if(!nzchar(compiler), "A C compiler is required for the mount topology fixture.")
  source <- test_path("..", "..", "src")
  skip_if(!file.exists(file.path(source, "retained-read.c")), "Run against the package source tree.")
  folder <- withr::local_tempdir()
  guard <- file.path(folder, "check")
  trust <- file.path(folder, "trust")
  dir.create(trust, mode = "0700")
  compile <- function(output, headers = character()) {
    processx::run(compiler, c("-UNDEBUG", "-Wall", "-Wextra", "-Werror", headers, "-I", source,
      test_path("fixtures", "decisions-mounts", "check.c"), "-o", output))
  }

  # Simulate Linux headers without the mount-ID macro after including sys/stat.h.
  dir.create(file.path(folder, "sys"))
  writeLines(c("#include_next <sys/stat.h>", "#undef STATX_MNT_ID"), file.path(folder, "sys", "stat.h"))
  without_mount_id <- file.path(folder, "check-without-mount-id")
  compile(without_mount_id, c("-I", folder))
  expect_identical(processx::run(without_mount_id, error_on_status = FALSE)$status, 77L)

  compile(guard)
  result <- processx::run(guard, trust, error_on_status = FALSE)
  skip_if(identical(result$status, 77L), "Linux mount identity headers are unavailable.")
  expect_identical(result$status, 0L)
})

test_that("publication stops before either output when reference preflight refuses its mount", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  folder <- normalizePath(withr::local_tempdir())
  store <- file.path(folder, "store")
  dir.create(store)
  reference <- file.path(folder, "out.json")
  destination <- file.path(folder, "cut")
  local_mocked_bindings(
    pairwise_external_decisions_target = function(...) list(ref = list(store = store)),
    run_backend_process = function(executable, args, ...) {
      expect_identical(args, c("--check-reference", store, reference))
      list(status = 1L)
    },
    pairwise_external_decisions_reader = function(...) stop("backend must not run"),
    .package = "pairwiseLLM"
  )
  expect_error(publish_pairwise_decisions_result_cut("run", store, strrep("0", 64L),
    "unused-schedule.json", destination, reference, source_quiescent = TRUE),
    class = "pairwisellm_file_write_failed")
  expect_false(any(file.exists(reference, destination)))
})

test_that("pinned #206 external reopen preserves four physical Gemini usage records", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_DECISIONS_EXTERNAL_CUT")
  skip_if(!nzchar(executable), "Run with the verified JudgmentLLM #206 console.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if(identical(Sys.info()[["effective_user"]], "root"), "Recovery trust is scoped to a regular caller.")
  folder <- tempfile()
  dir.create(folder, mode = "0700")
  folder <- normalizePath(folder)
  withr::defer(unlink(folder, recursive = TRUE, force = TRUE))
  inputs <- p2_sched1_inputs(folder, normalizePath(test_path("fixtures", "compare-decisions-350")))
  fixture <- normalizePath(test_path("fixtures", "compare-gemini-decisions"))
  env <- pairwiseLLM:::backend_process_env()
  run_process <- pairwiseLLM:::run_backend_process
  for (mode in c("live", "bulk_live")) {
    root <- file.path(folder, mode)
    store <- file.path(root, "store")
    dir.create(root, mode = "0700")
    dir.create(store)
    ledger <- file.path(root, "ledger")
    schedule <- write_pairwise_decisions_schedule(inputs$pairs, inputs$source, store,
      file.path(root, "schedule.json"))
    config <- file.path(root, "config.json")
    write_pairwise_spec(pairwise_spec("gemini", "decisions", "gemini-decision-1",
      inputs$responses, inputs$criteria, pair_presentations = schedule$pair_presentations,
      schema_version = 4L, capture = "minimal", execution = pairwise_execution(
        mode = mode, explanations = FALSE, concurrency = 1L,
        request_grouping = list(mode = "auto", max_questions_per_request = 3L))), config)
    produced <- processx::run(executable, c("run", paste0("--config=", config),
      paste0("--store=", store), "--json"), timeout = 45000, error_on_status = FALSE,
      env = c(env, PYTHONPATH = fixture, GOOGLE_API_KEY = "synthetic-gemini-placeholder",
        GOOGLE_GENAI_HTTP_CLIENT = "httpx", PAIRWISE_GEMINI_LEDGER = ledger))
    expect_identical(produced$status, 3L, info = produced$stderr)
    run <- jsonlite::parse_json(produced$stdout)
    seal <- p2_manifest_sha(run$artifacts$manifest)

    result <- run_process(executable, c("results", "publish-decisions", paste0("--run=", run$run_id),
      paste0("--store=", store), "--json"))
    expect_identical(result$status, 0L)
    reply <- jsonlite::parse_json(result$stdout)
    destination <- file.path(root, "selected")
    digest <- materialize_pairwise_external_fixture(reply, dirname(run$artifacts$manifest), destination)
    reference <- file.path(root, "selected.json")
    recover <- function() {
      recover_pairwise_decisions_result_cut(run$run_id, store, seal, schedule$schedule_file,
        destination, reference, handoff_sha256 = digest, executable = executable)
    }
    commands <- character()
    cut <- with_mocked_bindings(recover(),
      run_backend_process = function(exe, args, ...) {
        if (args[[1L]] %in% c("--check-reference", "--write-reference")) {
          expect_identical(args[[2L]], store)
          expect_identical(tail(args, 1L), destination)
          commands <<- c(commands, args[[1L]])
        }
        run_process(exe, args, ...)
      }, .package = "pairwiseLLM")
    expect_identical(commands, c("--check-reference", "--write-reference"))
    expect_identical(cut$provenance$manifest$result_high_water_mark, 12L)
    expect_external_gemini_usage(cut)
    expect_identical(import_pairwise_decisions_result_cut(reference, executable = executable), cut)
    padded <- file.path(root, "large-structured-reference.json")
    writeLines(c(strrep(" ", 16384L), readLines(reference)), padded)
    expect_error(import_pairwise_decisions_result_cut(padded, executable = executable), "saved result reference size")
    expect_identical(readLines(ledger), rep("3", 4L))
  }
})
