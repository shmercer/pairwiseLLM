p4_anthropic_fixture <- function(folder, model) {
  console <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_ORDINARY")
  source <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_SOURCE")
  skip_if(!all(nzchar(c(console, source))), "Supply the verified #210 installed console and source archive.")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if(!nzchar(system.file("tests", package = "pairwiseLLM")) ||
            isTRUE(getOption("pkgload.test")), "Requires installed pairwiseLLM with tests.")

  python <- file.path(dirname(console), "python")
  driver <- normalizePath(test_path("fixtures", "compare-batch-350", "anthropic-collection.py"))
  launch <- function(action) c(python, "-IB", driver, action, source, folder)
  wrapper <- file.path(folder, "synthetic Anthropic console")
  writeLines(c("#!/bin/sh",
    paste("exec", paste(shQuote(c(launch("console"), console)), collapse = " "), '"$@"')),
    wrapper, useBytes = TRUE)
  Sys.chmod(wrapper, "0700")
  env <- c(PATH = Sys.getenv("PATH"), HOME = folder, TMPDIR = tempdir(), LC_ALL = "C.UTF-8",
           R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  drive <- function(action) {
    result <- processx::run(python, launch(action)[-1L], env = env, timeout = 60000L)
    invisible(result$stdout)
  }
  study <- p4_study_spec(folder, model)
  pairs <- study$pairs[1:3, ]
  unlink(study$spec$pairs)
  write_pairwise_pairs(pairs, study$spec$pairs)
  drive("configure")
  list(console = wrapper, spec = study$spec, pairs = pairs, env = env, drive = drive,
       events = function() lapply(jsonlite::parse_json(drive("events")), unlist),
       fault = file.path(folder, "fault"))
}

p4_check_anthropic_batch <- function(model, explicit_reasoning) {
  folder <- withr::local_tempdir(pattern = "Anthropic comparative caf\u00e9 ; ")
  fixture <- p4_anthropic_fixture(folder, model)
  console <- fixture$console
  withr::local_envvar(c(ANTHROPIC_API_KEY = NA_character_, OPENAI_API_KEY = "synthetic-must-be-filtered",
                       DBUS_SESSION_BUS_ADDRESS = "synthetic-must-be-filtered"))
  original_key <- c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key")
  replacement_key <- c(ANTHROPIC_API_KEY = "synthetic-anthropic-replaced-key")
  role <- "anthropic_comparative_ordinary"
  pin <- read_backend_pin()[[role]]
  spec <- fixture$spec
  if (explicit_reasoning) {
    spec$generation <- pairwise_generation(max_output_tokens = 1024L, effort = "medium",
                                           reasoning_mode = "adaptive")
    spec$capture <- "minimal"
  }
  pairs <- fixture$pairs
  store <- file.path(folder, "store")
  prepared <- prepare_pairwise_batch(spec, pairs, "001", store, console, backend_pin = role)
  ref <- prepared$reference
  expect_identical(ref$backend, pin)
  expect_identical(pairwise_batch_status(ref, console)$crosswalk, prepared$crosswalk)
  for (field in c("pair_uid", "task_id", "attempt_id", "request_uid", "member_key")) {
    expect_length(unique(vapply(prepared$crosswalk, `[[`, "", field)), 3L)
  }
  expect_identical(fixture$events(), list())
  expect_error(submit_pairwise_batch(ref, console, pairs[3:1, ]),
               "preparation schedule commitment")
  writeLines("after_ordinary_create_binding", fixture$fault)
  withr::with_envvar(original_key, expect_error(submit_pairwise_batch(ref, console, pairs),
    class = "pairwisellm_batch_submit_response_lost"))
  unlink(fixture$fault)
  posts <- list(c("LOOKUP", "anthropic"), c("POST", "/v1/messages/batches"))
  expect_identical(fixture$events(), posts)
  expect_identical(pairwise_batch_status(ref, console)$data$batch$accepted_jobs, 0L)

  saved <- file.path(folder, "original.rds")
  output <- file.path(folder, "fresh.rds")
  fresh <- function(expr, env = character()) {
    result <- processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "-e", paste("a <- commandArgs(TRUE); library(pairwiseLLM);",
        "s <- readRDS(a[1L]); console <- a[2L]; saveRDS(", expr, ", a[3L])"), saved, console, output),
      env = c(fixture$env, env), timeout = 60000L, error_on_status = FALSE)
    expect_identical(result$status, 0L, info = result$stderr)
    readRDS(output)
  }
  original <- list(reference = ref, pairs = pairs)
  saveRDS(original, saved)
  submission <- fresh("submit_pairwise_batch(s$reference, console, s$pairs)")
  expect_identical(submission$exit_status, 0L)
  expect_identical(submission$submission_backend, pin)
  proof <- submission$data$create_proof
  receipt <- submission$data$create_receipt
  expect_identical(proof$acceptance$create_receipt, receipt)
  expect_identical(receipt$remote_id, "msgbatch_1")
  expect_identical(proof$source_manifest_sha256, ref$source_manifest_sha256)
  expect_identical(fixture$events(), posts)
  receipt_file <- list.files(store, paste0("^", receipt$instance_id, "[.]json$"),
                             full.names = TRUE, recursive = TRUE)
  expect_length(receipt_file, 1L)
  receipt_sha <- p2_manifest_sha(receipt_file)

  request <- jsonlite::parse_json(fixture$drive("body"))$requests
  expect_identical(vapply(request, `[[`, "", "custom_id"),
                   vapply(prepared$crosswalk, `[[`, "", "member_key"))
  for (row in request) {
    params <- row$params
    expect_identical(params$model, model)
    expect_identical(params$service_tier, "standard_only")
    expect_false(params$stream)
    expect_identical(params$max_tokens, if (explicit_reasoning) 1024L else 2048L)
    expect_identical(params$output_config$effort, if (explicit_reasoning) "medium")
    expect_identical(params$thinking, if (explicit_reasoning) list(type = "adaptive"))
    schema <- params$output_config$format$schema
    expect_identical(schema$required, list("winner_id"))
    expect_identical(schema$properties$winner_id$enum, list("essay_01", "essay_02"))
    expect_false(schema$additionalProperties)
  }

  original$proof <- proof
  saveRDS(original, saved)
  collect <- function(schedule = pairs, saved_proof = proof, ...) {
    collect_pairwise_batch(ref, console, credential = "ordinary", pairs = schedule,
                           create_proof = saved_proof, ...)
  }
  wrong <- proof
  wrong$acceptance$create_receipt$expires_at <- "2030-01-03T00:00:00Z"
  wrong_digest <- proof
  wrong_digest$create_proof_sha256 <- strrep("0", 64L)
  testthat::with_mocked_bindings(
    {
      expect_error(collect(pairs[3:1, ]), "preparation schedule commitment")
      expect_error(collect(saved_proof = NULL), "create_proof")
      expect_error(collect(saved_proof = wrong), "original Anthropic create proof")
      expect_error(collect(saved_proof = wrong_digest), "original Anthropic create proof")
    },
    pairwise_batch_key = function(...) stop("unexpected R credential lookup"), .package = "pairwiseLLM"
  )
  expect_identical(fixture$events(), posts)
  detached <- paste0(receipt_file, ".detached")
  expect_true(file.rename(receipt_file, detached))
  expect_error(collect(), "original Anthropic create proof")
  expect_true(file.rename(detached, receipt_file))
  expect_identical(fixture$events(), posts)
  # The store changes after the read-only check in this synthetic CLI child.
  writeLines("drift_create_proof_job", fixture$fault)
  refused <- withr::with_envvar(original_key, expect_error(collect(),
    class = "pairwisellm_backend_command_error"))
  expect_identical(refused$exit_status, 2L)
  expect_true(file.exists(file.path(folder, "drift-create-proof-job")))
  unlink(fixture$fault)
  expect_identical(fixture$events(), posts)
  refused <- withr::with_envvar(replacement_key, expect_error(collect(),
    class = "pairwisellm_backend_command_error"))
  expect_identical(refused$exit_status, 2L)
  expect_identical(fixture$events(), c(posts, list(c("LOOKUP", "anthropic"))))

  fixture$drive("settle")
  partial <- withr::with_envvar(original_key, collect(wait_seconds = 2, max_result_rows = 1L))
  expect_identical(partial$exit_status, 3L)
  expect_identical(partial$data$create_proof_sha256, proof$create_proof_sha256)
  expect_identical(partial$data$batch$missing_members, 2L)
  publish <- function() {
    out <- import_pairwise_batch_results(pairs, ref$run_id, ref$store, ref$source_manifest_sha256, console)
    verify_pairwise_batch_result_cut(ref, out$provenance$manifest$bundle_id, console)
  }
  partial_ref <- publish()
  import <- function(cut) import_pairwise_batch_results(pairs, executable = console,
    reference = ref, result_cut = cut)
  before <- import(partial_ref)
  expect_identical(before$scientific$status, c("missing", "missing", "accepted"))
  expect_false(before$provenance$scientific_complete)
  settled <- fresh(paste("collect_pairwise_batch(s$reference, console, credential = 'ordinary',",
                         "pairs = s$pairs, create_proof = s$proof, progress = FALSE)"), original_key)
  expect_identical(settled$exit_status, 0L)
  expect_identical(settled$data$create_proof_sha256, proof$create_proof_sha256)
  final_ref <- publish()
  expect_false(identical(final_ref$bundle_id, partial_ref$bundle_id))
  expect_identical(import(partial_ref), before)
  original$cut <- final_ref
  saveRDS(original, saved)
  after <- fresh(paste("import_pairwise_batch_results(s$pairs, executable = console,",
                       "reference = s$reference, result_cut = s$cut)"))
  expect_true(after$provenance$scientific_complete)
  expect_identical(after$scientific[names(pairs)], tibble::as_tibble(pairs))
  expect_identical(after$scientific$winner_id, c("001", "001", "002"))
  expect_identical(after$scientific$winner_pos, c(1L, 2L, 2L))
  expect_true(all(is.na(after$scientific[c("p_left", "p_right", "p_tie", "p_first", "p_second",
                                          "confidence")])))
  expect_identical(build_bt_data(after$model), p2_frozen_binary())
  expect_identical(after$crosswalk, prepared$crosswalk)
  evidence <- lapply(after$audit$members, `[[`, "evidence")
  expect_length(evidence, 3L)
  expect_setequal(vapply(evidence, function(x) x$identity$attempt_id, ""),
                  after$scientific$attempt_id)
  expect_setequal(vapply(evidence, function(x) x$usage$remote_response_id, ""), paste0("msg_", 0:2))
  expect_length(unique(vapply(evidence, function(x) x$identity$observation_id, "")), 3L)
  for (entry in evidence) {
    expect_identical(entry$usage$reported_model, model)
    expect_identical(entry$usage$input_tokens, 7L)
    expect_identical(entry$usage$output_tokens, 3L)
    expect_null(entry$usage$total_tokens)
  }
  expect_identical(p2_manifest_sha(receipt_file), receipt_sha)
  expect_identical(Filter(function(x) x[1L] == "POST", fixture$events()), posts[2L])
  expect_false(file.exists(file.path(folder, "forbidden-io")))
}

test_that("installed Haiku uses the bound ordinary comparative Batch workflow", {
  p4_check_anthropic_batch("claude-haiku-5-5", TRUE)
})

test_that("installed Sonnet uses the bound ordinary comparative Batch workflow", {
  p4_check_anthropic_batch("claude-sonnet-5-5", FALSE)
})

test_that("an uncertain Anthropic create remains unresolved on re-entry", {
  folder <- withr::local_tempdir()
  fixture <- p4_anthropic_fixture(folder, "claude-sonnet-5-5")
  console <- fixture$console
  pairs <- fixture$pairs
  # A previous offline reference and its named audit remain readable.
  earlier <- p2_console()
  historical <- prepare_pairwise_batch(fixture$spec, pairs, "001", file.path(folder, "earlier"), earlier)
  old <- historical$reference
  expect_identical(pairwise_batch_status(old, console)$crosswalk, historical$crosswalk)
  empty <- import_pairwise_batch_results(pairs, old$run_id, old$store, old$source_manifest_sha256, earlier)
  for (reader in unique(c(console, Sys.getenv("PAIRWISELLM_TEST_BATCH_RESULT_READER", console)))) {
    saved <- verify_pairwise_batch_result_cut(old, empty$provenance$manifest$bundle_id, reader)
    reopened <- import_pairwise_batch_results(pairs, executable = reader, reference = old, result_cut = saved)
    expect_identical(reopened$scientific, empty$scientific)
  }
  prepared <- prepare_pairwise_batch(fixture$spec, pairs, "001", file.path(folder, "store"), console,
                                     backend_pin = "anthropic_comparative_ordinary")
  ref <- prepared$reference
  original_key <- c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key")
  withr::local_envvar(c(ANTHROPIC_API_KEY = NA_character_))
  writeLines("lost_ack", fixture$fault)
  submit <- function() submit_pairwise_batch(ref, console, pairs)
  unresolved <- withr::with_envvar(original_key, submit())
  unlink(fixture$fault)
  expect_identical(unresolved$exit_status, 3L)
  expect_null(unresolved$data$create_proof)
  expect_identical(unresolved$data$batch$unresolved_operations, 1L)
  for (again in list(submit(), withr::with_envvar(original_key, submit()))) {
    expect_identical(again$exit_status, 3L)
    expect_identical(again$data, unresolved$data)
  }
  expect_identical(pairwise_batch_status(ref, console)$data$batch$accepted_jobs, 0L)
  events <- fixture$events()
  expect_identical(Filter(function(x) x[1L] %in% c("LOOKUP", "POST", "GET"), events),
                   list(c("LOOKUP", "anthropic"), c("POST", "/v1/messages/batches")))
  expect_false(file.exists(file.path(folder, "forbidden-io")))
})

test_that("ordinary Anthropic Batch rejects work outside the admitted bounds", {
  folder <- withr::local_tempdir()
  fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5")
  spec <- fixture$spec
  pairs <- fixture$pairs
  role <- "anthropic_comparative_ordinary"
  store <- file.path(folder, "store")
  prepare <- function(spec, pairs) prepare_pairwise_batch(
    spec, pairs, "001", store, fixture$console, backend_pin = role)
  excessive <- spec
  excessive$generation <- pairwise_generation(max_output_tokens = 2049L)
  expect_error(prepare(excessive, pairs), "1 to 2,048")
  excessive$generation <- pairwise_generation(max_output_tokens = 2048L, reasoning_mode = "disabled")
  expect_error(prepare(excessive, pairs), "supported adaptive reasoning")
  too_many <- p2_schedule(pairs$trait_id[1L])
  too_many <- too_many[c(1L, rep(3L, 27L)), ]
  too_many$pair_uid <- sprintf("%03d", 1:28)
  too_many$repetition_index <- 0:27
  unlink(spec$pairs)
  write_pairwise_pairs(too_many, spec$pairs)
  expect_error(prepare(spec, too_many), "1 to 27")
  expect_false(file.exists(store))

  unlink(c(spec$pairs, spec$input))
  write_pairwise_pairs(pairs, spec$pairs)
  write_pairwise_responses(data.frame(item_id = c("001", "002"),
    text = c(strrep("synthetic text ", 4200L), "other synthetic text")), spec$input)
  prepared <- prepare(spec, pairs)
  testthat::with_mocked_bindings(
    expect_error(submit_pairwise_batch(prepared$reference, fixture$console, pairs),
                 class = "pairwisellm_backend_command_error"),
    pairwise_batch_key = function(...) stop("unexpected R credential lookup"), .package = "pairwiseLLM"
  )
  expect_identical(fixture$events(), list())
})
