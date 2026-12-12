p4_check_anthropic_receipt_recovery <- function(lifecycle = FALSE) {
  folder <- withr::local_tempdir()
  older <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_RECOVERY")
  if (lifecycle) {
    fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5",
      Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LIFECYCLE"),
      Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LIFECYCLE_SOURCE"))
    withr::local_envvar(c(PAIRWISELLM_BACKEND = fixture$console))
    withr::local_options(list(pairwisellm.backend = NULL))
    recovery <- submit_console <- NULL
  } else {
    source <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_RECOVERY_SOURCE")
    skip_if(!all(nzchar(c(older, source))), "Supply the verified recovery console and fixture source.")
    fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5")
    submit_console <- fixture$console
    recovery <- fixture$wrap(older, source, "synthetic recovery console")
  }
  pairs <- fixture$pairs
  store <- file.path(folder, "store")
  prepared <- if (lifecycle) {
    prepare_pairwise_batch(fixture$spec, pairs, "001", store)
  } else {
    prepare_pairwise_batch(fixture$spec, pairs, "001", store, submit_console,
                           backend_pin = "anthropic_comparative_ordinary")
  }
  ref <- prepared$reference
  if (lifecycle) {
    expect_identical(ref$backend, read_backend_pin()$anthropic_comparative_lifecycle)
    expect_identical(pairwise_batch_status(ref), prepared)
    if (nzchar(older)) {
      refused_store <- file.path(folder, "incompatible")
      expect_error(prepare_pairwise_batch(fixture$spec, pairs, "001", refused_store, older),
                   class = "pairwisellm_batch_backend_build_mismatch")
      expect_false(file.exists(refused_store))
      expect_error(pairwise_batch_status(ref, older), class = "pairwisellm_batch_backend_build_mismatch")
    }
  }
  saved <- file.path(folder, "original.rds")
  saveRDS(list(reference = ref, pairs = pairs), saved)
  no_submit <- file.path(folder, "recovery-only")
  withr::local_envvar(c(ANTHROPIC_API_KEY = "synthetic-must-be-filtered",
                       OPENAI_API_KEY = "synthetic-must-be-filtered",
                       DBUS_SESSION_BUS_ADDRESS = "synthetic-must-be-filtered"))
  file.create(no_submit)
  incompatible <- if (lifecycle) older else submit_console
  if (nzchar(incompatible)) {
    expect_error(recover_pairwise_batch_receipt(ref, incompatible),
                 class = "pairwisellm_batch_backend_build_mismatch")
  }
  expect_error(recover_pairwise_batch_receipt(ref, recovery), "accepted original Anthropic create proof")
  expect_identical(fixture$events(), list())
  unlink(no_submit)

  original_key <- c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key")
  writeLines("after_ordinary_create_binding", fixture$fault)
  lost <- withr::with_envvar(original_key,
    expect_error(submit_pairwise_batch(ref, submit_console, pairs),
                 class = "pairwisellm_batch_submit_response_lost"))
  expect_identical(lost$reference, ref)
  unlink(fixture$fault)
  sent <- list(c("LOOKUP", "anthropic"), c("POST", "/v1/messages/batches"))
  expect_identical(fixture$events(), sent)
  expect_identical(pairwise_batch_status(ref, submit_console)$data$batch$accepted_jobs, 0L)

  store_files <- function() {
    paths <- sort(list.files(store, all.files = TRUE, recursive = TRUE, no.. = TRUE))
    setNames(vapply(file.path(store, paths), p2_manifest_sha, ""), paths)
  }
  before <- store_files()
  file.create(no_submit)
  output <- file.path(folder, "proof.rds")
  fresh <- function(expr) {
    processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "-e", paste("a <- commandArgs(TRUE); library(pairwiseLLM);",
        "s <- readRDS(a[1L]); saveRDS(", expr, ", a[2L])"), saved, output),
      env = c(fixture$env, PAIRWISELLM_BACKEND = recovery %||% fixture$console,
              ANTHROPIC_API_KEY = "synthetic-must-be-filtered"), timeout = 60000L)
    readRDS(output)
  }
  proof <- fresh("recover_pairwise_batch_receipt(s$reference)")
  expect_identical(store_files(), before)
  expect_identical(fixture$events(), sent)
  expect_identical(proof$state, "accepted")
  expect_identical(proof$source_manifest_sha256, ref$source_manifest_sha256)
  acceptance <- proof$acceptance
  expect_identical(acceptance$source_manifest_sha256, ref$source_manifest_sha256)
  expect_identical(acceptance$run_id, "001")
  expect_identical(acceptance$shard_id, prepared$crosswalk[[1L]]$shard_id)
  receipt <- acceptance$create_receipt
  expect_identical(receipt$instance_id, acceptance$submission_id)
  expect_identical(receipt$remote_id, "msgbatch_1")
  expect_identical(receipt$outcome, "accepted")
  acceptance <- acceptance[sort(names(acceptance), method = "radix")]
  acceptance$create_receipt <- receipt[sort(names(receipt), method = "radix")]
  commitment <- pairwise_encode_json(list(1L, "anthropic-batch-create-proof-v1", acceptance))
  expect_identical(proof$create_proof_sha256, paste0(openssl::sha256(charToRaw(commitment))))

  # The saved R reference and its store copy agree on a seal the backend rejects.
  store_ref <- file.path(store, "pairwise-batch.json")
  original_bytes <- readBin(store_ref, "raw", file.size(store_ref))
  wrong <- ref
  wrong$source_manifest_sha256 <- strrep("0", 64L)
  expect_error(recover_pairwise_batch_receipt(wrong, recovery), "store receipt against the original")
  writeLines(pairwise_encode_json(wrong), store_ref)
  expect_error(recover_pairwise_batch_receipt(wrong, recovery), "original Anthropic create proof")
  writeBin(original_bytes, store_ref)
  expect_identical(store_files(), before)
  expect_identical(fixture$events(), sent)
  unlink(no_submit)

  collect <- function(saved_proof = proof) collect_pairwise_batch(
    ref, recovery, credential = "ordinary", pairs = pairs, create_proof = saved_proof,
    progress = FALSE)
  wrong <- proof
  wrong$acceptance$create_receipt$remote_id <- "msgbatch_wrong"
  testthat::with_mocked_bindings(
    {
      expect_error(collect(NULL), "create_proof")
      expect_error(collect(wrong), "original Anthropic create proof")
    },
    pairwise_batch_key = function(...) stop("unexpected R credential lookup"), .package = "pairwiseLLM"
  )
  expect_identical(fixture$events(), sent)
  fixture$drive("settle")
  collected <- withr::with_envvar(original_key, collect())
  expect_identical(collected$exit_status, 0L)
  expect_identical(collected$reference, ref)
  expect_identical(collected$data$source_manifest_sha256, ref$source_manifest_sha256)
  expect_identical(collected$data$create_proof_sha256, proof$create_proof_sha256)
  expect_identical(collected$data$batch$accepted_jobs, 1L)
  expect_identical(collected$data$batch$missing_members, 0L)
  events <- fixture$events()
  expect_identical(Filter(function(x) x[1L] == "POST", events), sent[2L])
  gets <- Filter(function(x) x[1L] == "GET", events)
  expect_gt(length(gets), 0L)
  job <- paste0("/v1/messages/batches/", receipt$remote_id)
  expect_true(all(vapply(gets, function(x) x[2L] %in% c(job, paste0(job, "/results")), logical(1L))))
  if (lifecycle) {
    expect_identical(collected$collection_backend, ref$backend)
    published <- import_pairwise_batch_results(pairs, ref$run_id, ref$store, ref$source_manifest_sha256)
    expect_identical(published$provenance$compatibility_pin, ref$backend)
    before <- store_files()
    cut <- verify_pairwise_batch_result_cut(ref, published$provenance$manifest$bundle_id)
    saveRDS(list(reference = ref, pairs = pairs, cut = cut), saved)
    reopened <- fresh("import_pairwise_batch_results(s$pairs, reference = s$reference, result_cut = s$cut)")
    expect_identical(store_files(), before)
    expect_identical(fixture$events(), events)
    expect_true(reopened$provenance$scientific_complete)
    expect_identical(reopened$scientific$winner_id, c("001", "001", "002"))
    expect_identical(reopened$scientific$winner_pos, c(1L, 2L, 2L))
    expect_identical(build_bt_data(reopened$model), p2_frozen_binary())
    usage <- lapply(reopened$audit$members, function(x) x$evidence$usage)
    expect_identical(vapply(usage, `[[`, 0L, "input_tokens"), rep(7L, 3L))
    expect_identical(vapply(usage, `[[`, 0L, "output_tokens"), rep(3L, 3L))
  }
  expect_false(file.exists(file.path(folder, "forbidden-io")))
}

test_that("installed local Anthropic receipt recovery preserves the original Batch", {
  p4_check_anthropic_receipt_recovery()
})

test_that("one installed Anthropic lifecycle console recovers and reopens the original Batch", {
  p4_check_anthropic_receipt_recovery(lifecycle = TRUE)
})
