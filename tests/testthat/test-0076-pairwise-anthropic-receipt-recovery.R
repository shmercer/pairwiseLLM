test_that("installed local Anthropic receipt recovery preserves the original Batch", {
  console <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_RECOVERY")
  source <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_RECOVERY_SOURCE")
  skip_if(!all(nzchar(c(console, source))), "Supply the verified recovery console and fixture source.")
  folder <- withr::local_tempdir()
  fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5")
  recovery <- fixture$wrap(console, source, "synthetic recovery console")
  pairs <- fixture$pairs
  store <- file.path(folder, "store")
  prepared <- prepare_pairwise_batch(fixture$spec, pairs, "001", store, fixture$console,
                                     backend_pin = "anthropic_comparative_ordinary")
  ref <- prepared$reference
  saved <- file.path(folder, "original.rds")
  saveRDS(list(reference = ref, pairs = pairs), saved)
  no_submit <- file.path(folder, "recovery-only")
  withr::local_envvar(c(ANTHROPIC_API_KEY = "synthetic-must-be-filtered",
                       OPENAI_API_KEY = "synthetic-must-be-filtered",
                       DBUS_SESSION_BUS_ADDRESS = "synthetic-must-be-filtered"))
  file.create(no_submit)
  expect_error(recover_pairwise_batch_receipt(ref, fixture$console),
               class = "pairwisellm_batch_backend_build_mismatch")
  expect_error(recover_pairwise_batch_receipt(ref, recovery), "accepted original Anthropic create proof")
  expect_identical(fixture$events(), list())
  unlink(no_submit)

  original_key <- c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key")
  writeLines("after_ordinary_create_binding", fixture$fault)
  lost <- withr::with_envvar(original_key,
    expect_error(submit_pairwise_batch(ref, fixture$console, pairs),
                 class = "pairwisellm_batch_submit_response_lost"))
  expect_identical(lost$reference, ref)
  unlink(fixture$fault)
  sent <- list(c("LOOKUP", "anthropic"), c("POST", "/v1/messages/batches"))
  expect_identical(fixture$events(), sent)
  expect_identical(pairwise_batch_status(ref, fixture$console)$data$batch$accepted_jobs, 0L)

  store_files <- function() {
    paths <- sort(list.files(store, all.files = TRUE, recursive = TRUE, no.. = TRUE))
    setNames(vapply(file.path(store, paths), p2_manifest_sha, ""), paths)
  }
  before <- store_files()
  file.create(no_submit)
  output <- file.path(folder, "proof.rds")
  processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "-e", paste("a <- commandArgs(TRUE); library(pairwiseLLM);",
      "s <- readRDS(a[1L]); saveRDS(recover_pairwise_batch_receipt(s$reference, a[2L]), a[3L])"),
      saved, recovery, output), env = fixture$env, timeout = 60000L)
  proof <- readRDS(output)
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
  expect_false(file.exists(file.path(folder, "forbidden-io")))
})
