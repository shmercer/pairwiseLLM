test_that("saved result-cut import refuses mixed or incomplete identities before launch", {
  local_mocked_bindings(run_backend_process = function(...) stop("unexpected backend launch"),
                        .package = "pairwiseLLM")
  pairs <- p2_schedule()
  for (argument in c("run_id", "store", "source_manifest_sha256", "backend_pin")) {
    args <- c(list(pairs = pairs, reference = list()), setNames(list(NULL), argument))
    expect_error(do.call(import_pairwise_batch_results, args), "omit run_id",
                 class = "pairwisellm_invalid_spec")
  }
  expect_error(import_pairwise_batch_results(pairs, result_cut = list()), "saved preparation reference",
               class = "pairwisellm_invalid_spec")
  expect_error(verify_pairwise_batch_result_cut(list(), strrep("a", 64L)),
               "original preparation reference", class = "pairwisellm_unverified_native_batch")
})

test_that("the #271 alternate reader is confined to offline #264 result cuts", {
  pin <- read_backend_pin()
  reader <- pin$anthropic_comparative_partitioned_result_reader
  identity <- list(installed_identity_version = 1L, package_version = reader$version,
    package_payload_sha256 = reader$package_payload_sha256,
    named_batch_audit_verification = list(schema_version = 1L, audit_schema_versions = list(3L)))
  ref <- list(kind = pairwise_native_batch_routes$anthropic$kind,
              backend = pin$anthropic_comparative_partitioned_retry,
              run_id = "001", store = withr::local_tempdir())
  run_key <- paste0(openssl::sha256(charToRaw(ref$run_id)))
  directory <- file.path(ref$store, "runs", run_key)
  dir.create(directory, recursive = TRUE)
  manifest <- file.path(directory, "manifest.json")
  stopifnot(file.copy(test_path("fixtures", "compare-batch-350", "anthropic-sonnet-264-manifest.json"),
                      manifest))
  ref$source_manifest_sha256 <- p2_manifest_sha(manifest)
  id <- strrep("a", 64L)
  cut <- list(kind = "pairwise_batch_result_cut", schema_version = 1L, run_id = ref$run_id,
              store = ref$store, source_manifest_sha256 = ref$source_manifest_sha256, bundle_id = id,
              audit_manifest_sha256 = strrep("c", 64L), reader = identity, crosswalk_store = NULL)
  local_mocked_bindings(
    check_installed_backend = function(executable, pin, execution_deadline = NULL) {
      list(executable = executable, version = reader$version)
    },
    probe_backend_identity = function(...) list(status = "ok", data = identity),
    pairwise_verify_native_batch_reference = function(reference, executable = NULL, deadline = NULL) reference,
    pairwise_batch_query = function(backend, command, args, ...) {
      expect_identical(command, c("batch", "result-cut"))
      expect_true(paste0("--reader-sha256=", identity$package_payload_sha256) %in% args)
      stop(errorCondition("Reached the offline reader.", class = "test_result_cut_reader"))
    },
    .package = "pairwiseLLM"
  )
  mismatch <- "pairwisellm_batch_backend_build_mismatch"
  expect_error(verify_pairwise_batch_result_cut(ref, id), class = "test_result_cut_reader")
  expect_error(retry_pairwise_batch(ref, cut, inspect = TRUE), class = mismatch)
  expect_error(retry_pairwise_batch(ref, cut, pair_uids = "001"), class = mismatch)
  other <- ref
  other$backend <- pin$anthropic_comparative_portable_retry
  expect_error(verify_pairwise_batch_result_cut(other, id), class = mismatch)
  identity$package_payload_sha256 <- strrep("0", 64L)
  expect_error(verify_pairwise_batch_result_cut(ref, id), class = mismatch)
  identity$package_payload_sha256 <- ref$backend$package_payload_sha256
  expect_error(verify_pairwise_batch_result_cut(ref, id), class = "test_result_cut_reader")
})

test_that("attempt acceptance preserves the explicit winner, confidence and orientation", {
  input <- p2_synthetic_mapping()
  map <- pairwiseLLM:::pairwise_batch_map
  result <- do.call(map, input)
  science <- result$scientific
  expect_identical(science$pair_uid, input$pairs$pair_uid)
  expect_identical(science$status, c(rep("accepted", 3L), "missing"))
  expect_identical(science$winner_id, c("001", "001", "002", NA_character_))
  expect_identical(science$winner_pos, c(1L, 2L, 2L, NA_integer_))
  expect_identical(science$p_left, c(.49, .49, NA_real_, NA_real_))
  expect_identical(science$p_right, c(.51, .51, NA_real_, NA_real_))
  expect_identical(science$p_first, c(.49, .51, NA_real_, NA_real_))
  expect_identical(science$p_second, c(.51, .49, NA_real_, NA_real_))
  expect_identical(science$confidence, c(.83, .83, NA_real_, NA_real_))
  expect_identical(result$model$attempt_id, c("attempt-1", "attempt-2", "attempt-5"))
  expect_identical(result$result_audit$disposition,
                   c("selected", "selected", "refused", "selected", "unknown_attempt"))
  expect_identical(build_bt_data(result$model), p2_frozen_binary())
  input$raw <- rev(input$raw)
  shuffled <- do.call(map, input)
  expect_identical(shuffled$scientific, science)
  expect_identical(shuffled$model, result$model)
})

test_that("unverified rows never add evidence and successful attempt conflicts stay unresolved", {
  input <- p2_synthetic_mapping()
  map <- pairwiseLLM:::pairwise_batch_map
  for (change in list(list(run_id = "other"), list(manifest_sha256 = strrep("b", 64L)),
                      list(task_id = "task-1"), list(trait_id = "wrong"),
                      list(request_uid = "unknown"), list(pair_uid = "003"),
                      list(source_pair_uid = "002"), list(left_item_id = "002"),
                      list(presented_order = list("001", "002")))) {
    broken <- input
    broken$raw[[2L]][names(change)] <- change
    result <- do.call(map, broken)
    expect_identical(result$result_audit$disposition[2L], "identity_mismatch")
    expect_identical(result$model$pair_uid, c("001", "003"))
    expect_identical(result$scientific$status[2L], "unresolved")
  }
  for (change in list(list(confidence = TRUE), list(p_right = .99), list(winner_id = NULL),
                      list(winner_id = "essay_02"), list(tie = TRUE))) {
    broken <- input
    broken$raw[[2L]][names(change)] <- change
    result <- do.call(map, broken)
    expect_identical(result$result_audit$disposition[2L], "malformed")
    expect_identical(result$model$pair_uid, c("001", "003"))
  }

  duplicate <- input
  duplicate$raw[[6L]] <- duplicate$raw[[1L]]
  result <- do.call(map, duplicate)
  expect_identical(result$scientific$status[3L], "duplicate_attempt")
  expect_identical(result$result_audit$disposition[c(1, 6)], rep("duplicate_attempt", 2L))
  expect_identical(result$model$pair_uid, c("001", "002"))

  conflict <- input
  conflict$raw[[3L]]$status <- "complete"
  conflict$raw[[3L]]$winner_id <- "001"
  result <- do.call(map, conflict)
  expect_identical(result$scientific$status[3L], "conflict")
  expect_identical(result$result_audit$disposition[c(1, 3)], rep("unresolved_success", 2L))
  expect_identical(result$model$pair_uid, c("001", "002"))

  tie <- input
  tie$raw[[1L]]$winner_id <- NULL
  tie$raw[[1L]]$tie <- tie$raw[[1L]]$allow_ties <- TRUE
  result <- do.call(map, tie)
  expect_identical(result$scientific$status[3L], "tie")
  expect_identical(result$model$pair_uid, c("001", "002"))
})

test_that("every committed result is reconciled before selecting a retry", {
  input <- p2_synthetic_mapping()
  map <- pairwiseLLM:::pairwise_batch_map
  for (prior in list(NULL, "malformed JSONL row", list(attempt_id = "attempt-3"),
                     utils::modifyList(input$raw[[3L]], list(request_uid = "mismatch")),
                     utils::modifyList(input$raw[[3L]], list(confidence = TRUE)))) {
    broken <- input
    broken$raw[3L] <- if (is.null(prior)) NULL else list(prior)
    result <- do.call(map, broken)
    expect_identical(result$scientific$status, c("accepted", "accepted", "unresolved", "missing"))
    expect_identical(result$result_audit$disposition[1L], "unresolved_success")
    expect_identical(result$model$pair_uid, c("001", "002"))
  }

  pending <- input
  pending$members[[3L]]$result_ids <- list()
  stray <- do.call(map, pending)
  expect_identical(stray$scientific$status[3L], "unresolved")
  pending$raw <- pending$raw[-3L]
  result <- do.call(map, pending)
  expect_identical(result$scientific$status, c(rep("accepted", 3L), "missing"))
  expect_identical(result$model$attempt_id[3L], "attempt-5")

  shared <- input
  shared$members[[3L]]$result_ids <- shared$members[[5L]]$result_ids
  result <- do.call(map, shared)
  expect_identical(result$scientific$status[3L], "unresolved")
  expect_identical(result$model$pair_uid, c("001", "002"))
})

test_that("a member conflict in the cut excludes the entire occurrence", {
  input <- p2_synthetic_mapping()
  keys <- vapply(input$links, `[[`, "", "member_key")
  control <- function(id, code, sequence) {
    list(schema_version = 1L, fact_seq = sequence, kind = "conflict", entity_id = id,
         receipt_sha256 = strrep("f", 64L), record = list(schema_version = 1L, code = code))
  }
  identify <- pairwiseLLM:::pairwise_batch_conflict_members
  terminal <- control(strrep("b", 64L), "conflicting_terminal", 1L)
  for (key in keys[c(3L, 5L)]) {
    member <- control(key, "conflicting_member", 2L)
    input$conflicted <- identify(list(member, terminal), keys, 2L)
    expect_identical(input$conflicted, keys == key)
    result <- do.call(pairwiseLLM:::pairwise_batch_map, input)
    expect_identical(result$scientific$status, c("accepted", "accepted", "conflict", "missing"))
    expect_identical(result$result_audit$disposition, c("unresolved_success", "selected", "refused",
                                                         "selected", "unknown_attempt"))
    expect_identical(result$model$pair_uid, c("001", "002"))
  }
  expect_error(identify(list(member), keys, 1L), class = "pairwisellm_unverified_batch_import")
  expect_error(identify(list(member, member), keys, 2L), class = "pairwisellm_unverified_batch_import")
  member$record <- list(schema_version = 1L)
  expect_error(identify(list(member), keys, 2L), class = "pairwisellm_unverified_batch_import")
})

test_that("crosswalk and audit membership verification checks the sealed schedule and attempt ancestry", {
  input <- p2_synthetic_mapping()
  verify <- function(links) {
    pairwiseLLM:::pairwise_batch_links(list(crosswalk_version = 1L, presentation_version = 2L,
      source_manifest_sha256 = input$seal, rows = links), input$schedule, 1L, input$seal)
  }
  expect_identical(verify(rev(input$links)), rev(input$links))
  for (change in list(list(pair_uid = "999"), list(trait_id = "01"),
                      list(original_order = list("002", "001")), list(attempt_number = 2L),
                      list(attempt_id = "attempt-1"), list(request_uid = "request-1"))) {
    links <- input$links
    links[[2L]][names(change)] <- change
    expect_error(verify(links), class = "pairwisellm_unverified_batch_import")
  }
  links <- input$links
  links[[5L]]$request_uid <- "different-retry-request"
  expect_error(verify(links), class = "pairwisellm_unverified_batch_import")

  members <- lapply(input$links[1:4], function(x) list(
    preparation = c(list(run_id = input$run_id), x), result_ids = list()
  ))
  job <- list(preparation = list(run_id = input$run_id, shard_id = "shard-1"))
  cut <- pairwiseLLM:::pairwise_batch_cut_links
  expect_identical(cut(input$links, rev(members), list(job), input$run_id, 0L), rev(input$links[1:4]))
  expect_error(cut(input$links, members[-1L], list(job), input$run_id, 0L),
               class = "pairwisellm_unverified_batch_import")
  members[[1L]]$result_ids <- list(1L)
  expect_error(cut(input$links, members, list(job), input$run_id, 0L),
               class = "pairwisellm_unverified_batch_import")
  members[[1L]]$preparation$member_key <- strrep("f", 64L)
  expect_error(cut(input$links, members, list(job), input$run_id, 1L),
               class = "pairwisellm_unverified_batch_import")
})

test_that("the controls companion must match its committed bytes, type, location and row count", {
  dir <- withr::local_tempdir()
  bytes <- charToRaw('{"pair_uid":"001"}\n')
  sha <- paste0(openssl::sha256(bytes))
  relative <- paste0("objects/", substr(sha, 1L, 2L), "/", sha)
  path <- file.path(dir, relative)
  dir.create(dirname(path), recursive = TRUE)
  writeBin(bytes, path)
  entry <- list(schema_version = 1L, name = "controls.jsonl", rows = 1L,
    artifact = list(schema_version = 1L, sha256 = sha, relative_path = relative,
                    media_type = "application/x-ndjson", byte_length = length(bytes)))
  read <- function(file = entry) pairwiseLLM:::pairwise_batch_jsonl(
    list(run_directory = dir, manifest = list(files = list(file))), "controls.jsonl")
  expect_identical(read(), list(list(pair_uid = "001")))
  expect_error(read(NULL), class = "pairwisellm_unverified_batch_import")
  for (field in names(entry$artifact)) {
    bad <- entry
    bad$artifact[[field]] <- "altered"
    expect_error(read(bad), class = "pairwisellm_unverified_batch_import")
  }
  bad <- entry
  bad$rows <- 2L
  expect_error(read(bad), class = "pairwisellm_unverified_batch_import")
  bytes[15L] <- as.raw(0x39)
  writeBin(bytes, path)
  expect_error(read(), class = "pairwisellm_unverified_batch_import")

  # Check the legacy boundary at descriptor validation without a large file.
  local_mocked_bindings(
    pairwise_batch_read_audit_file = function(...) stop("Opened a file at the import ceiling"),
    .package = "pairwiseLLM"
  )
  bad <- entry
  bad$artifact$byte_length <- .Machine$integer.max
  expect_error(read(bad), class = "pairwisellm_unverified_batch_import")
})
