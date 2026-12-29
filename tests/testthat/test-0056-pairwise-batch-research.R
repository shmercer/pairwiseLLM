test_that("Batch import rejects inconsistent crosswalk evidence before scientific admission", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder)
  change <- identity
  local_mocked_bindings(pairwisellm_backend = fixture$backend,
    pairwise_batch_query = function(backend, command, args, run_id, ...) {
      report <- fixture$query(backend, command, args, run_id)
      if (identical(command, c("batch", "crosswalk"))) change(report) else report
    },
    pairwise_batch_map = function(...) stop("Scientific mapping ran with unverified evidence"),
    .package = "pairwiseLLM")
  destination <- file.path(folder, "research cut")
  wrong_sha <- strrep("c", 64L)
  for (alter in list(
    function(x) { x$data$row_schema <- "unknown"; x },
    function(x) { x$data$source_manifest_sha256 <- wrong_sha; x },
    function(x) { x$data$row_count <- 4L; x },
    function(x) { x$data$audit$bundle_id <- wrong_sha; x },
    function(x) { x$data$audit$cut$result_high_water_mark <- 1L; x },
    function(x) { x$data$audit$manifest_sha256 <- wrong_sha; x },
    function(x) { x$data$file$relative_path <- "../elsewhere"; x },
    function(x) { x$artifacts$crosswalk <- fixture$first_object; x }
  )) {
    change <- alter
    expect_error(fixture$import(destination), class = "pairwisellm_unverified_batch_import")
    expect_false(dir.exists(destination))
  }
  change <- identity
  bytes <- readBin(fixture$crosswalk, "raw", n = file.size(fixture$crosswalk))
  bytes[length(bytes) - 3L] <- charToRaw("x")
  writeBin(bytes, fixture$crosswalk)
  expect_error(fixture$import(destination), class = "pairwisellm_unverified_batch_import")
  expect_false(dir.exists(destination))
})

test_that("crosswalk identity is checked across decoded pages", {
  skip_if_not_installed("fs")
  fixture <- p2_synthetic_mapping()
  n <- 257L
  fields <- pairwiseLLM:::pairwise_batch_crosswalk_fields
  ids <- sprintf("%03d", seq_len(n))
  identity <- c("pair_uid", "pair_id", "trait_id", "original_order", "presented_order")
  links <- lapply(seq_len(n), function(i) {
    row <- fixture$links[[1L]][fields]
    row[c("pair_uid", "task_id", "request_uid", "attempt_id", "member_key")] <-
      list(ids[i], paste0("task-", ids[i]), paste0("request-", ids[i]), paste0("attempt-", ids[i]),
           sprintf("%064d", i))
    row
  })
  schedule <- lapply(links, `[`, identity)
  links[[n]]$member_key <- links[[1L]]$member_key
  path <- file.path(pairwiseLLM:::pairwise_base_dir(withr::local_tempdir()), "rows")
  # The crosswalk wire format requires LF delimiters on every platform.
  lines <- vapply(links, pairwiseLLM:::pairwise_jsonl_line, "")
  writeBin(charToRaw(paste0(lines, collapse = "")), path)
  artifact <- list(sha256 = p2_manifest_sha(path), byte_length = file.size(path))
  fail <- function() stop("Could not read the crosswalk file")
  rows <- pairwiseLLM:::pairwise_read_batch_crosswalk(path, artifact, n, fail)
  expect_identical(rows, links)
  expect_error(pairwiseLLM:::pairwise_read_batch_crosswalk(path, artifact, n - 1L, fail),
               "Could not read the crosswalk file")
  data <- list(crosswalk_version = 1L, presentation_version = 2L,
               source_manifest_sha256 = fixture$seal, rows = rows)
  expect_error(pairwiseLLM:::pairwise_batch_links(data, schedule, 1L, fixture$seal),
               class = "pairwisellm_unverified_batch_import")
})

test_that("research replay retains the accepted import and exact v1.6.0 binary rows", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder)
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
                        .package = "pairwiseLLM")
  original <- file.path(folder, "evidence caf\u00e9")
  imported <- fixture$import(original)
  reference <- imported$research_export
  manifest <- pairwiseLLM:::pairwise_os_path(file.path(original, "manifest.json"))
  expect_identical(jsonlite::read_json(manifest)$schema_version, 1L)
  expect_identical(reference$manifest_sha256, p2_manifest_sha(file.path(original, "manifest.json")))
  expect_identical(p2_manifest_sha(fixture$first_object), p2_manifest_sha(file.path(original, "results.jsonl")))
  unlink(fixture$store, recursive = TRUE)
  moved <- file.path(folder, "relocated")
  expect_true(file.rename(pairwiseLLM:::pairwise_os_path(original), moved))
  unexpected <- function(...) stop("Replay attempted to regenerate evidence")
  local_mocked_bindings(pairwisellm_backend = unexpected, pairwise_batch_map = unexpected,
                        build_bt_data = unexpected, .package = "pairwiseLLM")
  replayed <- replay_pairwise_batch_results(moved, reference$manifest_sha256)
  imported$research_export <- NULL
  imported$provenance[c("store", "manifest_path")] <- NULL
  expect_identical(replayed[names(imported)], imported)
  expect_identical(replayed$bt_data, p2_frozen_binary())
  expect_identical(replayed$scientific$status, c("accepted", "accepted", "accepted", "missing"))
  expect_identical(replayed$scientific$winner_id, c("001", "001", "002", NA_character_))
  expect_identical(replayed$scientific$p_first, c(.49, .51, NA_real_, NA_real_))
  expect_identical(replayed$scientific$p_second, c(.51, .49, NA_real_, NA_real_))
  expect_identical(replayed$scientific$confidence, c(.83, .83, NA_real_, NA_real_))
  expect_identical(replayed$model$attempt_id, c("attempt-1", "attempt-2", "attempt-5"))
  expect_identical(replayed$audit$results$disposition,
                   c("selected", "selected", "refused", "selected", "unknown_attempt"))
})

test_that("Batch usage counts equal counters once per distinct member attempt", {
  fixture <- p2_research_fixture(withr::local_tempdir(), edit = function(audit) {
    artifact <- list(sha256 = strrep("c", 64L), byte_length = 12L, relative_path = "retained.json")
    for (i in 1:3) {
      member <- audit$members[[i]]$preparation
      identity <- c(member[c("run_id", "request_uid", "attempt_id")],
                    list(submission_id = "job-1", observation_id = paste0("observation-", i)))
      usage <- c(identity, list(usage_source = "synthetic.reported_usage", semantics_version = 1L))
      if (i <= 2L) {
        usage <- c(usage, list(input_tokens = 12L, output_tokens = 3L, cache_read_tokens = 0L,
          reported_cost = list(amount = "0.00", currency = "USD"),
          estimated_cost = list(amount = "0.0123", currency = "USD")))
        if (i == 1L) {
          usage$usage_source <- "anthropic.messages.usage"
          usage$cache_write_tokens <- 11L
          usage$breakdown <- list(
            list(field = "cache_creation.ephemeral_5m_input_tokens", value = 0L),
            list(field = "cache_creation.ephemeral_1h_input_tokens", value = 11L))
        }
      } else {
        usage$reported_cost <- list(amount = "0.00", currency = "EUR")
      }
      audit$members[[i]]$evidence <- list(identity = identity, member_key = member$member_key,
        usage = usage, disposition = "redacted", retained = artifact)
    }
    audit$members[[2L]]$evidence$disposition <- "exact"
    audit$members[[2L]]$evidence$original <- artifact[c("sha256", "byte_length")]
    audit
  })
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
                        .package = "pairwiseLLM")
  original <- file.path(withr::local_tempdir(), "export")
  cut <- fixture$import(original)
  trimmed <- fixture$import(NULL, include_audit = FALSE)
  replay <- replay_pairwise_batch_results(original, cut$research_export$manifest_sha256)
  unexpected <- function(...) stop("Usage must use the existing import")
  local_mocked_bindings(run_backend_process = unexpected, pairwise_batch_read_bytes = unexpected,
                        .package = "pairwiseLLM")
  usage <- pairwise_request_usage(cut)
  expect_identical(usage$attempt_id, paste0("attempt-", 1:5))
  expect_identical(usage$input_tokens, c(12, 12, NA, NA, NA))
  expect_identical(usage$output_tokens, c(3, 3, NA, NA, NA))
  expect_identical(usage$cache_read_tokens, c(0, 0, NA, NA, NA))
  expect_identical(usage$cache_write_5m_tokens, c(0, NA, NA, NA, NA))
  expect_identical(usage$cache_write_1h_tokens, c(11, NA, NA, NA, NA))
  expect_true(all(is.na(usage$total_tokens)))
  expect_identical(usage$reported_cost, c(rep("0.00", 3L), rep(NA_character_, 2L)))
  expect_identical(usage$estimated_cost, c(rep("0.0123", 2L), rep(NA_character_, 3L)))
  expect_identical(usage$reported_cost_currency[1L], "USD")
  expect_identical(usage$submission_id[1:2], rep("job-1", 2L))
  expect_identical(usage$observation_id[1:2], paste0("observation-", 1:2))
  expect_identical(usage$screened_response_available, c(TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_identical(usage$full_response_available, c(FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_false(any(usage$visible_output_available))
  expect_identical(usage$request_uid[match(cut$model$attempt_id, usage$attempt_id)], cut$model$request_uid)
  expect_identical(usage$store, rep(cut$provenance$store, 5L))
  expect_identical(usage$bundle_id, rep(cut$provenance$manifest$bundle_id, 5L))
  totals <- pairwise_request_usage_summary(usage)
  expect_identical(totals$n_attempts, 5L)
  expect_identical(totals$tokens$known_total, c(24, 6, NA, NA, 0, 11))
  expect_equal(totals$tokens$n_attempts_reporting, c(2, 2, 0, 0, 2, 1))
  expect_equal(totals$tokens$n_attempts_missing, c(3, 3, 5, 5, 3, 4))
  expect_identical(totals$reported_charges,
                   tibble::tibble(amount = c("0.00", "0.00"), currency = c("USD", "EUR"),
                                  n_attempts = c(2L, 1L)))
  expect_identical(totals$estimated_charges,
                   tibble::tibble(amount = "0.0123", currency = "USD", n_attempts = 2L))
  expect_equal(totals$charge_coverage$n_attempts_reporting, c(3, 2))
  expect_equal(totals$charge_coverage$n_attempts_missing, c(2, 3))
  overlap <- pairwise_request_usage(replay)[2:3, ]
  overlap$bundle_id <- "another-cut"
  overlap$observation_id <- c("later-observation-2", "later-observation-3")
  expect_error(pairwise_request_usage_summary(rbind(usage, overlap)),
               "duplicate physical attempt.*unjoined.*one saved cut",
               class = "pairwisellm_invalid_spec")
  usage$store[] <- NA_character_
  expect_identical(pairwise_request_usage(replay), usage)
  expect_error(pairwise_request_usage(trimmed), "include_audit = TRUE", class = "pairwisellm_invalid_spec")
})

test_that("replay requires the original seal and rejects every changed or missing companion", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder, empty = TRUE)
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
                        .package = "pairwiseLLM")
  destination <- file.path(folder, "empty cut")
  reference <- fixture$import(destination)$research_export
  replay <- function(seal = reference$manifest_sha256) replay_pairwise_batch_results(destination, seal)
  original <- replay()
  expect_identical(original$scientific$status, rep("missing", 4L))
  expect_identical(original$bt_data, p2_frozen_binary()[integer(), ])
  expect_equal(nrow(original$audit$results), 0L)
  expect_identical(original$provenance$manifest$cut$result_high_water_mark, 0L)
  expect_error(replay(strrep("0", 64L)), "manifest seal", class = "pairwisellm_unverified_batch_research")
  expect_error(fixture$import(destination), "destination", class = "pairwisellm_unverified_batch_research")

  for (name in c("manifest.json", "scientific.rds", "results.jsonl", "members.jsonl",
                 "jobs.jsonl", "controls.jsonl")) {
    file <- file.path(destination, name)
    bytes <- readBin(file, "raw", n = file.size(file))
    unlink(file)
    expect_error(replay(), class = "pairwisellm_unverified_batch_research")
    altered <- if (length(bytes)) bytes else as.raw(0L)
    altered[1L] <- as.raw(bitwXor(as.integer(altered[1L]), 1L))
    writeBin(altered, file)
    expect_error(replay(), class = "pairwisellm_unverified_batch_research")
    writeBin(bytes, file)
  }

  # A matching internal snapshot hash still cannot replace the recorded seal.
  snapshot <- file.path(destination, "scientific.rds")
  saved <- readRDS(snapshot)
  saved$scientific$status[1L] <- "errored"
  saveRDS(saved, snapshot, compress = FALSE)
  manifest_path <- file.path(destination, "manifest.json")
  manifest <- jsonlite::read_json(manifest_path)
  manifest$snapshot$sha256 <- p2_manifest_sha(snapshot)
  manifest$snapshot$byte_length <- file.size(snapshot)
  unlink(manifest_path)
  pairwiseLLM:::write_pairwise_wire(manifest, manifest_path)
  expect_error(replay(), "manifest seal", class = "pairwisellm_unverified_batch_research")
  manifest$schema_version <- 4L
  unlink(manifest_path)
  pairwiseLLM:::write_pairwise_wire(manifest, manifest_path)
  expect_error(replay(p2_manifest_sha(manifest_path)), "manifest format",
               class = "pairwisellm_unverified_batch_research")

  writeBin(charToRaw("tampered"), fixture$first_object)
  failed <- file.path(folder, "failed cut")
  expect_error(fixture$import(failed), "audit artifact", class = "pairwisellm_unverified_batch_import")
  expect_false(dir.exists(failed))
})

test_that("replay rejects symlinked members even when the targets match the original seal", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder)
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
                        .package = "pairwiseLLM")
  destination <- file.path(folder, "export")
  seal <- fixture$import(destination)$research_export$manifest_sha256
  for (name in c("manifest.json", "results.jsonl", "members.jsonl", "jobs.jsonl",
                 "controls.jsonl", "scientific.rds")) {
    path <- file.path(destination, name)
    target <- file.path(folder, name)
    expect_true(file.rename(path, target))
    target_hash <- digest::digest(target, algo = "sha256", file = TRUE)
    linked <- suppressWarnings(file.symlink(target, path))
    if (.Platform$OS.type == "windows" && !isTRUE(linked)) skip("File symlinks are unavailable.")
    expect_true(linked)
    expect_error(replay_pairwise_batch_results(destination, seal),
                 class = "pairwisellm_unverified_batch_research")
    fs::file_delete(path)
    expect_false(file.exists(path))
    expect_identical(digest::digest(target, algo = "sha256", file = TRUE), target_hash)
    expect_true(file.rename(target, path))
  }
})

test_that("replay rejects a FIFO companion before trying to read it", {
  skip_on_os("windows")
  mkfifo <- Sys.which("mkfifo")
  skip_if(!nzchar(mkfifo), "mkfifo is unavailable.")
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder)
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
                        .package = "pairwiseLLM")
  destination <- file.path(folder, "export")
  seal <- fixture$import(destination)$research_export$manifest_sha256
  path <- file.path(destination, "results.jsonl")
  unlink(path)
  expect_identical(system2(mkfifo, shQuote(path)), 0L)

  # Record attempts to open the FIFO without letting a regression block the suite.
  open_file <- base::file
  opened <- FALSE
  local_mocked_bindings(file = function(description = "", ...) {
    if (identical(description, path)) {
      opened <<- TRUE
      stop("Attempted to open the FIFO")
    }
    open_file(description, ...)
  }, .package = "base")
  expect_error(replay_pairwise_batch_results(destination, seal), "results[.]jsonl",
               class = "pairwisellm_unverified_batch_research")
  expect_false(opened)
})

test_that("V2 replay preserves the frozen views, with or without full audit records", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder, edit = function(audit) {
    audit$controls <- p2_research_controls(3L, strrep("x", 3000L))
    audit$results[[1L]]$explanation <- strrep("y", 600L)
    audit
  })
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
    pairwise_batch_research_limit = 8192L, pairwise_batch_io_block = 256L, .package = "pairwiseLLM")
  destination <- file.path(folder, "export")
  imported <- fixture$import(destination)
  reference <- imported$research_export
  manifest <- jsonlite::read_json(file.path(destination, "manifest.json"))
  expect_identical(manifest$schema_version, 2L)
  expect_identical(manifest$snapshot$rows,
                   list(crosswalk = 5L, result_audit = 5L, scientific = 4L, model = 3L, bt_data = 3L))
  compact_path <- file.path(folder, "compact import")
  compact <- fixture$import(compact_path, include_audit = FALSE)
  expected <- imported
  expected$audit <- NULL
  expected$research_export$path <- pairwiseLLM:::pairwise_path(compact_path, "research_dir")
  expect_identical(compact, expected)
  expect_identical(p2_manifest_sha(file.path(compact_path, "controls.jsonl")),
                   p2_manifest_sha(file.path(destination, "controls.jsonl")))
  unlink(fixture$store, recursive = TRUE)
  moved <- file.path(folder, "moved")
  expect_true(file.rename(destination, moved))
  local_mocked_bindings(pairwisellm_backend = function(...) stop("Replay required the backend"),
                        .package = "pairwiseLLM")

  replayed <- replay_pairwise_batch_results(moved, reference$manifest_sha256)
  imported$research_export <- NULL
  imported$provenance[c("store", "manifest_path")] <- NULL
  expect_identical(replayed[names(imported)], imported)
  expect_identical(replayed$bt_data, p2_frozen_binary())
  expect_identical(replayed$scientific$repetition_index, c(0L, 0L, 1L, 2L))
  expect_identical(replayed$scientific$winner_id, c("001", "001", "002", NA_character_))
  expect_identical(replayed$crosswalk[[5L]]$attempt_number, 2L)
  expect_identical(replayed$audit$results$disposition,
                   c("selected", "selected", "refused", "selected", "unknown_attempt"))
  replayed$audit <- NULL
  expect_identical(replay_pairwise_batch_results(moved, reference$manifest_sha256, include_audit = FALSE),
                   replayed)
})

test_that("ordinary import retains valid records above the V2 research line limit", {
  folder <- withr::local_tempdir()
  note <- strrep("Synthetic explanation. ", 512L)
  fixture <- p2_research_fixture(folder, edit = function(audit) {
    audit$results[[1L]]$explanation <- note
    audit
  })
  # Exercise the same boundaries with a small, valid result companion.
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
    pairwise_batch_research_limit = 8192L, pairwise_batch_io_block = 256L, .package = "pairwiseLLM")
  path <- file.path(folder, "export")
  exported <- fixture$import(path)
  seal <- exported$research_export$manifest_sha256
  expect_identical(jsonlite::read_json(file.path(path, "manifest.json"))$schema_version, 2L)
  expect_identical(replay_pairwise_batch_results(path, seal)$bt_data, p2_frozen_binary())
  exported$research_export <- NULL

  local_mocked_bindings(pairwise_batch_large_line_limit = 1024L, .package = "pairwiseLLM")
  imported <- fixture$import(NULL)
  expect_identical(imported, exported)
  expect_identical(imported$audit$results$record[[1L]]$explanation, note)
  expect_identical(build_bt_data(imported$model), p2_frozen_binary())
  rejected <- file.path(folder, "rejected")
  expect_error(fixture$import(rejected), "audit artifact", class = "pairwisellm_unverified_batch_import")
  expect_false(dir.exists(rejected))
  expect_error(replay_pairwise_batch_results(path, seal), "results[.]jsonl",
               class = "pairwisellm_unverified_batch_research")
})

test_that("V2 replay rejects late corruption and inconsistent sealed evidence", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder, edit = function(audit) {
    audit$results[[1L]]$explanation <- strrep("x", 8192L)
    audit
  })
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
    pairwise_batch_research_limit = 8192L, pairwise_batch_io_block = 256L, .package = "pairwiseLLM")
  path <- file.path(folder, "export")
  seal <- fixture$import(path)$research_export$manifest_sha256
  manifest_path <- file.path(path, "manifest.json")
  manifest <- jsonlite::read_json(manifest_path)
  results <- file.path(path, "results.jsonl")
  original <- readBin(results, "raw", n = file.size(results))
  changed <- original
  changed[length(changed) - 1L] <- charToRaw("x")
  writeBin(changed, results)
  replay <- function(digest = seal) replay_pairwise_batch_results(path, digest, include_audit = FALSE)
  expect_error(replay(), "results[.]jsonl", class = "pairwisellm_unverified_batch_research")

  # Recommit the changed bytes to isolate framing and semantic checks.
  reseal <- function(updated) {
    unlink(manifest_path)
    pairwiseLLM:::write_pairwise_wire(updated, manifest_path)
    p2_manifest_sha(manifest_path)
  }
  update_results <- function() {
    updated <- manifest
    updated$provenance$manifest$files[[1L]]$artifact$sha256 <- p2_manifest_sha(results)
    updated$provenance$manifest$files[[1L]]$artifact$relative_path <-
      paste0("objects/", substr(p2_manifest_sha(results), 1L, 2L), "/", p2_manifest_sha(results))
    updated$provenance$manifest$files[[1L]]$artifact$byte_length <- file.size(results)
    updated
  }
  writeBin(utils::head(original, -1L), results)
  expect_error(replay(reseal(update_results())), "results[.]jsonl",
               class = "pairwisellm_unverified_batch_research")
  writeBin(original, results)
  wrong_count <- manifest
  wrong_count$provenance$manifest$files[[1L]]$rows <- 6L
  expect_error(replay(reseal(wrong_count)), "results[.]jsonl",
               class = "pairwisellm_unverified_batch_research")
  local_mocked_bindings(pairwise_batch_large_line_limit = 256L, .package = "pairwiseLLM")
  expect_error(replay(reseal(manifest)), "results[.]jsonl",
               class = "pairwisellm_unverified_batch_research")
  local_mocked_bindings(pairwise_batch_large_line_limit = 8L * 1024L * 1024L, .package = "pairwiseLLM")
  writeLines(rev(readLines(results)), results, useBytes = TRUE)
  expect_error(replay(reseal(update_results())), "scientific evidence",
               class = "pairwisellm_unverified_batch_research")
  writeBin(original, results)
  # Read a legacy V2 snapshot above the current switch to paged snapshots.
  local_mocked_bindings(pairwise_batch_research_limit = 256L, .package = "pairwiseLLM")
  expect_identical(replay(reseal(manifest))$bt_data, p2_frozen_binary())

  snapshot_path <- file.path(path, "scientific.rds")
  snapshot <- readRDS(snapshot_path)
  snapshot$crosswalk[[5L]]$member_key <- snapshot$crosswalk[[1L]]$member_key
  saveRDS(snapshot, snapshot_path, compress = FALSE)
  manifest$snapshot$byte_length <- file.size(snapshot_path)
  manifest$snapshot$sha256 <- p2_manifest_sha(snapshot_path)
  wrong_count <- manifest
  wrong_count$snapshot$rows$model <- 4L
  expect_error(replay(reseal(wrong_count)), "snapshot",
               class = "pairwisellm_unverified_batch_research")
  local_mocked_bindings(pairwise_batch_map = function(...) stop("Mapped conflicting identities"),
                        .package = "pairwiseLLM")
  expect_error(replay(reseal(manifest)), "scientific evidence",
               class = "pairwisellm_unverified_batch_research")
})

test_that("paged snapshots preserve the frozen research views, including empty sections", {
  folder <- withr::local_tempdir()
  for (empty in c(FALSE, TRUE)) {
    source <- file.path(folder, as.character(empty))
    dir.create(source)
    fixture <- p2_research_fixture(source, empty = empty)
    local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
      pairwise_batch_research_limit = 256L, pairwise_batch_io_block = 128L,
      pairwise_batch_snapshot_page_bytes = 2048L, .package = "pairwiseLLM")
    path <- file.path(source, "export")
    imported <- fixture$import(path)
    seal <- imported$research_export$manifest_sha256
    manifest <- jsonlite::read_json(file.path(path, "manifest.json"))
    expect_identical(manifest$schema_version, 3L)
    expect_equal(manifest$snapshot$byte_length, file.size(file.path(path, "scientific.rds")))
    expect_identical(manifest$snapshot$sha256, p2_manifest_sha(file.path(path, "scientific.rds")))
    expect_identical(fixture$import(NULL), imported[setdiff(names(imported), "research_export")])

    imported$research_export <- NULL
    imported$provenance[c("store", "manifest_path")] <- NULL
    unlink(fixture$store, recursive = TRUE)
    moved <- file.path(source, "moved")
    expect_true(file.rename(path, moved))
    replayed <- replay_pairwise_batch_results(moved, seal)
    expect_identical(replayed[names(imported)], imported)
    expect_identical(replayed$bt_data, if (empty) p2_frozen_binary()[integer(), ] else p2_frozen_binary())
    replayed$audit <- NULL
    expect_identical(replay_pairwise_batch_results(moved, seal, include_audit = FALSE), replayed)
  }
})

test_that("paged snapshots preserve a labeled AsIs column and its names across pages", {
  folder <- withr::local_tempdir()
  input <- p2_synthetic_mapping()
  input$pairs$pair_id <- I(stats::setNames(input$pairs$pair_id, c("last", "", NA_character_, "first")))
  attr(input$pairs$pair_id, "label") <- "Comparison identifier"
  attr(input$pairs$repetition_index, "label") <- "Repeat index"
  fixture <- p2_research_fixture(folder, input = input)
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
    pairwise_batch_research_limit = 256L, pairwise_batch_snapshot_page_rows = 2L,
    .package = "pairwiseLLM")
  path <- file.path(folder, "export")
  imported <- fixture$import(path)
  expect_identical(imported$scientific$pair_id, input$pairs$pair_id)
  seal <- imported$research_export$manifest_sha256
  expect_identical(jsonlite::read_json(file.path(path, "manifest.json"))$schema_version, 3L)
  unlink(fixture$store, recursive = TRUE)
  replayed <- replay_pairwise_batch_results(path, seal, include_audit = FALSE)
  expect_identical(replayed$scientific$pair_id, input$pairs$pair_id)
  expect_identical(replayed$scientific, imported$scientific)
  expect_identical(replayed$model, imported$model)
  expect_identical(replayed$bt_data, p2_frozen_binary())
})

test_that("paged replay keeps duplicates and retry conflicts out of model input", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder, edit = function(audit) {
    # Duplicate the original result after an unrelated attempt in a later page.
    audit$results[[6L]] <- audit$results[[4L]]
    # Record a conflict on the failed predecessor of the selected retry.
    audit$controls <- list(list(schema_version = 1L, fact_seq = 1L, kind = "conflict",
      entity_id = audit$members[[3L]]$preparation$member_key,
      receipt_sha256 = strrep("f", 64L), record = list(schema_version = 1L, code = "conflicting_member")))
    audit
  })
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
    pairwise_batch_research_limit = 256L, pairwise_batch_snapshot_page_rows = 2L,
    .package = "pairwiseLLM")
  path <- file.path(folder, "export")
  imported <- fixture$import(path)
  replayed <- replay_pairwise_batch_results(path, imported$research_export$manifest_sha256)
  expect_identical(replayed$audit, imported$audit)
  expect_identical(replayed$audit$results$disposition,
    c("unresolved_success", "selected", "refused", "duplicate_attempt", "unknown_attempt", "duplicate_attempt"))
  expect_identical(replayed$scientific$status, c("duplicate_attempt", "accepted", "conflict", "missing"))
  expect_identical(replayed$model$attempt_id, "attempt-2")
  expect_identical(replayed$bt_data, p2_frozen_binary()[2L, ])
})

test_that("paged replay checks the complete snapshot and named cut before returning model rows", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder, edit = function(audit) {
    audit$members <- lapply(audit$members, function(member) {
      member$preparation$attempt_number <- NULL
      member
    })
    audit
  })
  map <- pairwiseLLM:::pairwise_batch_map
  mapped <- FALSE
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
    pairwise_batch_research_limit = 256L, pairwise_batch_io_block = 128L,
    pairwise_batch_snapshot_page_rows = 2L, pairwise_batch_map = function(...) {
      mapped <<- TRUE
      map(...)
    }, .package = "pairwiseLLM")
  path <- file.path(folder, "export")
  seal <- fixture$import(path)$research_export$manifest_sha256
  manifest_path <- file.path(path, "manifest.json")
  manifest <- jsonlite::read_json(manifest_path)
  snapshot <- file.path(path, "scientific.rds")
  read_frames <- function() {
    con <- file(snapshot, "rb")
    on.exit(close(con))
    frames <- list()
    while (length(header <- readBin(con, "integer", 4L, size = 4L, endian = "big"))) {
      frames[[length(frames) + 1L]] <- list(header = header,
        payload = readBin(con, "raw", header[4L]))
    }
    frames
  }
  frames <- read_frames()
  write_frames <- function(frames) {
    con <- file(snapshot, "wb")
    on.exit(close(con))
    for (frame in frames) {
      writeBin(frame$header, con, size = 4L, endian = "big")
      writeBin(frame$payload, con)
    }
  }
  reseal <- function(updated = manifest) {
    updated$snapshot$byte_length <- file.size(snapshot)
    updated$snapshot$sha256 <- p2_manifest_sha(snapshot)
    unlink(manifest_path)
    pairwiseLLM:::write_pairwise_wire(updated, manifest_path)
    p2_manifest_sha(manifest_path)
  }
  replay <- function(digest = seal) replay_pairwise_batch_results(path, digest, include_audit = FALSE)
  reject <- function(expr, match, should_map = FALSE) {
    mapped <<- FALSE
    expect_error(expr, match, class = "pairwisellm_unverified_batch_research")
    expect_identical(mapped, should_map)
  }
  last <- length(frames)
  changed <- frames
  changed[[last]]$payload[1L] <- as.raw(0L)
  write_frames(changed)
  reject(replay(), "snapshot")
  reject(replay(reseal()), "snapshot pages")

  # Each alternative can be decoded by R, even with identical output rows.
  last_page <- unserialize(frames[[last]]$payload)
  for (encoding in list(list(version = 2L), list(version = 3L, ascii = TRUE),
                        list(version = 3L, xdr = FALSE))) {
    changed <- frames
    changed[[last]]$payload <- do.call(serialize, c(list(last_page, NULL), encoding))
    changed[[last]]$header[4L] <- length(changed[[last]]$payload)
    expect_identical(unserialize(changed[[last]]$payload), last_page)
    write_frames(changed)
    reject(replay(reseal()), "snapshot pages")
  }

  changed <- frames
  changed[[last]]$header[4L] <- 8L * 1024L * 1024L + 1L
  write_frames(changed)
  reject(replay(reseal()), "snapshot pages")
  write_frames(frames[c(2L, 1L, seq.int(3L, last))])
  reject(replay(reseal()), "snapshot pages")
  write_frames(frames)
  wrong_count <- manifest
  wrong_count$snapshot$rows$scientific <- 3L
  reject(replay(reseal(wrong_count)), "snapshot pages")

  replace_page <- function(i, edit) {
    changed <- frames
    changed[[i]]$payload <- serialize(edit(unserialize(frames[[i]]$payload)), NULL, version = 3L)
    changed[[i]]$header[4L] <- length(changed[[i]]$payload)
    write_frames(changed)
  }
  # The retry is in a different page from the initial member.
  replace_page(3L, function(page) {
    page[[1L]]$member_key <- unserialize(frames[[1L]]$payload)[[1L]]$member_key
    page
  })
  reject(replay(reseal()), "scientific evidence")
  replace_page(3L, function(page) {
    page[[1L]]$shard_id <- "another-cut-shard"
    page
  })
  reject(replay(reseal()), "scientific evidence")
  replace_page(3L, function(page) {
    expect_identical(page[[1L]]$attempt_number, 2L)
    page[[1L]]$attempt_number <- 99L
    page
  })
  reject(replay(reseal()), "named crosswalk")

  write_frames(frames)
  expect_identical(manifest$snapshot$named_crosswalk$file$sha256, p2_manifest_sha(fixture$crosswalk))
  retained <- file.path(path, "crosswalk.jsonl")
  expect_identical(p2_manifest_sha(retained), p2_manifest_sha(fixture$crosswalk))
  wrong_cut <- manifest
  wrong_cut$snapshot$named_crosswalk$audit$bundle_id <- strrep("f", 64L)
  reject(replay(reseal(wrong_cut)), "named crosswalk")
  unlink(retained)
  reject(replay(reseal()), "named crosswalk")
  expect_true(file.copy(fixture$crosswalk, retained))

  replace_page(last, function(page) {
    page$result <- 1 - page$result
    page
  })
  reject(replay(reseal()), "scientific evidence", should_map = TRUE)

  # A well-framed smaller model/BT view still contradicts the committed cut.
  shortened <- manifest
  shortened$snapshot$rows$model <- shortened$snapshot$rows$bt_data <- 2L
  write_frames(frames[-c(last - 2L, last)])
  reject(replay(reseal(shortened)), "snapshot pages", should_map = TRUE)

  # The otherwise intact named-cut file cannot substitute for its descriptor.
  write_frames(frames)
  missing <- manifest
  missing$snapshot$named_crosswalk <- NULL
  reject(replay(reseal(missing)), "named crosswalk")
})

test_that("late source errors leave no research export and keep mapping behind validation", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder, edit = function(audit) {
    audit$controls <- p2_research_controls(4L, strrep("x", 300L))
    audit$controls[[4L]]$fact_seq <- 1L
    audit
  })
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
    pairwise_batch_io_block = 256L, pairwise_batch_map = function(...) stop("Mapped invalid source"),
    .package = "pairwiseLLM")
  destination <- file.path(folder, "export")
  expect_error(fixture$import(destination), "audit controls", class = "pairwisellm_unverified_batch_import")
  expect_false(dir.exists(destination))

  other <- file.path(folder, "other")
  dir.create(other)
  fixture <- p2_research_fixture(other)
  bytes <- readBin(fixture$first_object, "raw", n = file.size(fixture$first_object))
  bytes[length(bytes) - 1L] <- charToRaw("x")
  writeBin(bytes, fixture$first_object)
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
                        .package = "pairwiseLLM")
  expect_error(fixture$import(destination), "audit artifact", class = "pairwisellm_unverified_batch_import")
  expect_false(dir.exists(destination))
})

test_that("the final manifest commits only a complete research export", {
  folder <- withr::local_tempdir()
  fixture <- p2_research_fixture(folder)
  write_file <- pairwiseLLM:::pairwise_write_file
  destination <- file.path(folder, "export")
  manifest_path <- file.path(pairwiseLLM:::pairwise_path(destination, "research_dir"), "manifest.json")
  companions <- c("controls.jsonl", "jobs.jsonl", "members.jsonl", "results.jsonl", "scientific.rds")
  local_mocked_bindings(pairwisellm_backend = fixture$backend, pairwise_batch_query = fixture$query,
    pairwise_write_file = function(path, write) {
      if (identical(path, manifest_path)) {
        expect_setequal(list.files(destination), companions)
        stop("Synthetic final publication failure")
      }
      write_file(path, write)
    }, .package = "pairwiseLLM")
  expect_error(fixture$import(destination), "Synthetic final publication failure")
  expect_false(dir.exists(destination))
  local_mocked_bindings(pairwise_batch_research_limit = 256L, .package = "pairwiseLLM")
  companions <- c(companions, "crosswalk.jsonl")
  expect_error(fixture$import(destination), "Synthetic final publication failure")
  expect_false(dir.exists(destination))
  local_mocked_bindings(pairwise_batch_snapshot_page_bytes = 64L, .package = "pairwiseLLM")
  expect_error(fixture$import(destination), "snapshot page size",
               class = "pairwisellm_unverified_batch_research")
  expect_false(dir.exists(destination))
})
