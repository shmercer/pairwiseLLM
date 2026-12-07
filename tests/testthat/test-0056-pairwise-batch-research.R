p2_research_fixture <- function(dir, empty = FALSE) {
  skip_if_not_installed("fs")
  input <- p2_synthetic_mapping()
  store <- file.path(dir, "local store")
  dir.create(store)
  # The CLI reports paths under the resolved store.
  reported_store <- normalizePath(store, winslash = "/", mustWork = TRUE)
  run_dir <- file.path(reported_store, "runs", strrep("a", 64L))
  dir.create(file.path(run_dir, "batch", "audits"), recursive = TRUE)
  pair_path <- file.path(dir, "pairs.jsonl")
  write_pairwise_pairs(input$pairs, pair_path)
  schedule_sha <- p2_manifest_sha(pair_path)
  prep <- file.path(run_dir, "manifest.json")
  pairwiseLLM:::write_pairwise_wire(list(kind = "executable_run_manifest", schema_version = 12L,
    run_id = input$run_id, task_kind = "pairwise", sources = list(list(
      role = "pair", format = "jsonl", schema_version = 1L, record_count = nrow(input$pairs),
      byte_length = file.size(pair_path), raw_sha256 = schedule_sha))), prep)
  seal <- p2_manifest_sha(prep)
  unlink(pair_path)

  links <- input$links
  members <- Map(function(link, member) {
    list(preparation = c(list(run_id = input$run_id), link),
         result_ids = if (empty) list() else member$result_ids)
  }, links, input$members)
  jobs <- lapply(c("shard-1", "shard-2"), function(id) {
    list(preparation = list(run_id = input$run_id, shard_id = id))
  })
  raw <- if (empty) list() else lapply(input$raw, function(row) {
    row$manifest_sha256 <- seal
    row
  })
  companions <- list(results = raw, members = members, jobs = jobs, controls = list())
  files <- lapply(names(companions), function(name) {
    rows <- companions[[name]]
    bytes <- charToRaw(paste(vapply(rows, pairwiseLLM:::pairwise_jsonl_line, ""), collapse = ""))
    digest <- paste0(openssl::sha256(bytes))
    relative <- paste0("objects/", substr(digest, 1L, 2L), "/", digest)
    artifact <- file.path(run_dir, relative)
    dir.create(dirname(artifact), recursive = TRUE, showWarnings = FALSE)
    writeBin(bytes, artifact)
    list(schema_version = 1L, name = paste0(name, ".jsonl"), rows = length(rows),
         artifact = list(schema_version = 1L, sha256 = digest, relative_path = relative,
                         media_type = "application/x-ndjson", byte_length = length(bytes)))
  })
  bundle_id <- strrep("b", 64L)
  manifest_path <- file.path(run_dir, "batch", "audits", paste0(bundle_id, ".json"))
  manifest <- list(schema_version = 1L, kind = "native_batch_audit", run_id = input$run_id,
    normalized_result_schema = 1L, bundle_id = bundle_id, files = files,
    cut = list(schema_version = 1L, source_manifest_sha256 = seal, event_high_water_mark = 9L,
               result_high_water_mark = if (empty) 0L else 4L, fact_high_water_mark = 0L,
               operation_count = 0L, member_receipt_count = 0L))
  pairwiseLLM:::write_pairwise_wire(manifest, manifest_path)
  bytes <- charToRaw(paste(vapply(links, pairwiseLLM:::pairwise_jsonl_line, ""), collapse = ""))
  digest <- paste0(openssl::sha256(bytes))
  relative <- paste0("objects/", substr(digest, 1L, 2L), "/", digest)
  crosswalk_path <- file.path(run_dir, relative)
  dir.create(dirname(crosswalk_path), recursive = TRUE, showWarnings = FALSE)
  writeBin(bytes, crosswalk_path)
  list(
    import = function(path) import_pairwise_batch_results(input$pairs, input$run_id, store, seal,
                                                           research_dir = path),
    backend = function(...) list(version = "0.1.0a3", schemas = pairwiseLLM:::read_backend_pin()$schemas),
    query = function(backend, command, args, run_id, ...) {
      if (identical(command, c("results", "provenance"))) {
        return(list(run_id = run_id, run_status = "running", artifacts = list(store = reported_store,
          export = manifest_path), data = list(manifest_path = manifest_path, manifest = manifest)))
      }
      stopifnot(identical(command, c("batch", "crosswalk")), "--file" %in% args,
                paste0("--bundle-id=", bundle_id) %in% args)
      list(artifacts = list(crosswalk = crosswalk_path), data = list(crosswalk_file_version = 1L,
        row_schema = "batch-occurrence-link-v1", presentation_version = 2L,
        source_manifest_sha256 = seal, row_count = length(links),
        file = list(schema_version = 1L, sha256 = digest, relative_path = relative,
                    media_type = "application/x-ndjson", byte_length = length(bytes)),
        audit = list(schema_version = 1L, bundle_id = bundle_id, cut = manifest$cut,
                     manifest_sha256 = p2_manifest_sha(manifest_path))))
    },
    store = store, crosswalk = crosswalk_path,
    first_object = file.path(run_dir, files[[1L]]$artifact$relative_path)
  )
}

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
  writeLines(vapply(links, pairwiseLLM:::pairwise_encode_json, ""), path, useBytes = TRUE)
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
  manifest$schema_version <- 2L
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
    linked <- suppressWarnings(file.symlink(target, path))
    if (.Platform$OS.type == "windows" && !isTRUE(linked)) skip("File symlinks are unavailable.")
    expect_true(linked)
    expect_error(replay_pairwise_batch_results(destination, seal),
                 class = "pairwisellm_unverified_batch_research")
    unlink(path)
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
  read_bytes <- base::readBin
  opened <- FALSE
  local_mocked_bindings(readBin = function(con, ...) {
    if (identical(con, path)) {
      opened <<- TRUE
      stop("Attempted to read the FIFO")
    }
    read_bytes(con, ...)
  }, .package = "base")
  expect_error(replay_pairwise_batch_results(destination, seal), "results[.]jsonl",
               class = "pairwisellm_unverified_batch_research")
  expect_false(opened)
})
