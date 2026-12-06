p2_live_cut <- function(folder, mode = "live", change = identity, change_results = identity) {
  fixture <- p2_synthetic_mapping()
  schedule <- fixture$schedule
  run_id <- fixture$run_id
  kind <- paste0("generative_", mode)
  directory <- if (mode == "live") "live-provenance" else "bulk-provenance"
  run_dir <- file.path(folder, "runs", strrep("a", 64L))
  dir.create(file.path(run_dir, directory), recursive = TRUE)
  write_jsonl <- function(path, records) {
    bytes <- charToRaw(paste(vapply(records, pairwiseLLM:::pairwise_jsonl_line, ""), collapse = ""))
    writeBin(bytes, path)
    bytes
  }
  sha <- function(bytes) paste0(openssl::sha256(bytes))
  source <- write_jsonl(file.path(folder, "pairs.jsonl"), schedule)
  seal <- sha(write_jsonl(file.path(run_dir, "manifest.json"), list(list(
    kind = "executable_run_manifest", run_id = run_id, task_kind = "pairwise",
    schema_version = 4L, run_spec_version = 3L, initial_transport_count = length(schedule),
    initial_transport_sha256 = strrep("b", 64L), execution = list(mode = mode, grouping = "independent"),
    sources = list(list(schema_version = 1L, role = "pair", format = "jsonl",
      record_count = length(schedule), raw_sha256 = sha(source), byte_length = length(source))
    )
  ))))
  unlink(file.path(folder, "pairs.jsonl"))
  links <- fixture$links
  occurrences <- lapply(seq_along(schedule), function(i) {
    pair <- schedule[[i]]
    for (key in setdiff(c("source_pair_uid", "reversal_group"), names(pair))) {
      pair[key] <- list(NULL)
    }
    c(list(schema_version = 1L, pair = pair), links[[i]][c("task_id", "request_uid")])
  })
  results <- change_results(lapply(fixture$raw[1:4], function(row) {
    row$manifest_sha256 <- seal
    row$mode <- mode
    row
  }))
  # Independent producer for the fixture's public result digest.
  canonical <- function(x) {
    if (!is.list(x)) return(x)
    if (!is.null(names(x))) x <- x[order(names(x), method = "radix")]
    lapply(x, canonical)
  }
  physical <- lapply(seq_along(links), function(i) {
    link <- links[[i]]
    row <- Filter(function(x) identical(x$attempt_id, link$attempt_id), results)
    seq <- if (length(row)) c(2L, 4L, 5L, NA_integer_, 7L)[i]
    digest <- if (length(row)) sha(charToRaw(pairwiseLLM:::pairwise_encode_json(
      list(1L, "normalized-result", canonical(row[[1L]]))
    )))
    list(schema_version = 1L, run_id = run_id, request_uid = link$request_uid,
         attempt_id = link$attempt_id, attempt_number = link$attempt_number,
         payload_sha256 = strrep("c", 64L), authorization_id = if (i == 5L) "retry",
         attempt_state = if (length(row)) "normalized" else "uncertain",
         certainty = if (length(row)) "accepted" else "unknown",
         reservation = NULL, selected_usage = NULL,
         members = list(list(schema_version = 1L, task_id = link$task_id,
                             result_seq = seq, result_sha256 = digest)))
  })
  cut <- change(list(occurrences = occurrences[c(4, 1, 2, 3)], physical = rev(physical),
                     results = results, high_water = 7L))
  object <- function(records) {
    tmp <- tempfile(tmpdir = folder)
    bytes <- write_jsonl(tmp, records)
    digest <- sha(bytes)
    relative <- file.path("objects", substr(digest, 1L, 2L), digest)
    path <- file.path(run_dir, relative)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    file.copy(tmp, path, overwrite = TRUE)
    list(path = path, relative_path = relative, sha256 = digest, byte_length = length(bytes))
  }
  companion <- function(name, rows) {
    artifact <- object(rows)
    artifact$path <- NULL
    artifact$schema_version <- 1L
    artifact$media_type <- "application/x-ndjson"
    list(schema_version = 1L, name = name, rows = length(rows), artifact = artifact)
  }
  files <- list(companion("physical.jsonl", cut$physical))
  if (!is.null(cut$occurrences)) files[[2L]] <- companion("occurrences.jsonl", cut$occurrences)
  artifact <- object(cut$results)
  artifact$relative_path <- NULL
  bundle_id <- strrep("d", 64L)
  manifest <- list(schema_version = 1L, normalized_result_schema = 1L,
    run_id = run_id, kind = kind, bundle_id = bundle_id, source_manifest_sha256 = seal,
    event_high_water_mark = 30L, usage_high_water_mark = 0L,
    result_high_water_mark = cut$high_water, files = files)
  manifest_path <- file.path(run_dir, directory, paste0(bundle_id, ".json"))
  write_jsonl(manifest_path, list(manifest))
  query <- function(backend, command, args, ...) {
    if (identical(command, c("results", "provenance"))) {
      return(list(run_id = run_id,
        data = list(bundle_id = bundle_id, manifest_path = manifest_path, manifest = manifest)))
    }
    stopifnot(identical(command, c("results", "export")),
              paste0("--high-water-mark=", cut$high_water) %in% args)
    list(run_id = run_id, run_status = "completed", artifacts = list(export = artifact$path),
         data = list(export_id = strrep("e", 64L), format = "jsonl", view = "canonical",
           row_count = length(cut$results), result_high_water_mark = cut$high_water,
           incomplete_source = FALSE, files = list(artifact)))
  }
  list(query = query, pairs = fixture$pairs, seal = seal, run_id = run_id, files = files, run_dir = run_dir)
}

test_that("live import uses exact scheduled IDs and reconciles shuffled public evidence", {
  cut <- p2_live_cut(normalizePath(withr::local_tempdir(), winslash = "/"))
  local_mocked_bindings(pairwise_batch_query = function(...) cut$query(...),
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    .package = "pairwiseLLM")
  store <- dirname(dirname(cut$run_dir))
  out <- import_pairwise_live_results(cut$pairs, cut$run_id, store, cut$seal)
  expect_identical(out$scientific$pair_uid, c("001", "002", "003", "004"))
  expect_identical(out$scientific$status, c(rep("accepted", 3L), "unresolved"))
  expect_identical(out$scientific$winner_id, c("001", "001", "002", NA_character_))
  expect_identical(out$scientific$confidence, c(.83, .83, NA_real_, NA_real_))
  expect_identical(out$scientific$p_left, c(.49, .49, NA_real_, NA_real_))
  expect_identical(out$scientific$p_first, c(.49, .51, NA_real_, NA_real_))
  expect_identical(out$model$attempt_number, c(1L, 1L, 2L))
  expect_identical(out$model$attempt_id, c("attempt-1", "attempt-2", "attempt-5"))
  expect_identical(build_bt_data(out$model), p2_frozen_binary())
  expect_identical(out$audit$attempts$pair_uid[is.na(out$audit$attempts$result_seq)], "004")
  expect_true(out$provenance$incomplete_source)

  changed <- cut$pairs
  changed$source_pair_uid[2] <- "003"
  expect_error(import_pairwise_live_results(changed, cut$run_id, store, cut$seal),
               "preparation schedule commitment")
  expect_error(import_pairwise_live_results(cut$pairs, cut$run_id, store, strrep("0", 64L)),
               "preparation seal")
  relative <- cut$files[[2L]]$artifact$relative_path
  unlink(file.path(cut$run_dir, relative))
  expect_error(import_pairwise_live_results(cut$pairs, cut$run_id, store, cut$seal), "occurrences.jsonl")
})

test_that("missing and contradictory cut evidence fails before scientific admission", {
  changes <- list(
    "occurrences.jsonl" = function(x) { x$occurrences <- NULL; x },
    "prepared occurrence identities" = function(x) {
      x$occurrences[[1L]]$pair$source_pair_uid <- "002"
      x
    },
    "physical attempt membership" = function(x) {
      x$physical[[2L]]$members[[1L]]$task_id <- "wrong-task"
      x
    },
    "physical attempt membership" = function(x) {
      x$physical[[1L]]$attempt_number <- 3L
      x
    },
    "physical attempt membership" = function(x) {
      x$physical[[2L]]$members[[1L]]$result_seq <- 3L
      x
    },
    "physical attempt membership" = function(x) {
      x$physical <- x$physical[-2L]
      x
    },
    "canonical results and physical result links" = function(x) {
      x$results[[1L]]$winner_id <- "001"
      x
    },
    "canonical results and physical result links" = function(x) {
      x$results <- x$results[-1L]
      x
    },
    "canonical results and physical result links" = function(x) {
      x$physical[[1L]]$certainty <- "unknown"
      x
    }
  )
  local_mocked_bindings(pairwise_batch_query = function(...) cut$query(...),
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    .package = "pairwiseLLM")
  for (i in seq_along(changes)) {
    folder <- normalizePath(withr::local_tempdir(), winslash = "/")
    cut <- p2_live_cut(folder, mode = "bulk_live", change = changes[[i]])
    expect_error(import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal),
                 names(changes)[i], fixed = TRUE, class = "pairwisellm_unverified_live_import")
  }
})

test_that("result digest preserves Unicode, escaped strings and exact JSON numbers", {
  line <- r'{ {"zz": {"\u00e9": 1e-07, "x": "a\" b"}, "a": [{}, [], null], "y": -0.0, "x": true}}'
  line <- sub(r'{\u00e9}', "\u00e9", line, fixed = TRUE)
  digest <- pairwiseLLM:::pairwise_live_result_sha(line, jsonlite::parse_json(line), stop)
  expect_identical(digest, "0a95586f09baa0f80b725b69c743f6bfa9f94ae437adf3795d75f449d662ecd8")
})

test_that("ties, conflicting successes and indeterminate prior attempts stay out of BT", {
  folder <- normalizePath(withr::local_tempdir(), winslash = "/")
  local_mocked_bindings(pairwise_batch_query = function(...) cut$query(...),
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    .package = "pairwiseLLM")
  cut <- p2_live_cut(file.path(folder, "conflict"), change_results = function(rows) {
    # A verified tie on 002 and two verified wins on 003.
    rows[[2L]][c("tie", "allow_ties", "winner_id", "p_left", "p_right")] <-
      list(TRUE, TRUE, NULL, NULL, NULL)
    rows[[3L]]$winner_id <- "001"
    rows[[3L]]$status <- "complete"
    rows
  })
  out <- import_pairwise_live_results(cut$pairs, cut$run_id, file.path(folder, "conflict"), cut$seal)
  expect_identical(out$scientific$status, c("accepted", "tie", "conflict", "unresolved"))
  expect_identical(out$model$pair_uid, "001")
  expect_identical(sum(out$audit$results$disposition == "unresolved_success"), 2L)
  expect_true(out$provenance$incomplete_source)

  cut <- p2_live_cut(file.path(folder, "pending"), change_results = function(rows) rows[-3L])
  out <- import_pairwise_live_results(cut$pairs, cut$run_id, file.path(folder, "pending"), cut$seal)
  expect_identical(out$scientific$status, c("accepted", "accepted", "unresolved", "unresolved"))
  expect_identical(out$model$pair_uid, c("001", "002"))
  expect_identical(out$audit$results$disposition[1L], "unresolved_success")
  expect_true(out$provenance$incomplete_source)

  cut <- p2_live_cut(file.path(folder, "orientation"), change_results = function(rows) {
    rows[[2L]]$presented_order <- rev(rows[[2L]]$presented_order)
    rows
  })
  out <- import_pairwise_live_results(cut$pairs, cut$run_id, file.path(folder, "orientation"), cut$seal)
  expect_identical(out$scientific$status, c("accepted", "unresolved", "accepted", "unresolved"))
  expect_identical(out$model$pair_uid, c("001", "003"))
  expect_identical(out$audit$results$disposition[2L], "identity_mismatch")
  expect_true(out$provenance$incomplete_source)
})
