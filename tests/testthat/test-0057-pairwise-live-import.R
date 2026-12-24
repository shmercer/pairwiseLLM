p2_live_usage <- function(physical, mode, kind, failure_id = NULL) {
  c(list(schema_version = 1L), physical[c("run_id", "request_uid", "attempt_id",
    "submission_id", "observation_id")], list(
      invocation_kind = if (mode == "live") "live" else "managed_bulk_live",
      observation_kind = kind, definitive_failure_id = failure_id
    ))
}

p2_live_cut <- function(folder, mode = "live", change = identity, change_results = identity,
                        complete_fourth = FALSE) {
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
  rows <- fixture$raw[1:4]
  if (complete_fourth) {
    fourth <- rows[[1L]]
    fourth[names(schedule[[4L]])] <- schedule[[4L]]
    fourth[c("task_id", "request_uid", "attempt_id")] <-
      links[[4L]][c("task_id", "request_uid", "attempt_id")]
    rows[[5L]] <- fourth
  }
  results <- change_results(lapply(rows, function(row) {
    row$manifest_sha256 <- seal
    row$mode <- mode
    row["error_kind"] <- list(if (row$status == "refused") "provider_refusal")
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
    seq <- if (length(row)) c(2L, 4L, 5L, 6L, 7L)[i]
    digest <- if (length(row)) sha(charToRaw(pairwiseLLM:::pairwise_encode_json(
      list(1L, "normalized-result", canonical(row[[1L]]))
    )))
    attempt <- list(schema_version = 1L, run_id = run_id, request_uid = link$request_uid,
         attempt_id = link$attempt_id, attempt_number = link$attempt_number,
         payload_sha256 = strrep("c", 64L), authorization_id = if (i == 5L) "retry",
         attempt_state = if (length(row)) "normalized" else "uncertain",
         submission_id = paste0("submission-", i),
         submission_state = if (length(row)) "resolved" else "uncertain",
         certainty = if (length(row)) "accepted" else "unknown",
         observation_id = if (length(row)) paste0("observation-", i),
         reservation = NULL, selected_usage = NULL,
         members = list(list(schema_version = 1L, task_id = link$task_id,
                             result_seq = seq, result_sha256 = digest)))
    kind <- if (!length(row)) "invocation" else if (row[[1L]]$status == "refused") "refusal" else "response"
    attempt$selected_usage <- p2_live_usage(attempt, mode, kind)
    attempt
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

test_that("live import can exhaust the caller's elapsed budget while verifying the cut", {
  folder <- normalizePath(withr::local_tempdir(), winslash = "/")
  cut <- p2_live_cut(folder)
  now <- 100
  commands <- character()
  local_mocked_bindings(
    pairwise_elapsed_clock = function() now,
    check_installed_backend = function(executable, pin, execution_deadline) {
      expect_identical(execution_deadline$at, 103)
      now <<- 102
      list(schemas = pin$schemas)
    },
    pairwise_batch_query = function(backend, command, args, run_id, ..., execution_deadline) {
      expect_equal(pairwise_check_execution_deadline(execution_deadline), 1)
      commands <<- c(commands, paste(command, collapse = " "))
      output <- cut$query(backend, command, args, run_id, ...)
      now <<- 103
      output
    }
  )
  expect_error(import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal,
                                             timeout = 3, progress = FALSE),
               class = "pairwisellm_execution_deadline")
  expect_identical(commands, "results provenance")
})

test_that("live import does not deliver a page assembled after its deadline", {
  folder <- normalizePath(withr::local_tempdir(), winslash = "/")
  cut <- p2_live_cut(folder)
  now <- 100
  delivered <- 0L
  original_usage <- pairwise_request_usage
  local_mocked_bindings(
    pairwise_elapsed_clock = function() now,
    check_installed_backend = function(executable, pin, execution_deadline) list(schemas = pin$schemas),
    pairwise_batch_query = function(...) cut$query(...),
    pairwise_request_usage = function(imported) {
      usage <- original_usage(imported)
      now <<- 103
      usage
    }
  )
  receive <- function(page) delivered <<- delivered + 1L
  expect_error(import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal,
                timeout = 3, on_chunk = receive, chunk_size = 1L, progress = FALSE),
               class = "pairwisellm_execution_deadline")
  expect_identical(delivered, 0L)
})

test_that("live pages and lean imports preserve scientific views and physical usage", {
  folder <- normalizePath(withr::local_tempdir(), winslash = "/")
  cut <- p2_live_cut(folder, mode = "bulk_live")
  deadlines <- list()
  now <- 100
  local_mocked_bindings(pairwise_batch_query = function(..., timeout, execution_deadline) {
      expect_identical(timeout, Inf)
      deadlines[length(deadlines) + 1L] <<- list(execution_deadline)
      now <<- now + 1
      cut$query(...)
    },
    pairwise_elapsed_clock = function() now,
    check_installed_backend = function(executable, pin, execution_deadline) {
      expect_identical(execution_deadline$at, 220)
      now <<- now + 1
      list(schemas = pin$schemas)
    },
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    .package = "pairwiseLLM")
  read_cut <- function(...) import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal, ...)
  full <- read_cut(timeout = 120)
  expect_length(deadlines, 2L)
  expect_identical(deadlines[[1L]], deadlines[[2L]])
  expect_identical(deadlines[[1L]]$at, 220)
  lean <- read_cut(include_audit = FALSE)
  expect_identical(deadlines[3:4], list(NULL, NULL))
  usage <- pairwise_request_usage(full)
  expect_identical(lean$scientific, full$scientific)
  expect_identical(lean$model, full$model)
  expect_identical(pairwise_coverage(cut$pairs, lean), pairwise_coverage(cut$pairs, full))
  expect_identical(pairwise_request_usage(lean), usage)
  expect_false("record" %in% names(lean$audit$results))
  expect_identical(usage$source_manifest_sha256, rep(cut$seal, 5L))
  expect_identical(usage$cut_manifest_sha256, rep(full$provenance$manifest_sha256, 5L))
  expect_identical(usage$scientific_slots, rep(1L, 5L))
  expect_equal(sum(usage$settled), 4L)
  expect_equal(sum(usage$uncertain), 1L)
  expect_equal(sum(usage$unsuccessful, na.rm = TRUE), 1L)
  expect_true(is.na(usage$unsuccessful[usage$uncertain]))
  second_store <- usage
  second_store$store <- file.path(folder, "other-store")
  expect_equal(pairwise_request_usage_summary(rbind(usage, second_store))$n_attempts, 10L)
  expect_error(pairwise_request_usage_summary(rbind(usage, usage)), "duplicate physical attempt")

  pages <- list()
  append_page <- function(page) pages[[length(pages) + 1L]] <<- page
  provenance <- read_cut(on_chunk = append_page, chunk_size = 1L)
  expect_identical(provenance, full$provenance)
  expect_identical(dplyr::bind_rows(lapply(pages, `[[`, "scientific")), full$scientific)
  expect_identical(dplyr::bind_rows(lapply(pages, `[[`, "model")), full$model)
  paged_usage <- dplyr::bind_rows(lapply(pages, `[[`, "usage"))
  expect_identical(paged_usage[match(usage$attempt_id, paged_usage$attempt_id), ], usage)
  expect_equal(nrow(pages[[3L]]$usage), 2L)

  path <- full$provenance$export$files[[1L]]$path
  con <- file(path, "r+b")
  seek(con, file.size(path) - 2L, rw = "write")
  writeBin(charToRaw("x"), con)
  close(con)
  pages <- list()
  expect_error(read_cut(on_chunk = append_page), "canonical results")
  expect_length(pages, 0L)
})

test_that("live schedule commitments keep the authored JSON spelling", {
  pairs <- p2_synthetic_mapping()$pairs
  pairs$trait_id[1:2] <- c("criterion-\u03a9", "criterion-quote\"\\")
  schedule <- pairwiseLLM:::pairwise_batch_schedule(pairs)
  path <- tempfile(tmpdir = withr::local_tempdir())
  write_pairwise_pairs(pairs, path)
  expect_identical(pairwiseLLM:::pairwise_live_schedule_commitment(schedule),
                   pairwiseLLM:::pairwise_batch_schedule_commitment(schedule))
  authored <- file(path, "rb")
  on.exit(close(authored))
  expect_identical(pairwiseLLM:::pairwise_live_schedule_commitment(schedule)$sha256,
                   paste0(openssl::sha256(authored)))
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
    "terminal result evidence" = function(x) {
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

test_that("both live routes admit a retry only after a supported terminal result", {
  outcomes <- list(
    list(status = "invalid", error = "invalid_output", kind = "response"),
    list(status = "refused", error = "provider_refusal", kind = "refusal"),
    list(status = "errored", error = "provider_error", kind = "provider_error"),
    list(status = "errored", error = "transport_not_submitted", kind = "invocation"),
    list(status = "cancelled", error = "confirmed_cancellation", kind = "confirmed_cancellation")
  )
  local_mocked_bindings(pairwise_batch_query = function(...) cut$query(...),
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    .package = "pairwiseLLM")
  for (mode in c("live", "bulk_live")) {
    for (outcome in outcomes) {
      folder <- normalizePath(withr::local_tempdir(), winslash = "/")
      cut <- p2_live_cut(folder, mode, complete_fourth = TRUE, change_results = function(rows) {
        rows[[3L]][c("status", "error_kind")] <- list(outcome$status, outcome$error)
        rows
      }, change = function(x) {
        prior <- x$physical[[3L]]
        failure_id <- NULL
        if (outcome$error == "transport_not_submitted") {
          prior[c("attempt_state", "submission_state", "certainty", "observation_id")] <-
            list("not_submitted", "confirmed_not_submitted", "not_submitted", NULL)
          failure_id <- "failure-3"
        }
        prior$selected_usage <- p2_live_usage(prior, mode, outcome$kind, failure_id)
        if (outcome$error == "provider_error") prior$selected_usage$provider_outcome <- "incomplete"
        x$physical[[3L]] <- prior
        x
      })
      out <- import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal)
      expect_identical(out$audit$results$disposition[3L], outcome$status)
      expect_identical(out$scientific$status, rep("accepted", 4L))
      expect_identical(out$model$attempt_number, c(1L, 1L, 2L, 1L))
      expect_identical(build_bt_data(out$model)[1:3, ], p2_frozen_binary())
      expect_false(out$provenance$incomplete_source)
    }
  }
})

test_that("digest-matched contradictions cannot clear a retry on either live route", {
  update <- function(attempt, fields) {
    attempt[names(fields)] <- fields
    attempt
  }
  nonacceptance <- function(attempt, mode, failure_id) {
    attempt <- update(attempt, list(attempt_state = "not_submitted",
      submission_state = "confirmed_not_submitted", certainty = "not_submitted",
      observation_id = NULL))
    attempt$selected_usage <- p2_live_usage(attempt, mode, "invocation", failure_id)
    attempt
  }
  cases <- list(
    list("refused", "provider_refusal", function(a) nonacceptance(a, mode, "failure-3")),
    list("invalid", "invalid_output", function(a) {
      a$selected_usage$observation_kind <- "refusal"
      a
    }),
    list("errored", "provider_error", function(a) {
      a <- update(a, list(attempt_state = "prepared", submission_state = "prepared",
                         certainty = "not_started", observation_id = NULL))
      update(a, list(selected_usage = NULL))
    }, "physical attempt membership"),
    list("errored", "provider_error", function(a) {
      a$selected_usage$observation_kind <- "response"
      a
    }),
    list("errored", "transport_not_submitted", function(a) nonacceptance(a, mode, NULL)),
    list("errored", "transport_not_submitted", function(a) {
      a <- nonacceptance(a, mode, "failure-3")
      update(a, list(attempt_state = "not_submitted", submission_state = "uncertain", certainty = "unknown"))
    }),
    list("errored", "unknown_error", identity),
    list("unresolved", NULL, identity),
    list("cancelled", "confirmed_cancellation", function(a) {
      a <- nonacceptance(a, mode, "failure-3")
      update(a, list(attempt_state = "cancelled", submission_state = "resolved"))
    }),
    list("refused", "provider_refusal", function(a) update(a, list(selected_usage = NULL))),
    list("refused", "provider_refusal", function(a) {
      a$selected_usage$observation_id <- "other-observation"
      a
    }, "physical attempt membership"),
    list("refused", "provider_refusal", function(a) {
      a$selected_usage$submission_id <- "other-submission"
      a
    }, "physical attempt membership"),
    list("refused", "provider_refusal", function(a) update(a, list(submission_state = "acknowledged"))),
    list("complete", NULL, function(a) {
      a$selected_usage$observation_kind <- "provider_error"
      a
    })
  )
  local_mocked_bindings(pairwise_batch_query = function(...) cut$query(...),
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    .package = "pairwiseLLM")
  for (mode in c("live", "bulk_live")) {
    for (case in cases) {
      folder <- normalizePath(withr::local_tempdir(), winslash = "/")
      cut <- p2_live_cut(folder, mode, complete_fourth = TRUE, change_results = function(rows) {
        rows[[3L]][c("status", "error_kind")] <- case[1:2]
        if (case[[1L]] == "complete") rows[[3L]]$winner_id <- "001"
        rows
      }, change = function(x) {
        x$physical[[3L]] <- case[[3L]](x$physical[[3L]])
        x
      })
      diagnostic <- if (length(case) == 4L) case[[4L]] else "terminal result evidence"
      expect_error(import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal),
                   diagnostic, fixed = TRUE, class = "pairwisellm_unverified_live_import")
    }
  }
})

test_that("digest-matched physical identities cannot be reused on either live route", {
  local_mocked_bindings(pairwise_batch_query = function(...) cut$query(...),
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    .package = "pairwiseLLM")
  for (mode in c("live", "bulk_live")) {
    for (field in c("submission_id", "observation_id")) {
      # Reuse the retry's ID on its invalid predecessor or an unrelated,
      # result-less attempt. The fixture hashes the companion after the edit.
      for (index in c(3L, 2L)) {
        folder <- normalizePath(withr::local_tempdir(), winslash = "/")
        cut <- p2_live_cut(folder, mode, change_results = function(rows) {
          rows[[3L]][c("status", "error_kind")] <- list("invalid", "invalid_output")
          rows
        }, change = function(x) {
          attempt <- x$physical[[index]]
          attempt[[field]] <- x$physical[[1L]][[field]]
          if (index == 2L && field == "observation_id") {
            attempt[c("attempt_state", "submission_state", "certainty")] <-
              list("response_saved", "acknowledged", "accepted")
          }
          kind <- if (is.null(attempt$observation_id)) "invocation" else "response"
          attempt$selected_usage <- p2_live_usage(attempt, mode, kind)
          x$physical[[index]] <- attempt
          x
        })
        expect_error(import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal),
                     "physical attempt membership", fixed = TRUE,
                     class = "pairwisellm_unverified_live_import")
      }
    }
  }
})

test_that("result-less physical evidence binds IDs and allows repeated nulls", {
  local_mocked_bindings(pairwise_batch_query = function(...) cut$query(...),
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    .package = "pairwiseLLM")
  for (mode in c("live", "bulk_live")) {
    for (field in c("submission_id", "observation_id")) {
      folder <- normalizePath(withr::local_tempdir(), winslash = "/")
      cut <- p2_live_cut(folder, mode, change = function(x) {
        x$physical[[2L]]$selected_usage[[field]] <- x$physical[[1L]][[field]]
        x
      })
      expect_error(import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal),
                   "physical attempt membership", fixed = TRUE,
                   class = "pairwisellm_unverified_live_import")
    }

    folder <- normalizePath(withr::local_tempdir(), winslash = "/")
    cut <- p2_live_cut(folder, mode, change_results = function(rows) rows[-3L], change = function(x) {
      for (i in 2:3) {
        x$physical[[i]][c("attempt_state", "submission_id", "submission_state", "certainty",
                          "observation_id", "selected_usage")] <-
          list("prepared", NULL, NULL, NULL, NULL, NULL)
      }
      x
    })
    out <- import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal)
    no_result <- out$audit$attempts[is.na(out$audit$attempts$result_seq), ]
    expect_identical(sort(no_result$attempt_id), c("attempt-3", "attempt-4"))
    expect_true(all(vapply(no_result$physical, function(attempt) {
      is.null(attempt$submission_id) && is.null(attempt$observation_id)
    }, logical(1L))))
    expect_identical(out$scientific$status, c("accepted", "accepted", "unresolved", "unresolved"))
    expect_identical(out$model$pair_uid, c("001", "002"))
    expect_true(out$provenance$incomplete_source)
  }
})

test_that("result-less predecessors hold retries and keep otherwise complete cuts incomplete", {
  local_mocked_bindings(pairwise_batch_query = function(...) cut$query(...),
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    .package = "pairwiseLLM")
  for (mode in c("live", "bulk_live")) {
    for (state in c("uncertain", "not_submitted", "response_saved")) {
      folder <- normalizePath(withr::local_tempdir(), winslash = "/")
      cut <- p2_live_cut(folder, mode, complete_fourth = TRUE,
        change_results = function(rows) rows[-3L], change = function(x) {
          prior <- x$physical[[3L]]
          prior$attempt_state <- state
          if (state == "not_submitted") {
            prior$submission_state <- "confirmed_not_submitted"
            prior$certainty <- "not_submitted"
          } else if (state == "response_saved") {
            prior$submission_state <- "acknowledged"
            prior$certainty <- "accepted"
            prior$observation_id <- "observation-3"
            prior$selected_usage <- p2_live_usage(prior, mode, "response")
          }
          x$physical[[3L]] <- prior
          x
        })
      out <- import_pairwise_live_results(cut$pairs, cut$run_id, folder, cut$seal)
      expect_identical(out$audit$attempts$attempt_state[is.na(out$audit$attempts$result_seq)], state)
      expect_identical(out$audit$attempts$attempt_id[is.na(out$audit$attempts$result_seq)], "attempt-3")
      expect_identical(out$audit$results$disposition[1L], "unresolved_success")
      expect_identical(out$scientific$status, c("accepted", "accepted", "unresolved", "accepted"))
      expect_identical(out$model$pair_uid, c("001", "002", "004"))
      expect_true(out$provenance$incomplete_source)
    }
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
    rows[[3L]]["error_kind"] <- list(NULL)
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
