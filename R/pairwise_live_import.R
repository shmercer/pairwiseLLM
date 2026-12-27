#' Import a sealed JudgmentLLM V3 comparative live result cut
#'
#' @inheritParams import_pairwise_batch_results
#' @param include_audit Keep complete physical and normalized audit records.
#'   Set to `FALSE` to keep scientific and usage tables with a smaller audit.
#' @param on_chunk Optional function called once per page in original schedule
#'   order. Each page contains `scientific`, `model` and `usage`. The import
#'   returns the provenance invisibly after calling the function.
#' @param chunk_size Maximum number of scheduled comparisons in a callback
#'   page. A comparison's attempts stay together.
#' @param timeout Optional positive elapsed limit in seconds across discovery,
#'   backend export and local verification. Omit it for no overall limit.
#' @param progress Show verification progress. `NULL` follows interactive R.
#' @return A versioned list with `provenance`, the verified occurrence
#'   `crosswalk`, the `audit` of results and physical attempts, a `scientific`
#'   data frame in schedule order, and traceable binary `model` rows suitable
#'   for [build_bt_data()]. Filter by criterion before fitting a single
#'   criterion model. Usage and cost belong to a physical attempt.
#' @details Import is local and supports sealed independent generative V3
#'   ordinary live and managed bulk-live runs. Record the preparation manifest
#'   SHA-256 with the original schedule. Use the reviewed installed wheel
#'   identified in the package compatibility record.
#'
#'   The importer verifies the occurrence and physical JSONL companions and
#'   reads the canonical result export at that bundle's result high-water
#'   mark. It verifies scope, explicit IDs, both item orders, lineage, and
#'   result membership and digests. Contradictory or missing companions and
#'   unverified terminal results stop import. Prior failed and result-less
#'   attempts stay in the audit. Every result-less attempt leaves its occurrence
#'   unresolved, including when a later attempt has a verified result.
#'   Conflicting successful attempts leave the occurrence in conflict.
#'   Ties stay out of the binary model rows. Explicit
#'   winners, independent confidence and both probability orientations are
#'   preserved when present.
#'
#'   The reader verifies byte lengths and SHA-256 digests using local scratch
#'   files. Each JSONL record may occupy up to 8 MiB. The schedule, verified
#'   identity indices and compact evidence remain in memory for all reads.
#'   A complete data frame uses memory proportional to its rows, and full
#'   audit records use memory proportional to retained evidence. Use
#'   `include_audit = FALSE` to omit raw results and trim physical records.
#'   With `on_chunk`, the reader checks all artifacts and result links before
#'   calling the function. It stages verified result records on local scratch
#'   space and returns one page of result and usage tables at a time. Write
#'   those tables to local files for portable analysis. Retain their
#'   provenance and keep the
#'   original run directory and saved reference for executable recovery.
#' @seealso [write_pairwise_pairs()], [build_bt_data()]
#' @family installed backend
#' @export
import_pairwise_live_results <- function(pairs, run_id, store, source_manifest_sha256,
                                         executable = NULL, include_audit = TRUE,
                                         on_chunk = NULL, chunk_size = 1024L, timeout = NULL,
                                         progress = NULL) {
  deadline <- pairwise_execution_deadline(timeout)
  pairwise_import_live_results(pairs, run_id, store, source_manifest_sha256,
    if (is.null(deadline)) pairwisellm_backend(executable) else {
      check_installed_backend(executable, read_backend_pin(), deadline)
    }, include_audit, on_chunk, chunk_size, progress, deadline)
}

pairwise_import_live_results <- function(pairs, run_id, store, source_manifest_sha256,
                                         backend, include_audit, on_chunk, chunk_size,
                                         progress, deadline, view = NULL, saved_route = NULL,
                                         bundle_id = NULL) {
  progress_report <- pairwise_operation_progress(progress, "Comparisons")
  heartbeat <- if (!is.null(progress_report)) function() progress_report()
  on_rows <- function(done, total) {
    pairwise_check_execution_deadline(deadline)
    if (!is.null(progress_report)) progress_report(completed = done, total = total)
  }
  if (!is.null(progress_report)) progress_report("Verifying the original schedule")
  pairwise_check_execution_deadline(deadline)
  include_audit <- pairwise_value(include_audit, "logical", "include_audit")
  if (!is.null(on_chunk) && !is.function(on_chunk)) {
    pairwise_config_error("on_chunk", "supply a function")
  }
  if (!pairwise_batch_count(chunk_size) || chunk_size < 1L || chunk_size > .Machine$integer.max) {
    pairwise_config_error("chunk_size", "supply a positive integer")
  }
  keep_records <- include_audit && is.null(on_chunk)
  if (!is.null(bundle_id) && !pairwise_sha256(bundle_id)) {
    pairwise_config_error("bundle_id", "supply the exact saved live result bundle ID")
  }
  schedule <- pairwise_batch_schedule(pairs)
  run_id <- pairwise_value(run_id, "id", "run_id")
  store <- pairwise_base_dir(store)
  if (!pairwise_sha256(source_manifest_sha256)) {
    pairwise_config_error("source_manifest_sha256", "supply the SHA-256 of the sealed preparation")
  }
  args <- c(paste0("--run=", run_id), paste0("--store=", store), "--json")
  force(backend)
  pairwise_check_execution_deadline(deadline)
  if (!is.null(progress_report)) progress_report("Reading verified run provenance")
  reply <- pairwise_batch_query(backend, c("results", "provenance"),
    c(args, if (!is.null(bundle_id)) paste0("--bundle-id=", bundle_id) else
      if (!is.null(view)) paste0("--view=", view)), run_id,
    pairwise_live_import_error, timeout = Inf, wait_callback = heartbeat,
    execution_deadline = deadline)
  bundle <- pairwise_live_bundle(reply, backend$schemas, store, source_manifest_sha256)
  manifest <- bundle$manifest
  if (!is.null(bundle_id) && !identical(manifest$bundle_id, bundle_id)) {
    pairwise_live_import_error("requested saved result cut")
  }
  if (is.null(bundle_id) && !is.null(view) && !identical(manifest$view, view)) {
    pairwise_live_import_error("requested result view")
  }
  mode <- bundle$mode
  preparation <- pairwise_batch_source_manifest(bundle$run_directory, run_id,
                                                source_manifest_sha256, mode)$manifest
  schedule_sha <- pairwise_batch_verify_schedule(preparation, schedule, mode,
                                                  pairwise_live_schedule_commitment(schedule))
  crosswalk <- pairwise_live_occurrences(
    pairwise_live_companion(bundle, "occurrences.jsonl", backend$schemas$live_occurrences,
                             on_rows = on_rows),
    schedule, backend$schemas$live_occurrences, on_rows
  )
  membership <- pairwise_live_attempts(bundle, crosswalk, backend$schemas$live_provenance,
                                       keep_records, on_rows)

  if (!is.null(progress_report)) progress_report("Opening canonical results and verifying attempts")
  export <- pairwise_batch_query(
    backend, c("results", "export"),
    c(args, "--format=jsonl", "--view=canonical",
      paste0("--high-water-mark=", manifest$result_high_water_mark)), run_id,
    pairwise_live_import_error, timeout = Inf, wait_callback = heartbeat,
    execution_deadline = deadline
  )
  result_cache <- if (!is.null(on_chunk)) file(open = "w+b")
  if (!is.null(result_cache)) on.exit(close(result_cache))
  raw <- pairwise_live_results(export, bundle, membership, backend$schemas$normalized_result,
                               keep_records, result_cache, on_rows)
  route <- pairwise_live_prepared_route(preparation, bundle$run_directory) %||% saved_route
  managed <- !is.null(manifest$view)
  export_data <- export$data
  if (managed) export_data$incomplete_source <- NULL
  provenance <- list(
    backend_version = backend$version, compatibility_pin = read_backend_pin()$backend,
    store = store, run_id = run_id, mode = mode, schedule_sha256 = schedule_sha,
    provider = route[["provider"]], endpoint = route[["endpoint"]], model = route[["model"]],
    crosswalk_version = backend$schemas$live_occurrences,
    manifest_path = bundle$manifest_path, manifest_sha256 = bundle$manifest_sha256,
    manifest = manifest, export = export_data, run_status = if (!managed) export$run_status,
    incomplete_source = if (managed) FALSE else export$data$incomplete_source || export$run_status != "completed"
  )
  if (!is.null(on_chunk)) {
    if (!is.null(progress_report)) progress_report("Assembling verified result pages")
    result <- pairwise_live_pages(pairs, schedule, crosswalk, membership, raw,
                                  result_cache, provenance, on_chunk, chunk_size, on_rows, deadline)
    pairwise_check_execution_deadline(deadline)
    if (!is.null(progress_report)) progress_report("Saved result pages verified")
    return(invisible(result))
  }
  out <- pairwise_live_map(pairs, schedule, crosswalk, membership, raw, provenance)
  pairwise_check_execution_deadline(deadline)
  provenance$incomplete_source <- provenance$incomplete_source ||
    !all(out$scientific$status %in% c("accepted", "tie"))
  if (!keep_records) out$result_audit$record <- NULL
  if (!is.null(progress_report)) progress_report("Saved results verified")
  list(mapping_version = 1L, provenance = provenance, crosswalk = crosswalk,
       audit = list(results = out$result_audit, attempts = membership),
       scientific = out$scientific, model = out$model)
}

pairwise_live_schedule_commitment <- function(schedule) {
  # A validated authored pair contains only strings, integers, logical
  # values and arrays of strings. It can use the same JSON spelling
  # without recursively encoding each scalar as a separate document.
  pairwise_batch_schedule_commitment(schedule, function(row) {
    paste0(jsonlite::toJSON(row, auto_unbox = TRUE, digits = NA, null = "null"), "\n")
  })
}

pairwise_live_prepared_route <- function(preparation, directory) {
  artifact <- preparation[["specification"]]
  # Usage can identify an invoked attempt independently. For prepared work,
  # use the frozen specification when its verified metadata is available.
  if (!backend_json_object(artifact) || !pairwise_sha256(artifact[["sha256"]]) ||
      !pairwise_batch_count(artifact[["byte_length"]]) ||
      artifact$byte_length > pairwise_batch_manifest_limit) return(NULL)
  relative <- paste0("objects/", substr(artifact$sha256, 1L, 2L), "/", artifact$sha256)
  if (!identical(artifact[["relative_path"]], relative)) return(NULL)
  bytes <- pairwise_batch_read_bytes(file.path(directory, relative), artifact$byte_length)
  if (is.null(bytes) || length(bytes) != artifact$byte_length ||
      !pairwise_batch_matches_sha(bytes, artifact$sha256) || any(bytes == as.raw(0L))) return(NULL)
  spec <- pairwise_live_json(rawToChar(bytes))
  fields <- c("provider", "endpoint", "model")
  if (!backend_json_object(spec) || !all(vapply(spec[fields], pairwise_id, logical(1L)))) return(NULL)
  spec[fields]
}

pairwise_live_map <- function(pairs, schedule, crosswalk, attempts, raw, provenance) {
  members <- lapply(attempts$result_seq, function(seq) {
    list(result_ids = if (is.na(seq)) list() else list(seq))
  })
  occurrence_index <- match(attempts$pair_uid, enc2utf8(pairs$pair_uid))
  links <- lapply(seq_len(nrow(attempts)), function(i) {
    occurrence <- crosswalk[[occurrence_index[i]]]
    c(occurrence$pair, occurrence[c("task_id", "request_uid")],
      list(attempt_id = attempts$attempt_id[i]))
  })
  out <- pairwise_batch_map(
    pairs, schedule, links, members, raw, provenance$run_id,
    provenance$manifest$source_manifest_sha256, provenance$manifest$normalized_result_schema,
    rep(FALSE, length(links)), provenance$mode, unresolved = is.na(attempts$result_seq)
  )
  out$model$attempt_number <- attempts$attempt_number[
    match(out$model$attempt_id, attempts$attempt_id)
  ]
  out
}

pairwise_live_pages <- function(pairs, schedule, crosswalk, attempts, results, result_cache, provenance,
                                on_chunk, chunk_size, on_rows, deadline) {
  # Use the schedule's positions to keep all attempts of a comparison
  # together, even when the physical rows and canonical results are shuffled.
  chunk_size <- as.double(chunk_size)
  page <- function(index) (index - 1L) %/% chunk_size + 1L
  n <- nrow(pairs)
  levels <- seq_len(ceiling(n / chunk_size))
  attempt_page <- page(match(attempts$pair_uid, enc2utf8(pairs$pair_uid)))
  groups <- split(seq_len(nrow(attempts)), factor(attempt_page, levels = levels))
  result_page <- attempt_page[results$attempt_index]
  result_groups <- split(results$offsets, factor(result_page, levels = levels))
  for (i in levels) {
    on_rows(i - 1L, length(levels))
    index <- seq.int((i - 1L) * chunk_size + 1L, min(i * chunk_size, n))
    physical <- attempts[groups[[i]], ]
    raw <- lapply(result_groups[[i]], function(offset) {
      seek(result_cache, offset, rw = "read")
      unserialize(result_cache)
    })
    views <- pairwise_live_map(pairs[index, , drop = FALSE], schedule[index], crosswalk[index],
                               physical, raw, provenance)
    audit <- list(attempts = physical, results = views$result_audit)
    usage <- pairwise_request_usage(list(provenance = provenance, audit = audit))
    pairwise_check_execution_deadline(deadline)
    on_chunk(list(scientific = views$scientific, model = views$model, usage = usage))
    provenance$incomplete_source <- provenance$incomplete_source ||
      !all(views$scientific$status %in% c("accepted", "tie"))
  }
  provenance
}

pairwise_live_import_error <- function(part) {
  stop(errorCondition(
    sprintf("Could not verify the JudgmentLLM comparative live %s.", part),
    class = "pairwisellm_unverified_live_import"
  ))
}

pairwise_live_bundle <- function(report, schemas, store, seal) {
  fail <- function() pairwise_live_import_error("provenance cut and preparation seal")
  data <- report$data
  manifest <- data[["manifest"]]
  if (!backend_json_object(manifest)) fail()
  kind <- manifest[["kind"]]
  if (!pairwise_string(kind) || !kind %in% c("generative_live", "generative_bulk_live")) fail()
  mode <- sub("^generative_", "", kind)
  counters <- c("event_high_water_mark", "result_high_water_mark", "usage_high_water_mark")
  path <- data[["manifest_path"]]
  bundle_id <- manifest[["bundle_id"]]
  if (!identical(manifest[["schema_version"]], schemas$live_provenance) ||
      !identical(manifest[["normalized_result_schema"]], schemas$normalized_result) ||
      !identical(manifest[["run_id"]], report$run_id) ||
      !identical(manifest[["source_manifest_sha256"]], seal) ||
      !pairwise_sha256(bundle_id) || !identical(data[["bundle_id"]], bundle_id) ||
      !all(vapply(counters, function(k) pairwise_batch_count(manifest[[k]]), logical(1L))) ||
      !pairwise_batch_array(manifest[["files"]]) || !pairwise_string(path)) fail()

  path <- pairwise_path(path, "manifest_path")
  store <- sub("/$", "", store)
  directory <- if (mode == "live") "live-provenance" else "bulk-provenance"
  suffix <- paste0("/", directory, "/", bundle_id, ".json")
  relative <- substring(path, nchar(store) + 1L)
  if (!startsWith(path, paste0(store, "/")) || !endsWith(relative, suffix) ||
      !grepl(paste0("^/runs/[0-9a-f]{64}/", directory, "/[0-9a-f]{64}[.]json$"),
             relative, useBytes = TRUE)) fail()

  bytes <- pairwise_batch_read_bytes(path, 1024L * 1024L)
  if (is.null(bytes) || length(bytes) > 1024L * 1024L || any(bytes == as.raw(0L))) fail()
  saved <- pairwise_live_json(rawToChar(bytes))
  # The control response and the saved manifest can order JSON keys differently.
  ordered <- function(value) {
    if (!is.list(value)) return(value)
    if (anyDuplicated(names(value))) fail()
    if (!is.null(names(value))) value <- value[order(names(value), method = "radix")]
    lapply(value, ordered)
  }
  if (!identical(ordered(saved), ordered(manifest))) fail()
  list(manifest = manifest, mode = mode, manifest_path = path,
       manifest_sha256 = paste0(openssl::sha256(bytes)),
       run_directory = substr(path, 1L, nchar(path) - nchar(suffix)))
}

pairwise_live_json <- function(text) {
  Encoding(text) <- "UTF-8"
  if (validUTF8(text)) tryCatch(jsonlite::parse_json(text), error = function(e) NULL)
}

pairwise_live_companion <- function(bundle, name, schema, project = identity, on_rows = NULL) {
  fail <- function() pairwise_live_import_error(name)
  entries <- Filter(function(x) backend_json_object(x) && identical(x[["name"]], name),
                    bundle$manifest$files)
  if (length(entries) != 1L || !identical(entries[[1L]][["schema_version"]], schema)) fail()
  entry <- entries[[1L]]
  artifact <- entry[["artifact"]]
  if (!backend_json_object(artifact) || !identical(artifact[["schema_version"]], 1L) ||
      !identical(artifact[["media_type"]], "application/x-ndjson") ||
      !pairwise_sha256(artifact[["sha256"]])) fail()
  relative <- paste0("objects/", substr(artifact$sha256, 1L, 2L), "/", artifact$sha256)
  if (!identical(artifact[["relative_path"]], relative)) fail()
  pairwise_live_lines(file.path(bundle$run_directory, relative), artifact, entry[["rows"]], fail,
                      function(text) {
    value <- pairwise_live_json(text)
    if (!backend_json_object(value)) fail()
    project(value)
  }, on_rows = on_rows)
}

pairwise_live_lines <- function(path, artifact, rows, fail, project_line, on_rows = NULL) {
  size <- artifact[["byte_length"]]
  if (!pairwise_batch_count(size) || size >= 2^53 ||
      !pairwise_batch_count(rows) || rows > min(size, .Machine$integer.max) ||
      !pairwise_sha256(artifact[["sha256"]])) fail()
  snapshot <- file(open = "w+b")
  on.exit(close(snapshot))
  pairwise_batch_verify_jsonl(path, artifact, rows, snapshot, fail, archive = TRUE,
                             line_limit = pairwise_batch_large_line_limit, on_rows = on_rows)
  pairwise_batch_scan_jsonl(snapshot, rows, fail, project_line, on_rows = on_rows)
}

pairwise_live_occurrences <- function(rows, schedule, schema, on_rows) {
  fail <- function() pairwise_live_import_error("prepared occurrence identities")
  fields <- c("schema_version", "pair_uid", "pair_id", "trait_id", "left_item_id",
              "right_item_id", "original_order", "presented_order", "source_pair_uid",
              "repetition_index", "is_reversal", "reversal_group")
  valid <- function(row) {
    identical(row[["schema_version"]], schema) && backend_json_object(row[["pair"]]) &&
      all(fields %in% names(row$pair)) && pairwise_id(row$pair[["pair_uid"]]) &&
      pairwise_id(row[["request_uid"]]) && pairwise_id(row[["task_id"]])
  }
  if (!all(vapply(rows, valid, logical(1L)))) fail()
  uids <- vapply(rows, function(row) row$pair$pair_uid, "")
  index <- match(vapply(schedule, `[[`, "", "pair_uid"), uids)
  if (length(rows) != length(schedule) || anyNA(index) ||
      anyDuplicated(vapply(rows, `[[`, "", "request_uid")) ||
      anyDuplicated(vapply(rows, `[[`, "", "task_id"))) fail()
  rows <- rows[index]
  for (i in seq_along(schedule)) {
    if (i %% 256L == 1L) on_rows(i - 1L, length(schedule))
    pair <- schedule[[i]]
    if (is.null(pair$repetition_index)) pair$repetition_index <- 0L
    if (is.null(pair$is_reversal)) pair$is_reversal <- FALSE
    if (!pairwise_batch_same(rows[[i]]$pair, pair, fields)) fail()
  }
  rows
}

pairwise_live_index <- function(ids) {
  list2env(stats::setNames(as.list(seq_along(ids)), ids), parent = emptyenv(),
           size = max(29L, length(ids)))
}

pairwise_live_attempts <- function(bundle, crosswalk, schema, keep_records, on_rows) {
  fail <- function() pairwise_live_import_error("physical attempt membership")
  manifest <- bundle$manifest
  mode <- bundle$mode
  request_ids <- vapply(crosswalk, `[[`, "", "request_uid")
  request_index <- pairwise_live_index(request_ids)
  identities <- c("submission_id", "observation_id")
  usage_identity <- c("run_id", "request_uid", "attempt_id", identities)
  states <- c("prepared", "claimed", "submitting", "acknowledged", "response_saved",
              "normalized", "uncertain", "not_submitted", "errored", "cancelled")
  rows <- pairwise_live_companion(bundle, "physical.jsonl", schema, function(attempt) {
    if (!identical(attempt[["schema_version"]], manifest$schema_version) ||
        !identical(attempt[["run_id"]], manifest$run_id) ||
        !pairwise_id(attempt[["request_uid"]]) || !pairwise_id(attempt[["attempt_id"]]) ||
        !pairwise_batch_count(attempt[["attempt_number"]]) ||
        attempt$attempt_number < 1L || attempt$attempt_number > .Machine$integer.max ||
        !pairwise_string(attempt[["attempt_state"]]) || !attempt$attempt_state %in% states ||
        !pairwise_sha256(attempt[["payload_sha256"]]) ||
        !pairwise_batch_array(attempt[["members"]]) || length(attempt$members) != 1L ||
        !all(c("authorization_id", "certainty", "selected_usage", "reservation", identities) %in%
             names(attempt))) fail()
    auth <- attempt$authorization_id
    if (attempt$attempt_number == 1L && !is.null(auth)) fail()
    if (attempt$attempt_number > 1L && !pairwise_id(auth)) fail()
    certainty <- attempt$certainty
    if (!is.null(certainty) &&
        (!pairwise_string(certainty) || !certainty %in% c("not_started", "not_submitted", "unknown", "accepted"))) fail()

    i <- get0(attempt$request_uid, envir = request_index, inherits = FALSE)
    member <- attempt$members[[1L]]
    if (is.null(i) || !backend_json_object(member) ||
        !identical(member[["schema_version"]], manifest$normalized_result_schema) ||
        !identical(member[["task_id"]], crosswalk[[i]]$task_id) ||
        !all(c("result_seq", "result_sha256") %in% names(member))) fail()
    has_result <- !is.null(member$result_seq)
    if (has_result && (!pairwise_batch_count(member$result_seq) || member$result_seq < 1 ||
        member$result_seq > manifest$result_high_water_mark ||
        !pairwise_sha256(member$result_sha256))) fail()
    if ((!has_result && !is.null(member$result_sha256)) ||
        (!has_result && attempt$attempt_state == "normalized") ||
        (has_result && attempt$attempt_state %in% c("prepared", "claimed", "submitting",
                                                   "acknowledged", "response_saved", "uncertain"))) fail()

    submission_id <- attempt[["submission_id"]]
    observation_id <- attempt[["observation_id"]]
    if ((!is.null(submission_id) && !pairwise_id(submission_id)) ||
        (!is.null(observation_id) && (is.null(submission_id) || !pairwise_id(observation_id)))) fail()

    usage <- attempt$selected_usage
    kinds <- if (mode == "live") c("live", "unknown") else "managed_bulk_live"
    if (!is.null(usage) && (!backend_json_object(usage) ||
        is.null(submission_id) || !all(usage_identity %in% names(usage)) ||
        !pairwise_batch_same(usage, attempt, usage_identity) ||
        !pairwise_string(usage[["invocation_kind"]]) || !usage$invocation_kind %in% kinds)) fail()
    reservation <- attempt$reservation
    if (!is.null(reservation)) {
      if (mode != "bulk_live" || is.null(submission_id) || !backend_json_object(reservation)) fail()
      receipt <- reservation[["receipt"]]
      if (!identical(reservation[["schema_version"]], 1L) ||
          !pairwise_sha256(reservation[["receipt_sha256"]]) ||
          !pairwise_batch_count(reservation[["event_seq"]]) || reservation$event_seq < 1L ||
          reservation$event_seq > manifest$event_high_water_mark ||
          !backend_json_object(receipt) ||
          !identical(receipt[["manifest_sha256"]], manifest$source_manifest_sha256) ||
          !pairwise_batch_same(receipt, attempt, c("run_id", "request_uid", "attempt_id",
                                                   "submission_id", "payload_sha256"))) fail()
    }

    if (!keep_records) {
      fields <- c(usage_identity, "selected_usage", "attempt_number", "attempt_state",
                  "submission_state", "certainty")
      attempt <- attempt[fields]
    }
    list(pair_uid = crosswalk[[i]]$pair$pair_uid, task_id = member$task_id,
         result_seq = if (has_result) member$result_seq else NA_integer_,
         result_sha256 = if (has_result) member$result_sha256 else NA_character_,
         authorization_id = if (is.null(auth)) NA_character_ else auth,
         attempt_number = as.integer(attempt$attempt_number), physical = attempt)
  }, on_rows = on_rows)
  physical <- lapply(rows, `[[`, "physical")
  field <- function(name) vapply(physical, function(row) {
    value <- row[[name]]
    if (is.null(value)) NA_character_ else value
  }, "")
  sequences <- vapply(rows, `[[`, 0, "result_seq")
  if (all(is.na(sequences) | sequences <= .Machine$integer.max)) sequences <- as.integer(sequences)
  attempts <- tibble::tibble(
    pair_uid = vapply(rows, `[[`, "", "pair_uid"), task_id = vapply(rows, `[[`, "", "task_id"),
    request_uid = field("request_uid"), attempt_id = field("attempt_id"),
    attempt_number = vapply(rows, `[[`, 1L, "attempt_number"), attempt_state = field("attempt_state"),
    certainty = field("certainty"), authorization_id = vapply(rows, `[[`, "", "authorization_id"),
    result_seq = sequences,
    result_sha256 = vapply(rows, `[[`, "", "result_sha256"), physical = physical
  )
  # Both live routes bind each non-null ID to one physical attempt in this run.
  for (name in identities) {
    if (anyDuplicated(field(name), incomparables = NA_character_)) fail()
  }
  sequences <- attempts$result_seq[!is.na(attempts$result_seq)]
  numbers <- split(attempts$attempt_number, attempts$request_uid)
  if (!setequal(names(numbers), request_ids) ||
      anyDuplicated(attempts$attempt_id) || anyDuplicated(sequences) ||
      (if (length(sequences)) max(sequences) else 0) != manifest$result_high_water_mark ||
      !all(vapply(numbers, function(x) all(sort(x) == seq_along(x)), logical(1L)))) fail()
  attempts
}

pairwise_live_results <- function(report, bundle, attempts, schema, keep_records, result_cache, on_rows) {
  fail <- function() pairwise_live_import_error("canonical results and physical result links")
  data <- report$data
  manifest <- bundle$manifest
  if (!identical(data[["result_high_water_mark"]], manifest$result_high_water_mark) ||
      !identical(data[["format"]], "jsonl") || !identical(data[["view"]], "canonical") ||
      !pairwise_sha256(data[["export_id"]]) || is.null(report$run_status) ||
      !identical(data[["row_count"]], sum(!is.na(attempts$result_seq))) ||
      !(identical(data[["incomplete_source"]], TRUE) ||
        identical(data[["incomplete_source"]], FALSE)) ||
      !pairwise_batch_array(data[["files"]]) || length(data$files) != 1L) fail()
  artifact <- data$files[[1L]]
  if (!backend_json_object(artifact) || !pairwise_sha256(artifact[["sha256"]]) ||
      !pairwise_string(artifact[["path"]]) ||
      !identical(artifact$path, report$artifacts[["export"]])) fail()
  path <- file.path(bundle$run_directory, "objects", substr(artifact$sha256, 1L, 2L), artifact$sha256)
  if (!identical(pairwise_path(artifact$path, "result export"), path)) fail()
  attempt_index <- pairwise_live_index(attempts$attempt_id)
  mapping_fields <- c("schema_version", "task_kind", "run_id", "manifest_sha256", "mode",
    "pair_uid", "pair_id", "trait_id", "task_id", "request_uid", "attempt_id", "original_order",
    "presented_order", "left_item_id", "right_item_id", "source_pair_uid", "repetition_index",
    "is_reversal", "reversal_group", "status", "winner_id", "tie", "allow_ties", "confidence",
    "p_left", "p_right", "p_tie", "probability_sum_tolerance")
  results <- pairwise_live_lines(path, artifact, data$row_count, fail, function(line) {
    row <- pairwise_live_json(line)
    if (!backend_json_object(row) || !identical(row[["schema_version"]], schema) ||
        !identical(row[["task_kind"]], "pairwise") || !identical(row[["mode"]], bundle$mode) ||
        !identical(row[["run_id"]], manifest$run_id) ||
        !identical(row[["manifest_sha256"]], manifest$source_manifest_sha256) ||
        !pairwise_id(row[["attempt_id"]])) fail()
    i <- get0(row$attempt_id, envir = attempt_index, inherits = FALSE)
    if (is.null(i) || is.na(attempts$result_seq[i]) ||
        !identical(row[["request_uid"]], attempts$request_uid[i]) ||
        !identical(row[["task_id"]], attempts$task_id[i]) ||
        !identical(row[["pair_uid"]], attempts$pair_uid[i]) ||
        !identical(pairwise_live_result_sha(line, row, fail), attempts$result_sha256[i])) fail()
    if (!pairwise_live_terminal_result(row, attempts$physical[[i]])) {
      pairwise_live_import_error("terminal result evidence")
    }
    if (!keep_records) row <- row[intersect(mapping_fields, names(row))]
    if (is.null(result_cache)) return(row)
    offset <- seek(result_cache, rw = "write")
    serialize(row, result_cache, xdr = FALSE, version = 3L)
    c(i, offset)
  }, on_rows = on_rows)
  if (!is.null(result_cache)) {
    indices <- vapply(results, `[[`, 0, 1L)
    if (anyDuplicated(indices)) fail()
    return(list(attempt_index = indices, offsets = vapply(results, `[[`, 0, 2L)))
  }
  indices <- match(vapply(results, `[[`, "", "attempt_id"), attempts$attempt_id)
  if (anyDuplicated(indices)) fail()
  results
}

pairwise_live_terminal_result <- function(row, physical) {
  # A committed independent observation normalizes the attempt and resolves
  # its accepted submission. Invoked nonacceptance has a failure reference.
  status <- row[["status"]]
  error_kind <- row[["error_kind"]]
  if (!pairwise_string(status) || !"error_kind" %in% names(row)) return(FALSE)
  nonacceptance <- identical(status, "errored") && identical(error_kind, "transport_not_submitted")
  outcome <- switch(status,
    complete = list(error = NULL, kind = "response"),
    invalid = list(error = "invalid_output", kind = "response"),
    refused = list(error = "provider_refusal", kind = "refusal"),
    errored = if (nonacceptance) list(error = "transport_not_submitted", kind = "invocation")
      else list(error = "provider_error", kind = "provider_error"),
    cancelled = list(error = "confirmed_cancellation", kind = "confirmed_cancellation")
  )
  if (is.null(outcome) || !identical(error_kind, outcome$error)) return(FALSE)

  usage <- physical[["selected_usage"]]
  if (!backend_json_object(usage) || !identical(usage[["schema_version"]], 1L) ||
      !"definitive_failure_id" %in% names(usage) ||
      !identical(usage[["observation_kind"]], outcome$kind)) return(FALSE)

  if (nonacceptance) {
    return(identical(physical[["attempt_state"]], "not_submitted") &&
      identical(physical[["submission_state"]], "confirmed_not_submitted") &&
      identical(physical[["certainty"]], "not_submitted") &&
      is.null(physical[["observation_id"]]) && pairwise_id(usage[["definitive_failure_id"]]))
  }
  identical(physical[["attempt_state"]], "normalized") &&
    identical(physical[["submission_state"]], "resolved") &&
    identical(physical[["certainty"]], "accepted") &&
    pairwise_id(physical[["observation_id"]]) && is.null(usage[["definitive_failure_id"]])
}

pairwise_live_result_sha <- function(line, row, fail) {
  # The canonical JSONL view preserves Python's scalar spellings. For the
  # member digest, keep those tokens, sort object keys and remove whitespace.
  # Re-encoding doubles through R could change the committed bytes.
  pattern <- r'{ "(?:[^"\\]|\\.)*" | [^\x20\x09\x0A\x0D{}\[\]:,"]+ | [][{}:,] }'
  tokens <- regmatches(line, gregexpr(paste0("(?x)", pattern), line, perl = TRUE, useBytes = TRUE))[[1L]]
  Encoding(tokens) <- "UTF-8"
  cursor <- 0L
  canonical <- function(value) {
    cursor <<- cursor + 1L
    if (!is.list(value)) return(tokens[cursor])
    keys <- names(value)
    if (anyDuplicated(keys)) fail()
    entries <- vapply(seq_along(value), function(i) {
      if (i > 1L) cursor <<- cursor + 1L
      if (is.null(keys)) return(canonical(value[[i]]))
      key <- tokens[cursor + 1L]
      cursor <<- cursor + 2L
      paste0(key, ":", canonical(value[[i]]))
    }, "")
    cursor <<- cursor + 1L
    if (is.null(keys)) return(paste0("[", paste(entries, collapse = ","), "]"))
    paste0("{", paste(entries[order(keys, method = "radix")], collapse = ","), "}")
  }
  record <- canonical(row)
  if (cursor != length(tokens)) fail()
  paste0(openssl::sha256(charToRaw(paste0('[1,"normalized-result",', record, ']'))))
}
