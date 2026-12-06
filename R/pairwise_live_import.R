#' Import a sealed JudgmentLLM V3 comparative live result cut
#'
#' @inheritParams import_pairwise_batch_results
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
#' @seealso [write_pairwise_pairs()], [build_bt_data()]
#' @family installed backend
#' @export
import_pairwise_live_results <- function(pairs, run_id, store, source_manifest_sha256,
                                         executable = NULL) {
  check_pairwise_pairs_table(pairs)
  columns <- as.list(pairs)
  schedule <- lapply(seq_len(nrow(pairs)), function(i) {
    pairwise_pair_wire(lapply(columns, `[[`, i))
  })
  run_id <- pairwise_value(run_id, "id", "run_id")
  store <- pairwise_base_dir(store)
  if (!pairwise_sha256(source_manifest_sha256)) {
    pairwise_config_error("source_manifest_sha256", "supply the SHA-256 of the sealed preparation")
  }
  backend <- pairwisellm_backend(executable)
  args <- c(paste0("--run=", run_id), paste0("--store=", store), "--json")
  report <- pairwise_batch_query(backend, c("results", "provenance"), args, run_id,
                                 pairwise_live_import_error)
  bundle <- pairwise_live_bundle(report, backend$schemas, store, source_manifest_sha256)
  manifest <- bundle$manifest
  mode <- bundle$mode
  schedule_sha <- pairwise_batch_schedule_sha(bundle, schedule, run_id, source_manifest_sha256, mode)
  crosswalk <- pairwise_live_occurrences(
    pairwise_live_companion(bundle, "occurrences.jsonl", backend$schemas$live_occurrences),
    schedule, backend$schemas$live_occurrences
  )
  physical <- pairwise_live_companion(bundle, "physical.jsonl", backend$schemas$live_provenance)
  membership <- pairwise_live_attempts(physical, crosswalk, manifest, mode)

  export <- pairwise_batch_query(
    backend, c("results", "export"),
    c(args, "--format=jsonl", "--view=canonical",
      paste0("--high-water-mark=", manifest$result_high_water_mark)), run_id,
    pairwise_live_import_error
  )
  raw <- pairwise_live_results(export, bundle, membership, backend$schemas$normalized_result)
  members <- lapply(membership$result_seq, function(seq) {
    list(result_ids = if (is.na(seq)) list() else list(seq))
  })
  occurrence_index <- match(membership$pair_uid, enc2utf8(pairs$pair_uid))
  links <- lapply(seq_len(nrow(membership)), function(i) {
    occurrence <- crosswalk[[occurrence_index[i]]]
    c(occurrence$pair, occurrence[c("task_id", "request_uid")],
      list(attempt_id = membership$attempt_id[i]))
  })
  out <- pairwise_batch_map(
    pairs, schedule, links, members, raw, run_id, source_manifest_sha256,
    backend$schemas$normalized_result, rep(FALSE, length(links)), mode,
    unresolved = is.na(membership$result_seq)
  )
  out$model$attempt_number <- membership$attempt_number[
    match(out$model$attempt_id, membership$attempt_id)
  ]
  provenance <- list(
    backend_version = backend$version, compatibility_pin = read_backend_pin()$backend,
    store = store, run_id = run_id, mode = mode, schedule_sha256 = schedule_sha,
    crosswalk_version = backend$schemas$live_occurrences,
    manifest_path = bundle$manifest_path, manifest_sha256 = bundle$manifest_sha256,
    manifest = manifest, export = export$data, run_status = export$run_status,
    incomplete_source = export$data$incomplete_source || export$run_status != "completed" ||
      !all(out$scientific$status %in% c("accepted", "tie"))
  )
  list(mapping_version = 1L, provenance = provenance, crosswalk = crosswalk,
       audit = list(results = out$result_audit, attempts = membership),
       scientific = out$scientific, model = out$model)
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

pairwise_live_companion <- function(bundle, name, schema) {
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
  lines <- pairwise_live_lines(file.path(bundle$run_directory, relative), artifact, entry[["rows"]], fail)
  records <- lapply(lines, pairwise_live_json)
  if (!all(vapply(records, backend_json_object, logical(1L)))) fail()
  records
}

pairwise_live_lines <- function(path, artifact, rows, fail) {
  size <- artifact[["byte_length"]]
  if (!pairwise_batch_count(size) || size >= .Machine$integer.max ||
      !pairwise_batch_count(rows) || !pairwise_sha256(artifact[["sha256"]])) fail()
  bytes <- pairwise_batch_read_bytes(path, size)
  if (length(bytes) != size || !pairwise_batch_matches_sha(bytes, artifact$sha256) ||
      any(bytes == as.raw(0L))) fail()
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  if (!validUTF8(text) || (nzchar(text) && !endsWith(text, "\n"))) fail()
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  if (length(lines) != rows) fail()
  lines
}

pairwise_live_occurrences <- function(rows, schedule, schema) {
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
    pair <- schedule[[i]]
    if (is.null(pair$repetition_index)) pair$repetition_index <- 0L
    if (is.null(pair$is_reversal)) pair$is_reversal <- FALSE
    if (!pairwise_batch_same(rows[[i]]$pair, pair, fields)) fail()
  }
  rows
}

pairwise_live_attempts <- function(physical, crosswalk, manifest, mode) {
  fail <- function() pairwise_live_import_error("physical attempt membership")
  request_ids <- vapply(crosswalk, `[[`, "", "request_uid")
  identities <- c("submission_id", "observation_id")
  usage_identity <- c("run_id", "request_uid", "attempt_id", identities)
  states <- c("prepared", "claimed", "submitting", "acknowledged", "response_saved",
              "normalized", "uncertain", "not_submitted", "errored", "cancelled")
  rows <- lapply(physical, function(attempt) {
    if (!identical(attempt[["schema_version"]], manifest$schema_version) ||
        !identical(attempt[["run_id"]], manifest$run_id) ||
        !pairwise_id(attempt[["request_uid"]]) || !pairwise_id(attempt[["attempt_id"]]) ||
        !pairwise_batch_count(attempt[["attempt_number"]]) || attempt$attempt_number < 1L ||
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

    i <- match(attempt$request_uid, request_ids)
    member <- attempt$members[[1L]]
    if (is.na(i) || !backend_json_object(member) ||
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

    tibble::tibble(
      pair_uid = crosswalk[[i]]$pair$pair_uid, task_id = member$task_id,
      request_uid = attempt$request_uid, attempt_id = attempt$attempt_id,
      attempt_number = attempt$attempt_number, attempt_state = attempt$attempt_state,
      certainty = if (is.null(certainty)) NA_character_ else certainty,
      authorization_id = if (is.null(auth)) NA_character_ else auth,
      result_seq = if (has_result) member$result_seq else NA_integer_,
      result_sha256 = if (has_result) member$result_sha256 else NA_character_,
      physical = list(attempt)
    )
  })
  empty <- tibble::tibble(pair_uid = character(), task_id = character(), request_uid = character(),
    attempt_id = character(), attempt_number = integer(), attempt_state = character(), certainty = character(),
    authorization_id = character(), result_seq = integer(), result_sha256 = character(), physical = list())
  attempts <- dplyr::bind_rows(c(list(empty), rows))
  # Both live routes bind each non-null ID to one physical attempt in this run.
  for (field in identities) {
    ids <- vapply(physical, function(attempt) {
      id <- attempt[[field]]
      if (is.null(id)) NA_character_ else id
    }, "")
    if (anyDuplicated(ids, incomparables = NA_character_)) fail()
  }
  sequences <- attempts$result_seq[!is.na(attempts$result_seq)]
  numbers <- split(attempts$attempt_number, attempts$request_uid)
  if (!setequal(names(numbers), request_ids) ||
      anyDuplicated(attempts$attempt_id) || anyDuplicated(sequences) ||
      (if (length(sequences)) max(sequences) else 0) != manifest$result_high_water_mark ||
      !all(vapply(numbers, function(x) all(sort(x) == seq_along(x)), logical(1L)))) fail()
  attempts
}

pairwise_live_results <- function(report, bundle, attempts, schema) {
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
  lines <- pairwise_live_lines(path, artifact, data$row_count, fail)
  results <- lapply(lines, pairwise_live_json)
  valid <- function(row) {
    backend_json_object(row) && identical(row[["schema_version"]], schema) &&
      identical(row[["task_kind"]], "pairwise") && identical(row[["mode"]], bundle$mode) &&
      identical(row[["run_id"]], manifest$run_id) &&
      identical(row[["manifest_sha256"]], manifest$source_manifest_sha256) &&
      pairwise_id(row[["attempt_id"]])
  }
  if (!all(vapply(results, valid, logical(1L)))) fail()
  indices <- match(vapply(results, `[[`, "", "attempt_id"), attempts$attempt_id)
  if (anyNA(indices) || anyDuplicated(indices) ||
      !setequal(indices, which(!is.na(attempts$result_seq)))) fail()
  for (i in seq_along(results)) {
    row <- results[[i]]
    attempt <- attempts[indices[i], ]
    if (!pairwise_batch_same(row, attempt, c("request_uid", "task_id", "pair_uid")) ||
        !identical(pairwise_live_result_sha(lines[i], row, fail), attempt$result_sha256)) fail()
    if (!pairwise_live_terminal_result(row, attempt$physical[[1L]])) {
      pairwise_live_import_error("terminal result evidence")
    }
  }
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
