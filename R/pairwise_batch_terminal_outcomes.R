pairwise_read_terminal_outcomes <- function(backend, ref, cut, manifest) {
  fail <- function() pairwise_batch_import_error("screened terminal outcomes")
  provider <- switch(as.character(manifest$schema_version),
    `2` = "openai", `3` = "anthropic", `5` = "gemini", NULL)
  if (is.null(provider) || !identical(manifest$run_id, ref$run_id) ||
      !identical(manifest$bundle_id, cut$bundle_id) ||
      !identical(manifest$cut$source_manifest_sha256, ref$source_manifest_sha256)) fail()

  pairwise_batch_outside_store(pairwise_base_dir(tempdir()), ref$store, "tempdir")
  scratch <- pairwise_tempdir()
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  directory <- pairwise_base_dir(scratch)
  args <- c(pairwise_native_batch_args(ref),
    paste0("--source-manifest-sha256=", ref$source_manifest_sha256),
    paste0("--bundle-id=", cut$bundle_id),
    paste0("--audit-manifest-sha256=", cut$audit_manifest_sha256),
    paste0("--destination=", directory))
  report <- pairwise_batch_query(backend, c("batch", "terminal-outcomes"), args,
                                 ref$run_id, timeout = 600, envelope_command = "batch")
  data <- report$data
  if (!is.null(report$run_status) || !identical(data$terminal_outcomes_version, 1L) ||
      !identical(data$row_schema, "batch-terminal-outcome-v1") ||
      !identical(data$provider, provider) || !identical(data$bundle_id, cut$bundle_id) ||
      !identical(data$audit_manifest_sha256, cut$audit_manifest_sha256) ||
      !pairwise_batch_json_same(data$cut, manifest$cut) ||
      !pairwise_batch_count(data$row_count) || data$row_count > 1000000L) fail()

  artifact <- data$file
  if (!backend_json_object(artifact) || !identical(artifact$schema_version, 1L) ||
      !identical(artifact$media_type, "application/x-ndjson") ||
      !pairwise_sha256(artifact$sha256) || !pairwise_batch_count(artifact$byte_length) ||
      artifact$byte_length > 512L * 1024L * 1024L ||
      data$row_count > artifact$byte_length) fail()
  sha <- artifact$sha256
  relative <- paste0("objects/", substr(sha, 1L, 2L), "/", sha)
  path <- paste0(directory, "/", relative)
  reported <- report$artifacts[["terminal_outcomes"]]
  if (!identical(artifact$relative_path, relative) || !pairwise_string(reported) ||
      !identical(pairwise_path(reported, "terminal_outcomes"), path) ||
      !identical(pairwise_saved_run_real_path(path), path)) fail()

  snapshot <- file(open = "w+b")
  on.exit(close(snapshot), add = TRUE)
  rows <- pairwise_batch_read_audit_file(path, artifact, data$row_count, snapshot, fail,
    project = function(row) pairwise_check_terminal_outcome(row, provider, fail),
    archive = TRUE, line_limit = 4095L)
  list(provider = provider, rows = rows)
}

pairwise_check_terminal_outcome <- function(row, provider, fail) {
  fields <- c("schema_version", "request_uid", "attempt_id", "member_key", "outcome", "provider_code",
              "provider_reason", "provider_message", "judgmentllm_diagnostic")
  if (!backend_json_object(row) || !setequal(names(row), fields) ||
      !identical(row$schema_version, 1L) ||
      !pairwise_id(row$request_uid) || !pairwise_id(row$attempt_id) ||
      !pairwise_sha256(row$member_key) || !pairwise_string(row$outcome) ||
      !row$outcome %in% c("provider_error", "expired", "cancelled") ||
      !is.null(row$provider_message)) fail()
  code <- row$provider_code
  valid_code <- switch(provider,
    openai = is.character(code) && isTRUE(code %in% c("batch_expired", "invalid_json_line")),
    anthropic = is.character(code) && isTRUE(code %in% c("api_error", "invalid_request_error")),
    gemini = is.integer(code) && isTRUE(code %in% 1:16))
  reason <- row$provider_reason
  diagnostic <- if (identical(code, 13L)) "INTERNAL (13)" else if (identical(code, 14L)) "UNAVAILABLE (14)"
  if ((!is.null(code) && !valid_code) ||
      (!is.null(reason) && !(provider == "anthropic" && pairwise_string(reason) &&
        reason %in% c("errored", "expired", "canceled"))) ||
      !identical(row$judgmentllm_diagnostic, diagnostic)) fail()
  row
}

pairwise_join_terminal_outcomes <- function(attempts, links, evidence) {
  fail <- function() pairwise_batch_import_error("screened terminal outcome identities")
  rows <- evidence$rows
  ids <- vapply(rows, `[[`, "", "attempt_id")
  position <- match(ids, attempts$attempt_id)
  original <- links[position]
  if (anyNA(position) || anyDuplicated(ids) || !all(attempts$attempt_number[position] == 1L) ||
      !identical(vapply(original, `[[`, "", "attempt_id"), ids) ||
      !identical(vapply(rows, `[[`, "", "request_uid"), attempts$request_uid[position]) ||
      !identical(vapply(rows, `[[`, "", "member_key"), vapply(original, `[[`, "", "member_key"))) fail()

  fields <- c(terminal_outcome = "outcome", provider_code = "provider_code",
    provider_reason = "provider_reason", provider_message = "provider_message",
    judgmentllm_diagnostic = "judgmentllm_diagnostic")
  for (field in names(fields)) {
    missing <- if (field == "provider_code" && evidence$provider == "gemini") NA_integer_ else NA_character_
    values <- rep(missing, nrow(attempts))
    values[position] <- vapply(rows, function(row) row[[fields[[field]]]] %||% missing, missing)
    attempts[[field]] <- values
  }
  attempts
}
