pairwise_batch_crosswalk_fields <- c(
  "pair_uid", "pair_id", "trait_id", "original_order", "presented_order",
  "task_id", "request_uid", "attempt_id", "attempt_number", "shard_id", "member_key"
)

pairwise_batch_file_crosswalk <- function(backend, args, run_id, directory, seal,
                                          audit_manifest = NULL,
                                          error = pairwise_batch_import_error,
                                          destination = NULL, timeout = 30, execution_deadline = NULL,
                                          on_progress = NULL) {
  fail <- function() error("sealed schedule and crosswalk file")
  args <- c(args, "--file")
  if (!is.null(audit_manifest)) args <- c(args, paste0("--bundle-id=", audit_manifest$bundle_id))
  # Long Windows catalog paths can exceed R's file metadata limit. Ask the
  # backend to write the same checked crosswalk in private temporary storage.
  object_suffix <- paste0("/objects/xx/", strrep("0", 64L))
  if (is.null(destination) && .Platform$OS.type == "windows" &&
      nchar(paste0(directory, object_suffix), type = "bytes") >= 260L) {
    staging <- pairwise_tempdir()
    on.exit(unlink(staging, recursive = TRUE), add = TRUE)
    destination <- pairwise_base_dir(staging)
  }
  if (!is.null(destination)) args <- c(args, paste0("--destination=", destination))
  report <- pairwise_batch_query(backend, c("batch", "crosswalk"), args, run_id, error,
                                 timeout = timeout, execution_deadline = execution_deadline,
                                 wait_callback = if (!is.null(on_progress)) function() on_progress())
  data <- report$data
  schemas <- backend$schemas
  pairwise_check_batch_crosswalk_descriptor(data, seal, fail,
    schemas$batch_crosswalk_file, schemas$batch_crosswalk_row)
  if (is.null(audit_manifest)) {
    if (!is.null(data$audit)) fail()
  } else {
    pairwise_verify_batch_crosswalk_audit(data, directory, audit_manifest, fail)
  }
  pairwise_batch_crosswalk_rows(data, destination %||% directory,
                                 report$artifacts[["crosswalk"]], schemas, fail, execution_deadline,
                                 on_progress)
}

pairwise_batch_crosswalk_rows <- function(data, directory, reported, schemas, fail,
                                          execution_deadline = NULL, on_progress = NULL) {
  artifact <- data$file
  path <- paste0(directory, "/", artifact$relative_path)
  if (!pairwise_string(reported) || !identical(pairwise_path(reported, "crosswalk"), path)) fail()
  rows <- pairwise_read_batch_crosswalk(path, artifact, data$row_count, fail,
                                        execution_deadline = execution_deadline,
                                        on_progress = on_progress)
  list(crosswalk_version = schemas$batch_crosswalk, presentation_version = data$presentation_version,
       source_manifest_sha256 = data$source_manifest_sha256, rows = rows, descriptor = data, path = path)
}

pairwise_check_batch_crosswalk_descriptor <- function(data, seal, fail, file_version = 1L,
                                                       row_schema = "batch-occurrence-link-v1") {
  if (!is.list(data)) fail()
  artifact <- data[["file"]]
  if (!setequal(names(data), c("crosswalk_file_version", "row_schema", "source_manifest_sha256",
                             "presentation_version", "row_count", "file", "audit")) ||
      !identical(data$crosswalk_file_version, file_version) ||
      !identical(data$row_schema, row_schema) ||
      !identical(data$source_manifest_sha256, seal) ||
      !is.integer(data$presentation_version) || length(data$presentation_version) != 1L ||
      !data$presentation_version %in% 1:2 || !pairwise_batch_count(data$row_count) ||
      !backend_json_object(artifact) || !identical(artifact[["schema_version"]], 1L) ||
      !identical(artifact[["media_type"]], "application/x-ndjson") ||
      !pairwise_sha256(artifact[["sha256"]]) || !pairwise_batch_count(artifact[["byte_length"]]) ||
      data$row_count > artifact$byte_length) fail()
  digest <- artifact$sha256
  relative <- paste0("objects/", substr(digest, 1L, 2L), "/", digest)
  if (!identical(artifact[["relative_path"]], relative)) fail()
}

pairwise_check_batch_crosswalk_audit <- function(data, manifest, fail) {
  audit <- data[["audit"]]
  members <- Filter(function(file) backend_json_object(file) && identical(file[["name"]], "members.jsonl"),
                    manifest$files)
  if (!backend_json_object(audit) || !identical(audit[["schema_version"]], 1L) ||
      !identical(audit[["bundle_id"]], manifest$bundle_id) ||
      !pairwise_batch_json_same(audit[["cut"]], manifest$cut) ||
      !pairwise_sha256(audit[["manifest_sha256"]]) || length(members) != 1L ||
      !isTRUE(data$row_count == members[[1L]][["rows"]])) fail()
}

pairwise_verify_batch_crosswalk_audit <- function(data, directory, manifest, fail) {
  pairwise_check_batch_crosswalk_audit(data, manifest, fail)
  path <- paste0(directory, "/batch/audits/", manifest$bundle_id, ".json")
  limit <- pairwise_batch_manifest_limit
  bytes <- pairwise_batch_read_bytes(path, limit)
  if (!length(bytes) || length(bytes) > limit || any(bytes == as.raw(0L)) ||
      !pairwise_batch_matches_sha(bytes, data$audit$manifest_sha256)) fail()
  json <- rawToChar(bytes)
  Encoding(json) <- "UTF-8"
  if (!validUTF8(json)) fail()
  saved <- tryCatch(jsonlite::parse_json(json), error = function(e) NULL)
  if (!pairwise_batch_json_same(saved, manifest)) fail()
}

# JSON object key order can differ between canonical files and CLI output.
pairwise_batch_json_same <- function(x, y) {
  if (!is.list(x) || !is.list(y)) return(identical(x, y))
  if (length(x) != length(y)) return(FALSE)
  if (!is.null(names(y))) {
    if (!backend_json_object(x) || !backend_json_object(y) || !setequal(names(x), names(y))) return(FALSE)
    x <- x[names(y)]
  } else if (!is.null(names(x))) return(FALSE)
  all(vapply(seq_along(y), function(i) pairwise_batch_json_same(x[[i]], y[[i]]), logical(1L)))
}

pairwise_read_batch_crosswalk <- function(path, artifact, row_count, fail, project = identity,
                                          archive = FALSE, execution_deadline = NULL,
                                          on_progress = NULL) {
  os_path <- pairwise_os_path(path)
  if (!archive) {
    resolved <- tryCatch(normalizePath(os_path, winslash = "/", mustWork = TRUE),
                         warning = function(w) NULL, error = function(e) NULL)
    if (!identical(pairwise_path_utf8(resolved), path)) fail()
  }
  if (!isTRUE(backend_file_type(os_path) == "file") ||
      !isTRUE(file.size(os_path) == artifact$byte_length)) fail()
  # Hash and decode the same bytes, even if the original file is replaced
  # during the read. The scratch connection is private and removed on close.
  input <- file(os_path, "rb")
  on.exit(close(input), add = TRUE)
  snapshot <- file(open = "w+b")
  on.exit(close(snapshot), add = TRUE)
  remaining <- artifact$byte_length
  newlines <- 0
  last <- as.raw(10L)
  while (remaining > 0) {
    pairwise_check_execution_deadline(execution_deadline)
    if (!is.null(on_progress)) on_progress()
    bytes <- readBin(input, "raw", n = min(remaining, 256L * 1024L))
    if (!length(bytes) || any(bytes == as.raw(0L) | bytes == as.raw(13L))) fail()
    if (remaining == artifact$byte_length &&
        identical(utils::head(bytes, 3L), as.raw(c(239L, 187L, 191L)))) fail()
    writeBin(bytes, snapshot)
    remaining <- remaining - length(bytes)
    newlines <- newlines + sum(bytes == as.raw(10L))
    last <- bytes[length(bytes)]
  }
  if (length(readBin(input, "raw", n = 1L)) || last != as.raw(10L) || newlines != row_count) fail()
  seek(snapshot, 0, rw = "read")
  if (!identical(paste0(openssl::sha256(snapshot)), artifact$sha256)) fail()
  seek(snapshot, 0, rw = "read")

  rows <- vector("list", row_count)
  offset <- 0
  fields <- pairwise_batch_crosswalk_fields
  page_rows <- if (archive) 1L else 256L
  while (offset < row_count) {
    pairwise_check_execution_deadline(execution_deadline)
    if (!is.null(on_progress)) on_progress()
    lines <- readLines(snapshot, n = page_rows, encoding = "UTF-8")
    if (!length(lines) || any(!validUTF8(lines))) fail()
    page <- lapply(lines, function(line) {
      row <- tryCatch(jsonlite::parse_json(line), error = function(e) NULL)
      if (!backend_json_object(row) || !setequal(names(row), fields)) fail()
      project(row[fields])
    })
    rows[offset + seq_along(page)] <- page
    offset <- offset + length(page)
  }
  rows
}
