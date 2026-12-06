#' Replay a sealed comparative Batch research export offline
#'
#' @param path Directory written by [import_pairwise_batch_results()] with
#'   `research_dir` set. The directory can be moved as a unit.
#' @param manifest_sha256 SHA-256 from the original import's `research_export`
#'   reference. Retain this digest separately from the export.
#' @return The saved mapping version, public provenance, crosswalk, audit,
#'   scientific and model views, and `bt_data` containing the exact frozen
#'   output of [build_bt_data()]. The model table identifies the criterion
#'   and selected attempt corresponding to each binary row.
#' @details Research export version 1 contains `manifest.json`, the original
#'   public results, members, jobs and controls JSONL companions, and
#'   `scientific.rds` with the accepted R views and binary inputs.
#'   The manifest preserves the public audit cut identity and original file
#'   commitments. Export captures the companions from the bytes checked during
#'   import. It omits local store and manifest paths, source files, and private
#'   backend artifacts. Treat public result records according to their content.
#'
#'   Replay checks the manifest against the separately retained digest and
#'   verifies all four companions and the R snapshot. Replay uses the fs package
#'   to require regular, non-symlink archive members before opening them. It
#'   restores frozen selections, missing and failed outcomes, and binary inputs
#'   from the export. Use the digest from the trusted import even when the file
#'   has been moved. Each companion and the R snapshot are limited to 64 MiB, and
#'   the manifest to 8 MiB. Publication requires a local filesystem with
#'   hard-link support.
#' @seealso [build_bt_data()]
#' @family installed backend
#' @export
replay_pairwise_batch_results <- function(path, manifest_sha256) {
  path <- pairwise_path(path, "path")
  if (!pairwise_sha256(manifest_sha256)) pairwise_batch_research_error("manifest seal")
  require_backend_package("fs")
  bytes <- pairwise_batch_read_bytes(file.path(path, "manifest.json"), pairwise_batch_manifest_limit)
  if (length(bytes) > pairwise_batch_manifest_limit ||
      !pairwise_batch_matches_sha(bytes, manifest_sha256) || any(bytes == as.raw(0L))) {
    pairwise_batch_research_error("manifest seal")
  }
  json <- rawToChar(bytes)
  Encoding(json) <- "UTF-8"
  manifest <- if (validUTF8(json)) tryCatch(jsonlite::parse_json(json), error = function(e) NULL)
  if (!backend_json_object(manifest) ||
      !identical(manifest[["kind"]], "pairwise_batch_research") ||
      !identical(manifest[["schema_version"]], 1L) ||
      !identical(manifest[["mapping_version"]], 1L)) pairwise_batch_research_error("manifest format")

  provenance <- manifest[["provenance"]]
  if (!backend_json_object(provenance)) pairwise_batch_research_error("public cut identity")
  cut <- provenance[["manifest"]]
  if (!backend_json_object(cut) || !pairwise_batch_array(cut[["files"]]) ||
      !identical(cut[["kind"]], "native_batch_audit") ||
      !pairwise_id(provenance[["run_id"]]) || !identical(cut[["run_id"]], provenance$run_id) ||
      !pairwise_sha256(cut[["bundle_id"]])) pairwise_batch_research_error("public cut identity")

  bundle <- list(manifest = cut, research_dir = path)
  records <- pairwise_batch_jsonl(bundle, "results.jsonl")
  members <- pairwise_batch_jsonl(bundle, "members.jsonl")
  jobs <- pairwise_batch_jsonl(bundle, "jobs.jsonl")
  controls <- pairwise_batch_jsonl(bundle, "controls.jsonl")
  saved <- pairwise_batch_read_snapshot(path, manifest[["snapshot"]], length(records))
  saved$result_audit$record <- records
  list(mapping_version = manifest$mapping_version, provenance = provenance, crosswalk = saved$crosswalk,
       audit = list(results = saved$result_audit, members = members, jobs = jobs, controls = controls),
       scientific = saved$scientific, model = saved$model, bt_data = saved$bt_data)
}

pairwise_batch_research_limit <- 64L * 1024L * 1024L
pairwise_batch_manifest_limit <- 8L * 1024L * 1024L

pairwise_batch_research_error <- function(part) {
  stop(errorCondition(
    sprintf("Could not verify the pairwise Batch research export %s.", part),
    class = "pairwisellm_unverified_batch_research"
  ))
}

pairwise_batch_read_bytes <- function(path, limit, archive = TRUE) {
  path <- pairwise_os_path(path)
  tryCatch({
    regular <- if (archive) backend_file_type(path) == "file" else utils::file_test("-f", path)
    if (isTRUE(regular)) readBin(path, "raw", n = limit + 1)
  }, warning = function(w) NULL, error = function(e) NULL)
}

pairwise_batch_matches_sha <- function(bytes, sha256) {
  !is.null(bytes) && identical(paste0(openssl::sha256(bytes)), sha256)
}

pairwise_batch_publish_research <- function(imported, path) {
  provenance <- imported$provenance
  provenance[c("store", "manifest_path")] <- NULL
  result_audit <- imported$audit$results[c("attempt_id", "disposition")]
  snapshot <- list(crosswalk = imported$crosswalk, result_audit = result_audit,
                   scientific = imported$scientific, model = imported$model,
                   bt_data = build_bt_data(imported$model))
  bytes <- serialize(snapshot, NULL, version = 3L)
  if (length(bytes) > pairwise_batch_research_limit) pairwise_batch_research_error("snapshot size")
  pairwise_write_file(file.path(path, "scientific.rds"), function(con) writeBin(bytes, con))
  manifest <- list(kind = "pairwise_batch_research", schema_version = 1L,
                   mapping_version = imported$mapping_version, provenance = provenance,
                   snapshot = list(sha256 = paste0(openssl::sha256(bytes)), byte_length = length(bytes)))
  bytes <- charToRaw(pairwise_jsonl_line(manifest))
  if (length(bytes) > pairwise_batch_manifest_limit) pairwise_batch_research_error("manifest size")
  seal <- paste0(openssl::sha256(bytes))
  # The final exclusive file publication commits the directory.
  pairwise_write_file(file.path(path, "manifest.json"), function(con) writeBin(bytes, con))
  list(path = path, manifest_sha256 = seal)
}

pairwise_batch_read_snapshot <- function(path, snapshot, result_rows) {
  if (!backend_json_object(snapshot) || !pairwise_sha256(snapshot[["sha256"]]) ||
      !pairwise_batch_count(snapshot[["byte_length"]]) ||
      snapshot$byte_length > pairwise_batch_research_limit) pairwise_batch_research_error("snapshot")
  bytes <- pairwise_batch_read_bytes(file.path(path, "scientific.rds"), snapshot$byte_length)
  if (length(bytes) != snapshot$byte_length || !pairwise_batch_matches_sha(bytes, snapshot$sha256)) {
    pairwise_batch_research_error("snapshot")
  }
  saved <- tryCatch(unserialize(bytes), warning = function(w) NULL, error = function(e) NULL)
  if (!is.list(saved) || !pairwise_batch_array(saved[["crosswalk"]]) ||
      !is.data.frame(saved[["scientific"]]) || !is.data.frame(saved[["model"]]) ||
      !is.data.frame(saved[["bt_data"]]) || nrow(saved$bt_data) != nrow(saved$model) ||
      !is.data.frame(saved[["result_audit"]]) || nrow(saved$result_audit) != result_rows ||
      !identical(names(saved$result_audit), c("attempt_id", "disposition"))) {
    pairwise_batch_research_error("snapshot format")
  }
  saved
}
