#' Replay a sealed comparative Batch research export offline
#'
#' @param path Directory written by [import_pairwise_batch_results()] with
#'   `research_dir` set. The directory can be moved as a unit.
#' @param manifest_sha256 SHA-256 from the original import's `research_export`
#'   reference. Retain this digest separately from the export.
#' @param include_audit Include the full public audit records (the default).
#'   Set to `FALSE` to omit the audit view. For versions 2 and 3, this retains only
#'   audit fields needed to verify the frozen scientific inputs during replay.
#' @return The saved mapping version, public provenance, crosswalk, audit,
#'   scientific and model views, and `bt_data` containing the exact frozen
#'   output of [build_bt_data()]. The model table identifies the criterion
#'   and selected attempt corresponding to each binary row.
#' @details A research export contains `manifest.json`, the original
#'   public results, members, jobs and controls JSONL companions, and
#'   `scientific.rds` with the accepted R views and binary inputs.
#'   The manifest preserves the public audit cut identity and original file
#'   commitments. Export captures the companions from the bytes checked during
#'   import. It omits local store and manifest paths, source files, and private
#'   backend artifacts. Treat public result records according to their content.
#'   Version 3 requires the verified public named-cut descriptor and
#'   `crosswalk.jsonl` for offline verification of attempt ordinals.
#'
#'   Replay checks the manifest against the separately retained digest and
#'   verifies all four companions and the R snapshot. Replay uses the fs package
#'   to require regular, non-symlink archive members before opening them. It
#'   restores frozen selections, missing and failed outcomes, and binary inputs
#'   from the export. Use the digest from the trusted import even when the file
#'   has been moved. Exports with companions and snapshot up to 64 MiB use
#'   version 1. A larger companion uses version 2. A larger snapshot uses
#'   version 3 with independently serialized pages of up to 8 MiB. Versions
#'   2 and 3 also commit the snapshot row counts and check the frozen views
#'   against the verified audit and schedule. Research export and replay
#'   allow up to 8 MiB per JSONL line in a companion above 64 MiB.
#'   Verification uses fixed-size byte reads and local scratch space.
#'   Version 3 checks the frozen views a page at a time. The schedule,
#'   crosswalk, audit indices and returned views still occupy memory.
#'   The manifest is limited to 8 MiB. Publication requires a local filesystem
#'   with hard-link support.
#' @seealso [build_bt_data()]
#' @family installed backend
#' @export
replay_pairwise_batch_results <- function(path, manifest_sha256, include_audit = TRUE) {
  path <- pairwise_path(path, "path")
  include_audit <- pairwise_value(include_audit, "logical", "include_audit")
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
  version <- if (backend_json_object(manifest)) manifest[["schema_version"]]
  if (!backend_json_object(manifest) ||
      !identical(manifest[["kind"]], "pairwise_batch_research") ||
      !any(vapply(1:3, identical, logical(1L), version)) ||
      !identical(manifest[["mapping_version"]], 1L)) pairwise_batch_research_error("manifest format")

  provenance <- manifest[["provenance"]]
  if (!backend_json_object(provenance)) pairwise_batch_research_error("public cut identity")
  cut <- provenance[["manifest"]]
  if (!backend_json_object(cut) || !pairwise_batch_array(cut[["files"]]) ||
      !identical(cut[["kind"]], "native_batch_audit") ||
      !pairwise_id(provenance[["run_id"]]) || !identical(cut[["run_id"]], provenance$run_id) ||
      !pairwise_sha256(cut[["bundle_id"]])) pairwise_batch_research_error("public cut identity")

  bundle <- list(manifest = cut, research_dir = path, research_version = version)
  companions <- c("results", "members", "jobs", "controls")
  audit <- stats::setNames(lapply(companions, function(name) {
    project <- if (include_audit) identity else function(row) {
      if (version >= 2L) pairwise_batch_project_audit(row, name) else NULL
    }
    pairwise_batch_jsonl(bundle, paste0(name, ".jsonl"), project = project)
  }), companions)
  saved <- pairwise_batch_read_snapshot(path, manifest[["snapshot"]], audit, provenance, version)
  if (version == 2L) pairwise_batch_verify_replay(saved, audit, provenance)
  out <- list(mapping_version = manifest$mapping_version, provenance = provenance,
              crosswalk = saved$crosswalk)
  if (include_audit) {
    saved$result_audit$record <- audit$results
    audit$results <- saved$result_audit
    out$audit <- audit
  }
  c(out, saved[c("scientific", "model", "bt_data")])
}

pairwise_batch_research_limit <- 64L * 1024L * 1024L
pairwise_batch_manifest_limit <- 8L * 1024L * 1024L
pairwise_batch_large_line_limit <- 8L * 1024L * 1024L
pairwise_batch_io_block <- 256L * 1024L
pairwise_batch_snapshot_page_bytes <- 8L * 1024L * 1024L
pairwise_batch_snapshot_page_rows <- 1024L
pairwise_batch_snapshot_sections <- c("crosswalk", "result_audit", "scientific", "model", "bt_data")

pairwise_batch_research_error <- function(part) {
  stop(errorCondition(
    sprintf("Could not verify the pairwise Batch research export %s.", part),
    class = "pairwisellm_unverified_batch_research"
  ))
}

pairwise_batch_read_bytes <- function(path, limit, archive = TRUE) {
  path <- pairwise_os_path(path)
  tryCatch({
    native <- windows_retained_path(path)
    regular <- if (archive || !identical(native, path)) {
      backend_file_type(path) == "file"
    } else utils::file_test("-f", path)
    if (isTRUE(regular)) readBin(native, "raw", n = limit + 1)
  }, warning = function(w) NULL, error = function(e) NULL)
}

pairwise_batch_matches_sha <- function(bytes, sha256) {
  !is.null(bytes) && identical(paste0(openssl::sha256(bytes)), sha256)
}

pairwise_batch_copy_verified <- function(path, artifact, snapshot, fail, inspect = identity,
                                         archive = TRUE) {
  path <- pairwise_os_path(path)
  ok <- tryCatch({
    native <- windows_retained_path(path)
    regular <- if (archive || !identical(native, path)) {
      backend_file_type(path) == "file"
    } else utils::file_test("-f", path)
    if (!isTRUE(regular) || !isTRUE(file.size(native) == artifact$byte_length)) fail()
    con <- file(native, "rb")
    on.exit(close(con))
    pairwise_batch_copy_bytes(con, snapshot, artifact$byte_length, fail, inspect)
    if (length(readBin(con, "raw", n = 1L))) fail()
    seek(snapshot, 0, rw = "read")
    identical(paste0(openssl::sha256(snapshot)), artifact$sha256)
  }, warning = function(w) FALSE, error = function(e) {
    if (inherits(e, "pairwisellm_execution_deadline")) stop(e)
    FALSE
  })
  if (!isTRUE(ok)) fail()
  seek(snapshot, 0, rw = "read")
}

pairwise_batch_copy_bytes <- function(from, to, remaining, fail, inspect = identity) {
  while (remaining > 0) {
    bytes <- readBin(from, "raw", n = min(remaining, pairwise_batch_io_block))
    if (!length(bytes)) fail()
    inspect(bytes)
    writeBin(bytes, to)
    remaining <- remaining - length(bytes)
  }
}

pairwise_batch_read_audit_file <- function(path, artifact, rows, snapshot, fail, project, archive,
                                          line_limit, on_rows = NULL) {
  pairwise_batch_verify_jsonl(path, artifact, rows, snapshot, fail, archive, line_limit)
  pairwise_batch_scan_jsonl(snapshot, rows, fail, function(text) {
    value <- if (validUTF8(text)) tryCatch(jsonlite::parse_json(text), error = function(e) NULL)
    project(if (backend_json_object(value)) value else text)
  }, on_rows = on_rows)
}

pairwise_batch_verify_jsonl <- function(path, artifact, rows, snapshot, fail, archive, line_limit,
                                        on_rows = NULL) {
  counted <- 0
  pending <- 0
  inspect <- function(bytes) {
    if (any(bytes == as.raw(0L))) fail()
    ends <- which(bytes == as.raw(10L))
    if (length(ends)) {
      if (any(diff(c(-pending, ends)) - 1 > line_limit)) fail()
      counted <<- counted + length(ends)
      pending <<- length(bytes) - ends[length(ends)]
    } else {
      pending <<- pending + length(bytes)
    }
    if (pending > line_limit || counted > rows) fail()
    if (!is.null(on_rows)) on_rows(counted, rows)
  }
  pairwise_batch_copy_verified(path, artifact, snapshot, fail, inspect, archive)
  if (pending != 0 || counted != rows) fail()
}

pairwise_batch_scan_jsonl <- function(snapshot, rows, fail, project_line, on_rows = NULL) {
  # Slice the authenticated bytes at LF only. In particular, preserve the
  # literal bytes of malformed audit records as the V1 reader did.
  records <- vector("list", rows)
  fragments <- list()
  offset <- 0
  repeat {
    bytes <- readBin(snapshot, "raw", n = pairwise_batch_io_block)
    if (!length(bytes)) break
    start <- 1L
    for (end in which(bytes == as.raw(10L))) {
      line <- bytes[seq.int(start, length.out = end - start)]
      if (length(fragments)) {
        line <- do.call(c, c(fragments, list(line)))
        fragments <- list()
      }
      text <- rawToChar(line)
      Encoding(text) <- "UTF-8"
      offset <- offset + 1
      records[offset] <- list(project_line(text))
      start <- end + 1L
    }
    if (start <= length(bytes)) fragments <- c(fragments, list(bytes[start:length(bytes)]))
    if (!is.null(on_rows)) on_rows(offset, rows)
  }
  if (offset != rows || length(fragments)) fail()
  records
}

pairwise_batch_publish_research <- function(imported, path, crosswalk) {
  provenance <- imported$provenance
  provenance[c("store", "manifest_path")] <- NULL
  result_audit <- imported$audit$results[c("attempt_id", "disposition")]
  snapshot <- list(crosswalk = imported$crosswalk, result_audit = result_audit,
                   scientific = imported$scientific, model = imported$model,
                   bt_data = build_bt_data(imported$model))
  snapshot_path <- file.path(path, "scientific.rds")
  paged <- FALSE
  pairwise_write_file(snapshot_path, function(con) {
    # Measure the exact legacy stream on disk so both older formats retain
    # their bytes, including when only a companion exceeds the threshold.
    serialize(snapshot, con, version = 3L)
    paged <<- seek(con, rw = "write") > pairwise_batch_research_limit
    if (paged) {
      seek(con, 0, rw = "write")
      truncate(con)
      pairwise_batch_write_snapshot_pages(con, snapshot)
    }
  })
  con <- file(pairwise_os_path(snapshot_path), "rb")
  on.exit(close(con))
  commitment <- list(sha256 = paste0(openssl::sha256(con)),
                     byte_length = file.size(pairwise_os_path(snapshot_path)))
  if (!pairwise_batch_count(commitment$byte_length) || commitment$byte_length >= 2^53) {
    pairwise_batch_research_error("snapshot size")
  }
  companions <- c("results.jsonl", "members.jsonl", "jobs.jsonl", "controls.jsonl")
  files <- Filter(function(x) backend_json_object(x) && x[["name"]] %in% companions,
                  provenance$manifest$files)
  sizes <- vapply(files, function(x) x$artifact$byte_length, 0)
  version <- if (paged) 3L else if (any(sizes > pairwise_batch_research_limit)) 2L else 1L
  if (version >= 2L) {
    commitment$rows <- lapply(snapshot, NROW)
  } else {
    # Preserve the V1 JSON integer and the resulting manifest seal.
    commitment$byte_length <- as.integer(commitment$byte_length)
  }
  if (version == 3L) {
    pairwise_batch_archive_crosswalk(path, crosswalk)
    commitment$named_crosswalk <- crosswalk$descriptor
  }
  manifest <- list(kind = "pairwise_batch_research", schema_version = version,
                   mapping_version = imported$mapping_version, provenance = provenance,
                   snapshot = commitment)
  bytes <- charToRaw(pairwise_jsonl_line(manifest))
  if (length(bytes) > pairwise_batch_manifest_limit) pairwise_batch_research_error("manifest size")
  seal <- paste0(openssl::sha256(bytes))
  # The final exclusive file publication commits the directory.
  pairwise_write_file(file.path(path, "manifest.json"), function(con) writeBin(bytes, con))
  list(path = path, manifest_sha256 = seal)
}

pairwise_batch_archive_crosswalk <- function(path, crosswalk) {
  fail <- function() pairwise_batch_research_error("named crosswalk")
  target <- pairwise_os_path(file.path(path, "crosswalk.jsonl"))
  con <- file(target, "w+b")
  on.exit(close(con))
  pairwise_batch_copy_verified(crosswalk$path, crosswalk$descriptor$file, con, fail)
  if (!isTRUE(Sys.chmod(target, "0600", use_umask = FALSE))) fail()
}

pairwise_batch_read_snapshot <- function(path, snapshot, audit, provenance, version) {
  fail <- function() pairwise_batch_research_error("snapshot")
  if (!backend_json_object(snapshot) || !pairwise_sha256(snapshot[["sha256"]]) ||
      !pairwise_batch_count(snapshot[["byte_length"]]) ||
      snapshot$byte_length >= 2^53 ||
      (version == 1L && snapshot$byte_length > pairwise_batch_research_limit)) fail()
  con <- file(open = "w+b")
  on.exit(close(con))
  pairwise_batch_copy_verified(file.path(path, "scientific.rds"), snapshot, con, fail)
  if (version == 3L) return(pairwise_batch_replay_snapshot_pages(con, snapshot, audit, provenance, path))
  saved <- tryCatch(unserialize(con), warning = function(w) NULL, error = function(e) NULL)
  if (!is.list(saved) || !pairwise_batch_array(saved[["crosswalk"]]) ||
      !is.data.frame(saved[["scientific"]]) || !is.data.frame(saved[["model"]]) ||
      !is.data.frame(saved[["bt_data"]]) || nrow(saved$bt_data) != nrow(saved$model) ||
      !is.data.frame(saved[["result_audit"]]) || nrow(saved$result_audit) != length(audit$results) ||
      !identical(names(saved$result_audit), c("attempt_id", "disposition"))) {
    pairwise_batch_research_error("snapshot format")
  }
  if (version == 2L && (length(readBin(con, "raw", n = 1L)) ||
      !pairwise_batch_json_same(snapshot[["rows"]], lapply(saved, NROW)))) fail()
  saved
}

pairwise_batch_snapshot_slice <- function(section, rows) {
  if (!is.data.frame(section)) return(section[rows])
  pairwise_batch_restore_column_attributes(section[rows, , drop = FALSE], section)
}

pairwise_batch_write_snapshot_pages <- function(con, snapshot) {
  scratch <- file(open = "w+b")
  on.exit(close(scratch))
  fail <- function() pairwise_batch_research_error("snapshot page size")
  for (section in seq_along(snapshot)) {
    data <- snapshot[[section]]
    total <- NROW(data)
    if (total > .Machine$integer.max) pairwise_batch_research_error("snapshot row count")
    offset <- 0L
    repeat {
      count <- min(pairwise_batch_snapshot_page_rows, total - offset)
      repeat {
        seek(scratch, 0, rw = "write")
        truncate(scratch)
        serialize(pairwise_batch_snapshot_slice(data, seq_len(count) + offset),
                  scratch, version = 3L)
        size <- seek(scratch, rw = "write")
        if (size <= pairwise_batch_snapshot_page_bytes) break
        if (count <= 1L) fail()
        count <- count %/% 2L
      }
      # Each frame has a section, zero-based row offset, row count and byte
      # length, all signed 32-bit integers in network byte order.
      writeBin(as.integer(c(section, offset, count, size)), con, size = 4L, endian = "big")
      seek(scratch, 0, rw = "read")
      pairwise_batch_copy_bytes(scratch, con, size, fail)
      offset <- offset + count
      if (offset == total) break
    }
  }
}

pairwise_batch_read_snapshot_page <- function(bytes) {
  # XDR magic and the big-endian R serialization version.
  if (!identical(utils::head(bytes, 6L), as.raw(c(0x58, 0x0a, 0, 0, 0, 3)))) return(NULL)
  con <- rawConnection(bytes, "rb")
  on.exit(close(con))
  page <- unserialize(con)
  if (!length(readBin(con, "raw", n = 1L))) page
}

pairwise_batch_scan_snapshot_pages <- function(con, counts, visit, fail) {
  seek(con, 0, rw = "read")
  for (section in seq_along(counts)) {
    name <- names(counts)[section]
    total <- counts[[section]]
    offset <- 0L
    repeat {
      frame <- readBin(con, "integer", n = 4L, size = 4L, endian = "big")
      if (length(frame) != 4L || anyNA(frame) || frame[1L] != section || frame[2L] != offset) fail()
      count <- frame[3L]
      size <- frame[4L]
      if (count < as.integer(total != 0L) ||
          count > min(total - offset, pairwise_batch_snapshot_page_rows) ||
          size <= 0L || size > pairwise_batch_snapshot_page_bytes) fail()
      bytes <- readBin(con, "raw", n = size)
      if (length(bytes) != size) fail()
      page <- tryCatch(pairwise_batch_read_snapshot_page(bytes),
                       warning = function(w) NULL, error = function(e) NULL)
      if (!(if (section == 1L) pairwise_batch_array(page) else is.data.frame(page)) ||
          NROW(page) != count) fail()
      visit(name, page, seq_len(count) + offset)
      offset <- offset + count
      if (offset == total) break
    }
  }
  if (length(readBin(con, "raw", n = 1L))) fail()
}

pairwise_batch_replay_snapshot_pages <- function(con, snapshot, audit, provenance, path) {
  fail <- function(...) pairwise_batch_research_error("snapshot pages")
  counts <- snapshot[["rows"]]
  if (!backend_json_object(counts) || !setequal(names(counts), pairwise_batch_snapshot_sections) ||
      !all(vapply(counts, function(n) pairwise_batch_count(n) && n <= .Machine$integer.max, logical(1L))) ||
      counts$crosswalk != length(audit$members) || counts$result_audit != length(audit$results) ||
      counts$model != counts$bt_data || counts$model > counts$scientific ||
      counts$scientific > counts$crosswalk) fail()
  counts <- counts[pairwise_batch_snapshot_sections]

  # Verify all frame boundaries first. Retain only the inputs required to
  # reconcile the whole cut. Check all frozen output rows on a second pass.
  links <- vector("list", counts$crosswalk)
  schedule_pages <- list()
  pairwise_batch_scan_snapshot_pages(con, counts, function(name, page, rows) {
    if (name == "crosswalk") links[rows] <<- page
    if (name == "scientific") {
      schedule_pages[[length(schedule_pages) + 1L]] <<- pairwise_batch_snapshot_pairs(page)
    }
  }, fail)
  pairs <- tryCatch(
    pairwise_batch_restore_column_attributes(dplyr::bind_rows(schedule_pages), schedule_pages[[1L]]),
    error = fail
  )
  schedule_pages <- NULL
  pairwise_batch_verify_research_crosswalk(path, snapshot[["named_crosswalk"]], provenance, links)
  mapped <- pairwise_batch_replay_map(pairs, links, audit, provenance)
  saved <- list(crosswalk = links,
                result_audit = mapped$result_audit[c("attempt_id", "disposition")],
                scientific = mapped$scientific, model = mapped$model,
                bt_data = build_bt_data(mapped$model))
  if (!pairwise_batch_json_same(counts, lapply(saved, NROW))) fail()
  pairwise_batch_scan_snapshot_pages(con, counts, function(name, page, rows) {
    if (!identical(page, pairwise_batch_snapshot_slice(saved[[name]], rows))) {
      pairwise_batch_research_error("scientific evidence")
    }
  }, fail)
  saved
}

pairwise_batch_restore_column_attributes <- function(table, source) {
  for (field in names(table)) {
    attrs <- attributes(source[[field]])
    keys <- setdiff(names(attrs), c("names", "dim"))
    if (!length(keys)) next
    column <- table[[field]]
    # Slicing and binding supply the row-dependent names and dimensions.
    for (key in keys) {
      value <- attrs[[key]]
      if (key == "dimnames") value[1L] <- list(dimnames(column)[[1L]])
      attr(column, key) <- value
    }
    table[[field]] <- column
  }
  table
}

pairwise_batch_verify_research_crosswalk <- function(path, descriptor, provenance, links) {
  fail <- function() pairwise_batch_research_error("named crosswalk")
  cut <- provenance$manifest
  counters <- cut[["cut"]]
  if (!backend_json_object(counters)) fail()
  pairwise_check_batch_crosswalk_descriptor(descriptor, counters[["source_manifest_sha256"]], fail)
  pairwise_check_batch_crosswalk_audit(descriptor, cut, fail)
  if (!identical(descriptor$presentation_version, provenance[["presentation_version"]]) ||
      descriptor$row_count != length(links)) fail()
  attempt <- function(row) {
    if (!is.list(row) || !pairwise_id(row[["attempt_id"]])) fail()
    row[c("attempt_id", "attempt_number")]
  }
  committed <- pairwise_read_batch_crosswalk(file.path(path, "crosswalk.jsonl"),
    descriptor$file, descriptor$row_count, fail, project = attempt, archive = TRUE)
  frozen <- lapply(links, attempt)
  index <- match(vapply(frozen, `[[`, "", "attempt_id"), vapply(committed, `[[`, "", "attempt_id"))
  if (anyNA(index) || anyDuplicated(index) || !identical(frozen, committed[index])) fail()
}

pairwise_batch_project_audit <- function(row, name) {
  pick <- function(object, fields) {
    if (backend_json_object(object)) object[intersect(names(object), fields)]
  }
  # Keep the fields consumed by the V1 scientific mapping and cut validators.
  # A wide public row is decoded once but its other data need not be retained.
  preparation <- function(fields) pick(pick(row, "preparation")$preparation, fields)
  switch(name,
    results = pick(row, c("attempt_id", "schema_version", "task_kind", "pair_uid",
      "pair_id", "trait_id", "task_id", "request_uid", "original_order", "presented_order",
      "source_pair_uid", "repetition_index", "is_reversal", "reversal_group", "run_id",
      "manifest_sha256", "mode", "left_item_id", "right_item_id", "status", "winner_id",
      "tie", "allow_ties", "confidence", "p_left", "p_right", "p_tie",
      "probability_sum_tolerance")),
    members = list(preparation = preparation(c("run_id", "shard_id", "attempt_id", "request_uid", "member_key")),
      result_ids = pick(row, "result_ids")$result_ids),
    jobs = list(preparation = preparation(c("run_id", "shard_id"))),
    controls = {
      row <- pick(row, c("schema_version", "fact_seq", "entity_id", "receipt_sha256", "kind", "record"))
      if (!is.null(row)) row["record"] <- list(pick(row$record, c("schema_version", "code")))
      row
    }
  )
}

pairwise_batch_snapshot_pairs <- function(scientific) {
  scientific[setdiff(names(scientific), c("status", "attempt_id", "winner_id", "winner_pos",
    "confidence", "p_left", "p_right", "p_tie", "p_first", "p_second"))]
}

pairwise_batch_verify_replay <- function(saved, audit, provenance) {
  mapped <- pairwise_batch_replay_map(pairwise_batch_snapshot_pairs(saved$scientific),
                                     saved$crosswalk, audit, provenance)
  if (!identical(mapped$result_audit[c("attempt_id", "disposition")], saved$result_audit) ||
      !identical(mapped$scientific, saved$scientific) || !identical(mapped$model, saved$model) ||
      !identical(build_bt_data(mapped$model), saved$bt_data)) {
    pairwise_batch_research_error("scientific evidence")
  }
}

pairwise_batch_replay_map <- function(pairs, crosswalk, audit, provenance) {
  fail <- function(...) pairwise_batch_research_error("scientific evidence")
  cut <- provenance$manifest[["cut"]]
  schema <- provenance$manifest[["normalized_result_schema"]]
  if (!backend_json_object(cut) || !identical(cut[["schema_version"]], 1L) ||
      !pairwise_sha256(cut[["source_manifest_sha256"]]) || !identical(schema, 1L) ||
      !pairwise_batch_count(cut[["result_high_water_mark"]]) ||
      !pairwise_batch_count(cut[["fact_high_water_mark"]])) fail()
  seal <- cut$source_manifest_sha256
  schedule <- tryCatch(pairwise_batch_schedule(pairs), pairwisellm_invalid_spec = fail)
  if (!identical(pairwise_batch_schedule_commitment(schedule)$sha256,
                 provenance[["schedule_sha256"]])) fail()

  data <- list(crosswalk_version = provenance[["crosswalk_version"]],
               presentation_version = provenance[["presentation_version"]],
               source_manifest_sha256 = seal, rows = crosswalk)
  links <- pairwise_batch_links(data, schedule, 1L, seal, fail)
  links <- tryCatch(pairwise_batch_cut_links(links, audit$members, audit$jobs, provenance$run_id,
                                             cut$result_high_water_mark),
                    pairwisellm_unverified_batch_import = fail)
  if (!identical(links, crosswalk)) fail()
  conflicted <- tryCatch(pairwise_batch_conflict_members(audit$controls,
    vapply(links, `[[`, "", "member_key"), cut$fact_high_water_mark),
    pairwisellm_unverified_batch_import = fail)
  pairwise_batch_map(pairs, schedule, links, audit$members, audit$results,
                     provenance$run_id, seal, schema, conflicted)
}
