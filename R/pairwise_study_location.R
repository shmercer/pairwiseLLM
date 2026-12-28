pairwise_study_location <- function(store, reference, run_id, mode, create = TRUE,
                                    executable = NULL) {
  supplied <- run_id
  if (mode == "live" && is.null(store) && !is.null(reference)) {
    reference <- pairwise_path(reference, "reference")
    store <- if (pairwise_decisions_record_exists(reference)) {
      pairwise_read_original_live(reference, executable)$store
    } else paste0(reference, ".store")
  }
  if (is.null(store)) {
    root <- pairwise_decisions_data_directory()
    dir.create(root, recursive = TRUE, mode = "0700", showWarnings = FALSE)
    store <- tempfile("comparison-", tmpdir = pairwise_base_dir(root))
  }
  store <- pairwise_path(store, "store")
  if (mode == "live") {
    if (create && !dir.exists(store) && !dir.create(store, mode = "0700", showWarnings = FALSE) &&
        !dir.exists(store)) {
      pairwise_config_error("store", "choose a private local directory with an existing parent")
    }
    if (create) store <- pairwise_base_dir(store)
    reference <- reference %||% paste0(store, ".live.json")
    reference <- pairwise_path(reference, "reference")
    if (create && !identical(pairwise_base_dir(dirname(reference)), dirname(reference))) {
      pairwise_config_error("reference", "choose a file in its original local directory")
    }
  }
  list(store = store, reference = reference, run_id = run_id %||% basename(store),
       explicit_id = supplied)
}

pairwise_study_fingerprint <- function(wire, options) {
  files <- list(wire$pairs, if (is.list(wire$input)) wire$input[["path"]] else wire$input, wire$prompt[["file"]],
                wire$criteria, wire$exemplars)
  hashes <- vapply(files, function(path) {
    if (is.character(path) && length(path) == 1L && file.exists(path)) judgment_hash(path) else ""
  }, "")
  digest::digest(list(wire, hashes, options), algo = "sha256")
}

pairwise_match_study <- function(path, fingerprint) {
  saved <- tryCatch(pairwise_decisions_read_manifest(path, limit = 8192L), error = function(e) NULL)
  if (!identical(saved$fingerprint, fingerprint)) {
    pairwise_config_error("store", "this location belongs to another study or could not be verified; choose a new location")
  }
}

pairwise_saved_pairs <- function(path) {
  if (!pairwise_string(path) || !isTRUE(backend_file_type(path) == "file")) {
    pairwise_config_error("pairs", "the saved schedule is unavailable; supply its original pair table")
  }
  lines <- readLines(pairwise_os_path(path), encoding = "UTF-8")
  rows <- lapply(lines, pairwise_decisions_jsonl_record)
  ids <- c("pair_id", "pair_uid", "left_item_id", "right_item_id", "trait_id")
  column <- function(key, type, default = NULL) vapply(rows, function(row) {
    row[[key]] %||% default
  }, type)
  result <- lapply(stats::setNames(ids, ids), column, type = "")
  result$presented_order <- lapply(rows, function(row) unlist(row$presented_order, use.names = FALSE))
  for (key in c("source_pair_uid", "reversal_group")) {
    values <- column(key, "", NA_character_)
    if (any(!is.na(values))) result[[key]] <- values
  }
  for (key in c("repetition_index", "is_reversal")) {
    if (all(vapply(rows, function(row) !is.null(row[[key]]), logical(1L)))) {
      result[[key]] <- column(key, if (key == "repetition_index") 0L else FALSE)
    }
  }
  tibble::as_tibble(result)
}

pairwise_saved_batch_pairs <- function(ref) {
  retained <- file.path(ref$store, "pairwise-batch-pairs.jsonl")
  if (!file.exists(retained)) {
    config <- file.path(ref$store, "pairwise-batch-config.json")
    if (isTRUE(backend_file_type(config) == "file")) {
      retained <- jsonlite::fromJSON(config, simplifyVector = FALSE)$pairs
    }
  }
  pairs <- pairwise_saved_pairs(retained)
  if (!identical(pairwise_live_schedule_commitment(pairwise_batch_schedule(pairs))$sha256,
                 ref$schedule_sha256)) pairwise_batch_schedule_error("batch_native")
  pairs
}

pairwise_recover_unstarted_batch <- function(store, backend) {
  if (!dir.exists(store) || file.exists(file.path(store, "pairwise-batch-study.json"))) return(FALSE)
  entries <- list.files(store, all.files = TRUE, no.. = TRUE)
  stage <- c("pairwise-batch-pairs.jsonl", "pairwise-batch-config.json")
  interrupted <- tempfile(".retained-unsealed-stage-", tmpdir = dirname(store))
  if (all(entries %in% stage)) {
    if (file.rename(store, interrupted)) return(FALSE)
  } else {
    authority <- c("authority.sqlite3", "authority.sqlite3-wal", "authority.sqlite3-shm",
                   "authority-v1.json", "authority.lock", "registry.sqlite3")
    if (all(entries %in% c(stage, authority)) && "authority-v1.json" %in% entries) {
      checked <- run_backend_process(backend$executable,
        c("runs", "list", "--store", store, "--limit", "1", "--json"), timeout = 30)
      report <- parse_backend_control(checked$stdout, "runs list")
      if (identical(checked$status, 0L) && identical(report$status, "ok") &&
          is.list(report$data$runs) && !length(report$data$runs) && is.null(report$data$next_cursor)) {
        retained <- intersect(stage, entries)
        if (!length(retained) || (dir.create(interrupted, mode = "0700") &&
              all(file.rename(file.path(store, retained), file.path(interrupted, retained))))) {
          return(TRUE)
        }
      }
    }
  }
  pairwise_native_batch_error("the verified empty original preparation")
}

pairwise_recover_study_batch <- function(store, executable, deadline = NULL,
                                         restart_preparation = FALSE) {
  original <- pairwise_decisions_read_manifest(file.path(store, "pairwise-batch-study.json"),
                                               limit = 8192L)
  config <- file.path(store, "pairwise-batch-config.json")
  if (!identical(original$store, store) || !pairwise_id(original$run_id) ||
      !pairwise_id(original$kind) || !pairwise_sha256(original$backend_payload_sha256) ||
      !isTRUE(backend_file_type(config) == "file") ||
      !identical(judgment_hash(config), original$configuration_sha256)) {
    pairwise_native_batch_error("the saved preparation identity")
  }
  backend <- pairwise_current_managed_backend(executable, payload = original$backend_payload_sha256,
                                           execution_deadline = deadline)
  checked <- pairwise_study_batch_backend(backend$executable, read_backend_pin(),
                                          execution_deadline = deadline)
  args <- pairwise_native_batch_args(original)
  can_restart <- restart_preparation &&
    identical(checked$pin, read_backend_pin()[[pairwise_managed_backend_role]]) &&
    is.list(original$prepare_options) &&
    is.null(names(original$prepare_options)) &&
    all(vapply(original$prepare_options, function(option) {
      pairwise_string(option) && grepl(
        "^--(max-job-requests|max-job-input-bytes|queue-input-tokens|queue-utilization-percent)=[0-9]+$",
        option)
    }, logical(1L)))
  status <- tryCatch(pairwise_batch_query(backend, c("batch", "status"), args, original$run_id,
      pairwise_native_batch_error, timeout = Inf, execution_deadline = deadline),
    pairwisellm_backend_command_error = function(e) {
      if (!can_restart || !identical(e$category, "not_found")) stop(e)
      prepare <- c(args, paste0("--config=", config), unlist(original$prepare_options))
      pairwise_batch_query(backend, c("batch", "prepare"), prepare, original$run_id,
        pairwise_native_batch_error, timeout = Inf, execution_deadline = deadline)
    })
  local <- status$data$batch
  if (!identical(status$run_status, "submitted") ||
      !identical(local$accepted_jobs, 0L) || !identical(local$unresolved_operations, 0L)) {
    pairwise_native_batch_error("a sealed original Batch with no submission evidence")
  }
  directory <- pairwise_native_batch_directory(status, store)
  source <- pairwise_batch_source_manifest(directory, original$run_id,
                                             status$data$source_manifest_sha256)
  manifest <- source$manifest
  if (!identical(local$missing_members, manifest$batch_member_count)) {
    pairwise_native_batch_error("the complete unsubmitted original membership")
  }
  materials <- pairwise_native_batch_source_commitments(
    jsonlite::fromJSON(config, simplifyVector = FALSE), waves = TRUE
  )
  materials$configuration <- pairwise_native_batch_file_commitment(config, "configuration")
  pairwise_verify_native_batch_manifest(manifest, original$kind, materials, waves = TRUE, study = TRUE)
  schedule <- pairwise_batch_schedule(pairwise_saved_pairs(file.path(store, "pairwise-batch-pairs.jsonl")))
  schedule_sha <- pairwise_batch_verify_schedule(manifest, schedule)
  crosswalk <- pairwise_batch_file_crosswalk(backend, args, original$run_id, directory,
    source$sha256, error = pairwise_native_batch_error, timeout = Inf, execution_deadline = deadline)
  links <- pairwise_batch_links(crosswalk, schedule, backend$schemas$batch_crosswalk, source$sha256)
  pairwise_verify_study_jobs(status, manifest, links)
  ref <- list(kind = original$kind, schema_version = 1L, backend = checked$pin,
              run_id = original$run_id, store = store, source_manifest_sha256 = source$sha256,
              schedule_sha256 = schedule_sha,
              crosswalk_sha256 = pairwise_native_batch_initial_sha(crosswalk, manifest, schedule_sha))
  path <- file.path(store, "pairwise-batch.json")
  if (!file.exists(path)) {
    tryCatch(pairwise_write_file(path, function(con) {
      writeBin(charToRaw(pairwise_jsonl_line(ref)), con)
    }), error = function(e) {
      if (!file.exists(path)) stop(e)
    })
  }
  if (!identical(ref, pairwise_read_native_batch_ref(store))) {
    pairwise_native_batch_error("the recovered original Batch reference")
  }
  ref
}

pairwise_preparation_lock <- function(reference, deadline = NULL) {
  parent <- pairwise_base_dir(dirname(reference))
  lock_path <- file.path(parent, paste0(".", basename(reference), ".pairwise-prepare.lock"))
  type <- backend_file_type(lock_path)
  if (!is.na(type) && type != "file") pairwise_config_error("reference", "choose a local study path with a regular preparation lock")
  remaining <- pairwise_check_execution_deadline(deadline)
  lock <- filelock::lock(lock_path, timeout = if (is.null(remaining)) Inf else floor(1000 * remaining))
  if (is.null(lock)) pairwise_config_error("reference", "the original is being prepared; reopen its saved reference shortly")
  lock
}
