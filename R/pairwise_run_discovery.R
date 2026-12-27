#' List saved comparison runs in a study directory
#'
#' Find recognized saved references in a project. Choose a verified location
#' explicitly when reopening a run with its existing reader.
#'
#' @param path A project or original run directory. Omit to see local saved
#'   project runs and the default Decisions folder.
#' @param backend `NULL` for ordinary [pairwisellm_backend()] discovery, or
#'   the installed JudgmentLLM console path.
#' @param progress Show local discovery progress. `NULL` follows interactive R.
#' @return A data frame with the location, verification, last verified status,
#'   original run ID, provider, model, mode, creation time, planned and completed
#'   tasks, interruption and unresolved outcome indicators, and diagnostic.
#'   `interrupted` is `TRUE` when pairwiseLLM retained evidence of a local
#'   interruption for this run, and `NA` when no such evidence is available.
#'   It is separate from the current outcome of provider requests. Task counts
#'   describe execution. Use scientific coverage to count admitted judgments.
#'   For projects that use private storage, `saved_original` is the local
#'   identifier, `authority_bytes` shows retained bytes, and `recovery_path`
#'   selects the original when its private record is available.
#'   Provide the former path to locate a missing project. Opening the
#'   recovery path does not start or resubmit work.
#' @details Discovery is local and does not contact providers, collect, resume,
#'   retry, or select a run. It visits at most 2,048 directories up to four
#'   levels below `path`, without following child directory links. An original
#'   Batch store is identified by its `pairwise-batch.json` reference. Bound
#'   Decisions references are identified through their saved preparation record.
#'   A managed generative run is found through its reference, configuration
#'   and saved seal. Use its verified location with [pairwise_live_status()]
#'   or [retry_pairwise_live()].
#'   Pass a verified Decisions reference location to [pairwise_decisions_status()].
#'   If the verified location is a preparation record ending in `.prepare.json`,
#'   remove that suffix and pass the reference path to
#'   [recover_pairwise_decisions_preparation()] for explicit local reopening.
#'   Discovery does not create that reference on its own.
#'   An ordinary synthetic reference without its saved seal is unverifiable
#'   in the listing. Explicit preparation recovery verifies its original proof
#'   and clean pre-dispatch state before saving a seal.
#'   For Batch, the location is its original store, where the existing
#'   preparation reference and result-cut files can be reopened explicitly.
#'   Moved or copied executable stores may fail original verification. Use
#'   [replay_pairwise_batch_results()] for supported portable research exports.
#' @seealso [recover_pairwise_decisions_preparation()], [inspect_pairwise_batch()]
#' @family saved comparative runs
#' @export
list_pairwise_runs <- function(path = pairwise_decisions_data_directory(), backend = NULL,
                               progress = NULL) {
  projects <- pairwise_project_rows(if (!missing(path)) path, backend)
  if (missing(path) && !dir.exists(path)) {
    return(projects[, names(projects) != ".store", drop = FALSE])
  }
  report <- pairwise_operation_progress(progress, "Comparisons")
  require_backend_package("fs")
  root <- pairwise_saved_run_real_path(pairwise_path(path, "path"))
  if ((is.na(root) || !dir.exists(root)) && nrow(projects)) {
    return(projects[, names(projects) != ".store", drop = FALSE])
  }
  if (is.na(root) || !dir.exists(root) || identical(dirname(root), root)) {
    stop("Supply an existing project or run directory in `path`.", call. = FALSE)
  }
  if (!is.null(report)) report("Looking for saved comparison runs")
  candidates <- pairwise_saved_run_locations(root, report)
  if (!length(candidates)) {
    if (!is.null(report)) report("Discovery complete")
    return(projects[, names(projects) != ".store", drop = FALSE])
  }

  console <- if (is.list(backend)) backend[["executable"]] else backend
  automatic <- !pairwise_backend_explicit(console)
  selected <- tryCatch({
    managed <- if (automatic) pairwise_probe_current_managed_backend(console, read_backend_pin())
    managed %||% pairwisellm_backend(console)
  }, error = identity)
  rows <- lapply(seq_along(candidates), function(i) {
    if (!is.null(report)) report("Verifying saved references", i - 1L, length(candidates))
    pairwise_saved_run_inspect(candidates[[i]], root, selected, automatic)
  })
  rows <- Filter(Negate(is.null), rows)
  result <- if (length(rows)) rbind(do.call(rbind, rows), projects) else projects
  verified <- which(result$verification == "verified")
  duplicates <- verified[duplicated(result[verified, c(".store", "run_id")])]
  result <- result[!seq_len(nrow(result)) %in% duplicates, names(result) != ".store", drop = FALSE]
  row.names(result) <- NULL
  if (!is.null(report)) report("Discovery complete")
  result
}

pairwise_saved_run_real_path <- function(path) {
  tryCatch(pairwise_path_utf8(normalizePath(pairwise_os_path(path), winslash = "/", mustWork = TRUE)),
           error = function(e) NA_character_, warning = function(w) NA_character_)
}

pairwise_saved_run_locations <- function(root, progress = NULL) {
  candidates <- character()
  visited <- 0L
  truncated <- FALSE
  visit <- function(directory, depth) {
    visited <<- visited + 1L
    if (!is.null(progress)) progress("Looking for saved comparison runs", visited)
    if (.Platform$OS.type == "unix" && file.access(pairwise_os_path(directory), mode = 5L) != 0L) {
      candidates <<- c(candidates, directory)
      return(invisible(NULL))
    }
    if (depth > 0L && !identical(pairwise_saved_run_real_path(directory), directory)) {
      return(invisible(NULL))
    }
    batch <- file.path(directory, "pairwise-batch.json")
    if (!file.exists(batch) && file.exists(file.path(directory, "pairwise-batch-study.json"))) {
      batch <- file.path(directory, "pairwise-batch-study.json")
    }
    if (!is.na(backend_file_type(batch))) {
      candidates <<- c(candidates, batch)
      return(invisible(NULL))
    }
    entries <- tryCatch(fs::dir_ls(pairwise_os_path(directory), all = TRUE),
                        error = function(e) NULL)
    if (is.null(entries)) {
      candidates <<- c(candidates, directory)
      return(invisible(NULL))
    }
    live_references <- intersect(entries,
      sub("[.]config[.]json$", "", entries[endsWith(entries, ".config.json")]))
    intents <- endsWith(entries, ".prepare.json") | pairwise_is_ordinary_decisions_reference(entries) |
      entries %in% live_references
    remaining <- 128L - length(candidates)
    candidates <<- c(candidates, utils::head(as.character(entries[intents]), remaining))
    if (sum(intents) > remaining) truncated <<- TRUE
    if (!is.na(backend_file_type(file.path(directory, "registry.sqlite3")))) return(invisible(NULL))
    directories <- entries[fs::file_info(entries, follow = FALSE, fail = FALSE)$type %in% "directory"]
    for (child in as.character(directories)) {
      if (depth >= 4L || visited >= 2048L || length(candidates) >= 128L) {
        truncated <<- TRUE
        break
      }
      visit(pairwise_path_utf8(child), depth + 1L)
    }
    invisible(NULL)
  }
  visit(root, 0L)
  if (truncated) {
    warning("Saved-run discovery reached its search limit. Choose a narrower directory.", call. = FALSE)
  }
  unique(candidates)
}

pairwise_saved_run_row <- function(location = NA_character_, verification = "unverifiable",
                                   detail = NA_character_) {
  data.frame(saved_original = NA_character_, recovery_path = NA_character_,
             authority_bytes = NA_real_, location = location, verification = verification, status = NA_character_,
    run_id = NA_character_, provider = NA_character_, model = NA_character_, mode = NA_character_,
    created_at = NA_character_, planned_tasks = NA_real_, completed_tasks = NA_real_,
    interrupted = NA, provider_outcome_unresolved = NA, detail = detail, .store = NA_character_)
}

pairwise_saved_run_inspect <- function(candidate, root, backend, automatic = FALSE) {
  if (identical(basename(candidate), "pairwise-batch-study.json")) {
    intent <- tryCatch(pairwise_decisions_read_manifest(candidate, limit = 8192L),
                       error = function(e) NULL)
    found <- pairwise_saved_run_row(dirname(candidate), "pending",
      "Check the original directory with pairwise_batch_status() to recover a sealed preparation.")
    if (pairwise_id(intent$run_id)) found$run_id <- intent$run_id
    return(found)
  }
  batch <- identical(basename(candidate), "pairwise-batch.json")
  ordinary <- pairwise_is_ordinary_decisions_reference(candidate)
  grouped <- endsWith(candidate, ".prepare.json")
  location <- if (batch) dirname(candidate) else candidate
  if (file.access(pairwise_os_path(candidate), mode = 4L) != 0L || dir.exists(candidate)) {
    return(pairwise_saved_run_row(location, "unreadable", "Could not read the saved run record."))
  }
  read_record <- function(path, limit) {
    if (!isTRUE(backend_file_type(path) == "file")) return(NULL)
    tryCatch(pairwise_decisions_read_manifest(path, limit = limit), error = function(e) NULL)
  }
  live_companions <- !batch && isTRUE(backend_file_type(paste0(candidate, ".config.json")) == "file")
  record <- read_record(candidate, if (live_companions) 16384L else 8192L)
  object <- is.list(record) && backend_json_object(record)
  live <- live_companions && object && isTRUE(record[["managed_live_retry"]])
  if (!batch && !ordinary && !grouped && !live) return(NULL)
  if (grouped && !live) location <- sub("\\.prepare\\.json$", "", candidate)
  expected_kind <- if (batch) vapply(pairwise_native_batch_routes, `[[`, "", "kind") else
    if (ordinary) "pairwise_ordinary_decisions_run" else "pairwise_grouped_decisions_preparation"
  if (!object ||
      (!live && (!pairwise_id(record[["kind"]]) || !record$kind %in% expected_kind)) ||
      !pairwise_id(record[["run_id"]]) ||
      !pairwise_string(record[["store"]])) {
    return(pairwise_saved_run_row(location, "invalid_record", "The saved run record is missing or invalid."))
  }
  store <- pairwise_saved_run_real_path(record$store)
  within_project <- !is.na(store) && (identical(store, root) || startsWith(store, paste0(root, "/")))
  if (!within_project || !identical(store, record$store) || (batch && !identical(store, location))) {
    return(pairwise_saved_run_row(location, "location_mismatch",
      "This location does not match the original saved run store. Portable exports use their own reader."))
  }
  if (ordinary && !live && (!identical(record$schema_version, 2L) ||
      !pairwise_decisions_record_exists(pairwise_ordinary_decisions_seal_path(list(reference = candidate))))) {
    row <- pairwise_saved_run_row(location, "unverifiable", paste(
      "This ordinary Decisions reference lacks a seal recorded before dispatch.",
      if (identical(record$schema_version, 2L)) "Use recover_pairwise_decisions_run() to prove the original preparation without starting."
      else "Open a previously saved cut by digest or inspect it with an independently saved original seal.",
      "Keep the original store and do not reuse its run ID."))
    row$run_id <- record$run_id
    return(row)
  }
  if (inherits(backend, "error")) {
    verification <- if (inherits(backend, "pairwisellm_backend_not_found")) "unverifiable" else "incompatible"
    return(pairwise_saved_run_row(location, verification, "Select the reviewed JudgmentLLM installation for this run."))
  }
  console <- if (!automatic) backend$executable
  result <- tryCatch({
    if (batch) {
      pairwise_saved_batch_status(store, backend, automatic)
    } else if (live) {
      intent <- pairwise_read_original_live(candidate)
      seal <- pairwise_original_live_seal(intent)
      checked <- pairwise_original_live_backend(console, intent)
      report <- pairwise_original_live_status(intent, checked)
      list(report = report, reference = c(intent, list(source_manifest_sha256 = seal)),
           mode = intent$mode, detail = if (is.null(seal)) {
             "Original preparation found. Reopen or explicitly continue this saved run."
           })
    } else if (ordinary) {
      intent <- pairwise_read_ordinary_decisions(candidate)
      seal <- pairwise_saved_ordinary_decisions_seal(intent)
      checked <- pairwise_ordinary_decisions_backend(console, intent)
      target <- pairwise_ordinary_decisions_status(intent, checked$backend, seal)
      list(report = target$report, reference = target$status$reference, mode = target$status$reference$mode)
    } else {
      pairwise_saved_decisions_status(candidate, location, store, console)
    }
  }, error = identity)
  if (inherits(result, "error")) {
    incompatible <- identical(result$category, "unsupported_capability") ||
      any(grepl("build_mismatch$|identity_unavailable$", class(result)))
    verification <- if (incompatible) "incompatible" else "unverifiable"
    return(pairwise_saved_run_row(location, verification,
      "Could not verify the original saved run with the selected backend and location."))
  }
  data <- result$report$data
  count <- function(value) if (pairwise_batch_count(value)) as.double(value) else NA_real_
  field <- function(value) if (pairwise_string(value)) value else NA_character_
  row <- pairwise_saved_run_row(result$location %||% location, "verified", result$detail %||% NA_character_)
  row$.store <- store
  row$status <- result$report$run_status
  row$run_id <- field(result$report$run_id)
  row$provider <- field(data$provider)
  row$model <- field(data$model)
  row$mode <- field(result$mode)
  row$created_at <- field(data$created_at)
  row$planned_tasks <- count(data$planned_tasks)
  row$completed_tasks <- count(data$completed_tasks)
  row$interrupted <- pairwise_saved_run_interrupted(result$reference)
  unresolved <- if (batch) data$batch[["unresolved_operations"]] else
    if (live) data$unresolved_submissions else data$submission_certainty[["unknown"]]
  row$provider_outcome_unresolved <- count(unresolved) > 0 ||
    isTRUE(data$gemini_cache_usage$unresolved_creates > 0L)
  row
}

# A local observation bound to the original reference. It is never used as
# evidence about provider acceptance or as authority to resume a run.
pairwise_run_interruption_path <- function(ref) {
  file.path(ref$store, paste0("pairwise-interrupted-", ref$source_manifest_sha256, ".json"))
}

pairwise_run_interruption_record <- function(ref) {
  c(list(kind = "pairwise_local_interruption", schema_version = 1L),
    ref[c("run_id", "store", "source_manifest_sha256")])
}

pairwise_record_run_interruption <- function(ref) {
  if (!pairwise_sha256(ref$source_manifest_sha256) || !pairwise_id(ref$run_id) ||
      !pairwise_string(ref$store)) return(invisible(NULL))
  path <- pairwise_run_interruption_path(ref)
  # A diagnostic write failure must not replace the original interruption.
  tryCatch({
    if (is.na(backend_file_type(pairwise_os_path(path)))) {
      write_pairwise_wire(pairwise_run_interruption_record(ref), path)
    }
  }, error = function(e) NULL)
  invisible(NULL)
}

pairwise_saved_run_interrupted <- function(ref) {
  path <- pairwise_run_interruption_path(ref)
  bytes <- pairwise_batch_read_bytes(path, 8192L)
  record <- tryCatch(pairwise_decisions_decode_manifest(bytes, limit = 8192L),
                     error = function(e) NULL)
  if (identical(record, pairwise_run_interruption_record(ref))) TRUE else NA
}

pairwise_saved_batch_status <- function(store, backend, automatic = FALSE) {
  reference <- pairwise_read_native_batch_ref(store)
  pin <- read_backend_pin()
  if (automatic && pairwise_is_study_batch(reference, pin)) {
    backend <- pairwise_study_batch_backend(NULL, pin, ref = reference)$backend
  }
  checked <- setup_build_status(backend$executable, backend$version, pin, details = TRUE)
  if (!identical(checked$status, "verified") ||
      !identical(checked$package_payload_sha256, reference$backend$package_payload_sha256)) {
    stop(errorCondition("The installed JudgmentLLM build does not match the Batch reference.",
                        class = "pairwisellm_saved_run_build_mismatch"))
  }
  args <- pairwise_native_batch_args(reference)
  report <- pairwise_batch_query(backend, c("runs", "status"), args, reference$run_id)
  directory <- pairwise_native_batch_directory(report, store)
  manifest <- pairwise_batch_source_manifest(directory, reference$run_id,
                                              reference$source_manifest_sha256)$manifest
  if (is.null(report$run_status) ||
      !pairwise_batch_same(report$data, manifest$generation, c("provider", "endpoint", "model"))) {
    pairwise_batch_import_error("original saved run status")
  }
  pairwise_batch_outside_store(pairwise_base_dir(tempdir()), store, "tempdir")
  scratch <- pairwise_tempdir()
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  destination <- pairwise_base_dir(scratch)
  crosswalk <- pairwise_batch_file_crosswalk(backend, args, reference$run_id, directory,
                                             reference$source_manifest_sha256, destination = destination)
  pairwise_verify_native_batch_crosswalk(crosswalk, manifest, reference)
  list(report = report, reference = reference, mode = "batch_native")
}

pairwise_saved_decisions_status <- function(candidate, reference_path, store, console) {
  intent <- pairwise_decisions_read_preparation_intent(candidate)
  if (!identical(intent$store, store) || is.null(intent$preparation_identity)) {
    pairwise_decisions_run_error("the original preparation identity")
  }
  target <- pairwise_decisions_run_backend(intent, console)
  reference_type <- backend_file_type(reference_path)
  if (!is.na(reference_type) && reference_type != "file") {
    pairwise_decisions_run_error("a regular saved reference file")
  }
  seal_written <- !is.na(reference_type)
  if (!seal_written) {
    require_backend_package("filelock", "1.0.2")
    pairwise_decisions_require_no_start(intent)
  }
  seal <- pairwise_decisions_original_preparation_seal(intent, target)
  if (seal_written) {
    ref <- pairwise_decisions_read_run_ref(reference_path)
    fields <- c("run_id", "store", "backend", "provider", "preparation_identity", "schedule_file", "schedule_sha256")
    if (!pairwise_batch_same(ref, intent, fields) ||
        !identical(ref$source_manifest_sha256, seal)) pairwise_decisions_run_error("the saved reference seal")
  } else {
    ref <- intent
    ref$source_manifest_sha256 <- seal
  }
  report <- pairwise_decisions_run_query(target, intent, c("runs", "status"))
  if (!identical(pairwise_decisions_preparation_seal(report, intent, target), seal)) {
    pairwise_decisions_run_error("the original preparation seal")
  }
  verified <- pairwise_decisions_run_target(ref, target, report)
  if (!seal_written) pairwise_decisions_verify_unstarted_preparation(intent, verified)
  list(report = report, reference = ref, mode = verified$settings$execution$mode,
       location = if (seal_written) reference_path else candidate,
       detail = if (!seal_written) "Original preparation verified. The local reference has not been saved.")
}
