#' Run and continue ordinary comparative Decisions
#'
#' @param spec A typed V4 Decisions specification with data-frame responses
#'   and a fixed design, or an explicit V4 synthetic `mock/synthetic` specification with
#'   independent scheduled pairs in a `.jsonl` file. Use
#'   [write_pairwise_pairs()] to save a schedule from a data frame.
#' @param run_id A new character run ID. Omit for a typed specification
#'   to assign an ID automatically.
#' @param store An existing local directory for the execution store. With the
#'   managed backend, supply an empty directory or the original active catalog.
#'   Omit for a typed specification to create a private store for that run.
#' @param reference Path to a new `.decisions-run.json` reference, or the
#'   original reference path when continuing. Omit for a typed specification
#'   to use the local pairwiseLLM data folder.
#' @param executable Installed console path. Omit for ordinary discovery.
#' @param progress `NULL` shows progress in interactive R. `TRUE` enables it
#'   in scripts and `FALSE` suppresses progress.
#' @param timeout Optional positive deadline in seconds. The typed one-call
#'   workflow shares one elapsed deadline across discovery, preparation,
#'   verification, the start lock, and execution.
#' @return Verified status for the saved preparation or execution.
#' @details With a reviewed backend that supports sealed synthetic comparisons,
#'   `run_pairwise_decisions()` saves the preparation identity before calling
#'   the offline preparer. It verifies and saves the original seal before start.
#'   [recover_pairwise_decisions_run()] can save a missing seal only when the
#'   original preparation identity and clean pre-dispatch state are verified.
#'   Continuation requires the saved seal and the unchanged configuration
#'   written next to the reference. Older unsealed references
#'   can still be inspected with an independently saved original seal, or a
#'   saved handoff digest can reopen their archived results.
#' @seealso [recover_pairwise_decisions_run()], [pairwise_decisions_status()]
#' @family saved comparative runs
#' @export
run_pairwise_decisions <- function(spec, run_id = NULL, store = NULL, reference = NULL,
                                   executable = NULL, progress = NULL, timeout = NULL) {
  if (pairwise_has_decisions_design(spec)) {
    deadline <- pairwise_execution_deadline(timeout, reference)
    prepared <- pairwise_prepare_decisions_data(spec, run_id, store, reference, executable,
                                                progress, deadline)
    if (!is.null(deadline)) deadline$reference <- prepared$saved_reference
    if (isTRUE(prepared$reused)) {
      message("The Decisions original already exists. Use resume_pairwise_decisions_run() to continue it.")
      return(prepared)
    }
    started <- pairwise_start_bound_decisions(prepared$saved_reference, executable,
                                              recover = FALSE, progress = progress, deadline = deadline)
    started$saved_reference <- prepared$saved_reference
    return(started)
  }
  timeout <- timeout %||% 300
  progress <- pairwise_progress_enabled(progress)
  if (!pairwise_number(timeout) || timeout <= 0) pairwise_config_error("timeout", "supply a positive deadline")
  wire <- pairwise_spec_wire(spec)
  if (!identical(wire$schema_version, 4L) || !identical(wire$provider, "mock") ||
      !identical(wire$endpoint, "synthetic") || is.null(wire$pairs) ||
      !identical(wire$execution$request_grouping$mode, "single") ||
      !identical(wire$execution$mode, "live") || identical(wire$capture, "minimal") ||
      !is.null(wire$output_path)) {
    pairwise_config_error("spec", "use explicit synthetic live Decisions with independently scheduled pairs and full capture")
  }
  pairwise_require_ordinary_decisions_jsonl(tolower(tools::file_ext(wire$pairs)))
  run_id <- pairwise_value(run_id, "id", "run_id")
  store <- pairwise_base_dir(store)
  reference <- pairwise_path(reference, "reference")
  if (!pairwise_is_ordinary_decisions_reference(reference) ||
      !identical(pairwise_base_dir(dirname(reference)), dirname(reference))) {
    pairwise_config_error("reference", "choose a new .decisions-run.json file in its original directory")
  }
  if (pairwise_decisions_record_exists(reference) ||
      pairwise_decisions_record_exists(paste0(reference, ".seal.json"))) {
    pairwise_decisions_run_error("a new ordinary Decisions reference path. Reopen the saved original")
  }
  checked <- pairwise_sealed_synthetic_backend(executable)
  backend <- checked$backend
  if (!is.null(backend$managed) &&
      !identical(checked$pin, read_backend_pin()[[pairwise_managed_backend_role]])) {
    pairwise_managed_upgrade()
  }
  if (is.null(backend$managed)) {
    pairwise_claim_ordinary_stage(store, backend, existing = TRUE)
  } else pairwise_prepare_managed_decisions_store(backend, store)
  config <- pairwise_ordinary_decisions_config_path(reference)
  write_pairwise_spec(spec, config)
  intent <- list(kind = "pairwise_ordinary_decisions_run", schema_version = 2L,
    run_id = run_id, store = store, reference = reference, model = wire$model,
    config_sha256 = pairwise_decisions_file_sha(config),
    backend_payload_sha256 = checked$identity$package_payload_sha256)
  identity <- pairwise_decisions_run_query(backend, intent, c("runs", "prepare-identity"))
  if (!pairwise_decisions_reply_store_matches(identity, intent$store) ||
      !identical(identity$data[["preparation_identity_version"]], backend$schemas$decisions_preparation_identity) ||
      !pairwise_id(identity$data[["preparation_identity"]])) {
    pairwise_decisions_run_error("the pre-prepare identity")
  }
  intent$preparation_identity <- identity$data$preparation_identity
  write_pairwise_wire(intent, reference)
  lost <- function(e) stop(errorCondition(
    paste("The local prepare reply is unavailable.",
          "Use recover_pairwise_decisions_run() to verify the saved preparation before starting."),
    class = "pairwisellm_decisions_prepare_response_lost", reference = reference))
  prepared <- tryCatch(pairwise_decisions_run_query(backend, intent, c("runs", "prepare"),
    c(paste0("--config=", config), paste0("--preparation-identity=", intent$preparation_identity),
      "--expect-provider=mock", "--expect-endpoint=synthetic",
      paste0("--expect-config-sha256=", intent$config_sha256))),
    pairwisellm_backend_process_error = lost, pairwisellm_invalid_backend_control = lost)
  target <- pairwise_save_ordinary_decisions_seal(intent, backend,
    pairwise_decisions_preparation_seal(prepared, intent, backend))
  pairwise_start_ordinary_decisions(intent, backend, target, progress, timeout)
}

#' @rdname run_pairwise_decisions
#' @export
resume_pairwise_decisions_run <- function(reference, executable = NULL,
                                          progress = NULL, timeout = NULL) {
  if (!pairwise_has_ordinary_decisions_reference(reference)) {
    result <- start_pairwise_decisions_run(reference, executable, timeout, recover = TRUE,
                                           progress = progress)
    result$saved_reference <- reference
    return(result)
  }
  timeout <- timeout %||% 300
  intent <- pairwise_read_ordinary_decisions(reference)
  seal <- pairwise_saved_ordinary_decisions_seal(intent)
  checked <- pairwise_sealed_synthetic_backend(executable, intent)
  progress <- pairwise_progress_enabled(progress)
  if (!pairwise_number(timeout) || timeout <= 0) pairwise_config_error("timeout", "supply a positive deadline")
  target <- pairwise_ordinary_decisions_status(intent, checked$backend, seal)
  pairwise_start_ordinary_decisions(intent, checked$backend, target, progress, timeout)
}

pairwise_sealed_synthetic_backend <- function(executable, intent = NULL) {
  pin <- read_backend_pin()
  if (!identical(pin[[pairwise_study_batch_role]][["sealed_synthetic_decisions_version"]], 1L)) {
    stop(errorCondition(
      paste("The reviewed JudgmentLLM build cannot prepare and start synthetic comparisons separately.",
            "Use plan_pairwise() and preview_pairwise() for a new study."),
      class = "pairwisellm_decisions_sealed_start_unavailable"))
  }
  checked <- pairwise_ordinary_decisions_backend(executable, intent)
  if (!identical(checked$pin[["sealed_synthetic_decisions_version"]], 1L)) {
    pairwise_decisions_run_error("the sealed synthetic Decisions backend identity")
  }
  checked
}

pairwise_ordinary_decisions_seal_path <- function(intent) paste0(intent$reference, ".seal.json")

pairwise_ordinary_decisions_config_path <- function(reference) paste0(reference, ".config.json")

pairwise_saved_ordinary_decisions_seal <- function(intent, expected = NULL) {
  if (identical(intent$schema_version, 2L)) {
    path <- pairwise_ordinary_decisions_seal_path(intent)
    if (!pairwise_decisions_record_exists(path)) pairwise_ordinary_decisions_unverified()
    record <- pairwise_decisions_read_manifest(path, limit = 16384L)
    if (!backend_json_object(record) ||
        !setequal(names(record), c("intent", "source_manifest_sha256")) ||
        !identical(record$intent, intent) || !pairwise_sha256(record$source_manifest_sha256) ||
        (!is.null(expected) && !identical(record$source_manifest_sha256, expected))) {
      pairwise_decisions_run_error("the saved original synthetic Decisions seal")
    }
    return(record$source_manifest_sha256)
  }
  if (!pairwise_sha256(expected)) pairwise_ordinary_decisions_unverified()
  expected
}

pairwise_save_ordinary_decisions_seal <- function(intent, backend, expected = NULL) {
  fail <- function() pairwise_decisions_run_error("the original synthetic preparation before dispatch")
  seal <- pairwise_decisions_original_preparation_seal(intent, backend)
  if (!is.null(expected) && !identical(seal, expected)) fail()
  target <- pairwise_ordinary_decisions_status(intent, backend, seal)
  if (!identical(pairwise_decisions_preparation_seal(target$report, intent, backend), seal) ||
      !pairwise_decisions_unstarted(list(status = target$status,
        source = list(initial_transport_count = target$manifest$initial_transport_count)))) fail()
  pairwise_ordinary_decisions_schedule(target)
  write_pairwise_wire(list(intent = intent, source_manifest_sha256 = seal),
                      pairwise_ordinary_decisions_seal_path(intent))
  target
}

pairwise_start_ordinary_decisions <- function(intent, backend, target, progress, timeout) {
  ref <- target$status$reference
  seal <- pairwise_saved_ordinary_decisions_seal(intent, ref$source_manifest_sha256)
  reconcile_cancelled <- !is.null(backend$managed) &&
    identical(target$status$run_status, "cancelled") &&
    isTRUE(target$status$data$unresolved_submissions > 0L)
  if (!target$status$run_status %in% c("completed", "cancelled") || reconcile_cancelled) {
    pairwise_ordinary_decisions_pair_source(target)
    config <- pairwise_ordinary_decisions_config_path(intent$reference)
    if (!identical(pairwise_saved_run_real_path(config), config) ||
        !identical(pairwise_decisions_file_sha(config), intent$config_sha256)) {
      pairwise_decisions_run_error("the unchanged configuration beside the saved reference")
    }
    stream <- progress && (.Platform$OS.type == "unix" || !is.null(backend$managed))
    args <- c("runs", "start", pairwise_native_batch_args(intent),
      paste0("--preparation-seal=", seal), if (stream) "--decisions-progress")
    result <- pairwise_run_backend_operation(ref, backend$executable, args, timeout = timeout,
      stderr_callback = if (stream) pairwise_ordinary_decisions_progress(intent$run_id))
    if (result$status %in% c(130L, -2L)) {
      stop(errorCondition("Decisions interrupted. Reopen the sealed run before explicitly continuing.",
        class = "pairwisellm_decisions_run_interrupted", reference = intent$reference))
    }
    reply <- parse_backend_control(result$stdout, "runs start")
    if (!result$status %in% c(0L, 3L) || !reply$status %in% c("ok", "partial") ||
        !identical(reply$run_id, intent$run_id) ||
        !identical(reply$data$saved_run$source_manifest_sha256, seal)) {
      pairwise_backend_command_error("runs start", result$status, reply$error$category)
    }
    target <- pairwise_ordinary_decisions_status(intent, backend, seal)
  }
  target$status
}

pairwise_ordinary_decisions_progress <- function(run_id) {
  backend_stderr_line_reader(function(bytes) {
    if (any(bytes == as.raw(0L))) return()
    event <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
    if (!identical(event$event, "decisions_progress") || !identical(event$schema_version, 1L) ||
        (!is.null(event$run_id) && !identical(event$run_id, run_id))) return()
    counts <- event$local
    if (pairwise_batch_count(counts$observed_responses) && pairwise_batch_count(counts$planned_requests)) {
      message(sprintf("Decisions progress: %d observed responses / %d planned requests.",
                      counts$observed_responses, counts$planned_requests))
    }
  }, max_bytes = 8192L)
}

pairwise_ordinary_decisions_unverified <- function() {
  stop(errorCondition(
    paste("The original preparation seal is unavailable. A sealed preparation can be recovered without starting.",
          "Reopen a saved cut by its handoff digest, or inspect the run using an independently saved original seal.",
          "Keep the original store and do not reuse its run ID."),
    class = "pairwisellm_decisions_original_seal_required"))
}

pairwise_ordinary_decisions_backend <- function(executable, intent = NULL,
                                                execution_deadline = NULL) {
  pin <- read_backend_pin()
  if (is.null(intent)) return(pairwise_study_batch_backend(
    executable, pin, execution_deadline = execution_deadline))
  roles <- intersect(pairwise_study_batch_roles, names(pin))
  matches <- roles[vapply(pin[roles], function(build) {
    !is.null(build$decisions_snapshot_version) &&
      identical(build$package_payload_sha256, intent$backend_payload_sha256)
  }, logical(1L))]
  if (length(matches) != 1L) {
    pairwise_decisions_run_error("the ordinary Decisions backend identity")
  }
  pairwise_check_batch_backend_identity(executable, pin, matches, "ordinary comparative Decisions",
                                        execution_deadline = execution_deadline)
}

pairwise_is_ordinary_decisions_reference <- function(path) {
  endsWith(path, ".decisions-run.json")
}

pairwise_has_ordinary_decisions_reference <- function(path) {
  if (!pairwise_is_ordinary_decisions_reference(path)) return(FALSE)
  tryCatch(identical(pairwise_decisions_read_manifest(path, limit = 8192L)$kind,
                     "pairwise_ordinary_decisions_run"), error = function(e) FALSE)
}

pairwise_read_ordinary_decisions <- function(reference, portable = FALSE) {
  reference <- pairwise_path(reference, "reference")
  intent <- pairwise_decisions_read_manifest(reference, limit = 8192L)
  fields <- c("kind", "schema_version", "run_id", "store", "reference", "model",
              "config_sha256", "backend_payload_sha256")
  sealed <- identical(intent[["schema_version"]], 2L)
  if (sealed) fields <- c(fields, "preparation_identity")
  if (!backend_json_object(intent) || !setequal(names(intent), fields) ||
      (sealed && !pairwise_id(intent$preparation_identity)) ||
      !identical(intent$kind, "pairwise_ordinary_decisions_run") ||
      !intent$schema_version %in% c(1L, 2L) || !identical(intent$reference, reference) ||
      !identical(pairwise_saved_run_real_path(reference), reference) ||
      !pairwise_id(intent$run_id) || !pairwise_id(intent$model) ||
      !pairwise_sha256(intent$config_sha256) || !pairwise_sha256(intent$backend_payload_sha256) ||
      (!portable && !identical(pairwise_saved_run_real_path(intent$store), intent$store)) ||
      (portable && !identical(pairwise_path(intent$store, "store"), intent$store))) {
    pairwise_decisions_run_error("the original ordinary Decisions reference and location")
  }
  intent
}

pairwise_ordinary_decisions_status <- function(intent, backend, seal = NULL, execution_deadline = NULL) {
  if (!pairwise_sha256(seal)) pairwise_ordinary_decisions_unverified()
  fail <- function() stop(errorCondition("Could not verify the saved original seal and ordinary Decisions preparation.",
                                         class = "pairwisellm_unverified_decisions_run"))
  report <- pairwise_decisions_run_query(backend, intent, c("runs", "status"),
                                        execution_deadline = execution_deadline)
  saved <- report$data$saved_run
  sealed <- identical(intent$schema_version, 2L)
  continuation <- if (sealed) "start" else "resume"
  if (!backend_json_object(saved) || !identical(saved$reference_version, 1L) ||
      !identical(saved$run_id, intent$run_id) ||
      !pairwise_decisions_original_path_matches(saved$store, intent$store) ||
      !identical(saved$mode, "live") || !identical(saved$continuation, continuation) ||
      !identical(saved$source_manifest_sha256, seal) ||
      !identical(report$data$task_kind, "pairwise") ||
      !identical(report$data$provider, "mock") || !identical(report$data$endpoint, "synthetic") ||
      !identical(report$data$model, intent$model) || is.null(report$run_status)) fail()
  directory <- pairwise_decisions_run_directory(intent$store, intent$run_id)
  path <- paste0(directory, "/manifest.json")
  if (!identical(pairwise_path(report$artifacts$store, "store"), intent$store) ||
      !identical(pairwise_path(report$artifacts$run_directory, "run_directory"), directory) ||
      !identical(pairwise_path(report$artifacts$manifest, "manifest"), path) ||
      !identical(pairwise_saved_run_real_path(path), path)) fail()
  manifest <- pairwise_decisions_read_manifest(path, seal)
  if (!identical(manifest$run_id, intent$run_id) ||
      !identical(manifest$run_spec_version, 4L) || !identical(manifest$task_kind, "pairwise") ||
      !identical(manifest$transport_protocol, "judgmentllm-decisions-offline-v1") ||
      !identical(manifest$allow_ties, FALSE) || !identical(manifest$capture, "full") ||
      !identical(manifest$execution$request_grouping$mode, "single") ||
      !identical(manifest$execution$mode, saved$mode) ||
      !pairwise_batch_same(manifest$generation, report$data, c("provider", "endpoint", "model")) ||
      !pairwise_batch_array(manifest$sources)) fail()
  if (sealed && (!identical(manifest$preparation_identity, intent$preparation_identity) ||
      !pairwise_sha256(manifest$bound_start_identity_sha256))) fail()
  configuration <- Filter(function(x) identical(x$role, "configuration"), manifest$sources)
  if (length(configuration) != 1L || !identical(configuration[[1L]]$raw_sha256, intent$config_sha256) ||
      (sealed && !pairwise_decisions_original_path_matches(
        configuration[[1L]]$original_location,
        pairwise_ordinary_decisions_config_path(intent$reference)))) fail()
  sidecar <- paste0(intent$reference, ".interrupted")
  interrupted <- if (sealed) {
    isTRUE(pairwise_saved_run_interrupted(saved))
  } else tryCatch(identical(pairwise_decisions_read_manifest(sidecar, limit = 8192L), intent),
                  error = function(e) FALSE)
  list(report = report, manifest = manifest, directory = directory, managed = !is.null(backend$managed),
       status = list(reference = saved, run_status = report$run_status, data = report$data,
                     interrupted = interrupted, reference_path = intent$reference))
}

pairwise_require_ordinary_decisions_jsonl <- function(format) {
  if (!identical(format, "jsonl")) {
    pairwise_config_error("pairs", paste("Ordinary synthetic Decisions requires a .jsonl schedule.",
      "Use write_pairwise_pairs() to save your data frame to a new .jsonl file for a new run"))
  }
}

pairwise_ordinary_decisions_pair_source <- function(target) {
  sources <- Filter(function(x) identical(x$role, "pair"), target$manifest$sources)
  if (length(sources) != 1L) pairwise_decisions_error("sealed ordinary Decisions schedule")
  source <- sources[[1L]]
  pairwise_require_ordinary_decisions_jsonl(source$format)
  source
}

pairwise_ordinary_decisions_schedule <- function(target) {
  fail <- function() pairwise_decisions_error("sealed ordinary Decisions schedule")
  source <- pairwise_ordinary_decisions_pair_source(target)
  artifact <- source$snapshot
  if (!identical(source$schema_version, 1L) ||
      !pairwise_batch_count(source$record_count) || source$record_count == 0L ||
      !identical(source$record_count, target$manifest$logical_task_count) ||
      !pairwise_sha256(source$raw_sha256) ||
      !identical(source$byte_length, artifact$byte_length) ||
      !identical(source$raw_sha256, artifact$sha256) || !pairwise_batch_count(artifact$byte_length) ||
      artifact$byte_length > 16L * 1024L * 1024L ||
      !identical(artifact$relative_path, pairwise_decisions_object_path(artifact$sha256))) fail()
  path <- if (isTRUE(target$managed)) {
    pairwise_path(source$original_location, "pairs")
  } else paste0(target$directory, "/", artifact$relative_path)
  if (!identical(pairwise_saved_run_real_path(path), path)) fail()
  text <- pairwise_decisions_checked_text(path, artifact, fail)
  if (!validUTF8(text)) fail()
  rows <- lapply(strsplit(text, "\r\n|\r|\n")[[1L]], pairwise_decisions_jsonl_record)
  if (!identical(length(rows), source$record_count) ||
      !all(vapply(rows, backend_json_object, logical(1L)))) fail()
  chr <- c("pair_id", "pair_uid", "left_item_id", "right_item_id", "trait_id")
  columns <- lapply(stats::setNames(chr, chr), function(field) vapply(rows, `[[`, "", field))
  for (field in c("original_order", "presented_order")) {
    columns[[field]] <- lapply(rows, function(row) {
      # PairTask defaults an omitted order to the two authenticated item IDs.
      order <- if (field %in% names(row)) row[[field]] else row[c("left_item_id", "right_item_id")]
      unlist(order, use.names = FALSE)
    })
  }
  for (field in c("source_pair_uid", "reversal_group")) {
    if (any(vapply(rows, function(row) !is.null(row[[field]]), logical(1L)))) {
      columns[[field]] <- pairwise_decisions_field(rows, function(row) row[[field]])
    }
  }
  for (field in c("repetition_index", "is_reversal")) {
    if (any(vapply(rows, function(row) !is.null(row[[field]]), logical(1L)))) {
      columns[[field]] <- unlist(lapply(rows, function(row) row[[field]] %||%
        if (field == "repetition_index") 0L else FALSE))
    }
  }
  pairs <- tibble::as_tibble(columns)
  schedule <- pairwise_decisions_schedule(pairs)
  list(pairs = pairs, schedule = schedule, source = list(
    requested_model = target$manifest$generation$model, role = "pair",
    raw_sha256 = source$raw_sha256,
    normalized_schedule_sha256 = pairwise_batch_schedule_commitment(schedule$wires)$sha256))
}

pairwise_read_ordinary_decisions_cut <- function(reference, digest, executable, destination = NULL) {
  if (!pairwise_sha256(digest)) pairwise_config_error("handoff_sha256", "supply the exact saved cut digest")
  intent <- pairwise_read_ordinary_decisions(reference, portable = !is.null(destination))
  checked <- pairwise_ordinary_decisions_backend(executable, intent)
  backend <- checked$backend
  portable <- !is.null(backend$managed)
  if (portable && is.null(destination)) pairwise_config_error("destination", "use the saved separate export directory")
  if (!portable && !is.null(destination)) pairwise_config_error("destination", "only managed synthetic Decisions uses a separate export directory")
  coordinates <- if (portable) {
    destination <- pairwise_base_dir(destination)
    c(paste0("--run=", intent$run_id), paste0("--destination=", destination), "--json")
  } else pairwise_native_batch_args(intent)
  opened <- pairwise_batch_query(backend, c("results", "open-decisions"),
    c(coordinates, paste0("--handoff-sha256=", digest)), intent$run_id, pairwise_decisions_run_error)
  directory <- destination %||% pairwise_decisions_run_directory(intent$store, intent$run_id)
  path <- pairwise_decisions_handoff_reply(opened, directory, digest, checked$pin$decisions_snapshot_version)
  if (!identical(pairwise_saved_run_real_path(path), path)) pairwise_decisions_error("ordinary Decisions handoff")
  receipt <- pairwise_decisions_read_manifest(path, digest, limit = 16384L)
  if (!identical(receipt$run_id, intent$run_id) ||
      !identical(receipt$handoff_version, checked$pin$decisions_snapshot_version) ||
      !pairwise_sha256(receipt$source_manifest_sha256)) pairwise_decisions_error("ordinary Decisions handoff")
  seal <- pairwise_saved_ordinary_decisions_seal(intent, receipt$source_manifest_sha256)
  if (portable) {
    manifest <- pairwise_decisions_read_manifest(
      file.path(directory, pairwise_decisions_object_path(seal)), seal, limit = 1024L * 1024L)
    if (!identical(manifest$run_id, intent$run_id) ||
        !identical(manifest$preparation_identity, intent$preparation_identity) ||
        !identical(manifest$task_kind, "pairwise") || !identical(manifest$generation$provider, "mock") ||
        !identical(manifest$generation$endpoint, "synthetic") || !identical(manifest$generation$model, intent$model)) {
      pairwise_decisions_error("managed synthetic Decisions preparation")
    }
    target <- list(manifest = manifest, directory = directory, managed = TRUE)
    ref <- list(run_id = intent$run_id, store = intent$store, source_manifest_sha256 = seal)
  } else {
    target <- pairwise_ordinary_decisions_status(intent, backend, seal)
    ref <- target$status$reference
  }
  verified <- pairwise_ordinary_decisions_schedule(target)
  pairs <- verified$pairs
  schedule <- verified$schedule
  source <- verified$source
  coverage <- NULL
  read <- function(kind) {
    reply <- pairwise_batch_query(backend, c("results", "read-decisions"),
      c(coordinates, paste0("--handoff-sha256=", digest),
        paste0("--kind=", kind), "--max-response-bytes=16777216"), ref$run_id,
      envelope_command = "results")
    data <- reply$data
    text <- data$jsonl
    if (!identical(data$delivery_version, 1L) || !identical(data$handoff_sha256, digest) ||
        !identical(data$kind, kind) || !pairwise_string(text) ||
        !pairwise_sha256(data$artifact_sha256) || !pairwise_batch_count(data$byte_length) ||
        !isTRUE(nchar(text, type = "bytes") == data$byte_length) ||
        !pairwise_batch_matches_sha(charToRaw(enc2utf8(text)), data$artifact_sha256) ||
        (nzchar(text) && !endsWith(text, "\n")) ||
        !identical(data$coverage$planned_assessments, length(schedule$wires)) ||
        !pairwise_batch_json_same(data$coverage, receipt$coverage) ||
        (!is.null(coverage) && !pairwise_batch_json_same(coverage, data$coverage))) {
      pairwise_decisions_error("ordinary Decisions cut delivery")
    }
    coverage <<- data$coverage
    strsplit(text, "\n", fixed = TRUE)[[1L]]
  }
  lines <- read("results")
  rows <- lapply(lines, pairwise_decisions_jsonl_record)
  canonical <- list(rows = rows, hashes = vapply(seq_along(lines), function(i) {
    pairwise_decisions_result_hash(lines[[i]], rows[[i]])
  }, ""))
  questions <- lapply(read("questions"), pairwise_decisions_jsonl_record)
  physical <- lapply(read("physical"), pairwise_decisions_jsonl_record)
  mapped <- pairwise_decisions_map(pairs, schedule, source, questions, physical, canonical,
                                  backend$schemas, ref$run_id, ref$source_manifest_sha256, "mock")
  list(mapping_version = 1L, provenance = list(run_id = ref$run_id, store = ref$store,
    manifest = list(totals = list(logical_tasks = coverage$planned_assessments)),
    source = source, source_manifest_sha256 = ref$source_manifest_sha256,
    handoff_sha256 = digest, destination = destination, cut_complete = mapped$cut_complete, coverage = coverage,
    synthetic = TRUE), audit = mapped$audit, scientific = mapped$scientific, model = mapped$model)
}
