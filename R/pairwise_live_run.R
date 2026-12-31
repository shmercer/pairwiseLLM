#' Prepare, execute, and reopen fixed generative comparisons
#'
#' @param spec A [pairwise_spec()] for a supported V3 generative route with
#'   an explicit `"live"` or `"bulk_live"` mode and an authored fixed schedule.
#' @param run_id A new character run ID.
#' @param store The project folder for the run. A compatible backend keeps the original run in private local storage.
#' @param reference Path to a new run reference file, or to the saved reference
#'   when inspecting or continuing. Keep its configuration and seal beside it.
#' @param executable Installed console path. Omit for ordinary discovery.
#' @param progress `NULL` shows progress in interactive R. `TRUE` enables it
#'   in scripts and `FALSE` suppresses progress.
#' @param timeout Optional positive elapsed limit in seconds. It includes
#'   discovery, preparation, execution and verification when those phases
#'   are part of the call. Omit it for no overall deadline.
#' @param max_new_requests Optional positive integer. Admit at most that many
#'   new original physical requests during this invocation.
#' @param pairs The original fixed schedule used in `spec`.
#' @param include_audit,on_chunk,chunk_size Reopening options passed to
#'   [import_pairwise_live_results()]. Use a callback to receive result and
#'   usage pages in original schedule order.
#' @return Preparation, execution and status return the verified backend
#'   envelope. Reopening returns the verified scientific and physical
#'   evidence from [import_pairwise_live_results()].
#'   Supported Gemini Developer runs may report `data$gemini_cache_usage`
#'   in status. Use [pairwise_live_status()] for current cache resources on
#'   managed runs. The saved cut keeps frozen physical member evidence.
#'   Cache resource accounting is separate from physical member
#'   token usage. An unresolved create may have an unknown charge.
#' @details Preparation and status are credential-free. Execution uses the
#'   configured credential for the original route and account. Resume requires
#'   the saved seal and unchanged original store and inputs. It preserves
#'   successful and unresolved submissions without sending them again.
#'   Inspect partial work with `pairwise_live_status()` before explicitly
#'   continuing. Result admission verifies each winner in its original essay
#'   orientation. Reversed or repeated presentations may yield different winners.
#' @seealso [pairwise_request_usage()], [pairwise_coverage()]
#' @family saved generative comparisons
#' @param view Read the original or cumulative verified cut for a managed run.
#' @param automatic_retry Opt in to supported managed automatic retry. The default is off.
#' @export
prepare_pairwise_live <- function(spec, run_id = NULL, store = NULL, reference = NULL, executable = NULL,
                                  timeout = NULL, progress = NULL, automatic_retry = FALSE) {
  prepare_original_pairwise_live(spec, run_id, store, reference, executable, progress,
                                  pairwise_execution_deadline(timeout, reference), automatic_retry)
}

prepare_original_pairwise_live <- function(spec, run_id, store, reference, executable, progress,
                                            deadline, automatic_retry = FALSE) {
  report <- pairwise_operation_progress(progress, "Comparisons")
  if (!is.null(report)) report("Checking the local comparison contract")
  wire <- pairwise_spec_wire(spec)
  if (!identical(wire$schema_version, 3L) || !pairwise_original_live_route(wire) ||
      !pairwise_string(wire$execution$mode) || !wire$execution$mode %in% c("live", "bulk_live")) {
    pairwise_config_error("spec", "use a supported V3 generative live route")
  }
  if (!is.null(report)) report("Preparing the original comparison run")
  named <- !is.null(store) || !is.null(reference)
  if (!is.null(reference)) {
    saved <- pairwise_locate_project_reference(pairwise_path(reference, "reference"),
                                               executable, preparing = TRUE,
                                               deadline = deadline)
    if (!is.null(saved)) {
      if (!is.null(store) && !identical(pairwise_saved_run_real_path(store),
                                        pairwise_saved_run_real_path(saved$project))) {
        pairwise_config_error("store", "the store and reference name different saved runs")
      }
      store <- saved$project
    }
  }
  public <- pairwise_study_location(store, reference, run_id, mode = "live", create = FALSE,
                                   executable = executable)
  project <- if (!file.exists(public$reference) || dir.exists(file.path(public$store, ".judgmentllm-project-v1"))) {
    pairwise_project_location(public$store, executable, TRUE, public$reference, deadline)
  }
  if (is.null(project)) {
    if (!dir.exists(public$store)) pairwise_original_live_error("original run location")
    location <- pairwise_study_location(public$store, public$reference, public$run_id, mode = "live")
  } else {
    workspace <- project$location$workspace
    location <- pairwise_study_location(workspace, paste0(workspace, ".live.json"),
                                        public$run_id, mode = "live")
  }
  run_id <- location$run_id
  store <- location$store
  reference <- location$reference
  if (named) {
    lock <- pairwise_preparation_lock(reference, deadline)
    on.exit(filelock::unlock(lock), add = TRUE)
  }
  if (!is.null(project)) wire <- pairwise_snapshot_project_sources(wire, store,
    retain = !file.exists(paste0(reference, ".study.json")))
  proof <- paste0(reference, ".study.json")
  fingerprint <- pairwise_study_fingerprint(wire, automatic_retry)
  if (pairwise_decisions_record_exists(reference)) {
    pairwise_match_study(proof, fingerprint)
    intent <- pairwise_read_original_live(reference, executable)
    if (!identical(intent$store, store)) pairwise_original_live_error("original run location")
    if (!is.null(location$explicit_id) && !identical(intent$run_id, location$explicit_id)) {
      pairwise_original_live_error("original run ID")
    }
    backend <- pairwise_original_live_backend(executable, intent, deadline)
    status <- tryCatch(pairwise_original_live_status(intent, backend, deadline, report),
      pairwisellm_backend_command_error = function(e) {
        if (is.null(project) || isTRUE(project$existing_only) ||
            !is.null(pairwise_original_live_seal(intent)) ||
            !identical(e$category, "not_found")) stop(e)
        config <- paste0(intent$reference, ".config.json")
        if (!identical(pairwise_decisions_file_sha(config), intent$configuration_file_sha256)) {
          pairwise_original_live_error("unchanged original configuration")
        }
        pairwise_batch_query(backend, c("runs", "prepare"),
          c(pairwise_native_batch_args(intent), paste0("--config=", config),
            if (automatic_retry) "--automatic-retry"), intent$run_id,
          pairwise_original_live_error, timeout = Inf, execution_deadline = deadline)
      })
    if (is.null(pairwise_original_live_seal(intent))) pairwise_original_live_save_seal(intent, status)
    pairwise_publish_project(project, store, run_id, deadline)
    return(c(status, list(saved_reference = reference, project_reference = if (!is.null(project)) public$reference,
                          reused = TRUE)))
  }
  if (pairwise_decisions_record_exists(paste0(reference, ".seal.json"))) {
    pairwise_config_error("reference", "choose a new file in its original local directory")
  }
  if (is.null(project) || isTRUE(project$existing_only)) {
    pairwise_config_error("store", "reopen the existing comparison using its saved reference")
  }
  backend <- pairwise_original_live_backend(project$backend$executable, execution_deadline = deadline)
  if (identical(wire$execution$cache_policy, "explicit") &&
      !pairwise_ordinary_cache_feature(wire$provider, "live") %in%
        pairwise_ordinary_backend_features(backend, deadline)) {
    pairwise_config_error("spec", "the installed backend cannot execute this explicit-cache live route")
  }
  automatic_retry <- pairwise_value(automatic_retry, "logical", "automatic_retry")
  managed_retry <- "managed-generative-live-retry-v1" %in% backend$live_protocols
  if (automatic_retry && !managed_retry) {
    pairwise_config_error("automatic_retry", "use a compatible managed generative backend")
  }
  if (!managed_retry) wire$execution$original_only <- TRUE
  pairwise_check_execution_deadline(deadline)
  config <- paste0(reference, ".config.json")
  pairs_path <- paste0(reference, ".pairs.jsonl")
  if (!file.exists(pairs_path) && !file.copy(wire$pairs, pairs_path)) {
    pairwise_config_error("pairs", "could not retain the authored schedule")
  }
  if (!identical(judgment_hash(wire$pairs), judgment_hash(pairs_path))) {
    pairwise_original_live_error("unchanged private pair schedule")
  }
  wire$pairs <- pairs_path
  if (!file.exists(config)) write_pairwise_wire(wire, config)
  serialized <- paste0(pairwise_encode_json(wire), "\n")
  if (!identical(pairwise_decisions_file_sha(config), paste0(openssl::sha256(charToRaw(serialized))))) {
    pairwise_original_live_error("unchanged private staged configuration")
  }
  if (file.exists(proof)) pairwise_match_study(proof, fingerprint)
  else write_pairwise_wire(list(fingerprint = fingerprint), proof)
  intent <- c(
    list(reference_version = 1L, run_id = run_id, store = store, reference = reference,
         configuration_file_sha256 = pairwise_decisions_file_sha(config),
         backend_payload_sha256 = backend$managed$package_payload_sha256),
    wire[c("provider", "endpoint", "model")], list(mode = wire$execution$mode)
  )
  if (managed_retry) intent$managed_live_retry <- TRUE
  write_pairwise_wire(intent, reference)
  status <- pairwise_batch_query(backend, c("runs", "prepare"),
    c(pairwise_native_batch_args(intent), paste0("--config=", config),
      if (automatic_retry) "--automatic-retry"), run_id,
    pairwise_original_live_error, timeout = Inf, execution_deadline = deadline,
    on_error = function(report, status) pairwise_original_live_diagnostic("runs prepare", report, status),
    wait_callback = if (!is.null(report)) function() report())
  pairwise_original_live_save_seal(intent, status)
  pairwise_publish_project(project, store, run_id, deadline)
  if (!is.null(report)) report("Preparation complete")
  if (pairwise_progress_enabled(progress)) {
    message("Saved run: ", if (is.null(project)) reference else public$reference, " (", status$data$planned_tasks, " planned comparisons)")
  }
  c(status, list(saved_reference = reference, project_reference = if (!is.null(project)) public$reference,
                 reused = FALSE))
}

#' @rdname prepare_pairwise_live
#' @export
run_pairwise_live <- function(spec, run_id = NULL, store = NULL, reference = NULL, executable = NULL,
                              progress = NULL, timeout = NULL,
                              max_new_requests = NULL, automatic_retry = FALSE) {
  deadline <- pairwise_execution_deadline(timeout, reference)
  prepared <- prepare_original_pairwise_live(spec, run_id, store, reference, executable,
                                             progress, deadline, automatic_retry)
  if (isTRUE(prepared$reused)) {
    message("The comparison original already exists. Use resume_pairwise_live_run() to continue it.")
    return(prepared)
  }
  resume_original_pairwise_live(prepared$saved_reference, executable, progress, max_new_requests, deadline)
}

#' @rdname prepare_pairwise_live
#' @export
pairwise_live_status <- function(reference, executable = NULL) {
  intent <- pairwise_read_original_live(reference, executable)
  pairwise_original_live_status(intent, pairwise_original_live_backend(executable, intent))
}

#' @rdname prepare_pairwise_live
#' @details Call `stop_pairwise_live_run()` in a second session to stop local
#'   live or bulk-live scheduling on the saved reference. The stop is permanent.
#'   Earlier requests can still settle. Ctrl+C interrupts the current call.
#'   Use [pairwise_live_status()] and [read_pairwise_live_run()] to inspect the
#'   original work and recover available judgments.
#' @export
stop_pairwise_live_run <- function(reference, executable = NULL) {
  intent <- pairwise_read_original_live(reference, executable)
  backend <- pairwise_original_live_backend(executable, intent)
  if (!"managed-execution-controls-v1" %in% backend$live_protocols) {
    pairwise_config_error("executable", "local stop requires the reviewed execution-controls backend")
  }
  status <- pairwise_original_live_status(intent, backend)
  seal <- pairwise_verify_original_live_status(intent, status)
  reply <- pairwise_batch_query(backend, c("runs", "cancel"),
    c(pairwise_native_batch_args(intent), paste0("--expected-seal=", seal)),
    intent$run_id, pairwise_original_live_error)
  pairwise_verify_original_live_status(intent, reply, seal)
  if (!identical(reply$data$local_scheduling_stopped, TRUE)) {
    pairwise_original_live_error("the checked local scheduling stop")
  }
  reply
}

#' @rdname prepare_pairwise_live
#' @param pair_uid Occurrence ID to preview from the original schedule.
#' @export
preview_pairwise_live <- function(reference, pair_uid, executable = NULL, timeout = NULL) {
  pair_uid <- pairwise_value(pair_uid, "id", "pair_uid")
  deadline <- pairwise_execution_deadline(timeout, reference)
  selected <- pairwise_original_live_inspection(reference, executable, deadline)
  intent <- selected$intent
  backend <- selected$backend
  status <- pairwise_original_live_status(intent, backend, deadline)
  seal <- pairwise_verify_original_live_status(intent, status)
  process <- run_backend_process(backend$executable,
    c("runs", "preview", pairwise_native_batch_args(intent),
      paste0("--expected-seal=", seal), paste0("--pair-uid=", pair_uid)),
    max_stdout_bytes = 16L * 1024L^2 + 4096L, execution_deadline = deadline)
  response <- parse_backend_control(process$stdout, "runs preview")
  if (!identical(process$status, 0L) || !identical(response$status, "ok")) {
    pairwise_backend_command_error("runs preview", process$status, response$error$category)
  }
  report <- response$data
  if (!identical(report$prepared_request_preview_version, 1L) ||
      !pairwise_string(report$availability) ||
      !report$availability %in% c("exact", "minimal_capture", "withheld") ||
      (identical(report$availability, "exact") &&
       (!identical(report$preparation_run_id, intent$run_id) ||
        !pairwise_batch_same(report, intent, c("provider", "endpoint", "model", "mode")) ||
        !is.list(report$requests) || length(report$requests) != 1L ||
        !pairwise_prepared_bytes_match(report$requests[[1L]]$prompt_text, report$requests[[1L]]$prompt) ||
        !pairwise_prepared_bytes_match(report$requests[[1L]]$payload_text, report$requests[[1L]]$payload)))) {
    pairwise_original_live_error("prepared preview")
  }
  report
}

#' @rdname prepare_pairwise_live
#' @export
resume_pairwise_live_run <- function(reference, executable = NULL,
                                     progress = NULL, timeout = NULL,
                                     max_new_requests = NULL) {
  resume_original_pairwise_live(reference, executable, progress, max_new_requests,
                                 pairwise_execution_deadline(timeout, reference))
}

resume_original_pairwise_live <- function(reference, executable, progress, max_new_requests, deadline) {
  progress <- pairwise_progress_enabled(progress)
  report <- pairwise_operation_progress(progress, "Comparisons")
  if (!is.null(report)) report("Verifying the saved comparison run")
  pairwise_check_execution_deadline(deadline)
  if (!is.null(max_new_requests) &&
      (!pairwise_batch_count(max_new_requests) || max_new_requests < 1 ||
       max_new_requests > .Machine$integer.max)) {
    pairwise_config_error("max_new_requests", "use a positive integer")
  }
  intent <- pairwise_read_original_live(reference, executable)
  backend <- pairwise_original_live_backend(executable, intent, deadline)
  status <- pairwise_original_live_status(intent, backend, deadline, report)
  seal <- pairwise_original_live_seal(intent)
  if (is.null(seal)) seal <- pairwise_original_live_save_seal(intent, status)
  if (status$run_status %in% c("completed", "cancelled") &&
      identical(status$data$unresolved_submissions, 0L) &&
      !isTRUE(status$data$recovery_required)) return(status)
  config <- paste0(intent$reference, ".config.json")
  if (!identical(pairwise_saved_run_real_path(config), config) ||
      !identical(pairwise_decisions_file_sha(config), intent$configuration_file_sha256)) {
    pairwise_original_live_error("original configuration")
  }
  args <- c("runs", "start", pairwise_native_batch_args(intent),
    paste0("--preparation-seal=", seal),
    if (!is.null(max_new_requests)) paste0("--max-new-requests=", as.integer(max_new_requests)),
    if (progress) "--progress-jsonl")
  variables <- switch(intent$provider, openai = "OPENAI_API_KEY", anthropic = "ANTHROPIC_API_KEY",
                      gemini = c("GOOGLE_API_KEY", "GEMINI_API_KEY"))
  credentials <- Sys.getenv(variables, unset = NA_character_, names = TRUE)
  credentials <- credentials[!is.na(credentials) & nzchar(trimws(credentials))]
  if (!length(credentials)) pairwise_config_error("credentials", "configure the original provider account in this R session")
  credential <- function(name) if (name %in% names(credentials)) credentials[[name]]
  if (!is.null(report)) report("Waiting for provider requests and retained results")
  interruption_ref <- if (isTRUE(intent$managed_live_retry)) {
    c(intent, list(source_manifest_sha256 = seal))
  }
  result <- pairwise_run_backend_operation(
    interruption_ref,
    backend$executable, args, timeout = Inf, execution_deadline = deadline,
    openai_key = credential("OPENAI_API_KEY"),
    anthropic_key = credential("ANTHROPIC_API_KEY"),
    gemini_env = credentials[names(credentials) %in% c("GOOGLE_API_KEY", "GEMINI_API_KEY")],
    generative_live = TRUE,
    stderr_callback = if (progress) pairwise_original_live_progress(intent$mode, report),
    wait_callback = if (!is.null(report)) function() report()
  )
  reply <- parse_backend_control(result$stdout, "runs start")
  if (!result$status %in% c(0L, 3L) ||
      !identical(reply$status, if (result$status == 0L) "ok" else "partial")) {
    pairwise_original_live_diagnostic("runs start", reply, result$status)
    pairwise_backend_command_error("runs start", result$status, reply$error$category)
  }
  pairwise_verify_original_live_status(intent, reply, seal)
  if (progress) pairwise_report_unresolved_gemini_cache(reply$data$gemini_cache_usage)
  reply
}

#' @rdname prepare_pairwise_live
#' @param bundle_id Optional exact bundle ID from a previously read managed live cut.
#' @export
read_pairwise_live_run <- function(reference, pairs = NULL, executable = NULL, include_audit = TRUE,
                                   on_chunk = NULL, chunk_size = 1024L, timeout = NULL,
                                   progress = NULL, view = c("cumulative", "original"), bundle_id = NULL) {
  view <- match.arg(view)
  deadline <- pairwise_execution_deadline(timeout, reference)
  report <- pairwise_operation_progress(progress, "Comparisons")
  if (!is.null(report)) report("Verifying the saved run and original reference")
  selected <- pairwise_original_live_inspection(reference, executable, deadline)
  intent <- selected$intent
  backend <- selected$backend
  seal <- pairwise_original_live_seal(intent)
  status <- pairwise_original_live_status(intent, backend, deadline, report)
  if (is.null(seal)) seal <- pairwise_original_live_save_seal(intent, status)
  if (is.null(pairs)) {
    file <- paste0(intent$reference, ".config.json")
    if (!identical(pairwise_decisions_file_sha(file), intent$configuration_file_sha256)) {
      pairwise_original_live_error("saved original configuration")
    }
    config <- jsonlite::fromJSON(file, simplifyVector = FALSE)
    pairs <- pairwise_saved_pairs(config$pairs)
  }
  result <- pairwise_import_live_results(pairs, intent$run_id, intent$store, seal, backend,
                                          include_audit, on_chunk, chunk_size, progress, deadline,
                                          view = if (isTRUE(intent$managed_live_retry)) view else NULL,
                                          saved_route = intent[c("provider", "endpoint", "model")], bundle_id = bundle_id)
  if (!is.null(report)) report("Saved results verified")
  # Managed snapshots keep only cut-scoped evidence. The current resource
  # accounting remains available from pairwise_live_status().
  cache <- if (!isTRUE(intent$managed_live_retry)) status$data$gemini_cache_usage
  if (!is.null(on_chunk)) {
    if (!is.null(cache)) result$gemini_cache_usage <- cache
    return(invisible(result))
  }
  if (!is.null(cache)) result$provenance$gemini_cache_usage <- cache
  result
}

pairwise_original_live_route <- function(wire) {
  paste(wire$provider, wire$endpoint) %in%
    c("openai responses", "anthropic messages", "gemini models.generate_content")
}

pairwise_live_timeout <- function(timeout) {
  if (!pairwise_number(timeout) || timeout <= 0) {
    pairwise_config_error("timeout", "supply a positive local deadline")
  }
}

pairwise_original_live_error <- function(field) {
  stop(errorCondition(sprintf("Could not verify the original generative run %s.", field),
                      class = "pairwisellm_original_live_reference_error"))
}

pairwise_original_live_diagnostic <- function(command, reply, status) {
  error <- reply$error
  if (!identical(reply$status, "error")) return(invisible(NULL))
  known <- switch(command,
    `runs prepare` = if (identical(error$category, "unsupported_capability")) {
      c("Native output is unavailable for this provider, model, schema and settings.",
        "Native output requires reviewed exact-scope qualification.",
        "The reviewed native output scope excludes this assessment shape.")
    },
    `runs start` = if (identical(error$category, "validation")) {
      "Continue this original generative live run with its original provider credential."
    }
  )
  if (is.character(error$message) && length(error$message) == 1L && error$message %in% known) {
    stop(errorCondition(error$message, class = "pairwisellm_backend_command_error",
                        command = command, exit_status = status, category = error$category))
  }
}

pairwise_original_live_inspection <- function(reference, executable, deadline) {
  details <- pairwise_project_reference_details(reference, "live", executable, deadline)
  intent <- pairwise_read_original_live(details$reference, resolved = TRUE)
  registry <- details$registry
  if (!is.null(registry) && !pairwise_backend_explicit(executable)) {
    pin <- read_backend_pin()
    roles <- pairwise_saved_backend_roles(pin, intent$backend_payload_sha256)
    # Reuse the identity receipt only for the preferred current managed
    # installation. Recheck its launch chain after resolving the saved project.
    if (identical(registry$managed$package_payload_sha256, pin[[roles[[1L]]]]$package_payload_sha256)) {
      pairwise_check_execution_deadline(deadline)
      checked <- tryCatch(find_backend_executable(registry$executable),
                          pairwisellm_backend_not_found = function(e) NULL)
      pairwise_check_execution_deadline(deadline)
      if (!identical(checked, registry$executable) ||
          !identical(judgment_selected_kit(checked), "current")) registry <- NULL
    } else registry <- NULL
  } else {
    registry <- NULL
  }
  backend <- pairwise_original_live_backend(executable, intent, deadline, registry)
  list(intent = intent, backend = backend)
}

pairwise_original_live_backend <- function(executable, intent = NULL, execution_deadline = NULL,
                                           verified_backend = NULL) {
  backend <- if (!is.null(verified_backend)) {
    verified_backend
  } else if (is.null(intent)) {
    pairwise_new_managed_backend(executable, execution_deadline = execution_deadline)
  } else pairwise_current_managed_backend(executable, payload = intent$backend_payload_sha256,
                                           execution_deadline = execution_deadline)
  process <- run_backend_information(backend$executable, "--capabilities",
                                 timeout = 5, max_output_bytes = 4096L,
                                 execution_deadline = execution_deadline)
  protocols <- tryCatch(jsonlite::parse_json(process$stdout), error = function(e) NULL)
  if (!identical(process$status, 0L) || !"generative-original-live-v1" %in% protocols) {
    pairwise_original_live_error("backend capability")
  }
  backend$live_protocols <- protocols
  backend
}

pairwise_read_original_live <- function(reference, executable = NULL, resolved = FALSE) {
  if (!resolved) reference <- pairwise_project_reference_path(reference, "live", executable)
  intent <- pairwise_decisions_read_manifest(reference, limit = 16384L)
  fields <- c("reference_version", "run_id", "store", "reference", "configuration_file_sha256",
              "backend_payload_sha256", "provider", "endpoint", "model", "mode")
  if (isTRUE(intent$managed_live_retry)) fields <- c(fields, "managed_live_retry")
  if (!backend_json_object(intent) || !setequal(names(intent), fields) ||
      !identical(intent$reference_version, 1L) || !identical(intent$reference, reference) ||
      !identical(pairwise_saved_run_real_path(reference), reference) ||
      !pairwise_id(intent$run_id) || !pairwise_id(intent$model) ||
      !pairwise_original_live_route(intent) || !pairwise_string(intent$mode) ||
      !intent$mode %in% c("live", "bulk_live") ||
      !pairwise_sha256(intent$configuration_file_sha256) ||
      !pairwise_sha256(intent$backend_payload_sha256) ||
      !identical(pairwise_base_dir(intent$store), intent$store)) {
    pairwise_original_live_error("identity")
  }
  intent
}

pairwise_original_live_seal <- function(intent) {
  path <- paste0(intent$reference, ".seal.json")
  if (!pairwise_decisions_record_exists(path)) return(NULL)
  record <- pairwise_decisions_read_manifest(path, limit = 16384L)
  if (!backend_json_object(record) ||
      !setequal(names(record), c("intent", "source_manifest_sha256")) ||
      !identical(record$intent, intent) || !pairwise_sha256(record$source_manifest_sha256)) {
    pairwise_original_live_error("saved seal")
  }
  record$source_manifest_sha256
}

pairwise_verify_original_live_status <- function(intent, status, seal = NULL) {
  ref <- status$data$generative_run
  if (!identical(status$run_id, intent$run_id) ||
      !identical(status$data$task_kind, "pairwise") ||
      !pairwise_batch_same(status$data, intent, c("provider", "endpoint", "model")) ||
      !pairwise_decisions_reply_store_matches(status, intent$store) ||
      !backend_json_object(ref) || !identical(ref$reference_version, 1L) ||
      !identical(isTRUE(ref$managed_live_retry), isTRUE(intent$managed_live_retry)) ||
      !pairwise_batch_same(ref, intent, c("run_id", "mode", "configuration_file_sha256")) ||
      !identical(pairwise_base_dir(ref$store), intent$store) ||
      !pairwise_sha256(ref$source_manifest_sha256) ||
      (!is.null(seal) && !identical(ref$source_manifest_sha256, seal))) {
    pairwise_original_live_error("backend reference")
  }
  cache <- status$data$gemini_cache_usage
  if (!is.null(cache) && !pairwise_valid_gemini_cache_usage(cache, intent$provider)) {
    pairwise_original_live_error("Gemini cache resource usage")
  }
  ref$source_manifest_sha256
}

pairwise_valid_gemini_cache_usage <- function(cache, provider) {
  counts <- c("create_intents", "confirmed_resources", "unresolved_creates",
              "rejected_creates", "resources_with_usage")
  totals <- c("confirmed_prefix_tokens", "estimated_storage_token_seconds")
  fields <- c("usage_version", counts, totals, "actual_charge_usd")
  if ("unsent_creates" %in% names(cache)) {
    counts <- c(counts, "unsent_creates")
    fields <- c(fields, "unsent_creates")
  }
  optional_count <- function(x) is.null(x) || pairwise_batch_count(x)
  identical(provider, "gemini") && backend_json_object(cache) &&
    setequal(setdiff(names(cache), "schema_version"), fields) &&
    (!("schema_version" %in% names(cache)) || identical(cache$schema_version, 1L)) &&
    identical(cache$usage_version, 1L) &&
    all(vapply(cache[counts], pairwise_batch_count, logical(1L))) &&
    all(vapply(cache[totals], optional_count, logical(1L))) &&
    (is.null(cache$actual_charge_usd) ||
      (pairwise_number(cache$actual_charge_usd) && cache$actual_charge_usd >= 0))
}

pairwise_report_unresolved_gemini_cache <- function(cache) {
  if (isTRUE(cache$unresolved_creates > 0L)) {
    message("A Gemini cache creation is unresolved. Inspect the saved run for recovery and possible charges.")
  }
}

pairwise_original_live_status <- function(intent, backend, deadline = NULL, report = NULL) {
  status <- pairwise_batch_query(backend, c("runs", "status"),
    pairwise_native_batch_args(intent), intent$run_id, pairwise_original_live_error,
    timeout = Inf, wait_callback = if (!is.null(report)) function() report(),
    execution_deadline = deadline)
  pairwise_verify_original_live_status(intent, status, pairwise_original_live_seal(intent))
  status
}

pairwise_original_live_save_seal <- function(intent, status) {
  seal <- pairwise_verify_original_live_status(intent, status)
  if (!identical(status$run_status, "submitted") ||
      !identical(status$data$executor_active, FALSE) ||
      !identical(status$data$untouched_original_requests, status$data$planned_requests) ||
      !identical(status$data$attempts, status$data$untouched_original_requests) ||
      !identical(status$data$results, 0L) ||
      !identical(status$data$unresolved_submissions, 0L)) {
    pairwise_original_live_error("unstarted preparation")
  }
  write_pairwise_wire(list(intent = intent, source_manifest_sha256 = seal),
                      paste0(intent$reference, ".seal.json"))
  seal
}

pairwise_original_live_progress <- function(mode, progress = NULL) {
  backend_stderr_line_reader(function(bytes) {
    line <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
    stages <- c("preparing", "executing", "settled", "partial", "failed", "interrupted")
    if (!backend_json_object(line) || !identical(line$schema_version, 1L) ||
        !identical(line$event, "live_progress") || !identical(line$mode, mode) ||
        !pairwise_string(line$stage) || !line$stage %in% stages) return(invisible(NULL))
    local <- if (backend_json_object(line$local)) line$local else list()
    counts <- list(
      planned = local$planned_requests, completed = local$completed_tasks,
      in_flight = line$physical_in_flight, peak = line$peak_physical_concurrency
    )
    counts <- Filter(function(x) pairwise_batch_count(x) && x <= .Machine$integer.max, counts)
    detail <- if (length(counts)) paste0(" (", paste(paste(names(counts), unlist(counts)),
                                                        collapse = ", "), ")") else ""
    cat("Comparison ", line$stage, detail, ".\n", sep = "", file = stderr())
    if (!is.null(progress)) progress(activity = TRUE)
  }, max_bytes = 511L)
}
