pairwise_study_batch_role <- "comparative_study_batch"
pairwise_study_batch_roles <- c(pairwise_managed_backend_roles, pairwise_study_batch_role, "comparative_study_batch_7669a86",
                                "comparative_study_batch_013fdc5")

pairwise_saved_study_batch_role <- function(ref, pin) {
  roles <- intersect(pairwise_study_batch_roles, names(pin))
  roles[vapply(pin[roles], identical, logical(1L), y = ref$backend)]
}

pairwise_is_study_batch <- function(ref, pin) length(pairwise_saved_study_batch_role(ref, pin)) == 1L

pairwise_study_batch_backend <- function(executable, pin, probe = FALSE, ref = NULL,
                                         execution_deadline = NULL, preparing = FALSE) {
  role <- if (is.null(ref)) pairwise_study_batch_role else pairwise_saved_study_batch_role(ref, pin)
  if (length(role) != 1L) pairwise_native_batch_error("the saved study Batch backend identity")
  if (is.null(ref)) {
    if (!pairwise_backend_explicit(executable)) {
      current <- if (preparing) {
        tryCatch(pairwise_new_managed_backend(executable, pin, execution_deadline),
                 pairwisellm_managed_backend_unavailable = function(e) NULL)
      } else pairwise_probe_current_managed_backend(executable, pin, execution_deadline)
      if (!is.null(current)) executable <- current$executable
    }
    executable <- find_backend_executable(executable)
    report <- probe_backend_identity(executable, execution_deadline = execution_deadline)
    roles <- c(pairwise_managed_backend_roles, role)
    matches <- roles[vapply(pin[roles], function(candidate) {
      !is.null(candidate) && identical(report$data[["package_payload_sha256"]], candidate$package_payload_sha256)
    }, logical(1L))]
    if (preparing) {
      if (pairwise_managed_backend_role %in% matches) role <- pairwise_managed_backend_role
      else if (length(matches) || !probe) pairwise_managed_upgrade()
      else return(NULL)
    } else if (length(matches)) role <- matches[[1L]] else if (probe) return(NULL)
  }
  pairwise_check_batch_backend_identity(executable, pin, role, "study-scale comparative Batch",
                                         execution_deadline = execution_deadline)
}

pairwise_study_output_cap <- function(settings) {
  backend_json_object(settings) && pairwise_batch_count(settings[["max_output_tokens"]]) &&
    settings$max_output_tokens > 0L
}

pairwise_study_batch_options <- function(options, provider) {
  # Supplying the documented default keeps small OpenAI jobs on the same
  # wave seal as larger runs. The backend still chooses its account policy.
  if (provider == "openai" && !length(options)) options$max_job_requests <- 5000L
  queue <- intersect(names(options), c("queue_input_tokens", "queue_utilization_percent"))
  if (length(queue) && provider != "openai") {
    pairwise_config_error(queue[[1L]], "queue overrides apply to OpenAI Responses Batch")
  }
  limits <- c(max_job_requests = 100000, max_job_input_bytes = 256000000,
              queue_input_tokens = 2^53 - 1, queue_utilization_percent = 100)
  vapply(names(options), function(name) {
    value <- options[[name]]
    if (!pairwise_batch_count(value) || value < 1 || value > limits[[name]]) {
      pairwise_config_error(name, sprintf("supply a whole number from 1 to %.0f", limits[[name]]))
    }
    paste0("--", gsub("_", "-", name, fixed = TRUE), "=", sprintf("%.0f", value))
  }, "", USE.NAMES = FALSE)
}

pairwise_study_local_timeout <- function(member_count, preparing = FALSE) {
  stopifnot(pairwise_batch_count(member_count))
  minimum <- if (preparing) 600 else 30
  if (member_count <= 10001L) return(minimum)
  # The verified local preparation and projection work grows with the member count.
  per_thousand <- if (preparing) 90 else 10
  min(86400, max(minimum, per_thousand * ceiling(member_count / 1000)))
}

pairwise_study_batch_prepare <- function(backend, args, run_id, progress, member_count,
                                         progress_report) {
  stream <- pairwise_batch_progress_enabled(progress, backend$executable,
                                             managed = !is.null(backend$managed))
  process <- run_backend_process(backend$executable,
    c("batch", "prepare", args, if (stream) "--progress-jsonl"),
    timeout = if (is.null(backend$managed)) {
      pairwise_study_local_timeout(member_count, preparing = TRUE)
    } else Inf,
    max_stdout_bytes = 8L * 1024L * 1024L,
    stderr_callback = if (stream) pairwise_batch_progress_reader(progress_report),
    wait_callback = if (!is.null(progress_report)) function() progress_report())
  report <- parse_backend_control(process$stdout, "batch prepare")
  if (!identical(process$status, 0L) || !identical(report$status, "ok") || !is.null(report$error)) {
    pairwise_storage_failure(report, "batch prepare", process$status)
    pairwise_backend_command_error("batch prepare", process$status, report$error$category)
  }
  if (!identical(report$run_id, run_id)) pairwise_native_batch_error("the prepared study run ID")
  report
}

pairwise_study_batch_target <- function(ref, backend, offset = NULL, execution_deadline = NULL,
                                        on_progress = NULL) {
  pairwise_check_execution_deadline(execution_deadline)
  args <- pairwise_native_batch_args(ref)
  if (!is.null(offset)) {
    offset <- pairwise_value(offset, "integer", "original_job_offset")
    if (offset < 0L) pairwise_config_error("original_job_offset", "supply a nonnegative job ordinal")
  }
  directory <- pairwise_batch_run_directory(ref$store, ref$run_id)
  source <- pairwise_batch_source_manifest(directory, ref$run_id, ref$source_manifest_sha256)
  manifest <- source$manifest
  pairwise_verify_native_batch_manifest(manifest, ref$kind, study = TRUE)
  timeout <- if (is.null(backend$managed)) pairwise_study_local_timeout(manifest$batch_member_count) else Inf
  status <- pairwise_batch_query(backend, c("batch", "status"),
    c(args, if (!is.null(offset)) paste0("--original-job-offset=", offset)),
    ref$run_id, pairwise_native_batch_error, timeout = timeout, execution_deadline = execution_deadline,
    wait_callback = if (!is.null(on_progress)) function() on_progress())
  if (!identical(status$data[["source_manifest_sha256"]], ref$source_manifest_sha256) ||
      !identical(pairwise_native_batch_directory(status, ref$store), directory)) {
    pairwise_native_batch_error("the preparation seal in the study Batch status")
  }
  pairwise_verify_native_batch_status(status, manifest)
  crosswalk <- pairwise_batch_file_crosswalk(backend, args, ref$run_id, directory,
    ref$source_manifest_sha256, error = pairwise_native_batch_error, timeout = timeout,
    execution_deadline = execution_deadline, on_progress = on_progress)
  links <- pairwise_batch_links(crosswalk, NULL, backend$schemas$batch_crosswalk,
    ref$source_manifest_sha256)
  pairwise_verify_native_batch_crosswalk(crosswalk, manifest, ref, execution_deadline)
  pairwise_verify_study_jobs(status, manifest, links, offset %||% 0L)
  pairwise_check_execution_deadline(execution_deadline)
  list(args = args, directory = directory, manifest = manifest,
       status = list(reference = ref, run_status = status$run_status, data = status$data,
                     crosswalk = links))
}

pairwise_verify_study_jobs <- function(report, manifest, links, offset = 0L) {
  fail <- function() pairwise_native_batch_error("the study Batch job page and original receipts")
  provider <- manifest$generation$provider
  data <- report$data
  jobs <- data[["original_jobs"]]
  capacity <- data[[paste0(provider, "_capacity")]]
  n <- manifest$batch_shard_count
  original <- Filter(function(link) identical(link$attempt_number, 1L), links)
  shard_ids <- unique(vapply(original, `[[`, "", "shard_id"))
  if (!backend_json_object(capacity) || !identical(capacity$original_job_count, n) ||
      length(shard_ids) != n || !pairwise_batch_array(jobs) || offset > n ||
      length(jobs) > n - offset || (offset < n && !length(jobs))) fail()
  end <- offset + length(jobs)
  cursor <- if (end < n) end
  if (!identical(capacity[["next_job_ordinal"]], cursor)) fail()

  if (provider == "gemini" && (!identical(capacity$backend, "developer") ||
      !pairwise_batch_count(capacity$accepted_original_jobs) ||
      capacity$accepted_original_jobs > n || capacity$accepted_original_jobs > data$batch$accepted_jobs)) fail()
  accepted <- remote <- character()
  for (i in seq_along(jobs)) {
    job <- jobs[[i]]
    ordinal <- offset + i - 1L
    if (!backend_json_object(job) || !identical(job$schema_version, 1L) ||
        !identical(job$ordinal, ordinal) || !identical(job$shard_id, shard_ids[[ordinal + 1L]])) fail()
    if (provider == "gemini") {
      if (!is.null(job$submission_id) && !pairwise_sha256(job$submission_id)) fail()
      next
    }
    proof <- job[["acceptance"]]
    if (identical(job$state, "accepted")) {
      if (!backend_json_object(proof) || !identical(proof$schema_version, 1L) ||
          !identical(proof$run_id, report$run_id) ||
          !identical(proof$source_manifest_sha256, data$source_manifest_sha256) ||
          !identical(proof$shard_id, job$shard_id) ||
          !pairwise_batch_accepted_receipt(proof$create_receipt) ||
          !identical(proof$submission_id, proof$create_receipt$instance_id) ||
          (provider == "anthropic" && !pairwise_sha256(job$create_proof_sha256))) fail()
      accepted <- c(accepted, proof$submission_id)
      remote <- c(remote, proof$create_receipt$remote_id)
    } else if (!is.null(proof) || !is.null(job[["create_proof_sha256"]])) fail()
  }
  if (anyDuplicated(accepted) || anyDuplicated(remote) ||
      (provider != "gemini" && offset == 0L && end == n &&
       data$batch$accepted_jobs > length(accepted) + data$batch$jobs - n)) fail()
}

pairwise_batch_require_cache_support <- function(manifest, backend, execution_deadline = NULL) {
  if (identical(manifest$execution[["cache_policy"]], "explicit") &&
      !pairwise_ordinary_cache_feature(manifest$generation$provider, "batch") %in%
        pairwise_ordinary_backend_features(backend, execution_deadline)) {
    pairwise_config_error("reference", "The installed backend cannot execute this explicit-cache Batch route.")
  }
}

pairwise_validate_batch_deadline <- function(seconds) {
  if (!is.null(seconds) && (!pairwise_number(seconds) || seconds <= 0 || seconds > 86400)) {
    pairwise_config_error("deadline_seconds", "supply a positive pass deadline of at most 86,400 seconds")
  }
}

pairwise_batch_execution_control <- function(reference, executable, action,
                                              timeout = NULL, progress = NULL) {
  deadline <- pairwise_execution_deadline(timeout, reference)
  reporter <- pairwise_operation_progress(progress, "Batch")
  if (!is.null(reporter)) reporter("Checking the original saved run")
  ref <- pairwise_verify_native_batch_reference(reference, executable, deadline)
  checked <- pairwise_study_batch_backend(executable, read_backend_pin(), ref = ref,
                                          execution_deadline = deadline)
  backend <- checked$backend
  scope <- pairwise_study_batch_target(ref, backend, execution_deadline = deadline,
                                       on_progress = reporter)
  provider <- scope$manifest$generation$provider
  feature <- if (action == "stop") "managed-execution-controls-v1" else
    paste0("managed-native-batch-", provider, "-cancel-v1")
  if (!feature %in% pairwise_ordinary_backend_features(backend, deadline)) {
    pairwise_config_error("reference", if (action == "stop")
      "local stop requires the reviewed execution-controls backend" else
      "provider cancellation is unavailable for this saved route. Use stop_pairwise_batch() and collect the original jobs")
  }
  if (action == "cancel" && isTRUE(scope$status$data$executor_active)) {
    stop(errorCondition(paste("The saved run has an active executor.",
      "Use stop_pairwise_batch() to stop local scheduling, then request cancellation once it drains."),
      class = "pairwisellm_batch_busy", reference = ref))
  }
  if (!is.null(reporter)) reporter(if (action == "stop") "Stopping local scheduling" else
    "Requesting cancellation for verified original jobs")
  seconds <- pairwise_check_execution_deadline(deadline)
  args <- c("batch", action, scope$args, paste0("--expected-seal=", ref$source_manifest_sha256),
    if (action == "cancel" && !is.null(seconds)) paste0("--deadline-seconds=", pairwise_encode_json(seconds)))
  process <- run_backend_process(backend$executable, args, timeout = Inf,
    openai_key = if (action == "cancel" && provider == "openai") pairwise_batch_openai_key(),
    anthropic_key = if (action == "cancel" && provider == "anthropic") pairwise_batch_key("ANTHROPIC_API_KEY"),
    managed_batch_cancel = action == "cancel", execution_deadline = deadline,
    wait_callback = if (!is.null(reporter)) function() reporter())
  reply <- pairwise_native_batch_control(process, paste("batch", action), ref, scope, study = TRUE)
  if (!isTRUE(reply$data$batch$local_stop)) pairwise_native_batch_error("the checked local scheduling stop")
  pass <- reply$data$cancel_pass
  if (action == "cancel" && !is.null(pass)) {
    dispositions <- c("unattempted", "read_failed", "skipped_terminal", "skipped_cancel_pending",
                      "acknowledged", "unknown", "refused_before_forward")
    if (!is.list(pass) || !identical(pass$schema_version, 1L) ||
        !all(dispositions %in% names(pass)) ||
        !all(vapply(pass[dispositions], pairwise_batch_count, logical(1))) ||
        !pairwise_batch_count(pass$selected) || pass$selected > 128L ||
        sum(unlist(pass[dispositions], use.names = FALSE)) != pass$selected ||
        !is.logical(pass$additional_eligible) || length(pass$additional_eligible) != 1L ||
        is.na(pass$additional_eligible) || !is.logical(pass$budget_exhausted) ||
        length(pass$budget_exhausted) != 1L || is.na(pass$budget_exhausted)) {
      pairwise_native_batch_error("the managed cancellation pass")
    }
  }
  list(reference = ref, exit_status = process$status, status = reply$status,
       run_status = reply$run_status, data = reply$data)
}

pairwise_study_batch_control <- function(ref, executable, action, pairs = NULL,
                                          wait_seconds = NULL, poll_interval_seconds = 30,
                                          deadline_seconds = NULL, max_result_rows = NULL,
                                          advance_waves = FALSE, original_only = FALSE, progress = NULL,
                                          execution_deadline = NULL) {
  if (!is.null(progress)) progress <- pairwise_value(progress, "logical", "progress")
  checked <- pairwise_study_batch_backend(executable, read_backend_pin(), ref = ref,
                                          execution_deadline = execution_deadline)
  backend <- checked$backend
  stream <- pairwise_batch_progress_enabled(progress, backend$executable,
                                             managed = !is.null(backend$managed))
  progress_report <- pairwise_operation_progress(progress, "Batch")
  if (!is.null(progress_report)) progress_report("Checking the saved run and original jobs")
  target <- pairwise_study_batch_target(ref, backend, execution_deadline = execution_deadline,
                                        on_progress = progress_report)
  manifest <- target$manifest
  pairwise_batch_require_cache_support(manifest, backend, execution_deadline)
  provider <- manifest$generation$provider
  if (!is.null(pairs)) pairwise_batch_verify_schedule(manifest, pairwise_batch_schedule(pairs))
  original_anthropic <- original_only && provider == "anthropic"
  if (original_only && !original_anthropic && advance_waves) {
    pairwise_config_error("original_only", "use original-only collection without wave advancement")
  }
  if (original_only && !original_anthropic &&
      (is.null(backend$managed) || !provider %in% c("openai", "gemini"))) {
    pairwise_config_error("original_only", "use a managed OpenAI or Gemini study Batch reference")
  }
  if (advance_waves && is.null(wait_seconds)) pairwise_config_error("advance_waves", "supply wait_seconds")
  local <- target$status$data$batch
  if (action %in% c("collect", "resume") && isTRUE(local$local_stop) &&
      local$accepted_jobs == 0L) {
    cut <- if (!original_only || original_anthropic) pairwise_publish_study_cut(ref, backend,
      wait_callback = if (!is.null(progress_report)) function() progress_report(),
      execution_deadline = execution_deadline)
    held <- local$unresolved_operations > 0L
    return(list(reference = ref, exit_status = if (held) 3L else 0L,
      status = if (held) "partial" else "ok", run_status = target$status$run_status,
      data = target$status$data, result_cut = cut))
  }
  if (isTRUE(local$local_stop)) advance_waves <- FALSE
  pairwise_validate_batch_deadline(deadline_seconds)
  if (!is.null(progress_report)) progress_report(switch(action, submit = "Submitting eligible original jobs",
    resume = "Continuing eligible original jobs", collect = "Collecting original jobs"))
  config <- if (!is.null(backend$managed) && identical(manifest$capture, "minimal")) {
    paste0("--config=", file.path(ref$store, "pairwise-batch-config.json"))
  }
  deadline_seconds <- pairwise_check_execution_deadline(execution_deadline) %||% deadline_seconds
  args <- c("batch", action, target$args, config,
    if (provider == "gemini") paste0("--gemini-developer-seal=", ref$source_manifest_sha256),
    if (original_only) "--original-only",
    if (advance_waves) "--advance-waves",
    if (!is.null(wait_seconds)) c("--wait", "--wait-seconds", pairwise_encode_json(wait_seconds),
      "--poll-interval-seconds", pairwise_encode_json(poll_interval_seconds)),
    if (!is.null(deadline_seconds)) c("--deadline-seconds", pairwise_encode_json(deadline_seconds)),
    if (!is.null(max_result_rows)) paste0("--max-result-rows=", max_result_rows),
    if (stream && action == "collect") "--progress-jsonl")
  # The managed backend bounds polling and each provider pass independently.
  # Local verification and publication can continue after a polling window.
  timeout <- if (!is.null(backend$managed)) Inf else
    max(60, (wait_seconds %||% deadline_seconds %||% 30) + 30)
  lost <- function(e) {
    if (inherits(e, "pairwisellm_execution_deadline") && identical(e$process_started, FALSE)) stop(e)
    stop(errorCondition(
      "The Batch response is unavailable. Inspect or recover the saved run before continuing.",
      class = "pairwisellm_batch_study_response_lost", reference = ref, action = action))
  }
  process <- tryCatch(pairwise_run_backend_operation(ref, backend$executable, args, timeout = timeout,
    openai_key = if (provider == "openai") pairwise_batch_openai_key(),
    anthropic_key = if (provider == "anthropic") pairwise_batch_key("ANTHROPIC_API_KEY"),
    anthropic_wave = provider == "anthropic",
    gemini_env = if (provider == "gemini") pairwise_gemini_batch_env(),
    stderr_callback = if (stream && action == "collect") pairwise_batch_progress_reader(progress_report),
    wait_callback = if (!is.null(progress_report)) function() progress_report(),
    execution_deadline = execution_deadline),
    pairwisellm_backend_process_error = lost)
  command <- paste("batch", action)
  report <- tryCatch({
    reply <- pairwise_native_batch_control(process, command, ref, target,
      study = TRUE, original_only = original_anthropic)
    pairwise_check_execution_deadline(execution_deadline, process_started = TRUE)
    reply
  }, pairwisellm_invalid_backend_control = lost, pairwisellm_execution_deadline = lost)
  data <- report$data
  if (!is.null(progress_report)) pairwise_report_unresolved_gemini_cache(data$gemini_cache_usage)
  result <- list(reference = ref, exit_status = process$status, status = report$status,
    run_status = report$run_status, data = data)
  result[[paste0(switch(action, submit = "submission", collect = "collection", resume = "resume"),
    "_backend")]] <- checked$pin
  if (action != "submit") {
    if (original_only && !original_anthropic) {
      return(result)
    }
    if (!is.null(progress_report) && data$batch$accepted_jobs > 0L) {
      progress_report("Verifying and publishing the result cut and its R reference")
    }
    stopped_without_receipts <- isTRUE(data$batch$local_stop) && data$batch$accepted_jobs == 0L
    result["result_cut"] <- list(if (original_anthropic && !stopped_without_receipts) {
      pairwise_study_original_audit(ref, backend, report, execution_deadline, progress_report)
    } else if (data$batch$accepted_jobs > 0L || stopped_without_receipts) {
      pairwise_publish_study_cut(ref, backend,
        wait_callback = if (!is.null(progress_report)) function() progress_report(),
        execution_deadline = execution_deadline)
    })
  }
  if (stream) message(sprintf("Batch: %s. Accepted jobs %d/%d, members without a local result %d.",
    report$status, data$batch$accepted_jobs, data$batch$jobs, data$batch$missing_members))
  result
}

pairwise_study_original_audit <- function(ref, backend, report, execution_deadline = NULL,
                                          on_progress = NULL) {
  data <- report$data
  audit <- data[["original_audit"]]
  fail <- function() pairwise_native_batch_error("the owned original Anthropic Batch audit")
  capacity <- data[["anthropic_capacity"]]
  projected <- data$batch[["accepted_jobs"]]
  retained <- capacity[["accepted_original_jobs"]]
  n <- capacity[["original_job_count"]]
  page <- data[["original_jobs"]]
  verified <- Filter(function(job) !is.null(job[["acceptance"]]), page)
  if (!pairwise_batch_count(projected) || !pairwise_batch_count(retained) ||
      !pairwise_batch_count(n) || !pairwise_batch_array(page) ||
      !identical(data$batch$jobs, n) || projected > retained || retained > n ||
      length(verified) > retained || retained > length(verified) + n - length(page)) fail()
  recovery <- "original_wave_create_recovery_required" %in% data$collection$codes
  unprojected <- retained > projected
  if (unprojected || recovery) {
    if (!unprojected || !recovery || !identical(report$status, "partial") ||
        !isTRUE(data$batch$recovery_required) || !is.null(audit)) fail()
    return(NULL)
  }
  if (projected == 0L) {
    if (!is.null(audit)) fail()
    return(NULL)
  }
  if (!backend_json_object(audit) ||
      !setequal(names(audit), c("schema_version", "bundle_id", "audit_manifest_sha256")) ||
      !identical(audit$schema_version, 1L) || !pairwise_sha256(audit$bundle_id) ||
      !pairwise_sha256(audit$audit_manifest_sha256)) fail()
  opened <- pairwise_open_study_cut(ref, backend$executable, audit$bundle_id,
    digest = audit$audit_manifest_sha256, prepare_crosswalk = TRUE,
    wait_callback = if (!is.null(on_progress)) function() on_progress(),
    execution_deadline = execution_deadline)
  if (opened$reference$scope != "original") fail()
  jobs <- pairwise_batch_jsonl(opened$bundle, "jobs.jsonl", project = function(job) {
    list(shard_id = job$preparation$shard_id, submission_id = job$submission_id, remote_id = job$remote_id)
  }, progress = function(...) {
    pairwise_check_execution_deadline(execution_deadline)
    if (!is.null(on_progress)) on_progress(...)
  })
  accepted <- Filter(function(job) !is.null(job$remote_id), jobs)
  expected <- lapply(verified, function(job) {
    list(shard_id = job$shard_id, submission_id = job$acceptance$submission_id,
         remote_id = job$acceptance$create_receipt$remote_id)
  })
  visible <- vapply(page, `[[`, "", "shard_id")
  actual <- Filter(function(job) job$shard_id %in% visible, accepted)
  if (length(accepted) != projected || !identical(actual, expected)) fail()
  opened$reference
}


pairwise_study_job_cursor <- function(data) {
  capacity <- data[c("openai_capacity", "anthropic_capacity", "gemini_capacity")]
  for (entry in capacity) {
    if (!is.null(entry)) return(entry[["next_job_ordinal"]])
  }
  NULL
}

#' Make a fixed comparative Batch schedule
#'
#' @param pairs A data frame with character `ID1` and `ID2` columns in
#'   original order, for example a selection from [make_pairs()].
#' @param criteria A data frame with character `trait_id`, `name` and
#'   `description` columns, also supplied to [pairwise_spec()].
#' @param repetitions A positive whole number of presentations per fixed pair.
#' @param include_reversals Add the reversed presentation after each repetition.
#' @return A tibble of scheduled comparative occurrences. Supply it to
#'   [write_pairwise_pairs()], [prepare_pairwise_batch()] and
#'   [import_pairwise_batch_results()].
#' @details Each supplied pair has its own identity. Rows follow the supplied
#'   pair order, then repetition, base before reversal, then criterion order.
#' @family native comparative Batch
#' @seealso [prepare_pairwise_batch()], [import_pairwise_batch_results()]
#' @export
make_pairwise_batch_schedule <- function(pairs, criteria, repetitions = 1L,
                                         include_reversals = FALSE) {
  schedule <- pairwise_fixed_decisions(pairs, criteria, repetitions, include_reversals)$pairs
  schedule$source_presentation_id <- NULL
  schedule$original_order <- unname(schedule$original_order)
  schedule$presented_order <- unname(schedule$presented_order)
  base <- schedule$repetition_index == 0L & !schedule$is_reversal
  source <- match(schedule$source_pair_uid, schedule$source_pair_uid[base])
  schedule$source_pair_uid <- schedule$pair_uid[base][source]
  schedule$source_pair_uid[base] <- NA_character_
  schedule
}
