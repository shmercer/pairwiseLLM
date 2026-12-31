#' Resume an original comparative Batch wave run
#'
#' @param reference The saved reference from [prepare_pairwise_batch()] for
#'   a managed study run or a historical sealed wave run. Historical pins
#'   include `openai_comparative_original_waves` or
#'   `openai_comparative_wave_wait`, `openai_comparative_wave_retry`,
#'   `openai_comparative_partitioned_retry`, `openai_comparative_portable_retry`,
#'   `openai_comparative_retry_wait`, `anthropic_comparative_original_waves`, `anthropic_comparative_expanded_waves`,
#'   `anthropic_comparative_large_input_waves`,
#'   `anthropic_comparative_partitioned_retry`, `anthropic_comparative_portable_retry`,
#'   `anthropic_comparative_wave_wait`, `anthropic_comparative_retry_wait`,
#'   the JudgmentLLM #274 pins `openai_comparative_expanded_waves` or
#'   `anthropic_comparative_retry_wait_274`, or the JudgmentLLM #262 build of
#'   `anthropic_comparative_expiration_retry`.
#' @param executable Installed JudgmentLLM console for the saved pin. With `NULL`,
#'   use the discovery order in [pairwisellm_backend()].
#' @param pairs Original scientific schedule, required for Anthropic Messages.
#' @param original_only On a managed OpenAI or Gemini run, resume
#'   only originally accepted jobs and return status without publishing a cut. Keep wave advancement off. Require Anthropic study original work under the
#'   backend's original-only guard. A registered retry causes a refusal.
#' @param progress Show study Batch resume progress. The default uses
#'   interactive POSIX progress when supported.
#' @return A list with the original `reference`, the `resume_backend` pin,
#'   integer `exit_status`, `status` (`"ok"` or `"partial"`), `run_status`
#'   and public Batch status `data`. Exit 3 leaves work pending. Read
#'   `data$original_jobs` for each sealed job's state and any create receipt.
#' @details On the managed study backend, resume reconciles and collects
#'   existing Responses, Messages and Gemini Developer work. For a bounded
#'   wait that can start eligible queued originals, use [collect_pairwise_batch()]
#'   with `wait_seconds` and `advance_waves = TRUE`. This includes an eligible
#'   managed Responses first job after a pre-dispatch failure or once its
#'   upload receipt is retained. Inspect [pairwise_batch_status()] on the
#'   same reference first. An uncertain upload or create remains held for
#'   reconciliation. A study response can include a named `result_cut`.
#'
#' Start the first wave with [submit_pairwise_batch()]. Keep the original
#'   provider key configured in R for remote continuation. Use
#'   `OPENAI_API_KEY` for Responses, `ANTHROPIC_API_KEY` for Messages, or
#'   `GOOGLE_API_KEY` or `GEMINI_API_KEY` for Gemini Developer.
#'   This function explicitly invokes one installed
#'   `batch resume` command. JudgmentLLM owns the journal and verifies the
#'   original credential. On compatible historical waves, resume can
#'   start at most one eligible original job in seal order. An unresolved
#'   upload or create holds capacity across invocations.
#'
#'   After an interrupted response, reopen the original reference with
#'   [pairwise_batch_status()] for offline receipt inspection. Use
#'   [collect_pairwise_batch()] to read jobs with verified acceptance.
#'   The historical Anthropic wave and OpenAI wave-wait and wave-retry pins
#'   also support advancing eligible originals during collection.
#'   On OpenAI, after an expiration,
#'   the backend wait can return before polling a later accepted original job.
#'   Use a bounded resume pass and collect again to settle the originals.
#' @seealso [submit_pairwise_batch()], [pairwise_batch_status()], [collect_pairwise_batch()]
#' @family native comparative Batch
#' @export
resume_pairwise_batch <- function(reference, executable = NULL, pairs = NULL,
                                  original_only = FALSE, progress = NULL) {
  ref <- pairwise_verify_native_batch_reference(reference, executable)
  pin <- read_backend_pin()
  original_only <- pairwise_value(original_only, "logical", "original_only")
  if (pairwise_is_study_batch(ref, pin)) {
    return(pairwise_study_batch_control(ref, executable, "resume", pairs,
      original_only = original_only, progress = progress))
  }
  if (original_only) pairwise_config_error("original_only", "use an Anthropic study Batch reference")
  role <- pairwise_anthropic_reference_wave_role(ref, pin)
  anthropic <- !is.null(role)
  if (anthropic) {
    schedule <- pairwise_anthropic_batch_schedule(pairs, ref)
    backend <- pairwise_check_anthropic_batch_backend(executable, pin, ref)$backend
  } else {
    if (!pairwise_openai_waves_reference(ref, pin)) {
      pairwise_config_error("reference", "use a partitioned original OpenAI Responses or Anthropic Messages Batch reference")
    }
    pairwise_require_ordinary_batch(ref)
    role <- pairwise_openai_batch_role(ref, pin)
    backend <- pairwise_check_ordinary_batch_backend(executable, pin, role)
  }
  target <- pairwise_native_batch_target(ref, backend)
  if (is.null(target$manifest[["ordinary_partition"]])) {
    pairwise_config_error("reference", "use a partitioned original Batch reference")
  }
  if (anthropic) pairwise_batch_verify_schedule(target$manifest, schedule)
  key_name <- if (anthropic) "ANTHROPIC_API_KEY" else "OPENAI_API_KEY"
  key <- pairwise_batch_key(key_name)
  if (is.null(key)) {
    stop(errorCondition(sprintf("Configure the original %s to resume this Batch run.", key_name),
                        class = "pairwisellm_batch_missing_key"))
  }
  if (anthropic && interactive()) message("Anthropic Batch: checking eligibility to advance one original job.")
  lost <- function(e) {
    stop(errorCondition(
      paste("The Batch resume response is unavailable.",
            "Use pairwise_batch_status() with the original reference before continuing the run."),
      class = "pairwisellm_batch_resume_response_lost", reference = ref
    ))
  }
  process <- tryCatch(
    pairwise_run_backend_operation(ref, backend$executable, c("batch", "resume", target$args),
                        timeout = 60, openai_key = if (!anthropic) key,
                        anthropic_key = if (anthropic) key, anthropic_wave = anthropic),
    pairwisellm_backend_process_error = lost
  )
  report <- tryCatch(pairwise_native_batch_control(process, "batch resume", ref, target),
                     pairwisellm_invalid_backend_control = lost)
  if (anthropic && interactive()) pairwise_anthropic_wave_progress(report$data)
  list(reference = ref, resume_backend = pin[[role]], exit_status = process$status,
       status = report$status, run_status = report$run_status, data = report$data)
}

pairwise_openai_partitioned_retry_roles <- c("openai_comparative_partitioned_retry",
                                           "openai_comparative_portable_retry",
                                           "openai_comparative_retry_wait",
                                           "openai_comparative_expanded_waves")
pairwise_openai_retry_roles <- c("openai_comparative_wave_retry", pairwise_openai_partitioned_retry_roles)
pairwise_openai_wait_roles <- c("openai_comparative_wave_wait", pairwise_openai_retry_roles)
pairwise_openai_wave_roles <- c("openai_comparative_original_waves", pairwise_openai_wait_roles)

pairwise_openai_batch_role <- function(ref, pin) {
  if (identical(ref$kind, pairwise_native_batch_routes$openai$kind)) {
    for (role in pairwise_openai_wave_roles) {
      if (identical(ref$backend, pin[[role]])) return(role)
    }
  }
  "openai_comparative_ordinary"
}

pairwise_openai_waves_reference <- function(ref, pin) {
  pairwise_openai_batch_role(ref, pin) %in% pairwise_openai_wave_roles
}

pairwise_openai_replay_pin <- "openai_comparative_original_output_replay"

pairwise_openai_original_replay_role <- function(ref, pin) {
  if (!identical(pairwise_openai_batch_role(ref, pin), "openai_comparative_expanded_waves")) return(NULL)
  directory <- pairwise_batch_run_directory(ref$store, ref$run_id)
  source <- tryCatch(pairwise_batch_source_manifest(directory, ref$run_id, ref$source_manifest_sha256,
                                                     backend_metadata = TRUE),
                     pairwisellm_unverified_batch_import = function(e) NULL)
  manifest <- source$manifest
  if (!identical(manifest$generation$provider, "openai") ||
      !identical(manifest$generation$endpoint, "responses") ||
      !identical(manifest$capture, "full") ||
      !identical(manifest$ordinary_partition$envelope_version, 2L) ||
      !isTRUE(manifest$batch_shard_count >= 2L)) return(NULL)
  pairwise_openai_replay_pin
}

pairwise_verify_original_jobs <- function(report, manifest, links, retry = FALSE, anthropic_wave_role = NULL) {
  if (is.null(manifest[["ordinary_partition"]])) return(invisible(NULL))
  anthropic <- identical(manifest$generation$provider, "anthropic")
  fail <- function() pairwise_native_batch_error("the original Batch jobs and create receipts")
  data <- report$data
  jobs <- data[["original_jobs"]]
  n <- manifest$batch_shard_count
  if (!pairwise_batch_array(jobs) || length(jobs) != n || data$batch$jobs < n ||
      (!retry && !is.null(data[["create_receipt"]]))) fail()
  shard_ids <- vapply(jobs, function(job) {
    if (!is.list(job) || !backend_json_object(job) || !pairwise_id(job[["shard_id"]])) fail()
    job$shard_id
  }, "")
  if (anyDuplicated(shard_ids)) fail()
  original <- Filter(function(link) identical(link$attempt_number, 1L), links)
  linked <- vapply(original, `[[`, "", "shard_id")
  if (!identical(shard_ids, unique(linked))) fail()
  if (anthropic) {
    child_shards <- setdiff(vapply(links, `[[`, "", "shard_id"), linked)
    max_children <- if (isTRUE(anthropic_wave_role %in% pairwise_anthropic_partitioned_retry_roles)) {
      # Every follow-up job needs at least one distinct original member.
      manifest$batch_member_count
    } else {
      as.integer(isTRUE(anthropic_wave_role %in% pairwise_anthropic_wave_retry_roles))
    }
    if (length(child_shards) > max_children ||
        (max_children == 0L && length(original) != length(links)) ||
        data$batch$jobs > n + max_children ||
        any(table(linked) > manifest$ordinary_partition$max_requests)) fail()
  }

  states <- c("ready", "capacity_waiting", "upload_accepted", "acceptance_uncertain", "accepted")
  if (anthropic) states <- setdiff(states, "upload_accepted")
  receipts <- remote_ids <- character()
  for (i in seq_along(jobs)) {
    job <- jobs[[i]]
    if (!identical(job[["schema_version"]], 1L) ||
        !identical(job[["ordinal"]], i - 1L) ||
        !pairwise_string(job[["state"]]) || !job$state %in% states) fail()
    acceptance <- job[["acceptance"]]
    if (job$state == "accepted") {
      fields <- c("schema_version", "run_id", "source_manifest_sha256", "shard_id",
                  "submission_id", "create_receipt")
      if (!backend_json_object(acceptance) || !setequal(names(acceptance), fields) ||
          !identical(acceptance$schema_version, 1L) ||
          !identical(acceptance$run_id, report$run_id) ||
          !identical(acceptance$source_manifest_sha256, data$source_manifest_sha256) ||
          !identical(acceptance$shard_id, job$shard_id) ||
          !pairwise_batch_accepted_receipt(acceptance$create_receipt) ||
          !identical(acceptance$create_receipt[["schema_version"]], 1L) ||
          !identical(acceptance$submission_id, acceptance$create_receipt$instance_id)) fail()
      if (anthropic && !pairwise_sha256(job[["create_proof_sha256"]])) fail()
      receipts <- c(receipts, acceptance$submission_id)
      remote_ids <- c(remote_ids, acceptance$create_receipt$remote_id)
    } else if (!is.null(acceptance) || (anthropic && !is.null(job[["create_proof_sha256"]]))) fail()
  }
  # The receipt can be durable before the corresponding local job projection.
  extra_jobs <- data$batch$jobs - n
  if ((extra_jobs > 0L && length(receipts) != n) ||
      data$batch$accepted_jobs > length(receipts) + extra_jobs || anyDuplicated(receipts) ||
      (anthropic && anyDuplicated(remote_ids))) fail()
}
