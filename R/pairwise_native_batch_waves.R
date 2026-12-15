#' Resume an original OpenAI comparative Batch run
#'
#' @param reference The saved reference from [prepare_pairwise_batch()] using
#'   a sealed wave run and its `openai_comparative_original_waves` or
#'   `openai_comparative_wave_wait` or `openai_comparative_wave_retry` pin.
#' @param executable Installed JudgmentLLM console for the saved pin. With `NULL`,
#'   use the discovery order in [pairwisellm_backend()].
#' @return A list with the original `reference`, the `resume_backend` pin,
#'   integer `exit_status`, `status` (`"ok"` or `"partial"`), `run_status`
#'   and public Batch status `data`. Exit 3 leaves work pending. Read
#'   `data$original_jobs` for each sealed job's state and any create receipt.
#' @details Start the first wave with [submit_pairwise_batch()]. Set the
#'   original `OPENAI_API_KEY` in the R environment before resuming. This
#'   function explicitly invokes one installed `batch resume` command.
#'   JudgmentLLM owns the journal, verifies the original credential, and may
#'   start at most one eligible original job in seal order. It can also
#'   collect verified accepted jobs during that pass. An unresolved upload
#'   or create holds capacity across invocations.
#'
#'   After an interrupted response, reopen the original reference with
#'   [pairwise_batch_status()] for offline receipt inspection. Use
#'   [collect_pairwise_batch()] to read jobs with verified acceptance or
#'   resume again to authorize continued original work. The
#'   Wave-wait and wave-retry pins also support advancing eligible original
#'   jobs during [collection][collect_pairwise_batch()]. After an expiration,
#'   the backend wait can return before polling a later accepted original job.
#'   Use a bounded resume pass and collect again to settle the originals.
#' @seealso [submit_pairwise_batch()], [pairwise_batch_status()], [collect_pairwise_batch()]
#' @family native comparative Batch
#' @export
resume_pairwise_batch <- function(reference, executable = NULL) {
  ref <- pairwise_verify_native_batch_reference(reference)
  pin <- read_backend_pin()
  if (!pairwise_openai_waves_reference(ref, pin)) {
    pairwise_config_error("reference", "use a partitioned original OpenAI Responses Batch reference")
  }
  pairwise_require_ordinary_batch(ref)
  role <- pairwise_openai_batch_role(ref, pin)
  backend <- pairwise_check_ordinary_batch_backend(executable, pin, role)
  target <- pairwise_native_batch_target(ref, backend)
  if (is.null(target$manifest[["ordinary_partition"]])) {
    pairwise_config_error("reference", "use a partitioned original OpenAI Responses Batch reference")
  }
  key <- pairwise_batch_openai_key()
  if (is.null(key)) {
    stop(errorCondition("Configure the original OPENAI_API_KEY to resume this Batch run.",
                        class = "pairwisellm_batch_missing_key"))
  }
  lost <- function(e) {
    stop(errorCondition(
      paste("The Batch resume response is unavailable.",
            "Use pairwise_batch_status() with the original reference before continuing the run."),
      class = "pairwisellm_batch_resume_response_lost", reference = ref
    ))
  }
  process <- tryCatch(
    run_backend_process(backend$executable, c("batch", "resume", target$args),
                        timeout = 60, openai_key = key),
    pairwisellm_backend_process_error = lost
  )
  report <- tryCatch(pairwise_native_batch_control(process, "batch resume", ref, target),
                     pairwisellm_invalid_backend_control = lost)
  list(reference = ref, resume_backend = pin[[role]], exit_status = process$status,
       status = report$status, run_status = report$run_status, data = report$data)
}

pairwise_openai_wait_roles <- c("openai_comparative_wave_wait", "openai_comparative_wave_retry")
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

pairwise_verify_openai_original_jobs <- function(report, manifest, links, retry = FALSE) {
  if (is.null(manifest[["ordinary_partition"]])) return(invisible(NULL))
  fail <- function() pairwise_native_batch_error("the original OpenAI jobs and create receipts")
  data <- report$data
  jobs <- data[["original_jobs"]]
  original <- Filter(function(link) identical(link$attempt_number, 1L), links)
  shard_ids <- unique(vapply(original, `[[`, "", "shard_id"))
  n <- manifest$batch_shard_count
  if (!pairwise_batch_array(jobs) || length(jobs) != n ||
      length(shard_ids) != n || data$batch$jobs < n ||
      (!retry && !is.null(data[["create_receipt"]]))) fail()

  states <- c("ready", "capacity_waiting", "upload_accepted", "acceptance_uncertain", "accepted")
  receipts <- character()
  for (i in seq_along(jobs)) {
    job <- jobs[[i]]
    if (!backend_json_object(job) || !identical(job[["schema_version"]], 1L) ||
        !identical(job[["ordinal"]], i - 1L) ||
        !identical(job[["shard_id"]], shard_ids[[i]]) ||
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
      receipts <- c(receipts, acceptance$submission_id)
    } else if (!is.null(acceptance)) fail()
  }
  # The receipt can be durable before the corresponding local job projection.
  extra_jobs <- data$batch$jobs - n
  if ((extra_jobs > 0L && length(receipts) != n) ||
      data$batch$accepted_jobs > length(receipts) + extra_jobs || anyDuplicated(receipts)) fail()
}
