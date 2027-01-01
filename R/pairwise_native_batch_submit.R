#' Submit or recover an ordinary native comparative Batch job
#'
#' @param reference The original reference from [prepare_pairwise_batch()],
#'   retained outside the store with the original R schedule.
#' @param executable Installed console from the `openai_comparative_ordinary`,
#'   `openai_comparative_original_waves`, `openai_comparative_wave_wait`,
#'   `openai_comparative_wave_retry`, `openai_comparative_partitioned_retry`,
#'   `openai_comparative_portable_retry`, `openai_comparative_retry_wait`,
#'   `anthropic_comparative_expiration_retry`,
#'   `anthropic_comparative_partitioned_retry`, `anthropic_comparative_portable_retry`,
#'   `anthropic_comparative_wave_wait`, `anthropic_comparative_retry_wait`,
#'   `anthropic_comparative_original_waves`, `anthropic_comparative_expanded_waves`,
#'   `anthropic_comparative_large_input_waves`,
#'   `anthropic_comparative_lifecycle`, earlier `anthropic_comparative_ordinary`,
#'   `gemini_comparative_batch_stream` or `gemini_comparative_batch_study_controls`
#'   wheel in the package compatibility record. With `NULL`, use the discovery
#'   order in [pairwisellm_backend()].
#'   Verify the wheel digest at installation.
#'   Use the JudgmentLLM #274 pin `openai_comparative_expanded_waves` or
#'   `anthropic_comparative_retry_wait_274` for references prepared with that build.
#' @param pairs The original scientific schedule, required for Anthropic
#'   Messages and configured Gemini Developer. Its row order, occurrence IDs, presentation and lineage must
#'   match the saved preparation.
#' @param progress Show study Batch submission progress. The default uses
#'   interactive POSIX progress when supported.
#' @param deadline_seconds Optional positive elapsed budget, up to 86,400
#'   seconds, for managed OpenAI, Anthropic and Gemini native Batch submission.
#'   It includes local verification, submission, and the reply. The backend's
#'   per-route limits still apply. A local deadline leaves accepted provider
#'   work running. Inspect the saved run before taking another submission action.
#' @return A list with the original `reference`, verified `submission_backend`
#'   pin, integer `exit_status`, `status` (`"ok"` or `"partial"`), `run_status`,
#'   and public Batch status `data`. For a single accepted job, read
#'   `data$create_receipt`. For partitioned OpenAI or Anthropic runs, read each
#'   job's verified `acceptance$create_receipt` in `data$original_jobs`, including
#'   on exit 3. Single-job Anthropic returns `data$create_proof` with the
#'   complete receipt and its commitment. Save it with the original
#'   reference and schedule. Exit 3 preserves an unresolved outcome.
#' @details On the shared study wheel, supply the saved reference and use the
#'   normally configured provider credential. An explicit submit starts
#'   eligible original jobs within the backend's limits. The backend verifies
#'   the preparation seal and journals each operation. After an interruption,
#'   inspect the original reference with [pairwise_batch_status()].
#'   On managed Responses, continue an eligible first job after a pre-dispatch
#'   failure or retained upload via [collect_pairwise_batch()] with a bounded
#'   `wait_seconds` and `advance_waves = TRUE`. Keep an uncertain upload or
#'   create for reconciliation. Plain collection reads accepted work.
#'   If the budget expires before the submit process starts, the call reports
#'   a timeout. If the response is lost after launch, inspect the same saved
#'   run with [pairwise_batch_status()] before continuing. A local deadline
#'   leaves already accepted provider work running.
#'
#'   For the historical provider-specific pins, this invokes the installed
#'   `batch submit` once on Linux for an original OpenAI Responses preparation with
#'   `"gpt-6-luna"` or `"gpt-6.1-terra"`, or for a bounded Anthropic Messages
#'   preparation with `"claude-haiku-5-5"` or `"claude-sonnet-5-5"`, or
#'   a configured V16 or V19 Gemini Developer preparation with `"gemini-3.5-flash-lite"`
#'   or `"gemini-3.8-flash"`.
#'   See [prepare_pairwise_batch()] for the admitted study settings. Keep
#'   the original store, RunSpec and source files in place for the first send.
#'   The selected console must report the reviewed installed build fingerprint.
#'   Use the same install for preparation, submission or recovery, collection
#'   and scientific import. Earlier supported references can be reopened directly.
#'
#'   For the configured Gemini role set `GOOGLE_API_KEY` or `GEMINI_API_KEY`
#'   (Google takes precedence). The key must be present before the permanent
#'   submission claim is created. The current Gemini study build also verifies
#'   the original sealed preparation offline before R can create the claim.
#'   This proof is required for earlier #244 preparations as well.
#'   A claimed run cannot be submitted again.
#'   After interruption, collection recovers the original retained receipt
#'   without creating a new job. An uncertain create stays unresolved.
#'   Use the same original credential for collection.
#'
#'   Set `OPENAI_API_KEY` or the workspace-scoped `ANTHROPIC_API_KEY` in the
#'   invoking environment for the first send. The launcher passes the selected
#'   key only to the submitting CLI child. JudgmentLLM journals the create,
#'   verifies the original receipt and controls whether a first send is allowed.
#'
#'   For compatible historical OpenAI or Anthropic waves, use submit to start the first wave, local status
#'   to inspect saved receipts, and [resume_pairwise_batch()] to advance
#'   eligible original work. Use the original credential for remote controls.
#'
#'   For historical single-job OpenAI or Anthropic recovery, start with the
#'   original reference in a fresh R session with the route's key unset.
#'   Call this function to recover a retained original receipt, including one
#'   written before local projection. JudgmentLLM recovers that receipt
#'   without credential lookup or provider requests. A consumed send with
#'   unclear acceptance and no verified original receipt stays unresolved.
#'   The R wrapper makes one submit call. For Anthropic it uses the local
#'   read-only proof to check for and verify the original receipt.
#'   For Anthropic, [recover_pairwise_batch_receipt()] provides a dedicated
#'   read-only recovery entry point after a lost submit reply.
#'
#'   Use [pairwise_batch_status()] for local status and
#'   [collect_pairwise_batch()] with `credential = "ordinary"` and the
#'   original credential to collect. For Anthropic, supply the same schedule.
#'   Earlier Anthropic pins also require the saved create proof to collect. Use [import_pairwise_batch_results()]
#'   with the original schedule and selected result cut to admit scientific evidence.
#' @seealso [prepare_pairwise_batch()], [pairwise_batch_status()]
#' @family native comparative Batch
#' @export
submit_pairwise_batch <- function(reference, executable = NULL, pairs = NULL, progress = NULL,
                                   deadline_seconds = NULL) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  pairwise_validate_batch_deadline(deadline_seconds)
  deadline <- pairwise_execution_deadline(deadline_seconds, reference)
  ref <- pairwise_verify_native_batch_reference(reference, executable, deadline)
  pairwise_check_execution_deadline(deadline)
  anthropic <- pairwise_is_anthropic_batch(ref)
  pin <- read_backend_pin()
  study <- pairwise_is_study_batch(ref, pin)
  if (!is.null(deadline) && (!study || is.null(ref$backend$managed_installation_version))) {
    pairwise_config_error("deadline_seconds", "use a managed native Batch reference")
  }
  if (study) {
    return(pairwise_study_batch_control(ref, executable, "submit", pairs, progress = progress,
                                        execution_deadline = deadline))
  }
  gemini <- pairwise_is_ordinary_gemini_batch(ref, pin)
  openai_role <- pairwise_openai_batch_role(ref, pin)
  waves <- pairwise_openai_waves_reference(ref, pin)
  if (gemini) {
    schedule <- pairwise_anthropic_batch_schedule(pairs, ref)
    checked <- pairwise_check_gemini_batch_backend(executable, pin, ref, submitting = TRUE)
    chosen <- checked$pin
    backend <- checked$backend
    config <- file.path(ref$store, "pairwise-batch-config.json")
    claim <- file.path(ref$store, ".pairwise-gemini-submit-attempted")
    already_attempted <- function() {
      pairwise_config_error("reference", "submission was already attempted; collect the original run")
    }
    if (dir.exists(claim)) already_attempted()
    pairwise_verify_gemini_batch_preparation(backend, ref, config)
  } else if (anthropic) {
    schedule <- pairwise_anthropic_batch_schedule(pairs, ref)
    checked <- pairwise_check_anthropic_batch_backend(executable, pin, ref)
    chosen <- checked$pin
    backend <- checked$backend
  } else {
    pairwise_require_ordinary_batch(ref)
    chosen <- pin[[openai_role]]
    backend <- pairwise_check_ordinary_batch_backend(executable, pin, openai_role)
  }
  target <- pairwise_native_batch_target(ref, backend)
  partitioned <- !is.null(target$manifest[["ordinary_partition"]])
  if (gemini) {
    pairwise_verify_gemini_batch_scope(target$manifest)
    pairwise_batch_verify_schedule(target$manifest, schedule)
  } else if (anthropic) {
    pairwise_verify_anthropic_batch_scope(target$manifest, pairwise_anthropic_reference_wave_role(ref, pin))
    pairwise_batch_verify_schedule(target$manifest, schedule)
    original <- if (!partitioned) {
      pairwise_anthropic_batch_proof(backend, ref, chosen$create_proof_version, target)
    }
    if (partitioned && interactive()) message("Anthropic Batch: submitting the first original job.")
  } else pairwise_verify_ordinary_batch_route(target$manifest, waves = waves)
  key_name <- if (anthropic) "ANTHROPIC_API_KEY" else "OPENAI_API_KEY"
  command <- "batch submit"
  lost <- function(e) {
    stop(errorCondition(
      paste("The Batch submit response is unavailable.",
            if (gemini) "Use collect_pairwise_batch() with the original reference and credential; it recovers the retained receipt without resending."
            else if (anthropic && !is.null(pin$anthropic_comparative_create_proof_recovery))
              "For local recovery, use recover_pairwise_batch_receipt() with the original reference."
            else if (partitioned)
              "Use pairwise_batch_status() with the original reference before continuing the run."
            else sprintf("Use the original reference and unset %s for local receipt recovery.", key_name)),
      class = "pairwisellm_batch_submit_response_lost", reference = ref
    ))
  }
  args <- c("batch", "submit", target$args)
  if (gemini) {
    env <- pairwise_gemini_batch_env()
    if (!dir.create(claim, mode = "0700", showWarnings = FALSE)) already_attempted()
    args <- c(args, paste0("--config=", config),
              paste0("--gemini-developer-seal=", ref$source_manifest_sha256))
  }
  process <- tryCatch(
    if (gemini) {
      pairwise_run_backend_operation(ref, backend$executable, args, timeout = 60, gemini_env = env)
    } else if (anthropic) {
      key <- if (is.null(original)) pairwise_batch_key(key_name)
      pairwise_run_backend_operation(ref, backend$executable, args, timeout = 60, anthropic_key = key)
    } else pairwise_run_backend_operation(ref, backend$executable, args,
                                         timeout = 60, openai_key = pairwise_batch_openai_key()),
    pairwisellm_backend_process_error = lost
  )
  report <- tryCatch(pairwise_native_batch_control(process, command, ref, target),
                     pairwisellm_invalid_backend_control = lost)
  receipt <- report$data[["create_receipt"]]
  if (!gemini && !partitioned && (identical(report$status, "ok") || !is.null(receipt))) {
    if (!pairwise_batch_accepted_receipt(receipt) || !identical(report$data$batch$accepted_jobs, 1L)) {
      pairwise_native_batch_error("the original accepted create receipt")
    }
    if (anthropic) {
      proof <- pairwise_anthropic_batch_proof(backend, ref, chosen$create_proof_version, target, original)
      if (is.null(proof) || !pairwise_batch_json_same(receipt, proof$acceptance$create_receipt)) {
        pairwise_native_batch_error("the original accepted create receipt against its proof")
      }
      report$data$create_proof <- proof
    }
  }
  if (anthropic && partitioned && interactive()) pairwise_anthropic_wave_progress(report$data)
  list(reference = ref, submission_backend = chosen, exit_status = process$status,
       status = report$status, run_status = report$run_status, data = report$data)
}

pairwise_batch_accepted_receipt <- function(receipt) {
  backend_json_object(receipt) &&
    pairwise_sha256(receipt[["instance_id"]]) && pairwise_sha256(receipt[["intent_sha256"]]) &&
    identical(receipt[["outcome"]], "accepted") && pairwise_id(receipt[["remote_id"]]) &&
    is.null(receipt[["fence"]])
}

pairwise_check_ordinary_batch_backend <- function(executable, pin, role = "openai_comparative_ordinary") {
  pairwise_check_batch_backend_identity(executable, pin, role,
                                        "ordinary comparative Batch")$backend
}

pairwise_check_batch_backend_identity <- function(executable, pin, role, purpose,
                                                   allow_legacy_preparation = FALSE, execution_deadline = NULL) {
  pairwise_check_backend_identity(executable, pin, role, purpose, "pairwisellm_batch_backend",
                                   allow_legacy_preparation = allow_legacy_preparation,
                                   execution_deadline = execution_deadline)
}

pairwise_batch_openai_key <- function() pairwise_batch_key("OPENAI_API_KEY")

pairwise_batch_key <- function(name) {
  key <- Sys.getenv(name)
  if (nzchar(trimws(key))) key
}

pairwise_require_ordinary_batch <- function(ref) {
  if (!identical(Sys.info()[["sysname"]], "Linux") ||
      !identical(ref$kind, pairwise_native_batch_routes$openai$kind)) {
    pairwise_config_error("reference", "use the original OpenAI Responses comparative Batch preparation on Linux")
  }
}

pairwise_ordinary_batch_models <- c("gpt-6-luna", "gpt-6.1-terra")

pairwise_verify_ordinary_batch_route <- function(manifest, waves = FALSE) {
  if (waves && identical(manifest$capture, "full") &&
      (identical(manifest$batch_shard_count, 1L) || !is.null(manifest[["ordinary_partition"]]))) {
    return(invisible(NULL))
  }
  if (waves) pairwise_native_batch_error("the sealed ordinary OpenAI job partition")
  if (!manifest$generation$model %in% pairwise_ordinary_batch_models ||
      !identical(manifest$batch_shard_count, 1L)) {
    pairwise_config_error("reference",
      "use a single-shard OpenAI Responses comparative Batch preparation for gpt-6-luna or gpt-6.1-terra")
  }
}
