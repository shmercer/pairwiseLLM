#' Collect native comparative Batch jobs
#'
#' @param reference The original reference from [prepare_pairwise_batch()],
#'   retained outside the store with the original R schedule.
#' @param executable Path to the installed JudgmentLLM console from the
#'   package compatibility record. For a JudgmentLLM #274 reference, use
#'   its `openai_comparative_expanded_waves` or
#'   `anthropic_comparative_retry_wait_274` pin. For slow output from an
#'   accepted original job in a saved OpenAI Responses V2 multi-job run, use
#'   the JudgmentLLM #278 `openai_comparative_original_output_replay` console
#'   with the original account and reference. Supply `wait_seconds` above 60
#'   and omit `deadline_seconds`. A saved output prefix can use up to 90
#'   seconds of the overall wait for replay. Collection starts no jobs. Use
#'   the preparation console for local status and to publish a result cut.
#'   The replay console can verify and reopen original named cuts. Use `openai_comparative_ordinary` for
#'   single-job OpenAI collection on the earlier pin and
#'   `openai_comparative_original_waves` for its saved references. Use
#'   `openai_comparative_wave_wait` for preparations made with that pin and
#'   to enable wave advancement, or `openai_comparative_wave_retry` or
#'   `openai_comparative_partitioned_retry`, `openai_comparative_portable_retry`, or
#'   `openai_comparative_retry_wait` to also
#'   collect linked retries authorized by [retry_pairwise_batch()]. Use
#'   `anthropic_comparative_expiration_retry` for an Anthropic run on the
#'   retry pin. Use `anthropic_comparative_original_waves` or
#'   `anthropic_comparative_expanded_waves` for the corresponding wave runs.
#'   Use `anthropic_comparative_wave_wait` or `anthropic_comparative_retry_wait`
#'   for verified original wave advancement
#'   on preparations made with JudgmentLLM #266 or #273, respectively.
#'   Use `anthropic_comparative_lifecycle` for earlier Anthropic
#'   collection (or the earlier ordinary or recovery console for compatible
#'   saved references), `gemini_comparative_batch_stream` for configured V19,
#'   `gemini_comparative_batch_study_controls` for configured V16
#'   Gemini Developer collection (or `gemini_comparative_batch_ordinary` for
#'   its earlier preparations), `openai_comparative_collection` for sealed collection
#'   or `openai_comparative_progress` for sealed POSIX collection with progress.
#'   With `NULL`, use the discovery order in [pairwisellm_backend()].
#' @param wait_seconds Optional finite provider polling window in seconds,
#'   greater than zero and at most 86,400. Managed local receipt verification
#'   and result publication can finish after this window. With `NULL`,
#'   collect in one pass. Earlier supported wave consoles can wait up to
#'   86,400 seconds with `advance_waves = TRUE`.
#' @param poll_interval_seconds Positive polling interval in seconds for an
#'   overall wait. JudgmentLLM uses a minimum interval of 30 seconds.
#' @param deadline_seconds Positive time limit per pass in seconds, at most
#'   30 on historical routes. On study runs, omission uses backend defaults.
#'   The backend determines the supported per-pass limit within a timed wait.
#' @param max_result_rows Positive integer row limit per pass. The default and
#'   maximum are 128 for earlier routes and unpartitioned Anthropic runs.
#'   For an expanded Anthropic partition, omission uses JudgmentLLM's sealed
#'   default. The maximum is 128 or the sealed requests per job plus one,
#'   whichever is larger. OpenAI Responses envelope version 2 also uses the
#'   sealed default when omitted, with a maximum of 128 or the sealed
#'   requests per job, whichever is larger. New managed Gemini Developer
#'   runs default to 128 rows or the sealed requests per job, whichever is larger.
#' @param credential Use `"ordinary"` for jobs from [submit_pairwise_batch()].
#'   The original-waves reference selects `"ordinary"` by default.
#'   Historical sealed jobs default to `"keyring"`.
#' @param progress A logical scalar or `NULL` (default). `NULL` shows progress
#'   in interactive R or RStudio with a capable console. Use `FALSE` for
#'   quiet collection or `TRUE` to request progress in interactive R or in a
#'   script. Managed study collection supports Windows, macOS and Linux.
#'   Earlier consoles may require POSIX for `--progress-jsonl`.
#' @param pairs The original scientific schedule. Optional with a study
#'   reference. Required for historical Anthropic and configured Gemini routes.
#' @param create_proof For earlier single-job Anthropic references, supply the
#'   complete `data$create_proof` saved from [submit_pairwise_batch()] or the
#'   proof from [recover_pairwise_batch_receipt()]. On the wave pin, single-job
#'   collection can recover it automatically. Omit for partitioned runs.
#' @param advance_waves Logical. Set to `TRUE` to allow billable starts of
#'   eligible original jobs during the wait. Requires a sealed OpenAI
#'   Responses wave run prepared with `openai_comparative_wave_wait` or
#'   either OpenAI retry pin and a
#'   verified first create receipt from [submit_pairwise_batch()], or a
#'   sealed Anthropic Messages partition. On the #266 and #273 pins, submit first
#'   and retain or recover the first original create receipt.
#' @param gemini_retry_download Logical. When a V19 pass reports
#'   `"collection_retry_download_required"` in `data$collection$codes`, set
#'   to `TRUE` to authorize one bounded download for the original accepted
#'   job. Use a single pass with `wait_seconds = NULL` and `advance_waves = FALSE`.
#' @param original_only On a managed OpenAI or Gemini run, collect
#'   accepted original jobs and return status without publishing a cut.
#'   Keep wave advancement off. Anthropic returns a verified original result
#'   cut when available and requires that no retry has been registered.
#'   Use `advance_waves = TRUE` on Anthropic only when you intend
#'   to start additional original jobs.
#' @return A list with the original `reference`, `collection_backend`
#'   pin, integer `exit_status`, `status` (`"ok"` or `"partial"`), `run_status`
#'   and public Batch status `data`. Exit 3 means pending or incomplete work.
#'   Exit 0 means the collection pass settled, including any terminal failures.
#'   Refusals and processing errors raise a backend command error.
#'   A study pass can also return a named `result_cut`. Save it alongside the
#'   preparation reference and original schedule for credential-free import.
#'   An Anthropic original-only pass reports no new cut while a retained
#'   acceptance awaits projection. Reopen the original run to recover it.
#' @details On a study run, use the intended configured credential. Collection
#'   without `advance_waves` reads accepted jobs. Supply a positive
#'   `wait_seconds` with `advance_waves = TRUE` to explicitly allow further
#'   original starts within that wait. For managed Responses, this includes
#'   an eligible first job after a pre-dispatch failure or when its upload
#'   was accepted before the job was created. Inspect [pairwise_batch_status()]
#'   and fix any local problem before advancing the same reference. Keep
#'   uncertain uploads or creates for reconciliation and use plain collection
#'   to read independently accepted jobs. To advance an authorized retry, repeat
#'   its saved [retry_pairwise_batch()] call with a bounded wait.
#'
#' This invokes one installed `batch collect` command with the original
#'   run ID and store. JudgmentLLM verifies the original accepted job and its
#'   receipts and owns the wait and provider reads. Keep the original source
#'   files in place. Historical keyring jobs require the preparation seal and
#'   original Linux Secret Service session. Historical ordinary collection uses
#'   the original configured `OPENAI_API_KEY` on the Linux routes in
#'   [submit_pairwise_batch()]. The key reaches only the collecting CLI child.
#'   JudgmentLLM refuses a replacement credential before remote reads.
#'   Verify the wheel digest when provisioning the executable. Ordinary
#'   collection checks the selected console's installed build fingerprint
#'   in both quiet and progress modes.
#'
#'   For Anthropic, use `credential = "ordinary"` and the original
#'   `ANTHROPIC_API_KEY`. R checks the original schedule. For unpartitioned jobs R
#'   also checks the proof with an uncredentialed, read-only command before
#'   looking up the key.
#'   The collection child receives the expected proof commitment and verifies
#'   it against the job before provider reads. R checks the echoed commitment.
#'   A partial interruption before the job check can omit the echo. Attribute
#'   a collection response to the saved receipt only when the echo is present.
#'
#'   Configured Gemini collection uses `credential = "ordinary"` and the
#'   original Gemini credential. It recovers a retained create acknowledgment
#'   before reading the original job, without resubmitting. It supports one
#'   V16 job with at most 16 members and a 64 KiB aggregate result File.
#'   V19 streams an 8 MiB File in frames of at most 512 KiB. After the
#'   backend pauses automatic downloads, `gemini_retry_download = TRUE`
#'   authorizes one download using the saved job, receipt, account and File
#'   metadata. If interrupted again, repeat that one-pass call when the same
#'   code is returned. The backend honors the pass deadline and local stop.
#'   Download continuation is collection only. Use the bundle ID from each
#'   import to save and reopen a named V4 audit, including the settled cut.
#'   Remote cancellation and retry of individual comparisons are outside
#'   the configured Gemini workflow.
#'
#'   By default, partitioned OpenAI and Anthropic collection and wait read
#'   accepted jobs. For partitioned Anthropic, JudgmentLLM verifies each
#'   job's acceptance and the original credential. Terminal results need
#'   verified end-of-stream evidence and complete attributable members before
#'   the next job can start. Progress includes local job and member counts,
#'   including jobs waiting for capacity and uncertain creates. Use the
#'   JudgmentLLM #264 or later Anthropic retry builds to retry expirations across originals.
#'   With `advance_waves = TRUE`, JudgmentLLM verifies and retains the
#'   original job's receipts and results before releasing capacity. It
#'   starts eligible original jobs only within the remaining wait budget.
#'   Missing evidence and uncertain uploads or creates hold capacity. On #266,
#'   `original_wave_release_unverified` in `data$collection$codes` reports a
#'   partial result when the backend cannot verify a predecessor's release.
#'   On compatible historical waves, [resume_pairwise_batch()] advances up to
#'   one eligible original job. A one-pass collection reads ready
#'   sources. Managed collection reports the provider jobs observed locally,
#'   source bytes where available, and physical results saved durably.
#'   On resume it distinguishes earlier results from this invocation.
#'   Updates appear about every three seconds and at phase changes.
#'   The estimated time remaining uses the recent local collection rate.
#'   Polling intervals and wait limits operate independently of reporting.
#'   Progress frames are best effort. The terminal JSON and exit status determine the result,
#'   including when exit 3 has zero missing local members or exit 0 includes
#'   terminal failures. Keep the original reference after pending work or interruption
#'   and call again using that reference. Use [pairwise_batch_status()] for
#'   local inspection and [import_pairwise_batch_results()] with the original
#'   schedule to read a verified cut, including after a partial exit.
#'   Collection can recover verified retry acceptance and read retry outputs.
#'   Only [retry_pairwise_batch()] authorizes retry dispatch. On the
#'   Anthropic retry pins, collect a partitioned run's accepted follow-ups
#'   with `advance_waves = FALSE` and omit `create_proof`. For single-job
#'   runs, the same original create proof applies to both attempts.
#'   JudgmentLLM #279 can collect a larger #276 retry run after one follow-up
#'   job is registered. Use the original reference and schedule, and keep
#'   `advance_waves = FALSE`.
#' @seealso [pairwise_batch_status()], [import_pairwise_batch_results()]
#' @family native comparative Batch
#' @export
collect_pairwise_batch <- function(reference, executable = NULL, wait_seconds = NULL,
                                   poll_interval_seconds = 30, deadline_seconds = 30,
                                   max_result_rows = 128L, credential = c("keyring", "ordinary"),
                                   progress = NULL, pairs = NULL, create_proof = NULL,
                                   advance_waves = FALSE, gemini_retry_download = FALSE,
                                   original_only = FALSE) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  deadline_supplied <- !missing(deadline_seconds)
  credential_supplied <- !missing(credential)
  credential <- match.arg(credential)
  if (!is.null(progress)) progress <- pairwise_value(progress, "logical", "progress")
  advance_waves <- pairwise_value(advance_waves, "logical", "advance_waves")
  gemini_retry_download <- pairwise_value(gemini_retry_download, "logical", "gemini_retry_download")
  if (gemini_retry_download && (!is.null(wait_seconds) || advance_waves)) {
    pairwise_config_error("gemini_retry_download", "use a single collection pass without wait or wave advancement")
  }
  if (!is.null(wait_seconds) &&
      (!pairwise_number(wait_seconds) || wait_seconds <= 0 || wait_seconds > 86400)) {
    pairwise_config_error("wait_seconds", "supply NULL or a positive wait of at most 86,400 seconds")
  }
  if (!pairwise_number(poll_interval_seconds) || poll_interval_seconds <= 0) {
    pairwise_config_error("poll_interval_seconds", "supply a positive number of seconds")
  }
  original_only <- pairwise_value(original_only, "logical", "original_only")
  pin <- read_backend_pin()
  recovery_deadline <- if (deadline_supplied) pairwise_execution_deadline(deadline_seconds, reference)
  if (pairwise_string(reference)) reference <- pairwise_verify_native_batch_reference(reference, executable, recovery_deadline)
  if (is.list(reference) && pairwise_is_study_batch(reference, pin)) {
    ref <- pairwise_verify_native_batch_reference(reference, executable, recovery_deadline)
    if ((credential_supplied && credential == "keyring") || !is.null(create_proof) || gemini_retry_download) {
      pairwise_config_error("reference", "use configured credentials and the saved study Batch reference")
    }
    return(pairwise_study_batch_control(ref, executable, "collect", pairs, wait_seconds,
      poll_interval_seconds, if (deadline_supplied) deadline_seconds,
      if (!missing(max_result_rows)) pairwise_value(max_result_rows, "integer", "max_result_rows"),
      advance_waves, original_only, progress))
  }
  if (original_only) pairwise_config_error("original_only", "use an Anthropic study Batch reference")
  if (!pairwise_number(deadline_seconds) || deadline_seconds <= 0 || deadline_seconds > 30) {
    pairwise_config_error("deadline_seconds", "supply a positive pass deadline of at most 30 seconds")
  }
  rows_supplied <- !missing(max_result_rows)
  max_result_rows <- pairwise_value(max_result_rows, "integer", "max_result_rows")
  anthropic_wave_role <- if (is.list(reference)) pairwise_anthropic_reference_wave_role(reference, pin)
  openai_expanded_pin <- is.list(reference) && identical(pairwise_openai_batch_role(reference, pin),
                                   "openai_comparative_expanded_waves")
  anthropic_expanded_pin <- !is.null(anthropic_wave_role) &&
    anthropic_wave_role %in% pairwise_anthropic_expanded_roles
  if (!openai_expanded_pin && !anthropic_expanded_pin && max_result_rows > 128L) {
    pairwise_config_error("max_result_rows", "supply at most 128 result rows per pass")
  }
  ref <- pairwise_verify_native_batch_reference(reference, executable, recovery_deadline)
  gemini_stream <- pairwise_is_streamed_gemini_batch(ref, pin)
  if (gemini_retry_download && !gemini_stream) {
    pairwise_config_error("gemini_retry_download", "use the original configured Gemini V19 Batch reference")
  }
  openai_role <- pairwise_openai_batch_role(ref, pin)
  waves <- openai_role %in% pairwise_openai_wave_roles
  anthropic_waves <- !is.null(anthropic_wave_role)
  if (advance_waves && !anthropic_waves && !openai_role %in% pairwise_openai_wait_roles) {
    pairwise_config_error("advance_waves", paste(
      "use an OpenAI Responses wave wait or retry pin, or an Anthropic Messages",
      "original waves, expanded waves or wave retry pin"))
  }
  keyring <- identical(credential, "keyring") && !(waves || anthropic_waves)
  if ((waves || anthropic_waves) && credential_supplied && identical(credential, "keyring")) {
    provider <- if (anthropic_waves) "Anthropic" else "OpenAI"
    pairwise_config_error("credential", sprintf("use ordinary for this %s Batch reference", provider))
  }
  anthropic <- pairwise_is_anthropic_batch(ref)
  gemini <- pairwise_is_ordinary_gemini_batch(ref, pin)
  replay <- FALSE
  if (gemini) {
    if (keyring || !is.null(create_proof)) pairwise_config_error("credential", "use ordinary for Gemini Batch")
    schedule <- pairwise_anthropic_batch_schedule(pairs, ref)
    checked <- pairwise_check_gemini_batch_backend(executable, pin, ref)
    chosen <- checked$pin
    backend <- checked$backend
  } else if (anthropic) {
    if (keyring) pairwise_config_error("credential", "use ordinary for Anthropic Messages Batch")
    schedule <- pairwise_anthropic_batch_schedule(pairs, ref)
    if (!anthropic_waves && is.null(create_proof)) {
      pairwise_config_error("create_proof", "supply the original Anthropic create proof from submission or local recovery")
    }
    recovery <- "anthropic_comparative_create_proof_recovery"
    roles <- pairwise_anthropic_batch_roles(pin, ref,
      c("anthropic_comparative_ordinary", if (!is.null(pin[[recovery]])) recovery),
      allow_large_retry_wait = !advance_waves)
    checked <- pairwise_check_batch_backend_identity(executable, pin, roles,
                                                       "ordinary Anthropic comparative Batch collection")
    chosen <- checked$pin
    backend <- checked$backend
  } else {
    if (!identical(ref$kind, pairwise_native_batch_routes$openai$kind)) {
      pairwise_config_error("reference", "supply an original OpenAI Responses or Anthropic Messages Batch reference")
    }
    if (!is.null(create_proof)) pairwise_config_error("create_proof", "use only with Anthropic Messages Batch")
    if (!keyring) pairwise_require_ordinary_batch(ref)
    chosen <- if (keyring) pin$openai_comparative_collection else pin[[openai_role]]
    if (keyring) {
      pin$backend <- chosen
      backend <- check_installed_backend(executable, pin)
    } else {
      replay_role <- if (!advance_waves && !deadline_supplied &&
                         !is.null(wait_seconds) && wait_seconds > 60) {
        pairwise_openai_original_replay_role(ref, pin)
      }
      if (is.null(replay_role)) {
        backend <- pairwise_check_ordinary_batch_backend(executable, pin, openai_role)
      } else {
        checked <- pairwise_check_batch_backend_identity(executable, pin, c(openai_role, replay_role),
                                                         "ordinary comparative Batch")
        backend <- checked$backend
        chosen <- checked$pin
        replay <- identical(chosen, pin[[replay_role]])
      }
    }
  }
  target <- pairwise_native_batch_target(ref, backend)
  if (identical(chosen, pin[[pairwise_anthropic_large_retry_wait_role]])) {
    pairwise_require_registered_large_retry(target, "reference")
  }
  expected <- NULL
  partition <- target$manifest[["ordinary_partition"]]
  partitioned <- !is.null(partition)
  expanded_anthropic <- anthropic_expanded_pin && partitioned
  expanded_openai <- openai_expanded_pin && identical(partition$envelope_version, 2L)
  expanded <- expanded_anthropic || expanded_openai
  if (anthropic_expanded_pin || openai_expanded_pin) {
    max_rows <- 128L
    if (expanded_openai) max_rows <- max(max_rows, partition$max_requests)
    if (expanded_anthropic) max_rows <- max(max_rows, partition$max_requests + 1L)
    if (max_result_rows > max_rows) {
      pairwise_config_error("max_result_rows", sprintf("supply at most %d result rows per pass", max_rows))
    }
  }
  if (gemini) {
    pairwise_verify_gemini_batch_scope(target$manifest)
    pairwise_batch_verify_schedule(target$manifest, schedule)
    if (!dir.exists(file.path(ref$store, ".pairwise-gemini-submit-attempted")))
      pairwise_config_error("reference", "submit the original Gemini preparation first")
  } else if (anthropic) {
    pairwise_verify_anthropic_batch_scope(target$manifest, anthropic_wave_role)
    pairwise_batch_verify_schedule(target$manifest, schedule)
    if (partitioned) {
      if (!is.null(create_proof)) pairwise_config_error("create_proof", "omit for a partitioned Anthropic run")
    } else {
      proof <- pairwise_anthropic_batch_proof(backend, ref, chosen$create_proof_version, target, create_proof)
      if (is.null(proof)) pairwise_native_batch_error("an accepted original Anthropic create proof")
      expected <- paste0("--expected-create-proof-sha256=", proof$create_proof_sha256)
    }
  } else if (!keyring) pairwise_verify_ordinary_batch_route(target$manifest, waves = waves)
  if (replay) {
    data <- target$status$data
    if (!identical(data$batch$jobs, target$manifest$batch_shard_count) ||
        !any(vapply(data$original_jobs, function(job) !is.null(job[["acceptance"]]), logical(1L))) ||
        !all(vapply(target$status$crosswalk, function(link) identical(link$attempt_number, 1L),
                    logical(1L)))) {
      pairwise_native_batch_error("accepted original OpenAI jobs without follow-ups")
    }
  }
  if (advance_waves) {
    if (!partitioned) {
      route <- if (anthropic_waves) "Anthropic Messages" else "OpenAI Responses"
      pairwise_config_error("advance_waves", sprintf("use a sealed %s wave run", route))
    }
    if (!anthropic_waves && is.null(target$status$data$original_jobs[[1L]][["acceptance"]])) {
      pairwise_config_error("advance_waves", "submit the original run first and verify its first create receipt with pairwise_batch_status()")
    }
    if (isTRUE(anthropic_wave_role %in% pairwise_anthropic_verified_wave_wait_roles) &&
        is.null(target$status$data$original_jobs[[1L]][["acceptance"]])) {
      # An interrupted submit can retain the receipt before projecting the job.
      first <- pairwise_anthropic_batch_proof(backend, ref, chosen$create_proof_version,
        shard_id = ref$original_shards[[1L]])
      if (is.null(first)) {
        pairwise_config_error("advance_waves", "submit the original run first and verify its first create receipt with recover_pairwise_batch_receipt()")
      }
    }
    wait_seconds <- wait_seconds %||% 86400
  }
  stream <- pairwise_batch_progress_enabled(progress, backend$executable)
  seal <- if (keyring) paste0("--openai-keyring-seal=", ref$source_manifest_sha256)
  args <- c("batch", "collect", target$args, seal, expected,
            if (!replay) c("--deadline-seconds", pairwise_encode_json(deadline_seconds)),
            if (!expanded || rows_supplied) c("--max-result-rows", as.character(max_result_rows)))
  if (!is.null(wait_seconds)) {
    args <- c(args, "--wait", if (advance_waves) "--advance-waves",
              "--wait-seconds", pairwise_encode_json(wait_seconds),
              "--poll-interval-seconds", pairwise_encode_json(poll_interval_seconds))
  }
  if (stream) args <- c(args, "--progress-jsonl")
  if (gemini) args <- c(args, paste0("--config=", file.path(ref$store, "pairwise-batch-config.json")),
                        paste0("--gemini-developer-seal=", ref$source_manifest_sha256),
                        if (gemini_retry_download) "--gemini-retry-download")
  key_name <- if (anthropic) "ANTHROPIC_API_KEY" else "OPENAI_API_KEY"
  key <- if (gemini) NULL else if (anthropic) pairwise_batch_key(key_name) else if (!keyring) pairwise_batch_openai_key()
  if (!keyring && !gemini && is.null(key)) {
    stop(errorCondition(sprintf("Configure the original %s for ordinary Batch collection.", key_name),
                        class = "pairwisellm_batch_collection_missing_key"))
  }
  # Allow the CLI to finish publishing its bounded pass and control response.
  timeout <- (wait_seconds %||% deadline_seconds) + 30
  reader <- if (stream) pairwise_batch_progress_reader()
  lost <- function(e) {
    if (gemini_stream) {
      stop(errorCondition(
        paste("The Gemini Batch collection response is unavailable.",
              "Collect again with the original reference.",
              "If collection reports collection_retry_download_required, set gemini_retry_download = TRUE."),
        class = "pairwisellm_gemini_collection_response_lost", reference = ref
      ))
    }
    if (!advance_waves && !(anthropic_waves && partitioned)) stop(e)
    operation <- if (advance_waves) "wave wait" else "collection"
    stop(errorCondition(
      paste(sprintf("The Batch %s response is unavailable.", operation),
            "Use pairwise_batch_status() with the original reference before continuing the run."),
      class = if (advance_waves) "pairwisellm_batch_wave_wait_response_lost" else
        "pairwisellm_batch_collection_response_lost",
      reference = ref
    ))
  }
  process <- if (gemini) {
    tryCatch(
      pairwise_run_backend_operation(ref, backend$executable, args, timeout = timeout,
                          gemini_env = pairwise_gemini_batch_env(), stderr_callback = reader),
      pairwisellm_backend_process_error = lost
    )
  } else if (anthropic) {
    tryCatch(
      pairwise_run_backend_operation(ref, backend$executable, args, timeout = timeout,
                          anthropic_key = key, anthropic_wave = anthropic_waves && partitioned,
                          stderr_callback = reader),
      pairwisellm_backend_process_error = lost
    )
  } else {
    tryCatch(
      pairwise_run_backend_operation(ref, backend$executable, args, timeout = timeout, openai_key = key,
                          openai_batch_keyring = keyring, stderr_callback = reader),
      pairwisellm_backend_process_error = lost
    )
  }
  report <- tryCatch(pairwise_native_batch_control(process, "batch collect", ref, target),
                     pairwisellm_invalid_backend_control = lost)
  if (anthropic && !partitioned) {
    echo <- report$data[["create_proof_sha256"]]
    if (!(is.null(echo) && identical(report$status, "partial")) &&
        !identical(echo, proof$create_proof_sha256)) {
      pairwise_native_batch_error("the original Anthropic create proof in the collection response")
    }
  }
  if (anthropic_waves && partitioned && stream) pairwise_anthropic_wave_progress(report$data)
  list(reference = ref,
       collection_backend = if (keyring && stream) pin$openai_comparative_progress else chosen,
       exit_status = process$status,
       status = report$status, run_status = report$run_status, data = report$data)
}

pairwise_batch_progress_enabled <- function(progress, executable, managed = FALSE) {
  if (identical(progress, FALSE) || (is.null(progress) && !interactive())) return(FALSE)
  # Managed callers have already verified a pinned console that accepts this flag.
  if (managed) return(TRUE)
  if (.Platform$OS.type == "unix") {
    help <- tryCatch(run_backend_process(executable, c("batch", "collect", "--help"), timeout = 5),
                     pairwisellm_backend_process_error = function(e) NULL)
    if (identical(help$status, 0L) &&
        grepl("(^|[[:space:]])--progress-jsonl([[:space:]]|$)", help$stdout, perl = TRUE)) {
      return(TRUE)
    }
  }
  if (isTRUE(progress)) {
    stop(errorCondition(
      paste("Batch progress requires a supported JudgmentLLM console with --progress-jsonl.",
            "Use the reviewed progress-capable wheel for the selected route or set progress = FALSE."),
      class = "pairwisellm_batch_progress_unavailable"
    ))
  }
  FALSE
}

pairwise_native_batch_control <- function(process, command, ref, target, retry = FALSE,
                                          study = FALSE, original_only = FALSE) {
  report <- parse_backend_control(process$stdout, command)
  ok <- identical(process$status, 0L) && identical(report$status, "ok") && is.null(report$error)
  partial <- identical(process$status, 3L) && identical(report$status, "partial") &&
    identical(report$error$category, "partial_completion") && identical(report$error$retryable, FALSE)
  if (!(ok || partial)) {
    pairwise_storage_failure(report, command, process$status, ref)
    if (original_only && identical(process$status, 2L) &&
        identical(report$error$category, "validation") &&
        identical(report$error$message, "Original-only Anthropic Batch operation refused: a retry is registered")) {
      stop(errorCondition("An Anthropic Batch retry is already registered for this run.",
        class = c("pairwisellm_batch_retry_registered", "pairwisellm_backend_command_error"),
        command = command, exit_status = process$status, category = "validation", reference = ref))
    }
    if (pairwise_is_anthropic_batch(ref) && !is.null(target$manifest[["ordinary_partition"]]) &&
        identical(process$status, 2L) && identical(report$error$category, "validation") &&
        report$error$message %in% c("Haiku Batch requires its original ANTHROPIC_API_KEY",
                                   "Sonnet Batch requires its original ANTHROPIC_API_KEY")) {
      stop(errorCondition("Use the original ANTHROPIC_API_KEY for this Batch run.",
        class = "pairwisellm_backend_command_error", command = command, exit_status = process$status,
        category = report$error$category, reference = ref))
    }
    pairwise_backend_command_error(command, process$status, report$error$category,
      diagnostic = report$data[["batch_collection_diagnostic"]])
  }
  if (!identical(report$run_id, ref$run_id) ||
      !identical(report$data[["source_manifest_sha256"]], ref$source_manifest_sha256) ||
      !identical(pairwise_native_batch_directory(report, ref$store), target$directory)) {
    pairwise_native_batch_error(paste("the original run and seal in the", command, "response"))
  }
  pairwise_verify_native_batch_status(report, target$manifest)
  if (study) pairwise_verify_study_jobs(report, target$manifest, target$status$crosswalk)
  else pairwise_verify_original_jobs(report, target$manifest, target$status$crosswalk, retry = retry,
    anthropic_wave_role = pairwise_anthropic_reference_wave_role(ref, read_backend_pin()))
  report
}
