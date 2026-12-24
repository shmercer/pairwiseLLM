#' Inspect or retry eligible comparative Batch failures
#'
#' @param reference The saved reference from [prepare_pairwise_batch()].
#'   Newly prepared managed Batch runs support verified OpenAI Responses
#'   and Anthropic Messages member expirations and Gemini Developer code 14
#'   for explicit retry or opt-in automatic retry. Verified Anthropic server
#'   errors and Gemini Developer code 13 require an explicit retry. Older
#'   Gemini Developer seals retain original execution, recovery and inspection.
#'   For historical runs, use
#'   `backend_pin = "openai_comparative_partitioned_retry"`,
#'   `"openai_comparative_portable_retry"`, `"openai_comparative_wave_retry"`,
#'   `"openai_comparative_retry_wait"`, `"openai_comparative_expanded_waves"`,
#'   `"anthropic_comparative_partitioned_retry"`, `"anthropic_comparative_portable_retry"`,
#'   `"anthropic_comparative_wave_wait"`, `"anthropic_comparative_retry_wait"`,
#'   `"anthropic_comparative_retry_wait_274"`, `"anthropic_comparative_expiration_retry"`,
#'   or `"anthropic_comparative_large_input_retry"`.
#' @param result_cut Optional for a retry-capable managed run. For the historical
#'   interface, supply the saved original cut from [collect_pairwise_batch()] or
#'   [verify_pairwise_batch_result_cut()].
#'   Inspection can use an original partial cut. A study cut without the
#'   evidence required by the original route reports unavailable eligibility.
#'   Dispatch requires an original cut saved after all jobs settle. Use this
#'   same cut for recovery.
#' @param pair_uids Optional distinct occurrence IDs from the original schedule
#'   (`pairs$pair_uid`). Omit to retry all currently eligible original requests.
#'   Supply only eligible occurrences for a selected retry. Omit for inspection.
#'   The large-input #276 retry pin requires an explicit selection for dispatch.
#'   With a JudgmentLLM #265, #266, #272, #273, #274 or #276 portable retry pin, an explicit selection can
#'   contain up to 16,384 occurrences, subject to the run's sealed limits.
#'   The shared study wheel uses the sealed original member count as the
#'   explicit selector ceiling.
#' @param page_size Between 1 and 256 verified physical requests per managed
#'   inspection page.
#' @param cursor A continuation returned by the previous managed inspection
#'   page. Start again if the saved evidence changes.
#' @param action On a retry-capable managed run, use `retry` for the first
#'   selection, `new` for a different disjoint selection, `resume` to continue
#'   saved work, or `outcome` to read its current disposition offline.
#' @param inspect Set to `TRUE` for credential-free, read-only inspection.
#' @param executable Installed JudgmentLLM console for the saved pin in the compatibility
#'   record, or the reviewed #279 console for timed continuation of a larger
#'   #276 retry. With `NULL`, use discovery in [pairwisellm_backend()].
#' @param timeout Positive subprocess timeout in seconds, applied to each
#'   inspection page or dispatch invocation. `NULL` uses the operation's
#'   default deadline and allows extra time after a requested backend wait.
#' @param progress Show inspection and execution progress. `NULL` follows interactive R.
#' @param create_proof Optional saved original Anthropic proof from submission
#'   or [recover_pairwise_batch_receipt()] for a single-job run. If omitted,
#'   recover it locally. For a partitioned Anthropic run, omit this argument.
#'   JudgmentLLM verifies the original receipts and supplies their joint proof.
#' @param wait_seconds Optional positive overall wait of at most 86,400
#'   seconds. Continue a registered multi-job OpenAI Responses retry with
#'   JudgmentLLM #272 or #274, or a registered multi-job Anthropic Messages retry
#'   on Pop!_OS with JudgmentLLM #273 or #274. With #279, continue an explicitly
#'   selected retry registered by #276 as one follow-up job on an original
#'   wave seal above 4 MiB per job. Omit for inspection and initial registration.
#'   On study runs, supply a wait on the first call or on an identical saved
#'   selection to continue and collect its authorized follow-ups.
#' @return For a retry-capable managed run, inspection returns a list with
#'   separate scientific and physical counts, verified dispositions, group
#'   membership and the next cursor when available. Explicit work returns the
#'   run control response. Offline outcome reads include the saved operation
#'   disposition and observed usage counters. For a historical run, inspection returns one row per original occurrence with the criterion,
#'   original job and attempt identities, and the backend eligibility reason.
#'   `dispatch_ready` marks eligible rows in a cut with complete original job,
#'   source and member evidence. JudgmentLLM still verifies current settlement, the
#'   original account and available capacity before forwarding. Anthropic
#'   inspection reports `original_source_unverified` for expirations whose
#'   result source or completion cannot be verified.
#'   Dispatch returns `reference`, `result_cut`, `retry_backend`, `retry_id`,
#'   `exit_status`, `status`, `run_status` and the backend's `data`, including
#'   selected, retried and successful request counts and any create receipt.
#'   With either partitioned retry pin, returns `next_action` and the known
#'   run-wide `unresolved_operations` count. An exit status of 3 can include
#'   a receipt for the latest verified acceptance while other jobs remain.
#'   When the selection spans several jobs, `data$retry_shard_ids` lists them
#'   in order and the accepted and successful request counts are cumulative.
#'   With `wait_seconds`, `status = "ok"` means the selection has verified
#'   terminal collection. A partial response can include all create receipts
#'   while results are still pending. Terminal collection can include failures.
#'   Study dispatch can return `cumulative_cut` for original and retry attempts.
#'   An empty eligible set returns `status = "no_eligible"` without dispatch.
#' @details Study inspection uses bounded UID-file queries on the same saved
#'   cut for OpenAI and Anthropic. Gemini candidate inspection uses the pinned
#'   console's bounded control reply. The backend verifies cut-bound failure evidence and checks current
#'   restrictions such as a registered retry. Pages can observe changes in
#'   those restrictions. Dispatch verifies current eligibility under backend
#'   ownership before starting work.
#'
#'   Use the ordinary Linux Luna or Terra Responses route and original
#'   `OPENAI_API_KEY` for dispatch. Keep the original store, configuration and
#'   sources. After an expiration, a plain wait can stop before polling a later
#'   original job. Use [resume_pairwise_batch()] for a bounded original pass
#'   and collect again before publishing the settled original cut.
#'
#'   Each original request can receive one new attempt. With JudgmentLLM #263,
#'   the backend durably partitions the selected requests under the sealed
#'   limits. Each explicit call can advance one eligible job. Collect accepted
#'   work, then repeat the same retry call to reconcile or advance the selection.
#'   Ordinary collection never dispatches a retry job. The historical #251 pin
#'   requires the selection to fit in one job. Reconcile and collect a pending
#'   selection before starting a different selection.
#'   After interruption or uncertain acceptance, call again with the same
#'   original cut and selection, including omission for all eligible. The
#'   same arguments identify the same linked operation across fresh R sessions.
#'   JudgmentLLM recovers its journal and receipts and never forwards an
#'   accepted or uncertain operation again.
#'
#'   To wait for a registered multi-job retry on the #272 pin, repeat the
#'   original retry call with `wait_seconds` and the original account. Use the
#'   same cut and occurrence IDs, or omit `pair_uids` again if you omitted it
#'   initially. JudgmentLLM collects accepted jobs and advances the saved
#'   selection when the preceding jobs have verified results. A deadline or
#'   unresolved acceptance can leave a partial result. Repeat the same timed
#'   call to continue. If the first call stopped before registration, repeat
#'   it without `wait_seconds` to register the selection.
#'
#'   Use [collect_pairwise_batch()] to read accepted work, then publish a
#'   combined cut with the coordinate form of [import_pairwise_batch_results()].
#'   If the wait stops at an earlier expiration, use a bounded resume pass
#'   followed by collection to read later accepted jobs.
#'   Save its own result-cut reference. Use the saved original cut to reopen
#'   original evidence and the combined cut to analyze reconciled results.
#'
#'   For ordinary Anthropic Messages Batch, use the original
#'   `ANTHROPIC_API_KEY` for dispatch and keep the original create proof and
#'   sealed configuration. After the originals settle, JudgmentLLM #264
#'   partitions one eligible selection within the sealed job limits. Each
#'   explicit call reconciles acceptance or advances up to one job. Collect
#'   the preceding job through verified result completion before calling
#'   again with the same original cut and selection. An unresolved create
#'   blocks further dispatch. JudgmentLLM #262 allows one follow-up job
#'   within the sealed limits. On the #273 pin, use the same timed workflow
#'   described above once the multi-job selection is registered, with the
#'   original Anthropic credential. For a selection that fits one job, use
#'   the untimed retry and collect the accepted job.
#'   For a run prepared with `"anthropic_comparative_large_input_retry"`
#'   on JudgmentLLM #276, save the verified original-only cut after all
#'   original waves settle. Inspect eligibility, then explicitly supply and
#'   retain the selected `pair_uids`. Register the retry with #276 and omit
#'   `wait_seconds`. After exactly one follow-up job is registered, you can
#'   repeat the call with the same original reference, original cut, occurrence
#'   IDs and credential, select the reviewed JudgmentLLM #279 console with
#'   `executable`, and supply a positive `wait_seconds` up to 86,400.
#'   A partial reply can leave the job pending or its acceptance unresolved.
#'   Repeat the same timed call to continue. Plain collection can read accepted
#'   work with the original reference and schedule.
#'   Supply the original create proof for single-job collection and omit
#'   `advance_waves` when collecting follow-ups for a partitioned run.
#'   Publish and save a new cut for the combined evidence.
#' @seealso [pairwise_batch_coverage()], [pairwise_request_usage()]
#' @family native comparative Batch
#' @export
retry_pairwise_batch <- function(reference, result_cut = NULL, pair_uids = NULL, inspect = FALSE,
                                 executable = NULL, timeout = NULL, create_proof = NULL,
                                 wait_seconds = NULL, progress = NULL, action = "retry", page_size = 128L, cursor = NULL) {
  if (!pairwise_string(action) || !action %in% c("retry", "new", "resume", "outcome")) {
    pairwise_config_error("action", "choose a supported Batch retry action")
  }
  elapsed_limit <- timeout
  report_progress <- pairwise_operation_progress(progress, "Batch retry")
  if (!is.null(report_progress)) report_progress("Verifying the original cut and retry eligibility")
  inspect <- pairwise_value(inspect, "logical", "inspect")
  waiting <- !is.null(wait_seconds)
  if (waiting && (!pairwise_number(wait_seconds) || wait_seconds <= 0 || wait_seconds > 86400)) {
    pairwise_config_error("wait_seconds", "supply NULL or a positive wait of at most 86,400 seconds")
  }
  if (!(pairwise_number(page_size)) || page_size != floor(page_size) ||
      page_size < 1L || page_size > 256L) {
    stop("Choose a retry page size from 1 to 256.", call. = FALSE)
  }
  if (!is.null(cursor) && (!is.character(cursor) || length(cursor) != 1L ||
      is.na(cursor) || !grepl("^[0-9a-f]{64}:([0-9a-f]{48}:)?[1-9][0-9]{0,10}$", cursor))) {
    stop("Use a cursor returned by retry inspection.", call. = FALSE)
  }
  if (!inspect && (page_size != 128L || !is.null(cursor))) {
    stop("Use page controls with retry inspection.", call. = FALSE)
  }
  if (inspect && waiting) pairwise_config_error("wait_seconds", "omit for offline retry inspection")
  timeout <- timeout %||% max(3600, (wait_seconds %||% 0) + 30)
  if (inspect && !is.null(pair_uids)) pairwise_config_error("pair_uids", "omit for inspection")
  if (!is.null(pair_uids) && (!is.character(pair_uids) || !length(pair_uids) ||
      !all(vapply(pair_uids, pairwise_id, logical(1L))) || anyDuplicated(pair_uids))) {
    pairwise_config_error("pair_uids", "supply distinct original occurrence IDs")
  }
  if (!pairwise_number(timeout) || timeout <= 0) {
    pairwise_config_error("timeout", "supply a positive number of seconds")
  }
  ref <- pairwise_verify_native_batch_reference(reference)
  pin <- read_backend_pin()
  study <- pairwise_is_study_batch(ref, pin)
  gemini <- study && identical(ref$kind, pairwise_native_batch_routes$gemini$kind)
  if (study && is.null(result_cut)) {
    execution_deadline <- pairwise_execution_deadline(elapsed_limit)
    checked <- pairwise_study_batch_backend(executable, pin, ref = ref,
                                            execution_deadline = execution_deadline)
    backend <- checked$backend
    if (pairwise_managed_retry_capable(backend, execution_deadline)) {
      if (!is.null(create_proof)) pairwise_config_error("create_proof", "omit for managed native Batch")
      if (action %in% c("resume", "outcome") && !is.null(pair_uids)) {
        pairwise_config_error("pair_uids", "use the saved reference without selection IDs")
      }
      if (action == "outcome" && waiting) pairwise_config_error("wait_seconds", "omit for offline outcome")
      target <- if (inspect) {
        directory <- pairwise_batch_run_directory(ref$store, ref$run_id)
        source <- pairwise_batch_source_manifest(directory, ref$run_id, ref$source_manifest_sha256)
        pairwise_verify_native_batch_manifest(source$manifest, ref$kind, study = TRUE)
        list(args = pairwise_native_batch_args(ref), manifest = source$manifest)
      } else {
        pairwise_study_batch_target(ref, backend, execution_deadline = execution_deadline,
                                    on_progress = report_progress)
      }
      offline <- inspect || action == "outcome"
      provider <- target$manifest$generation$provider
      selector <- if (length(pair_uids) > 32L) {
        path <- tempfile("native-batch-selection-")
        on.exit(unlink(path), add = TRUE)
        if (!file.create(path) || !Sys.chmod(path, "0600")) {
          stop("Could not protect the temporary retry selector.", call. = FALSE)
        }
        writeLines(enc2utf8(pair_uids), path, useBytes = TRUE)
        paste0("--pair-uid-file=", path)
      } else if (length(pair_uids)) paste0("--pair-uid=", pair_uids)
      page <- c(if (page_size != 128L) paste0("--page-size=", page_size),
                if (!is.null(cursor)) paste0("--cursor=", cursor))
      args <- c("batch", "retry", target$args,
                if (inspect) "--inspect" else paste0("--action=", action),
                selector, page,
                if (waiting) paste0("--wait-seconds=", pairwise_encode_json(wait_seconds)))
      process <- pairwise_run_backend_operation(
        ref, backend$executable, args, timeout = Inf,
        gemini_env = if (!offline && provider == "gemini") pairwise_gemini_batch_env(required = FALSE) else character(),
        openai_key = if (!offline && provider == "openai") pairwise_batch_openai_key(),
        anthropic_key = if (!offline && provider == "anthropic") pairwise_batch_key("ANTHROPIC_API_KEY"),
        execution_deadline = execution_deadline,
        managed_batch_retry = !offline,
        wait_callback = if (!is.null(report_progress)) function() report_progress()
      )
      if (inspect) {
        report <- parse_backend_control(process$stdout, "batch retry")
        if (!identical(process$status, 0L) || !identical(report$status, "ok") ||
            !identical(report$run_id, ref$run_id) ||
            !identical(report$data$retry_inspection_version, 1L) ||
            !identical(report$data$source_manifest_sha256, ref$source_manifest_sha256)) {
          pairwise_backend_command_error("batch retry", process$status, report$error$category)
        }
        return(report$data)
      }
      if (identical(process$status, 2L)) {
        error <- parse_backend_control(process$stdout, "batch retry")$error
        if (identical(error$category, "validation") && pairwise_string(error$message) &&
            (startsWith(error$message, "Select the complete physical request group: ") ||
             startsWith(error$message, "Research ID is absent from the saved run: ") ||
             error$message %in% c("Use the new action to start a later disjoint retry selection.",
                                  "Resume the active Batch retry selection.",
                                  "Resume the active Gemini Batch retry selection",
                                  "Resume the active Anthropic Batch retry selection first.",
                                  "Resume the active OpenAI Batch retry selection."))) {
          stop(errorCondition(error$message, reference = ref, category = error$category,
            class = c("pairwisellm_batch_retry_selection_error", "pairwisellm_backend_command_error")))
        }
      }
      reply <- pairwise_native_batch_control(process, "batch retry", ref, target,
                                             retry = TRUE, study = TRUE)
      if (!is.null(report_progress)) {
        report_progress(sprintf("%d accepted jobs, %d unresolved operations",
          reply$data$batch$accepted_jobs, reply$data$batch$unresolved_operations))
      }
      return(reply)
    }
  }
  if (page_size != 128L || !is.null(cursor)) {
    stop("This saved Batch uses the historical inspection interface.", call. = FALSE)
  }
  if (action != "retry") pairwise_config_error("action", "use the historical retry interface for this saved run")
  if (gemini && !inspect) {
    pairwise_config_error("reference", "Gemini Developer retry dispatch awaits provider qualification. Use inspect = TRUE.")
  }
  source <- if (!study) pairwise_batch_preverify_source(ref$store, ref$run_id, ref$source_manifest_sha256, pin, ref)
  if (isTRUE(source$large_input) && !source$large_retry) {
    pairwise_config_error("reference", "JudgmentLLM #276 supports original waves only. Use a supported expiration retry pin")
  }
  if (isTRUE(source$large_retry) && !inspect && is.null(pair_uids)) {
    pairwise_config_error("pair_uids", "supply the explicit saved selection of original occurrences")
  }
  anthropic <- if (study) pairwise_is_anthropic_batch(ref) else pairwise_is_anthropic_retry_batch(ref, pin)
  wave_role <- pairwise_anthropic_reference_wave_role(ref, pin)
  role <- if (study) {
    pairwise_study_batch_role
  } else if (anthropic) {
    wave_role %||% "anthropic_comparative_expiration_retry"
  } else pairwise_openai_batch_role(ref, pin)
  large_retry_wait <- waiting && isTRUE(source$large_retry)
  if (large_retry_wait) role <- pairwise_anthropic_large_retry_wait_role
  if (waiting && !study && is.null(pin[[role]]$retry_wait_capability)) {
    pairwise_config_error("wait_seconds", paste(
      "use an ordinary OpenAI Responses wave run prepared with the JudgmentLLM #272 retry wait pin",
      "or an Anthropic Messages wave run prepared with the JudgmentLLM #273 retry wait pin"))
  }
  if (!study && !anthropic && !role %in% pairwise_openai_retry_roles) {
    pairwise_config_error("reference",
      "use an ordinary run prepared with an Anthropic expiration retry or OpenAI wave retry pin")
  }
  partitioned_openai <- (study && !anthropic && !gemini) || role %in% pairwise_openai_partitioned_retry_roles
  partitioned_anthropic <- (study && anthropic) || large_retry_wait || role %in% pairwise_anthropic_partitioned_retry_roles
  if (!anthropic) {
    if (!study) pairwise_require_ordinary_batch(ref)
    if (!is.null(create_proof)) pairwise_config_error("create_proof", "use only with Anthropic Messages Batch")
  }
  pairwise_check_saved_batch_result_cut(result_cut, ref)
  if ((study || isTRUE(source$large_retry)) && !identical(result_cut[["scope"]], "original")) {
    pairwise_config_error("result_cut", "supply the saved original-only result cut")
  }
  opened <- pairwise_open_batch_result_cut(ref, result_cut$bundle_id, executable,
                                           result_cut$crosswalk_store, saved = result_cut,
                                           large_retry_wait = large_retry_wait)
  backend <- opened$backend
  if (large_retry_wait) {
    pairwise_require_registered_large_retry(pairwise_native_batch_target(ref, backend), "wait_seconds")
  }
  retry_capability <- pin[[role]]$retry_capability
  wait_capability <- pin[[role]]$retry_wait_capability
  if (study && !gemini) {
    retry_capability <- if (anthropic) "anthropic-messages-expiration-retry-v1" else "openai-responses-wave-retry-v1"
    wait_capability <- if (anthropic) "anthropic-messages-wave-retry-wait-v1" else "openai-responses-wave-retry-wait-v1"
  }
  capability <- run_backend_process(backend$executable, "--capabilities", timeout = 5)
  advertised <- tryCatch(jsonlite::parse_json(capability$stdout), error = function(e) NULL)
  if (!identical(capability$status, 0L) || !pairwise_batch_array(advertised) ||
      !all(vapply(advertised, pairwise_string, logical(1L))) ||
      (!gemini && !retry_capability %in% advertised)) {
    pairwise_native_batch_error("the installed Batch expiration retry capability")
  }
  if (waiting && !wait_capability %in% advertised) {
    pairwise_native_batch_error("the installed Batch retry wait capability")
  }
  selector_capability <- "batch-retry-request-uid-file-v1"
  portable <- selector_capability %in% advertised
  if (!is.null(pin[[role]]$retry_selector_capability) && !portable) {
    pairwise_native_batch_error("the installed Batch retry selector file capability")
  }

  bundle <- opened$bundle
  directory <- bundle$run_directory
  manifest <- pairwise_batch_source_manifest(directory, ref$run_id, ref$source_manifest_sha256)$manifest
  pairwise_verify_native_batch_manifest(manifest, ref$kind, waves = !anthropic && !study, study = study)
  pairwise_batch_require_cache_support(manifest, backend)
  if (!study && anthropic) {
    pairwise_verify_anthropic_batch_scope(manifest, wave_role)
  } else if (!study) {
    pairwise_verify_ordinary_batch_route(manifest, waves = TRUE)
    if (is.null(manifest[["ordinary_partition"]])) {
      pairwise_config_error("reference", "use a sealed OpenAI Responses wave run")
    }
  }
  fail <- function() pairwise_native_batch_error("the original retry cut and occurrence crosswalk")
  crosswalk <- opened$crosswalk_rows %||% pairwise_batch_crosswalk_rows(opened$crosswalk, opened$crosswalk_directory,
    opened$crosswalk_path, backend$schemas, fail)
  links <- pairwise_batch_links(crosswalk, NULL, backend$schemas$batch_crosswalk,
    ref$source_manifest_sha256, fail)
  pairwise_verify_native_batch_crosswalk(crosswalk, manifest, ref)
  if (any(vapply(links, `[[`, 0L, "attempt_number") != 1L)) {
    pairwise_config_error("result_cut", "use a named cut containing only original attempts")
  }
  jobs <- pairwise_batch_jsonl(bundle, "jobs.jsonl")
  members <- pairwise_batch_jsonl(bundle, "members.jsonl")
  links <- pairwise_batch_cut_links(links, members, jobs, ref$run_id,
                                    bundle$manifest$cut$result_high_water_mark)
  target <- list(directory = directory, manifest = manifest, status = list(crosswalk = links))
  args <- c(pairwise_native_batch_args(ref), paste0("--bundle-id=", result_cut$bundle_id))
  if (study && !portable) pairwise_native_batch_error("the installed study Batch retry selector capability")
  if (gemini) return(pairwise_study_gemini_retry_inspection(backend, args, ref, result_cut, links, timeout))
  proof <- commitment <- original_proofs <- NULL
  partitioned <- anthropic && !is.null(manifest[["ordinary_partition"]])
  if (partitioned && !is.null(create_proof)) {
    pairwise_config_error("create_proof", "omit for a partitioned Anthropic run")
  }
  if (anthropic && !partitioned) {
    unverified <- function(e = NULL) pairwise_native_batch_error("the accepted original Anthropic create proof")
    proof <- tryCatch(
      pairwise_anthropic_batch_proof(backend, ref, pin[[role]]$create_proof_version, target, create_proof),
      pairwisellm_backend_command_error = unverified
    )
    if (is.null(proof)) unverified()
    commitment <- proof$create_proof_sha256
    args <- c(args, paste0("--expected-create-proof-sha256=", commitment))
  }
  if (isTRUE(source$large_retry)) {
    original_proofs <- lapply(ref$original_shards, function(shard_id) {
      pairwise_anthropic_batch_proof(backend, ref, pin[[role]]$create_proof_version, shard_id = shard_id)
    })
    if (length(original_proofs) != length(jobs) || any(vapply(original_proofs, is.null, logical(1L)))) {
      pairwise_config_error("result_cut", "collect and verify all original waves before retry")
    }
    # The selector verifies settlement and binds the ordered original receipts.
    # Also require each exact public proof to match the named cut.
    operations <- pairwise_batch_jsonl(bundle, "operations.jsonl")
    for (i in seq_along(jobs)) {
      acceptance <- original_proofs[[i]]$acceptance
      job <- jobs[[i]]
      receipts <- Filter(function(op) {
        identical(op[["receipt"]][["instance_id"]], acceptance$submission_id)
      }, operations)
      if (!identical(acceptance$shard_id, job$preparation$shard_id) ||
          !identical(acceptance$submission_id, job$submission_id) ||
          !identical(acceptance$create_receipt$remote_id, job$remote_id) ||
          length(receipts) != 1L ||
          !pairwise_batch_json_same(receipts[[1L]]$receipt, acceptance$create_receipt)) {
        pairwise_native_batch_error("the exact original Anthropic receipts in the retry cut")
      }
    }
  }
  ready <- anthropic || pairwise_batch_retry_cut_ready(bundle, jobs, members)
  request_uids <- NULL
  selected <- NULL
  if (!is.null(pair_uids)) {
    selected <- match(enc2utf8(pair_uids), vapply(links, `[[`, "", "pair_uid"))
    if (anyNA(selected)) pairwise_config_error("pair_uids", "use occurrence IDs from the original schedule")
    request_uids <- vapply(links[selected], `[[`, "", "request_uid")
    pairwise_validate_batch_retry_uids(request_uids, if (study) manifest$batch_member_count else 16384L)
    request_uids <- sort(request_uids, method = "radix")
  }
  study_accepted <- study && all(vapply(jobs, function(job) {
    pairwise_id(job[["submission_id"]]) && pairwise_id(job[["remote_id"]])
  }, logical(1L)))
  if (study && !(if (anthropic) study_accepted else ready)) {
    if (inspect) return(pairwise_batch_retry_rows(links, jobs, "original_cut_incomplete",
      eligible = NA, ready = FALSE))
    pairwise_config_error("result_cut", "collect and verify all original waves, then save the settled original cut")
  }

  if (study && (inspect || is.null(request_uids) || anthropic)) {
    # Dispatch validates the selection under the backend lock. For an explicit
    # Messages selection the proof commitment is independent of page membership.
    inspection_links <- if (!inspect && !is.null(selected)) links[selected[1L]] else links
    eligibility <- pairwise_study_retry_inspect_pages(args, ref, inspection_links, timeout,
      function(page_args, page, timeout) pairwise_inspect_batch_retry(backend, page_args, ref,
        result_cut, page, jobs, ready, anthropic, proof, study = TRUE, timeout = timeout),
      progress = report_progress)
  } else if (!study && (inspect || partitioned)) {
    eligibility <- pairwise_inspect_batch_retry(backend, args, ref, result_cut, links, jobs,
      ready, anthropic, proof)
  } else eligibility <- NULL
  if (inspect) return(eligibility$requests)
  if (!is.null(eligibility)) {
    if (anthropic) {
      commitment <- eligibility$create_proof_sha256
      args <- c(args, paste0("--expected-create-proof-sha256=", commitment))
    }
    if (study && is.null(request_uids) && !any(eligibility$requests$eligible) &&
        !any(eligibility$requests$reason %in% c("retry_slot_used", "superseded"))) {
      if (any(eligibility$requests$reason %in% c("missing_member_evidence", "original_source_unverified"))) {
        pairwise_config_error("result_cut", "collect and verify all original waves, then save the settled original cut")
      }
      return(list(reference = ref, result_cut = result_cut, status = "no_eligible",
        exit_status = 0L, data = list(eligible_requests = 0L, selected_requests = 0L),
        next_action = "No verified original outcomes are eligible for retry."))
    }
  }
  if (!ready) {
    pairwise_config_error("result_cut", "collect and verify all original waves, then save the settled original cut")
  }
  if (isTRUE(source$large_retry) && !is.null(selected) &&
      any(!eligibility$requests$reason[selected] %in% c("verified_expiration", "retry_slot_used"))) {
    pairwise_config_error("pair_uids", "select verified original expirations after all original waves settle")
  }
  # The backend owns the single operation journal. The same explicit selector
  # deterministically addresses it even if current eligibility has changed.
  operation <- if (anthropic) "pairwise-anthropic-expiration-retry-v1" else "pairwise-openai-wave-retry-v1"
  identity <- list(operation, ref$run_id, ref$source_manifest_sha256, result_cut$bundle_id, as.list(request_uids))
  retry_id <- paste0(openssl::sha256(charToRaw(pairwise_encode_json(identity))))
  if ((anthropic || !is.null(backend$managed)) && identical(manifest$capture, "minimal")) {
    args <- c(args, paste0("--config=", file.path(ref$store, "pairwise-batch-config.json")))
  }
  args <- c("batch", "retry", args, paste0("--retry-id=", retry_id))
  if (waiting) args <- c(args, "--wait-seconds", pairwise_encode_json(wait_seconds))
  if (!is.null(request_uids) && !portable) {
    args <- pairwise_batch_retry_legacy_args(backend$executable, args, request_uids)
  }
  key_name <- if (anthropic) "ANTHROPIC_API_KEY" else "OPENAI_API_KEY"
  key <- if (anthropic) pairwise_batch_key(key_name) else pairwise_batch_openai_key()
  if (is.null(key)) {
    stop(errorCondition(sprintf("Configure the original %s to retry this Batch run.", key_name),
                        class = "pairwisellm_batch_missing_key"))
  }
  lost <- function(e) {
    stop(errorCondition(
      paste("The Batch retry response is unavailable.",
            "Repeat retry_pairwise_batch() with the same original result cut and occurrence selection."),
      class = "pairwisellm_batch_retry_response_lost", reference = ref,
      result_cut = result_cut, retry_id = retry_id
    ))
  }
  if (!is.null(request_uids) && portable) {
    folder <- pairwise_batch_retry_directory(ref$store)
    on.exit(unlink(folder, recursive = TRUE, force = TRUE), add = TRUE)
    path <- file.path(folder, "request uids.txt")
    pairwise_write_batch_retry_uids(path, request_uids, pairwise_batch_retry_file_error,
      if (study) manifest$batch_member_count else 16384L)
    args <- c(args, "--request-uid-file", path)
  }
  if (!is.null(report_progress)) report_progress("Submitting or collecting the verified retry")
  process <- tryCatch(
    pairwise_run_backend_operation(ref, backend$executable, args,
                        timeout = timeout, openai_key = if (!anthropic) key,
                        anthropic_key = if (anthropic) key,
                        wait_callback = if (!is.null(report_progress)) function() report_progress()),
    pairwisellm_backend_process_error = lost
  )
  reply <- tryCatch(parse_backend_control(process$stdout, "batch retry"),
                    pairwisellm_invalid_backend_control = lost)
  if (identical(process$status, 130L)) lost(NULL)
  if (identical(reply$status, "error")) {
    pairwise_batch_retry_error(reply, process$status, key_name, ref)
  }
  report <- pairwise_native_batch_control(process, "batch retry", ref, target, retry = TRUE, study = study)
  pairwise_verify_batch_retry_response(report, result_cut, retry_id, links, request_uids,
    commitment, proof, jobs, partitioned_openai, partitioned_anthropic, waiting,
    large_retry_wait = large_retry_wait, study = study)
  if (isTRUE(source$large_retry) && !identical(
      lapply(report$data$original_jobs, `[[`, "create_proof_sha256"),
      lapply(original_proofs, `[[`, "create_proof_sha256"))) {
    pairwise_native_batch_error("the original Anthropic create proofs in the retry response")
  }
  result <- list(reference = ref, result_cut = result_cut, retry_backend = pin[[role]],
    retry_id = retry_id, exit_status = process$status, status = report$status,
    run_status = report$run_status, data = report$data)
  if (partitioned_openai || partitioned_anthropic) {
    result$unresolved_operations <- report$data$batch$unresolved_operations
    result$next_action <- if (waiting && identical(report$status, "ok")) {
      "Collection for this selection settled. Save a combined cut for the original and retry attempts."
    } else if (waiting) {
      paste("Repeat the same retry_pairwise_batch() call with wait_seconds to continue the saved selection.",
            "Use collect_pairwise_batch() to read accepted jobs without advancing the retry.")
    } else pairwise_batch_retry_next_action(report$data, partitioned_openai)
  }
  if (study && report$data$batch$accepted_jobs > 0L) {
    if (!is.null(report_progress)) report_progress("Verifying and saving the combined result cut")
    result$cumulative_cut <- pairwise_publish_study_cut(ref, backend,
      wait_callback = if (!is.null(report_progress)) function() report_progress())
  }
  if (!is.null(report_progress)) report_progress(if (identical(result$status, "ok"))
    "Retry operation completed" else "Retry returned a partial outcome. Inspect the saved run")
  result
}

pairwise_validate_batch_retry_uids <- function(uids, limit = 16384L) {
  if (!length(uids) || length(uids) > limit) {
    pairwise_config_error("pair_uids", paste("select between 1 and",
      format(limit, big.mark = ",", scientific = FALSE, trim = TRUE),
      "original occurrences per explicit retry"))
  }
  if (anyNA(uids) || any(!grepl("\\Arequest-[0-9a-f]{64}\\z", uids, perl = TRUE, useBytes = TRUE)) ||
      anyDuplicated(uids)) {
    pairwise_config_error("pair_uids", "the saved cut must map the selection to distinct original request UIDs")
  }
}

pairwise_batch_retry_file_error <- function() {
  pairwise_config_error("pair_uids", "could not write the private retry selection")
}

pairwise_batch_retry_directory <- function(store) {
  parent <- pairwise_base_dir(tempdir())
  pairwise_batch_outside_store(parent, store, "tempdir")
  folder <- pairwise_os_path(tempfile("pairwise-retry-", tmpdir = parent))
  if (!dir.create(folder, mode = "0700", showWarnings = FALSE)) pairwise_batch_retry_file_error()
  folder
}

pairwise_write_batch_retry_uids <- function(path, uids, fail, limit = 16384L) {
  pairwise_validate_batch_retry_uids(uids, limit)
  tryCatch({
    if (!file.create(path, showWarnings = FALSE) ||
        (.Platform$OS.type == "unix" && !isTRUE(Sys.chmod(path, "0600", use_umask = FALSE)))) fail()
    con <- file(path, "wb")
    on.exit(close(con))
    writeLines(uids, con, useBytes = TRUE)
  }, warning = function(w) fail(), error = function(e) fail())
}

pairwise_study_retry_inspect_pages <- function(args, ref, links, timeout, read_page, progress = NULL) {
  # The installed CLI can inspect an explicit UID file. Limit each reply
  # without extending the control envelope's byte cap.
  page_size <- 2048L
  folder <- pairwise_batch_retry_directory(ref$store)
  on.exit(unlink(folder, recursive = TRUE, force = TRUE), add = TRUE)
  path <- file.path(folder, "request uids.txt")
  pages <- lapply(seq.int(1L, length(links), by = page_size), function(start) {
    page <- links[seq.int(start, min(start + page_size - 1L, length(links)))]
    uids <- vapply(page, `[[`, "", "request_uid")
    pairwise_write_batch_retry_uids(path, uids, pairwise_batch_retry_file_error, page_size)
    if (!is.null(progress)) progress("Inspecting original outcomes", start - 1L, length(links))
    read_page(c(args, "--request-uid-file", path), page, timeout)
  })
  commitment <- pages[[1L]]$create_proof_sha256
  if (!all(vapply(pages, function(page) identical(page$create_proof_sha256, commitment), logical(1L)))) {
    pairwise_native_batch_error("the same original create commitment across retry inspection pages")
  }
  list(requests = dplyr::bind_rows(lapply(pages, `[[`, "requests")),
    create_proof_sha256 = commitment)
}

pairwise_batch_retry_legacy_args <- function(executable, args, uids) {
  flags <- paste0("--request-uid=", uids)
  base_bytes <- nchar(c(executable, args), type = "bytes")
  flag_bytes <- nchar(flags, type = "bytes")
  if (.Platform$OS.type == "windows") {
    # Allow for processx quoting and escaping non-selector arguments.
    fits <- sum(2 * base_bytes + 3) + sum(flag_bytes + 1) < 30000
  } else {
    # Count argv pointers and terminators and leave room for the launcher
    # and its restricted environment in a 128 KiB argument budget.
    fits <- sum(c(base_bytes, flag_bytes) + .Machine$sizeof.pointer + 1L) < 120 * 1024
  }
  if (!fits) {
    pairwise_config_error("pair_uids", paste(
      "the explicit selection exceeds the command-line budget for this saved backend pin.",
      "Use a smaller explicit selection if no retry has started, or prepare future runs",
      "with the corresponding JudgmentLLM #265 portable retry pin."
    ))
  }
  c(args, flags)
}

pairwise_batch_retry_next_action <- function(data, openai) {
  repeat_retry <- "Repeat retry_pairwise_batch() with the same original cut and selection."
  collect <- if (openai) {
    paste("Use collect_pairwise_batch() for accepted jobs.",
          "If collection stops at an earlier expiration, use resume_pairwise_batch()",
          "for a bounded pass and collect again.")
  } else {
    "Use collect_pairwise_batch() with the original schedule to collect accepted jobs."
  }
  if (data$batch$unresolved_operations > 0L) {
    return(paste("The run reports unresolved operations. Check pairwise_batch_status() and",
                 "repeat the same retry call to reconcile acceptance."))
  }
  if (data$retried_requests < data$selected_requests) {
    if (data$retried_requests > 0L) {
      return(paste(collect, repeat_retry))
    }
    return(repeat_retry)
  }
  paste("All selected jobs were accepted.", collect,
        "After collection settles, save a combined cut for the original and retry attempts.")
}

pairwise_batch_retry_cut_ready <- function(bundle, jobs, members) {
  if (!all(vapply(jobs, function(job) pairwise_id(job[["submission_id"]]), logical(1L))) ||
      !all(vapply(members, function(member) !is.null(member[["evidence"]]) &&
        length(member[["result_ids"]]) == 1L, logical(1L)))) return(FALSE)

  # The named cut has already been verified by JudgmentLLM. Use its public
  # source records to distinguish a member-complete cut from a settled cut.
  controls <- pairwise_batch_jsonl(bundle, "controls.jsonl")
  kinds <- vapply(controls, `[[`, "", "kind")
  if (any(kinds %in% c("conflict", "stop", "cancel_all"))) return(FALSE)
  records <- lapply(controls[kinds == "cursor"], `[[`, "record")
  sources <- Filter(function(row) identical(row[["record_type"]], "openai_batch_ready_v1"), records)
  eof <- Filter(function(row) isTRUE(row[["exhausted"]]), records)
  absent <- Filter(function(row) identical(row[["record_type"]], "openai_batch_absent_v1"), records)
  closed <- c(eof, lapply(absent, `[[`, "ready"))
  expected <- expand.grid(submission_id = vapply(jobs, `[[`, "", "submission_id"),
                          role = c("output", "error"), stringsAsFactors = FALSE)
  actual <- vapply(sources, function(row) paste(row$submission_id, row$role), "")
  setequal(actual, paste(expected$submission_id, expected$role)) &&
    all(vapply(sources, `[[`, "", "source_id") %in% vapply(closed, `[[`, "", "source_id"))
}

pairwise_inspect_batch_retry <- function(backend, args, ref, cut, links, jobs, ready, anthropic, proof,
                                         study = FALSE, timeout = 30) {
  report <- pairwise_batch_query(backend, c("batch", "retry"), c(args, "--inspect"), ref$run_id,
    timeout = timeout)
  data <- report$data
  fail <- function() pairwise_native_batch_error("the verified retry eligibility response")
  if (anthropic && !pairwise_sha256(data[["create_proof_sha256"]])) fail()
  if (!is.null(proof) && (!identical(data[["create_proof_sha256"]], proof$create_proof_sha256) ||
      length(jobs) != 1L ||
      !pairwise_batch_same(jobs[[1L]], proof$acceptance, "submission_id") ||
      !identical(jobs[[1L]][["remote_id"]], proof$acceptance$create_receipt$remote_id))) fail()
  if (!pairwise_batch_same(data, cut, c("source_manifest_sha256", "bundle_id", "audit_manifest_sha256")) ||
      !pairwise_batch_array(data[["requests"]]) || length(data$requests) != length(links)) fail()
  ids <- function(rows, field) vapply(rows, `[[`, "", field)
  requests <- data$requests
  if (!all(vapply(requests, function(row) backend_json_object(row) &&
      (anthropic || identical(row[["schema_version"]], 1L)) && pairwise_id(row[["request_uid"]]) &&
      pairwise_string(row[["reason"]]), logical(1L)))) fail()
  idx <- match(ids(requests, "request_uid"), ids(links, "request_uid"))
  if (anyNA(idx) || anyDuplicated(idx)) fail()
  jobs_by_shard <- stats::setNames(jobs, vapply(jobs, function(job) job$preparation$shard_id, ""))
  for (i in seq_along(requests)) {
    row <- requests[[i]]
    link <- links[[idx[[i]]]]
    if (!pairwise_batch_same(row, link, "member_key") ||
        !identical(row[["original_attempt_id"]], link$attempt_id) ||
        !identical(row[["task_ids"]], list(link$task_id))) fail()
    job <- jobs_by_shard[[link$shard_id]]
    if (anthropic) {
      if (!pairwise_id(job[["submission_id"]]) ||
          (!is.null(proof) && !identical(link$shard_id, proof$acceptance$shard_id)) ||
          !row$reason %in% c("verified_expiration", "successful", "other_provider_outcome",
                            "missing_member_evidence", "original_source_unverified", "retry_slot_used",
                            if (study) "verified_server_error")) fail()
      requests[[i]]$submission_id <- job$submission_id
      if (identical(row$reason, "verified_expiration")) requests[[i]]$failure_category <- "batch_expired"
    } else if (!pairwise_batch_same(row, link, "shard_id") ||
        !identical(row[["submission_id"]], job[["submission_id"]]) ||
        (row$reason == "verified_expiration" &&
         !identical(row[["failure_category"]], "batch_expired"))) fail()
  }
  requests <- requests[order(idx)]
  reason <- ids(requests, "reason")
  eligible <- reason %in% c("verified_expiration", if (study && anthropic) "verified_server_error")
  failure_category <- vapply(requests, function(row) row[["failure_category"]] %||% NA_character_, "")
  list(requests = pairwise_batch_retry_rows(links, jobs, reason, eligible, ready, failure_category),
    create_proof_sha256 = data[["create_proof_sha256"]])
}

pairwise_batch_retry_rows <- function(links, jobs, reason, eligible, ready, failure_category = NA_character_) {
  ids <- function(rows, field) vapply(rows, `[[`, "", field)
  shard <- ids(links, "shard_id")
  idx <- match(shard, vapply(jobs, function(job) job$preparation$shard_id, ""))
  submission <- vapply(jobs, function(job) job[["submission_id"]] %||% NA_character_, "")
  tibble::tibble(pair_uid = ids(links, "pair_uid"), pair_id = ids(links, "pair_id"),
    trait_id = ids(links, "trait_id"), task_id = ids(links, "task_id"),
    request_uid = ids(links, "request_uid"), original_attempt_id = ids(links, "attempt_id"),
    shard_id = shard, member_key = ids(links, "member_key"), submission_id = submission[idx],
    reason = reason, failure_category = failure_category, eligible = eligible,
    dispatch_ready = ifelse(is.na(eligible), NA, eligible & ready))
}

pairwise_batch_retry_error <- function(report, status, key_name, reference) {
  if (identical(status, 1L) && identical(report$error$category, "execution") &&
      (is.null(report$run_id) || identical(report$run_id, reference$run_id))) {
    pairwise_storage_failure(report, "batch retry", status, reference)
  }
  # Surface only reviewed, content-free backend guidance.
  message <- report$error$message
  known <- c(
    "Collect and verify all original OpenAI Batch waves before retrying",
    "Reconcile and collect the existing OpenAI Batch retry before starting another",
    "OpenAI Batch retry ID is bound to a different selection",
    "Select fewer request UIDs to fit the retry within one sealed OpenAI Batch job",
    "OpenAI Batch retry plan exceeds its metadata bound",
    "One selected request exceeds the sealed OpenAI Batch retry job limits",
    "OpenAI Batch retry requires verified expiration for every selected request",
    "Anthropic Batch retry requires verified expiration for every selected request",
    "Collect and verify all original Anthropic Batch jobs before retrying",
    "Anthropic Batch retry selection exceeds the sealed job request limit. Select fewer request UIDs.",
    "Anthropic Batch retry must fit one sealed job. Select fewer request UIDs.",
    "An Anthropic Batch retry request exceeds the sealed job byte limit",
    "Anthropic Batch retry slot already belongs to a different retry command",
    "Anthropic Batch retry authorization no longer matches the saved evidence",
    "Anthropic Batch retry ended before attempt registration",
    "Anthropic Batch retry requires its projected original create"
  )
  if (identical(report$error$category, "retry_account_unverified") ||
      (identical(key_name, "ANTHROPIC_API_KEY") && identical(report$error$category, "validation") &&
       message %in% c("Haiku Batch requires its original ANTHROPIC_API_KEY",
                      "Sonnet Batch requires its original ANTHROPIC_API_KEY"))) {
    message <- sprintf("Use the original %s for this Batch retry.", key_name)
  } else if (identical(message, "Retry wait requires a registered multi-job retry selection")) {
    message <- paste("Retry wait requires the registered multi-job selection.",
                     "Use the same original cut and occurrence selection.",
                     "If it has not been registered, call retry_pairwise_batch() without wait_seconds first.")
  } else if (identical(message, paste(
      "Retry wait requires a registered multi-job retry selection or an",
      "explicit registered selection on an expanded Anthropic wave seal"))) {
    message <- paste("Use the same registered original cut and explicit occurrence selection.",
                     "To register a selection, call retry_pairwise_batch() with #276 and omit wait_seconds.")
  } else if (!message %in% known) {
    pairwise_backend_command_error("batch retry", status, report$error$category)
  }
  stop(errorCondition(message, class = "pairwisellm_backend_command_error",
                      command = "batch retry", exit_status = status, category = report$error$category))
}

pairwise_verify_batch_retry_response <- function(report, cut, retry_id, links, request_uids,
                                                  commitment, proof, jobs, partitioned_openai,
                                                  partitioned_anthropic, waiting = FALSE,
                                                  large_retry_wait = FALSE, study = FALSE) {
  data <- report$data
  fail <- function() pairwise_native_batch_error("the linked Batch retry response")
  counts <- c("eligible_requests", "selected_requests", "retried_requests",
              "successful_requests", "remaining_failed_requests")
  if (!pairwise_batch_same(data, cut, c("bundle_id", "audit_manifest_sha256")) ||
      !identical(data[["retry_id"]], retry_id) || !pairwise_id(data[["retry_shard_id"]]) ||
      data$retry_shard_id %in% vapply(links, `[[`, "", "shard_id") ||
      !all(counts %in% names(data)) ||
      !all(vapply(data[counts], pairwise_batch_count, logical(1L))) ||
      data$selected_requests < 1L || data$selected_requests > data$eligible_requests ||
      data$eligible_requests > length(links) ||
      (!is.null(request_uids) && data$selected_requests != length(request_uids)) ||
      data$successful_requests + data$remaining_failed_requests != data$selected_requests) fail()

  shards <- data[["retry_shard_ids"]]
  if ((!study && waiting && !large_retry_wait && is.null(shards)) ||
      (large_retry_wait && !is.null(shards))) fail()
  partitioned_retry <- partitioned_openai || partitioned_anthropic
  if (!is.null(shards) && (!partitioned_retry || !pairwise_batch_array(shards) ||
      length(shards) < 2L || length(shards) > data$selected_requests ||
      !all(vapply(shards, pairwise_id, logical(1L))) || anyDuplicated(shards) ||
      !identical(shards[[1L]], data$retry_shard_id) ||
      any(vapply(shards, identity, "") %in% vapply(links, `[[`, "", "shard_id")))) fail()

  receipt <- data[["create_receipt"]]
  if (!is.null(commitment) && !identical(data[["create_proof_sha256"]], commitment)) fail()
  if (is.null(proof)) {
    returned <- data[["original_jobs"]]
    if (!all(vapply(returned, function(job) identical(job$state, "accepted"), logical(1L)))) fail()
    originals <- lapply(returned, function(job) job$acceptance$create_receipt)
    if (!is.null(commitment) || partitioned_openai) {
      identities <- function(shard, submission, remote) list(shard, submission, remote)
      expected <- lapply(jobs, function(job) {
        identities(job$preparation$shard_id, job$submission_id, job$remote_id)
      })
      observed <- lapply(returned, function(job) {
        identities(job$shard_id, job$acceptance$submission_id, job$acceptance$create_receipt$remote_id)
      })
      if (!identical(observed, if (study) utils::head(expected, length(observed)) else expected)) fail()
    }
  } else {
    originals <- list(proof$acceptance$create_receipt)
  }
  original_count <- if (study) length(jobs) else length(originals)
  expected_jobs <- original_count + max(1L, length(shards))
  if (data$batch$jobs <= original_count ||
      (!is.null(commitment) && (data$batch$jobs != expected_jobs ||
        data$batch$accepted_jobs < original_count))) fail()
  if (partitioned_retry &&
      (data$batch$jobs < expected_jobs ||
       data$successful_requests > data$retried_requests ||
       data$retried_requests > data$selected_requests ||
       (data$retried_requests > 0L && data$batch$accepted_jobs <= original_count))) fail()
  if (large_retry_wait) {
    accepted <- !is.null(receipt)
    if (data$batch$accepted_jobs != length(originals) + as.integer(accepted) ||
        data$retried_requests != (if (accepted) data$selected_requests else 0L)) fail()
  }
  if (partitioned_anthropic && identical(report$status, "ok") &&
      data$batch$accepted_jobs != expected_jobs) fail()
  if (identical(report$status, "ok") || (partitioned_retry && !is.null(receipt))) {
    if (!pairwise_batch_accepted_receipt(receipt) || !identical(receipt$schema_version, 1L) ||
        data$batch$accepted_jobs <= original_count ||
        any(vapply(originals, function(original) {
          identical(receipt$instance_id, original$instance_id) || identical(receipt$remote_id, original$remote_id)
        }, logical(1L))) || data$retried_requests < 1L ||
        (identical(report$status, "ok") && data$retried_requests != data$selected_requests)) fail()
  } else if (!partitioned_retry && (!is.null(receipt) || data$retried_requests != 0L)) fail()
}


pairwise_study_gemini_retry_inspection <- function(backend, args, ref, cut, links, timeout) {
  # This pin interprets selected Gemini UIDs as required candidates, so
  # arbitrary membership pages cannot enumerate candidates.
  report <- tryCatch(
    pairwise_batch_query(backend, c("batch", "retry"), c(args, "--inspect"), ref$run_id,
      timeout = timeout),
    pairwisellm_backend_output_limit = function(e) {
      if (!identical(e$stream, "stdout")) stop(e)
      stop(errorCondition(
        "Gemini candidate inspection exceeds the control limit. This backend has no bounded candidate reader.",
        class = c("pairwisellm_gemini_retry_inspection_limit", "pairwisellm_backend_output_limit"),
        reference = ref, result_cut = cut))
    }
  )
  data <- report$data
  fail <- function() pairwise_native_batch_error("the Gemini Developer retry inspection")
  if (!identical(data$bundle_id, cut$bundle_id) || !identical(data$backend, "developer") ||
      !identical(data$dispatch_qualified, FALSE) || !pairwise_batch_array(data$candidates)) fail()
  ids <- vapply(links, `[[`, "", "request_uid")
  candidates <- vapply(data$candidates, function(candidate) {
    if (!backend_json_object(candidate) || !pairwise_id(candidate$request_uid)) fail()
    candidate$request_uid
  }, "")
  positions <- match(candidates, ids)
  if (anyNA(positions) || anyDuplicated(positions)) fail()
  provider_code <- rep(NA_integer_, length(links))
  for (i in seq_along(positions)) {
    candidate <- data$candidates[[i]]
    link <- links[[positions[[i]]]]
    if (!identical(candidate$backend, "developer") ||
        !identical(candidate$original_attempt_id, link$attempt_id) ||
        !identical(candidate$original_member_key, link$member_key) ||
        !is.integer(candidate$code) || length(candidate$code) != 1L ||
        !candidate$code %in% c(13L, 14L)) fail()
    provider_code[[positions[[i]]]] <- candidate$code
  }
  eligible <- !is.na(provider_code)
  tibble::tibble(pair_uid = vapply(links, `[[`, "", "pair_uid"), request_uid = ids,
    reason = ifelse(eligible, "verified_terminal_failure", "no_verified_candidate"),
    provider_code = provider_code, eligible = eligible, dispatch_ready = FALSE)
}

pairwise_managed_retry_capable <- function(backend, execution_deadline = NULL) {
  capability <- run_backend_process(backend$executable, "--capabilities", timeout = 5,
                                    execution_deadline = execution_deadline)
  advertised <- tryCatch(jsonlite::parse_json(capability$stdout), error = function(e) NULL)
  identical(capability$status, 0L) && pairwise_batch_array(advertised) &&
    "managed-native-batch-retry-v1" %in% advertised
}
