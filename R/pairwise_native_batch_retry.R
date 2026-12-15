#' Inspect or retry verified OpenAI comparative Batch expirations
#'
#' @param reference The saved reference from [prepare_pairwise_batch()] with
#'   `backend_pin = "openai_comparative_wave_retry"`.
#' @param result_cut The saved original cut from [verify_pairwise_batch_result_cut()].
#'   Inspection can use an original partial cut. Dispatch requires an original
#'   cut saved after all original jobs settle. Use this same cut for recovery.
#' @param pair_uids Optional distinct occurrence IDs from the original schedule
#'   (`pairs$pair_uid`). Omit to retry all currently eligible original requests.
#'   Supply only eligible occurrences for a selected retry. Omit for inspection.
#' @param inspect Set to `TRUE` for credential-free, read-only inspection.
#' @param executable Installed JudgmentLLM #251 console from the compatibility
#'   record. With `NULL`, use discovery in [pairwisellm_backend()].
#' @param timeout Positive subprocess timeout in seconds.
#' @return Inspection returns one row per original occurrence with the criterion,
#'   original job and attempt identities, and the backend eligibility reason.
#'   `dispatch_ready` marks eligible rows in a cut with complete original job,
#'   source and member evidence. JudgmentLLM still verifies current settlement, the
#'   original account and available capacity before forwarding.
#'   Dispatch returns `reference`, `result_cut`, `retry_backend`, `retry_id`,
#'   `exit_status`, `status`, `run_status` and the backend's `data`, including
#'   selected, retried and successful request counts and any create receipt.
#' @details Use the ordinary Linux Luna or Terra Responses route and original
#'   `OPENAI_API_KEY` for dispatch. Keep the original store, configuration and
#'   sources. After an expiration, a plain wait can stop before polling a later
#'   original job. Use [resume_pairwise_batch()] for a bounded original pass
#'   and collect again before publishing the settled original cut.
#'
#'   Each original request can receive one new attempt. The selection must
#'   fit in one job within the sealed limits. Select fewer occurrences when
#'   needed. Reconcile and collect a pending retry before starting another.
#'   After interruption or uncertain acceptance, call again with the same
#'   original cut and selection, including omission for all eligible. The
#'   same arguments identify the same linked operation across fresh R sessions.
#'   JudgmentLLM recovers its journal and receipts and never forwards an
#'   accepted or uncertain operation again.
#'
#'   Use [collect_pairwise_batch()] to read accepted work, then publish a
#'   combined cut with the coordinate form of [import_pairwise_batch_results()].
#'   If the wait stops at an earlier expiration, use a bounded resume pass
#'   followed by collection to read later accepted jobs.
#'   Save its own result-cut reference. Use the saved original cut to reopen
#'   original evidence and the combined cut to analyze reconciled results.
#' @seealso [pairwise_batch_coverage()], [pairwise_request_usage()]
#' @family native comparative Batch
#' @export
retry_pairwise_batch <- function(reference, result_cut, pair_uids = NULL, inspect = FALSE,
                                 executable = NULL, timeout = 60) {
  inspect <- pairwise_value(inspect, "logical", "inspect")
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
  role <- "openai_comparative_wave_retry"
  if (!identical(pairwise_openai_batch_role(ref, pin), role)) {
    pairwise_config_error("reference", "use an ordinary OpenAI run prepared with openai_comparative_wave_retry")
  }
  pairwise_require_ordinary_batch(ref)
  pairwise_check_saved_batch_result_cut(result_cut, ref)
  opened <- pairwise_open_batch_result_cut(ref, result_cut$bundle_id, executable,
                                           result_cut$crosswalk_store, saved = result_cut)
  backend <- opened$backend
  capability <- run_backend_process(backend$executable, "--capabilities", timeout = 5)
  advertised <- tryCatch(jsonlite::parse_json(capability$stdout), error = function(e) NULL)
  if (!identical(capability$status, 0L) || !pairwise_batch_array(advertised) ||
      !pin[[role]]$retry_capability %in% unlist(advertised, use.names = FALSE)) {
    pairwise_native_batch_error("the installed OpenAI wave retry capability")
  }

  bundle <- opened$bundle
  directory <- bundle$run_directory
  manifest <- pairwise_batch_source_manifest(directory, ref$run_id, ref$source_manifest_sha256)$manifest
  pairwise_verify_native_batch_manifest(manifest, ref$kind, waves = TRUE)
  pairwise_verify_ordinary_batch_route(manifest, waves = TRUE)
  if (is.null(manifest[["ordinary_partition"]])) {
    pairwise_config_error("reference", "use a sealed OpenAI Responses wave run")
  }
  fail <- function() pairwise_native_batch_error("the original retry cut and occurrence crosswalk")
  crosswalk <- pairwise_batch_crosswalk_rows(opened$crosswalk, opened$crosswalk_directory,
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
  ready <- pairwise_batch_retry_cut_ready(bundle, jobs, members)
  args <- c(pairwise_native_batch_args(ref), paste0("--bundle-id=", result_cut$bundle_id))
  if (inspect) return(pairwise_inspect_batch_retry(backend, args, ref, result_cut, links, jobs, ready))
  if (!ready) {
    pairwise_config_error("result_cut", "collect and verify all original waves, then save the settled original cut")
  }

  request_uids <- NULL
  if (!is.null(pair_uids)) {
    selected <- match(enc2utf8(pair_uids), vapply(links, `[[`, "", "pair_uid"))
    if (anyNA(selected)) pairwise_config_error("pair_uids", "use occurrence IDs from the original schedule")
    request_uids <- sort(vapply(links[selected], `[[`, "", "request_uid"), method = "radix")
    args <- c(args, paste0("--request-uid=", request_uids))
  }
  # The backend owns the single operation journal. The same explicit selector
  # deterministically addresses it even if current eligibility has changed.
  identity <- list("pairwise-openai-wave-retry-v1", ref$run_id, ref$source_manifest_sha256,
                   result_cut$bundle_id, as.list(request_uids))
  retry_id <- paste0(openssl::sha256(charToRaw(pairwise_encode_json(identity))))
  key <- pairwise_batch_openai_key()
  if (is.null(key)) {
    stop(errorCondition("Configure the original OPENAI_API_KEY to retry this Batch run.",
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
  process <- tryCatch(
    run_backend_process(backend$executable, c("batch", "retry", args, paste0("--retry-id=", retry_id)),
                        timeout = timeout, openai_key = key),
    pairwisellm_backend_process_error = lost
  )
  reply <- tryCatch(parse_backend_control(process$stdout, "batch retry"),
                    pairwisellm_invalid_backend_control = lost)
  if (identical(process$status, 130L)) lost(NULL)
  if (identical(reply$status, "error")) pairwise_batch_retry_error(reply, process$status)
  target <- list(directory = directory, manifest = manifest, status = list(crosswalk = links))
  report <- pairwise_native_batch_control(process, "batch retry", ref, target, retry = TRUE)
  pairwise_verify_batch_retry_response(report, result_cut, retry_id, links, request_uids)
  list(reference = ref, result_cut = result_cut, retry_backend = pin[[role]], retry_id = retry_id,
       exit_status = process$status, status = report$status, run_status = report$run_status,
       data = report$data)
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

pairwise_inspect_batch_retry <- function(backend, args, ref, cut, links, jobs, ready) {
  report <- pairwise_batch_query(backend, c("batch", "retry"), c(args, "--inspect"), ref$run_id)
  data <- report$data
  fail <- function() pairwise_native_batch_error("the verified retry eligibility response")
  if (!pairwise_batch_same(data, cut, c("source_manifest_sha256", "bundle_id", "audit_manifest_sha256")) ||
      !pairwise_batch_array(data[["requests"]]) || length(data$requests) != length(links)) fail()
  ids <- function(rows, field) vapply(rows, `[[`, "", field)
  requests <- data$requests
  if (!all(vapply(requests, function(row) backend_json_object(row) &&
      identical(row[["schema_version"]], 1L) && pairwise_id(row[["request_uid"]]) &&
      pairwise_string(row[["reason"]]), logical(1L)))) fail()
  idx <- match(ids(requests, "request_uid"), ids(links, "request_uid"))
  if (anyNA(idx) || anyDuplicated(idx)) fail()
  jobs_by_shard <- stats::setNames(jobs, vapply(jobs, function(job) job$preparation$shard_id, ""))
  for (i in seq_along(requests)) {
    row <- requests[[i]]
    link <- links[[idx[[i]]]]
    if (!pairwise_batch_same(row, link, c("member_key", "shard_id")) ||
        !identical(row[["original_attempt_id"]], link$attempt_id) ||
        !identical(row[["task_ids"]], list(link$task_id)) ||
        !identical(row[["submission_id"]], jobs_by_shard[[link$shard_id]][["submission_id"]]) ||
        (row$reason == "verified_expiration" &&
         !identical(row[["failure_category"]], "batch_expired"))) fail()
  }
  requests <- requests[order(idx)]
  reason <- ids(requests, "reason")
  eligible <- reason == "verified_expiration"
  tibble::tibble(pair_uid = ids(links, "pair_uid"), pair_id = ids(links, "pair_id"),
    trait_id = ids(links, "trait_id"), task_id = ids(links, "task_id"),
    request_uid = ids(links, "request_uid"), original_attempt_id = ids(links, "attempt_id"),
    shard_id = ids(links, "shard_id"), member_key = ids(links, "member_key"),
    submission_id = vapply(requests, function(row) row[["submission_id"]] %||% NA_character_, ""),
    reason = reason,
    failure_category = vapply(requests, function(row) row[["failure_category"]] %||% NA_character_, ""),
    eligible = eligible, dispatch_ready = eligible & ready)
}

pairwise_batch_retry_error <- function(report, status) {
  # Surface only reviewed, content-free backend guidance.
  message <- report$error$message
  known <- c(
    "Collect and verify all original OpenAI Batch waves before retrying",
    "Reconcile and collect the existing OpenAI Batch retry before starting another",
    "Select fewer request UIDs to fit the retry within one sealed OpenAI Batch job",
    "OpenAI Batch retry requires verified expiration for every selected request"
  )
  if (identical(report$error$category, "retry_account_unverified")) {
    message <- "Use the original OPENAI_API_KEY for this Batch retry."
  } else if (!message %in% known) {
    pairwise_backend_command_error("batch retry", status, report$error$category)
  }
  stop(errorCondition(message, class = "pairwisellm_backend_command_error",
                      command = "batch retry", exit_status = status, category = report$error$category))
}

pairwise_verify_batch_retry_response <- function(report, cut, retry_id, links, request_uids) {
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

  receipt <- data[["create_receipt"]]
  if (!all(vapply(data$original_jobs, function(job) identical(job$state, "accepted"), logical(1L))) ||
      data$batch$jobs <= length(data$original_jobs)) fail()
  originals <- vapply(data$original_jobs, function(job) job$acceptance$submission_id, "")
  if (identical(report$status, "ok")) {
    if (!pairwise_batch_accepted_receipt(receipt) || !identical(receipt$schema_version, 1L) ||
        receipt$instance_id %in% originals || data$batch$accepted_jobs <= length(originals) ||
        any(vapply(data$original_jobs, function(job) {
          identical(receipt$remote_id, job$acceptance$create_receipt$remote_id)
        }, logical(1L))) || data$retried_requests != data$selected_requests) fail()
  } else if (!is.null(receipt) || data$retried_requests != 0L) fail()
}
