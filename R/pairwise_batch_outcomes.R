#' Inspect comparative Batch outcomes for the original schedule
#'
#' @param pairs The original schedule from [make_pairwise_batch_schedule()] or
#'   the schedule supplied to [prepare_pairwise_batch()].
#' @param reference The saved study Batch preparation reference.
#' @param result_cut A saved named cut. Omit to publish and inspect the current
#'   local evidence.
#' @param original_cut The saved original cut for assessing retry eligibility
#'   while viewing a cumulative cut.
#' @param executable Installed console path. Omit for normal discovery.
#' @param quiet Suppress the physical attempt summary. Defaults to quiet in
#'   scripts and verbose in interactive R.
#' @return A list with the complete planned `comparisons`, `attempts` keyed
#'   by request and attempt ID, physical `counts`, and the named `result_cut`.
#'   The `admitted` flag identifies the comparisons in the verified model input.
#' @details This reads verified local evidence without a provider credential.
#'   `terminal_failure` has a verified unsuccessful member result. Pending work
#'   includes waiting jobs and accepted jobs without terminal evidence.
#'   Incomplete collection means a terminal job lacks its verified member
#'   outcome even though a source may be available. A verified Gemini terminal
#'   job with no output File has outcome `terminal_job_failure`. Its individual
#'   member outcomes remain unknown. A missing result requires an exhausted
#'   original source that establishes absence. An unresolved send has a durable
#'   operation without a verified acceptance. Conflicts and invalid evidence
#'   stay unresolved.
#'   In `counts`, `failed` counts verified unsuccessful member results.
#'   `terminal_job_failures` counts distinct accepted jobs with affected
#'   attempts, and `terminal_job_affected_attempts` counts those attempts.
#'   `unresolved` is the total of `pending`, `incomplete_collection`,
#'   `missing_result`, `uncertain_acceptance` and `unverified_or_disputed`.
#'   Earlier named cuts retain their own execution evidence. Retry eligibility
#'   is checked locally when the original evidence permits inspection and can
#'   change after a retry selection is registered. `retry_reason_basis` marks
#'   reasons that come from current backend inspection. These reasons apply
#'   only to failures verified in the displayed cut. A partial eligibility
#'   cut can leave retry eligibility unavailable while the report still
#'   displays the outcome at its original evidence watermark.
#'
#'   With a compatible reader, `terminal_outcome`, `provider_code`,
#'   `provider_reason`, and `judgmentllm_diagnostic` describe screened original
#'   failures and cancellations from the displayed cut. Member codes are integer
#'   for Gemini Developer and character for OpenAI and Anthropic. The separate
#'   integer `job_error_code` holds the verified Gemini Job code when supplied.
#'   Job evidence alone supplies neither a member result nor a retry candidate.
#'   The provider message is missing for this projection. The `judgmentllm_diagnostic` label
#'   comes from JudgmentLLM. Earlier reader builds retain their existing
#'   diagnostic fields. Gemini Developer retry eligibility is false while
#'   provider qualification is pending.
#'   If the pinned console's Gemini candidate response exceeds its output
#'   limit, the report retains the saved outcomes and marks candidate
#'   inspection unavailable.
#'   Use comparison and presentation IDs to join with study data. Keep excluded
#'   rows as missing judgments for analysis and record any separate scoring
#'   run under its own scientifically appropriate design and provenance.
#' @family native comparative Batch
#' @seealso [collect_pairwise_batch()], [pairwise_batch_coverage()]
#' @export
inspect_pairwise_batch <- function(pairs = NULL, reference, result_cut = NULL, original_cut = NULL,
                                   executable = NULL, quiet = !interactive()) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  quiet <- pairwise_value(quiet, "logical", "quiet")
  ref <- pairwise_verify_native_batch_reference(reference, executable)
  pin <- read_backend_pin()
  if (!pairwise_is_study_batch(ref, pin)) {
    pairwise_config_error("reference", "use a study Batch preparation reference")
  }
  imported <- import_pairwise_batch_results(pairs, reference = ref, result_cut = result_cut,
    executable = executable, progress = !quiet)
  cut <- imported$result_cut
  directory <- pairwise_batch_run_directory(ref$store, ref$run_id)
  audit_manifest <- imported$provenance$manifest
  bundle <- list(manifest = audit_manifest, run_directory = directory)
  operations <- pairwise_batch_jsonl(bundle, "operations.jsonl", project = function(row) {
    list(shard_id = row$intent$shard_id, kind = row$intent$kind, outcome = row$receipt$outcome)
  })
  # Enable this contract only for a study wheel whose coordinated pin declares it.
  screened <- identical(ref$backend[["terminal_outcomes_version"]], 1L)
  attempts <- pairwise_study_attempt_outcomes(imported, operations, directory, legacy_codes = !screened)
  if (screened) {
    backend <- pairwise_study_batch_backend(executable, pin, ref = ref)$backend
    evidence <- pairwise_read_terminal_outcomes(backend, ref, cut, audit_manifest)
    attempts <- pairwise_join_terminal_outcomes(attempts, imported$crosswalk, evidence)
  }
  initial <- attempts$attempt_number == 1L
  gemini <- identical(ref$kind, pairwise_native_batch_routes$gemini$kind)
  inspect_cut <- original_cut %||% if (identical(cut$scope, "original")) cut
  if (!is.null(original_cut)) {
    pairwise_check_saved_batch_result_cut(original_cut, ref)
    if (!identical(original_cut$scope, "original")) {
      pairwise_config_error("original_cut", "supply the saved original result cut")
    }
  }
  verified <- attempts$outcome %in% c("successful", "terminal_failure", "terminal_job_failure")
  attempts$retry_candidate <- ifelse(!initial | attempts$outcome == "successful", FALSE, NA)
  attempts$retry_eligible <- if (gemini) rep(FALSE, nrow(attempts)) else rep(NA, nrow(attempts))
  attempts$retry_reason <- ifelse(!initial, "follow_up_attempt",
    ifelse(attempts$outcome == "successful", "successful",
           if (is.null(inspect_cut)) "original_cut_required" else "awaiting_verified_original_settlement"))
  attempts$retry_eligible[!initial | attempts$outcome == "successful"] <- FALSE
  failed_job <- attempts$outcome == "terminal_job_failure"
  attempts$retry_reason[initial & failed_job] <- "job_failed_without_verified_member_outcome"
  attempts$retry_reason_basis <- rep("saved_cut", nrow(attempts))
  target <- which(initial & attempts$outcome == "terminal_failure")
  eligibility <- if (!is.null(inspect_cut) && length(target)) {
    tryCatch(retry_pairwise_batch(ref, inspect_cut, inspect = TRUE, executable = executable),
      pairwisellm_gemini_retry_inspection_limit = identity)
  }
  if (inherits(eligibility, "pairwisellm_gemini_retry_inspection_limit")) {
    attempts$retry_reason[target] <- "backend_inspection_output_limit"
    attempts$retry_reason_basis[target] <- "current_backend_inspection"
  } else if (!is.null(eligibility)) {
    idx <- match(attempts$request_uid[target], eligibility$request_uid)
    if (anyNA(idx)) pairwise_batch_import_error("original retry eligibility identity")
    reason <- eligibility$reason[idx]
    unavailable <- is.na(eligibility$eligible[idx]) |
      reason %in% c("original_cut_incomplete", "original_job_or_sources_unverified",
        "original_source_unverified", "missing_member_evidence", "failure_unverified_or_disputed",
        "failure_not_normalized_at_cut", "successful")
    keep <- !unavailable
    rows <- target[keep]
    idx <- idx[keep]
    attempts$retry_candidate[rows] <- eligibility$eligible[idx]
    attempts$retry_eligible[rows] <- eligibility$dispatch_ready[idx]
    attempts$retry_reason[target[unavailable]] <- ifelse(reason[unavailable] == "successful",
      "current_inspection_differs_from_cut", reason[unavailable])
    attempts$retry_reason[rows] <- eligibility$reason[idx]
    attempts$retry_reason_basis[target[reason != "original_cut_incomplete"]] <- "current_backend_inspection"
    if (!screened) {
      code <- if (gemini) as.character(eligibility$provider_code[idx]) else eligibility$failure_category[idx]
      absent <- is.na(attempts$provider_code[rows])
      attempts$provider_code[rows[absent]] <- code[absent]
    }
    if (gemini) {
      attempts$retry_reason[rows[eligibility$eligible[idx]]] <- "provider_qualification_required"
    }
  }
  comparisons <- imported$scientific
  idx <- match(comparisons$pair_uid, attempts$pair_uid[initial])
  comparisons$original_request_uid <- attempts$request_uid[initial][idx]
  comparisons$original_attempt_id <- attempts$attempt_id[initial][idx]
  latest <- order(attempts$attempt_number, decreasing = TRUE)
  latest <- latest[match(comparisons$pair_uid, attempts$pair_uid[latest])]
  comparisons$latest_request_uid <- attempts$request_uid[latest]
  comparisons$latest_attempt_id <- attempts$attempt_id[latest]
  comparisons$execution_outcome <- attempts$outcome[latest]
  comparisons$job_state <- (attempts[["job_state"]] %||% rep(NA_character_, nrow(attempts)))[latest]
  comparisons$job_error_code <- attempts$job_error_code[latest]
  comparisons$admitted <- comparisons$pair_uid %in% imported$model$pair_uid
  counts <- tibble::tibble(
    physical_attempts = nrow(attempts), successful = sum(attempts$outcome == "successful"),
    failed = sum(attempts$outcome == "terminal_failure"),
    terminal_job_failures = length(unique(attempts$submission_id[failed_job])),
    terminal_job_affected_attempts = sum(failed_job), unresolved = sum(!verified),
    pending = sum(attempts$outcome == "pending"),
    incomplete_collection = sum(attempts$outcome == "incomplete_collection"),
    missing_result = sum(attempts$outcome == "missing_result"),
    uncertain_acceptance = sum(attempts$outcome == "uncertain_acceptance"),
    unverified_or_disputed = sum(attempts$outcome == "unresolved"),
    retry_eligible = sum(attempts$retry_eligible %in% TRUE),
    eligibility_unavailable = sum(initial & is.na(attempts$retry_eligible)))
  if (!quiet) {
    message(sprintf(paste("Batch named cut has %d successful attempts and %d verified unsuccessful member results.",
      "Terminal jobs without verified member outcomes total %d and affect %d physical attempts.",
      "There are %d pending attempts, %d with incomplete collection, %d with missing results,",
      "%d with uncertain acceptance and %d with unverified or disputed evidence.",
      "%d retry-eligible attempts. Original eligibility unavailable for %d."),
      counts$successful, counts$failed, counts$terminal_job_failures, counts$terminal_job_affected_attempts,
      counts$pending, counts$incomplete_collection, counts$missing_result, counts$uncertain_acceptance,
      counts$unverified_or_disputed, counts$retry_eligible, counts$eligibility_unavailable))
  }
  list(comparisons = comparisons, attempts = attempts, counts = counts, result_cut = cut)
}

pairwise_study_attempt_outcomes <- function(imported, operations, directory, legacy_codes = TRUE) {
  links <- imported$crosswalk
  audit <- imported$audit
  ids <- function(rows, getter) vapply(rows, function(row) getter(row) %||% NA_character_, "")
  attempts <- ids(links, function(x) x$attempt_id)
  members <- audit$members[match(attempts, ids(audit$members, function(x) x$preparation$attempt_id))]
  shards <- ids(links, function(x) x$shard_id)
  jobs <- audit$jobs[match(shards, ids(audit$jobs, function(x) x$preparation$shard_id))]
  submissions <- ids(jobs, function(x) x$submission_id)
  records <- audit$controls
  statuses <- Filter(function(x) identical(x$kind, "status") &&
    pairwise_id(x$record$submission_id) &&
    isTRUE(x$record$state %in% c("running", "completed", "failed", "cancelled")), records)
  statuses <- rev(statuses)
  matching_status <- match(submissions, ids(statuses, function(x) x$record$submission_id))
  state <- ids(statuses, function(x) x$record$state)[matching_status]
  exhausted <- Filter(function(x) identical(x$kind, "cursor") &&
    isTRUE(x$record$exhausted) && pairwise_id(x$record$submission_id), records)
  withheld <- Filter(function(x) identical(x$kind, "withheld"), records)
  withheld_ids <- ids(withheld, function(x) x$entity_id)
  withheld_sources <- sub(":[0-9]+$", "", withheld_ids)
  # Gemini Developer and Messages have one member-result source per job.
  # OpenAI can have both output and error Files, each with its own cursor.
  schema <- imported$provenance$manifest$schema_version
  closed <- switch(as.character(schema),
    `2` = pairwise_openai_closed_result_sources(records, exhausted, withheld_sources),
    `3` = {
      affected <- Filter(function(x) x$record[["source_id"]] %in% withheld_sources, exhausted)
      setdiff(ids(exhausted, function(x) x$record$submission_id),
              ids(affected, function(x) x$record$submission_id))
    },
    `5` = ids(exhausted, function(x) x$record$submission_id), character())
  at_eof <- state %in% "completed" & submissions %in% closed
  if (identical(schema, 5L)) {
    media <- Filter(function(x) startsWith(x$entity_id, "gemini-study-media:") &&
      identical(x$record$incomplete, FALSE), records)
    complete_media <- sub("^gemini-study-media:", "", ids(media, function(x) x$entity_id))
    at_eof <- at_eof & submissions %in% complete_media
  }
  sends <- Filter(function(x) isTRUE(x$kind %in% c("upload", "create")) &&
    (is.null(x$outcome) || identical(x$outcome, "unresolved")), operations)
  uncertain <- is.na(submissions) & shards %in% ids(sends, function(x) x$shard_id)
  conflicts <- pairwise_batch_conflict_members(records, ids(links, function(x) x$member_key),
    imported$provenance$manifest$cut$fact_high_water_mark)
  terminal_conflicts <- Filter(function(x) identical(x$kind, "conflict") &&
    identical(x$record$code, "conflicting_terminal"), records)
  disputed <- submissions %in% ids(terminal_conflicts, function(x) x$entity_id)
  outcomes <- rep("pending", length(links))
  outcomes[uncertain] <- "uncertain_acceptance"
  outcomes[state %in% c("completed", "failed", "cancelled")] <- "incomplete_collection"
  job_error_code <- rep(NA_integer_, length(links))
  if (identical(schema, 5L)) {
    no_file <- vapply(statuses, function(row) {
      record <- row$record
      identical(record[["record_type"]], "gemini_study_batch_job_v1") &&
        !any(vapply(record[c("output_file_id", "error_file_id", "output_file", "results_url")],
                    pairwise_id, logical(1L)))
    }, logical(1L))
    job_failed <- state %in% c("failed", "cancelled") & no_file[matching_status] %in% TRUE
    outcomes[job_failed] <- "terminal_job_failure"
    codes <- rep(NA_integer_, length(statuses))
    codes[no_file] <- vapply(statuses[no_file], function(row) {
      record <- row$record
      value <- record[["error_code"]]
      if (is.null(value)) return(NA_integer_)
      if (!is.integer(value) || !pairwise_batch_count(value) || !value %in% 1:16 ||
          !record[["state"]] %in% c("failed", "cancelled")) {
        pairwise_batch_import_error("Gemini Batch Job error code")
      }
      value
    }, integer(1L))
    verified_job <- job_failed & !disputed
    job_error_code[verified_job] <- codes[matching_status[verified_job]]
  }
  outcomes[at_eof] <- "missing_result"
  outcomes[ids(links, function(x) x$member_key) %in% withheld_ids] <-
    "incomplete_collection"
  code <- normalized <- rep(NA_character_, length(links))
  result <- audit$results
  matched <- match(attempts, result$attempt_id)
  duplicate <- result$attempt_id[duplicated(result$attempt_id)]
  for (i in seq_along(links)) {
    j <- matched[[i]]
    n <- length(members[[i]]$result_ids)
    if (conflicts[[i]] || attempts[[i]] %in% duplicate || n > 1L) {
      outcomes[[i]] <- "unresolved"
    } else if (!is.na(j) && n == 1L) {
      disposition <- result$disposition[[j]]
      outcomes[[i]] <- if (disposition == "selected") "successful" else if (
        disposition %in% c("invalid", "refused", "errored", "cancelled")) "terminal_failure" else "unresolved"
      if (outcomes[[i]] %in% c("successful", "terminal_failure")) {
        normalized[[i]] <- result$record[[j]]$status
      }
      if (legacy_codes && outcomes[[i]] == "terminal_failure") {
        code[[i]] <- pairwise_study_provider_code(members[[i]]$evidence, links[[i]], directory)
      }
    } else if (disputed[[i]] || n > 0L || !is.na(j) || !is.null(members[[i]]$evidence)) {
      outcomes[[i]] <- "unresolved"
    }
  }
  labels <- c(successful = "Verified comparative result", terminal_failure = "Verified unsuccessful result",
    terminal_job_failure = "Verified terminal job without a result File or member outcome",
    pending = "Awaiting execution or a verified terminal status", uncertain_acceptance = "Operation has no verified acceptance",
    incomplete_collection = "Terminal job with an incomplete local result", missing_result = "Verified source ended without this result",
    unresolved = "Member evidence is incomplete, invalid or disputed")
  tibble::tibble(pair_uid = ids(links, function(x) x$pair_uid), task_id = ids(links, function(x) x$task_id),
    request_uid = ids(links, function(x) x$request_uid), attempt_id = attempts,
    attempt_number = vapply(links, `[[`, 0L, "attempt_number"), shard_id = shards,
    submission_id = submissions, job_state = state, job_error_code = job_error_code, outcome = outcomes,
    normalized_outcome = normalized, provider_code = code, provider_message = NA_character_,
    diagnostic = unname(labels[outcomes]))
}

pairwise_openai_closed_result_sources <- function(controls, exhausted, withheld_sources) {
  cursors <- lapply(Filter(function(x) identical(x$kind, "cursor"), controls), `[[`, "record")
  ready <- Filter(function(x) identical(x$record_type, "openai_batch_ready_v1"), cursors)
  absent <- Filter(function(x) identical(x$record_type, "openai_batch_absent_v1"), cursors)
  absent <- lapply(absent, `[[`, "ready")
  sources <- c(ready, absent)
  key <- function(x) paste(x$submission_id, x$source_id, sep = ":")
  closed <- vapply(c(lapply(exhausted, `[[`, "record"), absent), key, "")
  available <- vapply(sources, key, "") %in% closed &
    !vapply(sources, `[[`, "", "source_id") %in% withheld_sources
  by_submission <- split(seq_along(sources), vapply(sources, `[[`, "", "submission_id"))
  names(Filter(function(rows) {
    all(available[rows]) && setequal(vapply(sources[rows], `[[`, "", "role"), c("output", "error"))
  }, by_submission))
}

pairwise_study_provider_code <- function(evidence, link, directory) {
  if (!identical(evidence$member_key, link$member_key)) return(NA_character_)
  provider <- evidence$usage$provider
  if (identical(provider, "anthropic")) {
    result <- evidence$provider_result
    if ((identical(evidence$kind, "provider_error") && isTRUE(result %in% c("expired", "errored"))) ||
        (identical(evidence$kind, "confirmed_cancellation") && identical(result, "canceled"))) return(result)
  }
  if (!identical(provider, "gemini") || !identical(evidence$kind, "provider_error") ||
      !identical(evidence$disposition, "redacted")) return(NA_character_)
  artifact <- evidence$retained
  if (!pairwise_sha256(artifact$sha256) || !pairwise_batch_count(artifact$byte_length) ||
      artifact$byte_length > 65536L) return(NA_character_)
  sha <- artifact$sha256
  relative <- paste0("objects/", substr(sha, 1L, 2L), "/", sha)
  if (!identical(artifact$relative_path, relative)) return(NA_character_)
  bytes <- pairwise_batch_read_bytes(file.path(directory, relative), artifact$byte_length)
  if (length(bytes) != artifact$byte_length || !pairwise_batch_matches_sha(bytes, sha) ||
      any(bytes == as.raw(0L))) return(NA_character_)
  record <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
  if (!identical(record$record_type, "screened_gemini_batch_row_v1") ||
      !identical(record$kind, "provider_error") || !identical(record$key, link$member_key) ||
      !pairwise_batch_count(record$status_code)) return(NA_character_)
  as.character(record$status_code)
}
