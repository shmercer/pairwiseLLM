args <- commandArgs(trailingOnly = TRUE)
root <- args[[1L]]
phase <- args[[2L]]
timed <- identical(args[[3L]], "timed")
library(pairwiseLLM)

file <- function(name) file.path(root, name)
save <- function(value, name) saveRDS(value, file(paste0(name, ".rds")))
load <- function(name) readRDS(file(paste0(name, ".rds")))
if (phase == "prepare") {
  responses <- data.frame(item_id = c("009", "9"), text = c(
    "A covered bicycle rack keeps seats dry when it rains.",
    "Install a rack beside the entrance so it is easy to find."
  ))
  criteria <- data.frame(trait_id = c("01", "02"), name = c("Support", "Specificity"),
    description = c("Which proposal gives a clearer reason?", "Which proposal offers a more specific change?"))
  pairs <- data.frame(pair_id = rep(c("01", "02"), each = 3L), pair_uid = sprintf("%03d", 1:6),
    trait_id = rep(c("01", "02"), each = 3L), left_item_id = "009", right_item_id = "9",
    source_pair_uid = c(NA_character_, "001", "001", NA_character_, "004", "004"),
    repetition_index = rep(c(0L, 0L, 1L), 2L), is_reversal = rep(c(FALSE, TRUE, FALSE), 2L),
    reversal_group = rep(c("01", "02"), each = 3L))
  pairs$presented_order <- rep(list(c("009", "9"), c("9", "009"), c("009", "9")), 2L)
  write_pairwise_responses(responses, file("responses.jsonl"))
  write_pairwise_pairs(pairs, file("pairs.jsonl"))
  spec <- pairwise_spec("openai", "responses", "gpt-6-luna", input = file("responses.jsonl"),
    pairs = file("pairs.jsonl"), criteria = criteria, prompt = pairwise_prompt(
      preset = "pairwise_forced_choice", structured_output = "native",
      native_mechanism = "openai.responses.text.format"
    ), generation = pairwise_generation(max_output_tokens = 2048L), execution = pairwise_execution(
      mode = "batch_native", grouping = "independent", explanations = FALSE, cache_policy = "off"
    ), capture = "full", allow_ties = FALSE, base_dir = root)
  pin <- switch(args[[3L]], timed = "openai_comparative_retry_wait",
                portable = "openai_comparative_portable_retry",
                partitioned = "openai_comparative_partitioned_retry", "openai_comparative_wave_retry")
  prepared <- prepare_pairwise_batch(spec, pairs, "pairwise-wave-retry", file("store"), backend_pin = pin)
  stopifnot(prepared$data$batch$jobs == 2L, prepared$data$batch$accepted_jobs == 0L,
            prepared$data$batch$missing_members == 6L)
  save(prepared$reference, "reference")
  save(pairs, "pairs")
  keys <- vapply(prepared$crosswalk, `[[`, "", "member_key")
  names(keys) <- vapply(prepared$crosswalk, `[[`, "", "pair_uid")
  jsonlite::write_json(as.list(keys), file("member-keys.json"), auto_unbox = TRUE)
  quit(save = "no")
}

ref <- load("reference")
pairs <- load("pairs")
retry <- function(cut = "original", ...) {
  on.exit(stopifnot(!length(list.files(tempdir(), "^pairwise-retry-"))))
  retry_pairwise_batch(ref, load(cut), ...)
}
selected <- function(...) retry(pair_uids = "005", ...)
collect <- function(wait_seconds = 3, ...) collect_pairwise_batch(
  ref, wait_seconds = wait_seconds, poll_interval_seconds = 0.1, progress = FALSE, ...
)
settle <- function() {
  for (pass in seq_len(3L)) {
    resume_pairwise_batch(ref)
    current <- collect()
    if (current$exit_status == 0L) return(current)
  }
  stop("Synthetic Batch did not settle")
}
read_cut <- function(name) import_pairwise_batch_results(pairs, reference = ref, result_cut = load(name))
publish <- function(name) {
  imported <- import_pairwise_batch_results(pairs, ref$run_id, ref$store, ref$source_manifest_sha256)
  save(verify_pairwise_batch_result_cut(ref, imported$provenance$manifest$bundle_id), name)
  imported
}
refused <- function(expr, text = NULL, class = "pairwisellm_backend_command_error") {
  e <- tryCatch(force(expr), error = identity)
  stopifnot(inherits(e, class), is.null(text) || grepl(text, conditionMessage(e), fixed = TRUE))
  e
}
check <- function(cut, statuses, n_attempts, observed, reporting) {
  accepted <- which(statuses == "accepted")
  science <- cut$scientific
  winners <- rep(NA_character_, 6L)
  winners[accepted] <- rep(c("009", "9", "009"), 2L)[accepted]
  stopifnot(identical(science$status, statuses), identical(science$winner_id, winners),
    identical(science$pair_uid, pairs$pair_uid), identical(science$pair_id, pairs$pair_id),
    identical(science$trait_id, pairs$trait_id), identical(science$presented_order, pairs$presented_order),
    identical(science$original_order, rep(list(c("009", "9")), 6)),
    identical(science$source_pair_uid, pairs$source_pair_uid),
    identical(science$is_reversal, pairs$is_reversal),
    identical(science$repetition_index, pairs$repetition_index),
    identical(cut$model$pair_uid, pairs$pair_uid[accepted]),
    identical(cut$model$attempt_id, science$attempt_id[accepted]),
    identical(cut$model$winner_pos, rep(1L, length(accepted))))
  coverage <- pairwise_batch_coverage(pairs, cut)
  bt <- build_bt_data(cut$model)
  stopifnot(sum(coverage$comparisons$planned) == 6L,
    sum(coverage$comparisons$admitted) == length(accepted),
    identical(coverage$gaps$pair_uid, pairs$pair_uid[statuses != "accepted"]),
    identical(bt$object1, winners[accepted]), all(bt$result == 1))

  usage <- pairwise_request_usage(cut)
  totals <- pairwise_request_usage_summary(usage)
  known <- !is.na(usage$input_tokens)
  stopifnot(nrow(usage) == n_attempts, !anyDuplicated(usage$attempt_id),
    sum(!is.na(usage$observation_id)) == observed,
    !anyDuplicated(stats::na.omit(usage$observation_id)),
    sum(known) == reporting, all(usage$input_tokens[known] == 20),
    all(usage$output_tokens[known] == 10), all(is.na(usage$output_tokens[!known])),
    all(is.na(usage$cache_read_tokens[!known])), all(is.na(usage$reported_cost)),
    identical(totals$tokens$known_total[1:2], c(20, 10) * reporting),
    all(totals$tokens$n_attempts_reporting[1:2] == reporting),
    all(totals$tokens$n_attempts_missing[1:2] == n_attempts - reporting))
  usage
}

check_lineage <- function(cut) {
  initial <- Filter(function(x) x$attempt_number == 1L, cut$crosswalk)
  linked <- Filter(function(x) x$attempt_number == 2L, cut$crosswalk)
  lineage <- lapply(linked, function(x) {
    parent <- Filter(function(y) identical(x$request_uid, y$request_uid), initial)[[1L]]
    fields <- c("request_uid", "task_id", "pair_uid", "pair_id", "trait_id")
    stopifnot(identical(parent[fields], x[fields]), parent$attempt_id != x$attempt_id)
    list(pair_uid = x$pair_uid, original = parent$member_key, retry = x$member_key)
  })
  members <- setNames(cut$audit$members,
    vapply(cut$audit$members, function(x) x$preparation$member_key, ""))
  stopifnot(all(vapply(lineage, function(x) {
    !is.null(members[[x$retry]]$preparation$parent_receipt_sha256)
  }, logical(1L))))
  jsonlite::write_json(lineage, file("lineage.json"), auto_unbox = TRUE)
}

reopen <- function(names) {
  for (name in names) {
    reopened <- read_cut(name)
    previous <- load(paste0(name, "-import"))
    stopifnot(identical(reopened$scientific, previous$scientific),
              identical(reopened$model, previous$model),
              identical(reopened$audit, previous$audit),
              identical(pairwise_request_usage(reopened), pairwise_request_usage(previous)),
              identical(pairwise_batch_coverage(pairs, reopened), pairwise_batch_coverage(pairs, previous)))
  }
}

partitioned_retry <- function(wait_seconds = NULL) {
  uids <- load("selection")
  result <- retry(pair_uids = uids, wait_seconds = wait_seconds)
  stopifnot(identical(result$reference, ref), identical(result$result_cut, load("original")),
    identical(result$retry_id, load("partitioned-id")), identical(result$data$selected_requests, 4L),
    length(result$data$retry_shard_ids) == 2L, !anyDuplicated(result$data$retry_shard_ids),
    is.character(result$next_action), is.integer(result$unresolved_operations))
  if (file.exists(file("retry-shards.rds"))) {
    stopifnot(identical(result$data$retry_shard_ids, load("retry-shards")))
  } else save(result$data$retry_shard_ids, "retry-shards")
  result
}

partial_status <- c("accepted", "errored", "errored", rep("missing", 3L))
original_status <- c("accepted", rep("errored", 4L), "accepted")
selected_status <- replace(original_status, 5L, "accepted")
if (phase == "submit") {
  submitted <- submit_pairwise_batch(ref)
  stopifnot(submitted$data$batch$accepted_jobs == 1L)
} else if (phase == "partial-cut") {
  collect()
  collect()
  cut <- publish("partial")
  check(cut, partial_status, 6L, 3L, 1L)
  save(cut, "partial-import")
} else if (phase == "partial-inspect") {
  x <- retry("partial", inspect = TRUE)
  stopifnot(nrow(x) == 6L, setequal(x$pair_uid[x$eligible], c("002", "003")), !any(x$dispatch_ready),
            all(is.na(x$submission_id[x$pair_uid %in% c("004", "005", "006")])))
  refused(retry("partial"), "collect and verify all original waves", "pairwisellm_invalid_spec")
} else if (phase == "advance") {
  advanced <- collect(wait_seconds = 5, advance_waves = TRUE)
  if (advanced$data$batch$accepted_jobs == 1L) advanced <- resume_pairwise_batch(ref)
  stopifnot(advanced$data$batch$accepted_jobs == 2L)
} else if (phase == "original-cut") {
  collect(wait_seconds = 2)
  current <- settle()
  stopifnot(current$data$batch$jobs == 2L, current$data$batch$accepted_jobs == 2L,
            current$data$batch$missing_members == 0L)
  cut <- publish("original")
  check(cut, original_status, 6L, 6L, 2L)
  save(cut, "original-import")
} else if (phase == "wait-unregistered") {
  for (duration in list(0, -1, NA_real_, Inf, 86401, "1", c(1, 2))) {
    refused(retry(wait_seconds = duration), "positive wait", "pairwisellm_invalid_spec")
  }
  refused(retry(inspect = TRUE, wait_seconds = 1), "omit for offline", "pairwisellm_invalid_spec")
  if (timed) {
    refused(retry(pair_uids = c("002", "003", "004", "005"), wait_seconds = 1),
      "registered multi-job selection")
  } else {
    refused(retry(wait_seconds = 1), "JudgmentLLM #272", "pairwisellm_invalid_spec")
  }
} else if (phase == "wait-replacement") {
  refused(retry(pair_uids = "005", wait_seconds = 1), "registered multi-job selection")
} else if (phase == "wait-omitted-selection") {
  refused(retry(wait_seconds = 1), "registered multi-job selection")
} else if (phase == "plain-collect") {
  collect(wait_seconds = NULL)
} else if (phase == "wait-wrong-key") {
  refused(partitioned_retry(wait_seconds = 1), "original OPENAI_API_KEY")
} else if (phase %in% c("wait-first", "wait-uncertain", "wait-all-accepted", "wait-settled")) {
  reply <- partitioned_retry(wait_seconds = if (phase == "wait-uncertain") 20 else 1)
  settled <- phase == "wait-settled"
  first <- phase == "wait-first"
  all_accepted <- phase %in% c("wait-all-accepted", "wait-settled")
  stopifnot(identical(reply$exit_status, if (settled) 0L else 3L),
    identical(reply$status, if (settled) "ok" else "partial"),
    identical(reply$data$retried_requests, if (all_accepted) 4L else 3L),
    identical(reply$data$successful_requests, if (first) 0L else 3L),
    identical(reply$data$remaining_failed_requests, if (first) 4L else 1L),
    identical(reply$data$create_receipt$remote_id, if (all_accepted) "batch_4" else "batch_3"),
    identical(reply$unresolved_operations > 0L, phase == "wait-uncertain"),
    grepl(if (settled) "Collection for this selection settled" else "with wait_seconds",
          reply$next_action, fixed = TRUE))
} else if (phase == "settled-inspect") {
  x <- retry(inspect = TRUE)
  stopifnot(setequal(x$pair_uid[x$eligible], c("002", "003", "004", "005")),
    identical(x$eligible, x$dispatch_ready),
    length(unique(x$shard_id[x$dispatch_ready])) == 2L)
  refused(retry(pair_uids = c("004", "004")), "distinct", "pairwisellm_invalid_spec")
  refused(retry(pair_uids = "missing"), "original schedule", "pairwisellm_invalid_spec")
} else if (phase == "wrong-key") {
  refused(selected(), "original OPENAI_API_KEY")
} else if (phase == "ineligible") {
  refused(retry(pair_uids = c("001", "004")), "verified expiration")
} else if (phase == "partitioned-authorize") {
  # Freeze the entire eligible set in the researcher script before the first call.
  evidence <- retry(inspect = TRUE)
  uids <- evidence$pair_uid[evidence$dispatch_ready]
  save(uids, "selection")
  lost <- refused(retry(pair_uids = uids), "same original result cut", "pairwisellm_batch_retry_response_lost")
  stopifnot(identical(lost$reference, ref), identical(lost$result_cut, load("original")))
  save(lost$retry_id, "partitioned-id")
} else if (phase %in% c("partitioned-first", "partitioned-pending", "partitioned-lost-later",
                        "partitioned-uncertain-later")) {
  if (phase != "partitioned-first") collect(wait_seconds = NULL)
  result <- partitioned_retry()
  stopifnot(result$exit_status == 3L, result$data$retried_requests == 3L,
    result$data$successful_requests == if (phase %in% c("partitioned-first", "partitioned-pending")) 0L else 3L)
  if (phase == "partitioned-first") {
    stopifnot(result$data$create_receipt$remote_id == "batch_3",
      grepl("Use collect_pairwise_batch()", result$next_action, fixed = TRUE))
    save(result$data$create_receipt, "first-receipt")
  } else {
    receipt <- result$data$create_receipt
    stopifnot(is.null(receipt) || identical(receipt, load("first-receipt")))
    if (phase == "partitioned-pending") {
      refused(retry(pair_uids = "005"), "verified expiration")
    } else {
      stopifnot(result$unresolved_operations > 0L, grepl("reconcile acceptance", result$next_action, fixed = TRUE))
    }
  }
} else if (phase == "partitioned-collect-first") {
  # An expired original can stop collection before it reaches the later job.
  # Resume reads accepted work here, since every original job has already settled.
  for (pass in seq_len(3L)) {
    current <- resume_pairwise_batch(ref)
    if (current$data$batch$missing_members == 1L) break
  }
  collect(wait_seconds = NULL)
  cut <- publish("retry-partial")
  missing <- setdiff(load("selection"), cut$scientific$pair_uid[cut$scientific$status == "accepted"])
  stopifnot(length(missing) == 1L)
  statuses <- ifelse(pairs$pair_uid == missing, "errored", "accepted")
  check(cut, statuses, 10L, 9L, 5L)
  save(cut, "retry-partial-import")
} else if (phase == "partitioned-recover-later") {
  result <- partitioned_retry()
  stopifnot(result$exit_status == 0L, result$data$retried_requests == 4L,
    result$data$create_receipt$remote_id == "batch_4", result$unresolved_operations == 0L)
  save(result$data$create_receipt, "later-receipt")
} else if (phase == "partitioned-final") {
  settle()
  cut <- publish("final")
  final_status <- rep("accepted", 6L)
  if (timed) {
    partial <- load("retry-partial-import")
    final_status <- partial$scientific$status
  }
  usage <- check(cut, final_status, 10L, 10L, if (timed) 5L else 6L)
  original_success <- c(1L, 6L)
  stopifnot(identical(cut$scientific$attempt_id[original_success],
    load("original-import")$scientific$attempt_id[original_success]),
    sum(cut$audit$results$disposition == "errored") == (if (timed) 5L else 4L),
    length(unique(usage$submission_id)) == 4L)
  check_lineage(cut)
  save(cut, "final-import")
} else if (phase == "partitioned-repeat") {
  result <- partitioned_retry()
  stopifnot(result$exit_status == 0L, result$data$successful_requests == 4L,
    identical(result$data$create_receipt, load("later-receipt")))
} else if (phase == "partitioned-reopen-partial") {
  reopen(c("original", "retry-partial"))
} else if (phase == "partitioned-reopen-final") {
  reopen(c("partial", "original", "retry-partial", "final"))
  refused(retry("final", inspect = TRUE), "only original attempts", "pairwisellm_invalid_spec")
} else if (phase == "oversize") {
  refused(retry(), "Select fewer request UIDs")
} else if (phase == "interrupted") {
  lost <- refused(selected(), "same original result cut", "pairwisellm_batch_retry_response_lost")
  stopifnot(identical(lost$reference, ref), identical(lost$result_cut, load("original")))
  save(lost$retry_id, "selected-id")
} else if (phase == "pending-collect") {
  stopifnot(collect(wait_seconds = NULL)$data$batch$accepted_jobs == 2L)
} else if (phase %in% c("lost", "uncertain", "recover")) {
  result <- selected()
  stopifnot(identical(result$retry_id, load("selected-id")),
            result$data$selected_requests == 1L)
  if (phase == "recover") {
    stopifnot(result$exit_status == 0L, result$data$retried_requests == 1L,
              result$data$create_receipt$remote_id == "batch_3")
    save(result$data$create_receipt, "selected-receipt")
  } else {
    stopifnot(result$exit_status == 3L, result$data$retried_requests == 0L,
              is.null(result$data$create_receipt))
  }
} else if (phase == "pending-blocks-selection") {
  refused(retry(), "Reconcile and collect")
} else if (phase == "selected-cut") {
  settle()
  cut <- publish("selected")
  usage <- check(cut, selected_status, 7L, 7L, 3L)
  selected_usage <- usage[match(cut$scientific$attempt_id[5L], usage$attempt_id), ]
  stopifnot(identical(selected_usage$cache_read_tokens, 0))
  save(cut, "selected-import")
} else if (phase == "another-selection") {
  result <- retry(pair_uids = "003")
  stopifnot(result$exit_status == 0L, result$data$selected_requests == 1L,
            result$data$retried_requests == 1L, result$data$create_receipt$remote_id == "batch_4")
  settle()
} else if (phase == "all-remaining") {
  evidence <- retry(inspect = TRUE)
  stopifnot(setequal(evidence$pair_uid[evidence$dispatch_ready], c("002", "004")),
            all(evidence$reason[evidence$pair_uid %in% c("003", "005")] == "superseded"))
  result <- retry()
  stopifnot(result$exit_status == 0L, result$data$selected_requests == 2L,
            result$data$retried_requests == 2L, result$data$create_receipt$remote_id == "batch_5")
  save(result$retry_id, "all-id")
} else if (phase == "final-cut") {
  settle()
  cut <- publish("final")
  usage <- check(cut, rep("accepted", 6L), 10L, 10L, 6L)
  original_success <- c(1L, 6L)
  stopifnot(identical(cut$scientific$attempt_id[original_success],
                      load("original-import")$scientific$attempt_id[original_success]),
            identical(cut$scientific$attempt_id[5L], load("selected-import")$scientific$attempt_id[5L]),
            sum(usage$cache_read_tokens %in% 0) >= 1L,
            sum(cut$audit$results$disposition == "errored") == 4L,
            nrow(cut$audit$results) == 10L,
            length(unique(usage$submission_id)) == 5L,
            isTRUE(pairwise_batch_status(ref)$data$batch$accepted_jobs == 5L))
  check_lineage(cut)
  save(cut, "final-import")
} else if (phase == "repeat-dispatch") {
  prior <- selected()
  final <- retry()
  stopifnot(identical(prior$retry_id, load("selected-id")),
            identical(prior$data$create_receipt, load("selected-receipt")),
            identical(final$retry_id, load("all-id")), final$data$successful_requests == 2L)
} else if (phase == "reopen") {
  reopen(c("partial", "original", "selected", "final"))
  refused(retry("final", inspect = TRUE), "only original attempts", "pairwisellm_invalid_spec")
} else {
  stop("Unknown phase")
}
