args <- commandArgs(trailingOnly = TRUE)
root <- args[[1L]]
phase <- args[[2L]]
source(args[[3L]])
pin <- args[[4L]]
library(pairwiseLLM)

ref_path <- file.path(root, "original.rds")
if (startsWith(phase, "prepare")) {
  case <- comparative_batch_case()
  if (phase != "prepare") case$pairs <- case$pairs[1L, , drop = FALSE]
  spec <- write_comparative_batch_inputs(case, root)
  prepared <- prepare_pairwise_batch(
    spec, case$pairs, "comparative-waves", file.path(root, "store"),
    backend_pin = pin
  )
  stopifnot(prepared$data$batch$accepted_jobs == 0L,
            prepared$data$batch$missing_members == nrow(case$pairs))
  shard_ids <- vapply(prepared$crosswalk, `[[`, "", "shard_id")
  if (phase == "prepare") {
    stopifnot(identical(as.integer(rle(shard_ids)$lengths), c(2L, 1L)),
              identical(vapply(prepared$data$original_jobs, `[[`, "", "state"),
                        c("ready", "capacity_waiting")))
  } else if (phase == "prepare-single") {
    stopifnot(prepared$data$batch$jobs == 1L, is.null(prepared$data$original_jobs))
  } else {
    stopifnot(prepared$data$batch$jobs == 1L,
              identical(prepared$data$original_jobs[[1L]]$state, "ready"))
  }
  saveRDS(prepared$reference, ref_path)
  saveRDS(case$pairs, file.path(root, "schedule.rds"))
  jsonlite::write_json(vapply(prepared$crosswalk, `[[`, "", "member_key"),
                       file.path(root, "member-keys.json"))
  quit(save = "no")
}

ref <- readRDS(ref_path)
states <- function(x) vapply(x$data$original_jobs, `[[`, "", "state")
partial_ref_path <- file.path(root, "partial-cut.rds")

collect <- function(wait = NULL, advance = FALSE) {
  collect_pairwise_batch(ref, wait_seconds = wait, progress = FALSE, advance_waves = advance)
}
check_cut <- function(cut, completed, reporting = completed) {
  expected <- batch_expectations()$comparative
  scientific <- cut$scientific
  stopifnot(
    identical(scientific$pair_uid, expected$pair_uid),
    identical(scientific$pair_id, expected$pair_id),
    identical(scientific$trait_id, expected$trait_id),
    identical(scientific$winner_id,
              replace(expected$winner_id, seq_along(expected$winner_id) > completed, NA_character_)),
    identical(vapply(cut$crosswalk, function(x) x$original_order[[1L]], ""), rep("009", 3L)),
    identical(vapply(cut$crosswalk, function(x) x$original_order[[2L]], ""), rep("9", 3L)),
    identical(vapply(cut$crosswalk, function(x) x$presented_order[[1L]], ""), expected$first_presented),
    identical(vapply(cut$crosswalk, function(x) x$presented_order[[2L]], ""), expected$second_presented),
    sum(scientific$status == "accepted") == completed,
    identical(scientific$source_pair_uid, c(NA_character_, "001", "001")),
    identical(scientific$repetition_index, c(0L, 0L, 1L)),
    identical(scientific$is_reversal, c(FALSE, TRUE, FALSE)),
    identical(cut$model$pair_uid, expected$pair_uid[seq_len(completed)]),
    identical(cut$provenance$manifest$schema_version, 2L)
  )
  usage <- pairwise_request_usage(cut)
  summary <- pairwise_request_usage_summary(usage)
  observed <- !is.na(usage$observation_id)
  reported <- !is.na(usage$input_tokens)
  members <- vapply(cut$crosswalk, `[[`, "", "member_key")
  tokens <- summary$tokens[match(c("input_tokens", "output_tokens"), summary$tokens$counter), ]
  binary <- build_bt_data(cut$model)
  rows <- seq_len(completed)
  stopifnot(
    identical(binary$object1, expected$first_presented[rows]),
    identical(binary$object2, expected$second_presented[rows]),
    identical(binary$result, rep(1, completed)),
    nrow(usage) == 3L, !anyDuplicated(usage$attempt_id), sum(observed) == completed,
    !anyDuplicated(usage$observation_id[observed]),
    setequal(usage$member_key[reported], members[seq_len(reporting)]),
    all(usage$input_tokens[reported] == 20), all(usage$output_tokens[reported] == 10),
    all(is.na(usage$output_tokens[!reported])),
    identical(tokens$known_total, if (reporting) reporting * c(20, 10) else c(NA_real_, NA_real_)),
    all(tokens$n_attempts_reporting == reporting), all(tokens$n_attempts_missing == 3L - reporting),
    all(is.na(usage$reported_cost))
  )
}

publish <- function() {
  pairs <- readRDS(file.path(root, "schedule.rds"))
  import_pairwise_batch_results(pairs, ref$run_id, ref$store, ref$source_manifest_sha256)
}
reopen <- function(cut) {
  pairs <- readRDS(file.path(root, "schedule.rds"))
  import_pairwise_batch_results(pairs, reference = ref, result_cut = cut)
}

if (phase == "empty-cut") {
  check_cut(publish(), 0L)
} else if (phase %in% c("advance-before-submit", "advance-unsupported")) {
  message <- if (phase == "advance-before-submit") "submit the original run first" else "prepared with openai_comparative_wave_wait"
  error <- tryCatch(collect(2, advance = TRUE), error = identity)
  stopifnot(inherits(error, "pairwisellm_invalid_spec"), grepl(message, conditionMessage(error), fixed = TRUE),
            inherits(tryCatch(collect(2, advance = NA), error = identity), "pairwisellm_invalid_spec"),
            inherits(tryCatch(collect(86401, advance = TRUE), error = identity), "pairwisellm_invalid_spec"))
} else if (phase == "default-before-submit") {
  for (wait in list(NULL, 1)) {
    pending <- collect(wait)
    stopifnot(pending$exit_status == 3L, pending$data$batch$accepted_jobs == 0L)
  }
} else if (phase == "submit") {
  submitted <- submit_pairwise_batch(ref)
  stopifnot(identical(submitted$exit_status, 3L), submitted$data$batch$accepted_jobs == 1L,
            identical(states(submitted), c("accepted", "capacity_waiting")),
            identical(submitted$data$original_jobs[[1L]]$acceptance$create_receipt$remote_id, "batch_1"))
} else if (phase == "submit-single") {
  submitted <- submit_pairwise_batch(ref)
  stopifnot(identical(submitted$exit_status, 0L), submitted$data$batch$accepted_jobs == 1L,
            is.null(submitted$data$original_jobs),
            identical(submitted$data$create_receipt$remote_id, "batch_1"))
  stopifnot(inherits(tryCatch(resume_pairwise_batch(ref), error = identity),
                     "pairwisellm_invalid_spec"))
  if (identical(pin, "openai_comparative_wave_wait")) {
    stopifnot(inherits(tryCatch(collect(2, advance = TRUE), error = identity), "pairwisellm_invalid_spec"))
    first <- collect(10)
    # A bounded wait can commit the member before verifying the last result source.
    settled <- if (first$exit_status == 3L) collect() else first
    stopifnot(settled$exit_status == 0L, settled$data$batch$accepted_jobs == 1L,
              settled$data$batch$missing_members == 0L)
  }
} else if (phase == "submit-single-wave") {
  submitted <- submit_pairwise_batch(ref)
  done <- collect(10, advance = TRUE)
  stopifnot(done$exit_status == 0L, done$data$batch$missing_members == 0L,
            identical(states(done), "accepted"),
            identical(done$data$original_jobs[[1L]]$acceptance, submitted$data$original_jobs[[1L]]$acceptance))
} else if (phase == "collect-only") {
  pending <- collect()
  stopifnot(pending$exit_status == 3L, pending$data$batch$accepted_jobs == 1L,
            identical(states(pending), c("accepted", "capacity_waiting")))
} else if (phase == "partial") {
  collected <- collect(2)
  stopifnot(identical(collected$exit_status, 3L), collected$data$batch$missing_members == 1L,
            identical(states(collected), c("accepted", "capacity_waiting")))
  cut <- publish()
  check_cut(cut, 2L)
  saved <- verify_pairwise_batch_result_cut(ref, cut$provenance$manifest$bundle_id)
  saveRDS(saved, partial_ref_path)
  check_cut(reopen(saved), 2L)
  saveRDS(collected$data$original_jobs[[1L]]$acceptance, file.path(root, "wave-one-receipt.rds"))
} else if (phase == "insufficient-budget") {
  pending <- collect(0.05, advance = TRUE)
  stopifnot(pending$exit_status == 3L, pending$data$batch$accepted_jobs == 1L,
            pending$data$batch$missing_members == 1L, identical(states(pending), c("accepted", "capacity_waiting")))
} else if (phase == "incomplete-hold") {
  pending <- collect(4, advance = TRUE)
  stopifnot(pending$exit_status == 3L, pending$data$batch$accepted_jobs == 1L,
            pending$data$batch$missing_members == 2L, identical(states(pending), c("accepted", "capacity_waiting")))
} else if (phase == "interrupt-wait") {
  error <- tryCatch(collect(15, advance = TRUE), error = identity)
  stopifnot(inherits(error, "pairwisellm_batch_wave_wait_response_lost"), identical(error$reference, ref))
} else if (phase == "interrupt") {
  error <- tryCatch(resume_pairwise_batch(ref), error = identity)
  stopifnot(inherits(error, "pairwisellm_batch_resume_response_lost"), identical(error$reference, ref))
} else if (phase == "receipt") {
  stopifnot(!nzchar(Sys.getenv("OPENAI_API_KEY")))
  status <- pairwise_batch_status(ref)
  acceptance <- status$data$original_jobs[[2L]]$acceptance
  stopifnot(identical(states(status), c("accepted", "accepted")),
            status$data$batch$accepted_jobs == 1L,
            identical(acceptance$create_receipt$remote_id, "batch_2"))
  saveRDS(acceptance, file.path(root, "wave-two-receipt.rds"))
} else if (phase %in% c("replacement", "replacement-advance")) {
  e <- tryCatch(collect(2, advance = phase == "replacement-advance"), error = identity)
  stopifnot(inherits(e, "pairwisellm_backend_command_error"), identical(e$exit_status, 2L))
} else if (phase %in% c("advance-finish", "advance-recover")) {
  recovered <- phase == "advance-recover"
  final <- collect(15, advance = TRUE)
  stopifnot(final$exit_status == 0L, final$data$batch$accepted_jobs == 2L,
            final$data$batch$missing_members == 0L, identical(final$reference, ref),
            identical(final$data$original_jobs[[1L]]$acceptance, readRDS(file.path(root, "wave-one-receipt.rds"))),
            identical(final$data$original_jobs[[2L]]$acceptance$create_receipt$remote_id, "batch_2"))
  if (recovered) {
    stopifnot(identical(final$data$original_jobs[[2L]]$acceptance, readRDS(file.path(root, "wave-two-receipt.rds"))))
    file.create(file.path(root, "final-usage-absent"))
  }
  cut <- publish()
  check_cut(cut, 3L, reporting = if (recovered) 2L else 3L)
  saveRDS(verify_pairwise_batch_result_cut(ref, cut$provenance$manifest$bundle_id),
          file.path(root, "final-cut.rds"))
} else if (phase == "finish") {
  receipt <- readRDS(file.path(root, "wave-two-receipt.rds"))
  recovered <- collect(2)
  stopifnot(identical(recovered$data$original_jobs[[2L]]$acceptance, receipt))
  final <- collect(2)
  stopifnot(identical(final$exit_status, 0L), final$data$batch$accepted_jobs == 2L,
            final$data$batch$missing_members == 0L,
            identical(final$data$original_jobs[[2L]]$acceptance, receipt))
  cut <- publish()
  check_cut(cut, 3L)
  saveRDS(verify_pairwise_batch_result_cut(ref, cut$provenance$manifest$bundle_id),
          file.path(root, "final-cut.rds"))
} else if (phase == "reopen") {
  partial <- reopen(readRDS(partial_ref_path))
  final <- reopen(readRDS(file.path(root, "final-cut.rds")))
  check_cut(partial, 2L)
  check_cut(final, 3L, reporting = if (file.exists(file.path(root, "final-usage-absent"))) 2L else 3L)
  stopifnot(isFALSE(partial$provenance$scientific_complete),
            isTRUE(final$provenance$scientific_complete),
            identical(pairwise_request_usage(final),
                      pairwise_request_usage(reopen(readRDS(file.path(root, "final-cut.rds"))))))
} else if (phase %in% c("uncertain", "uncertain-wait")) {
  pending <- if (phase == "uncertain-wait") collect(4, advance = TRUE) else resume_pairwise_batch(ref)
  stopifnot(identical(pending$exit_status, 3L), pending$data$batch$unresolved_operations == 1L,
            identical(states(pending), c("accepted", "acceptance_uncertain")),
            is.null(pending$data$original_jobs[[2L]]$acceptance))
} else if (phase == "upload-interrupt") {
  error <- tryCatch(submit_pairwise_batch(ref), error = identity)
  stopifnot(inherits(error, "pairwisellm_batch_submit_response_lost"), identical(error$reference, ref))
} else if (phase == "upload-status") {
  stopifnot(identical(states(pairwise_batch_status(ref)), c("upload_accepted", "capacity_waiting")))
} else if (phase == "upload-resume") {
  submitted <- resume_pairwise_batch(ref)
  stopifnot(identical(submitted$exit_status, 3L), submitted$data$batch$accepted_jobs == 1L,
            identical(states(submitted), c("accepted", "capacity_waiting")))
} else {
  stop("Unknown test phase")
}
