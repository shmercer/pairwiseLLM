#' Summarize coverage of comparative judgments
#'
#' @param pairs The original schedule supplied to the result import.
#' @param imported A verified Batch, Decisions, or generative live import, including its scientific
#'   and model views. `pairwise_batch_coverage()` accepts only Batch imports.
#' @param condition Optional label for the model or settings represented by this
#'   import. Summarize each separately when comparing conditions.
#' @return A list of data frames: `comparisons` counts planned and admitted
#'   presentations by criterion and presentation order; `essays` counts each
#'   essay's planned and admitted appearances by criterion; and `gaps` lists
#'   non-admitted occurrences and their scientific status. Each includes the
#'   condition label if supplied. Counts are occurrences, not attempts.
#' @details The original schedule remains the denominator even when an essay has
#'   no admitted comparisons. Reversals and intentional repetitions are separate
#'   occurrences. Presentation order is derived from the validated order, not
#'   inferred from a reversal label. This function checks the schedule and the
#'   consistency of the imported views; it does not independently verify an
#'   arbitrary object. Use the verified import, including both saved references
#'   and the original schedule when reopening a result cut. A gap may be missing,
#'   invalid, unresolved or otherwise excluded from the model. Audit-only records
#'   do not add coverage. Coverage does not establish retry eligibility or send
#'   requests.
#' @seealso [import_pairwise_batch_results()], [import_pairwise_decisions_result_cut()], [build_bt_data()]
#' @family installed backend
#' @export
pairwise_batch_coverage <- function(pairs, imported, condition = NULL) {
  schedule <- pairwise_batch_schedule(pairs)
  fail <- function() stop("Coverage requires the original schedule and consistent scientific and model views from a verified Batch import.", call. = FALSE)
  pairwise_coverage_label(condition)
  if (!length(schedule) || !is.list(imported) || !identical(imported$mapping_version, 1L) ||
      !is.list(imported$crosswalk) ||
      !is.list(imported$provenance) ||
      !identical(imported$provenance$schedule_sha256, pairwise_batch_schedule_commitment(schedule)$sha256) ||
      !is.data.frame(imported$scientific) || !is.data.frame(imported$model)) fail()
  scientific <- imported$scientific
  model <- imported$model
  required <- c("pair_uid", "trait_id", "status", "attempt_id", "winner_id", "winner_pos", "presented_order")
  if (!all(required %in% names(scientific)) || nrow(scientific) != nrow(pairs) ||
      !identical(scientific$pair_uid, pairs$pair_uid)) fail()
  # Reuse the writer's complete schedule validation, including lineage and order.
  cols <- names(pairs)
  if (!all(cols %in% names(scientific)) ||
      !identical(pairwise_batch_schedule(scientific[, cols, drop = FALSE]), schedule)) fail()
  statuses <- c("accepted", "missing", "invalid", "refused", "errored", "cancelled",
                "unresolved", "duplicate_attempt", "conflict", "tie")
  if (!is.character(scientific$status) || anyNA(scientific$status) ||
      any(!scientific$status %in% statuses)) fail()
  needed <- c("pair_uid", "trait_id", "A_id", "B_id", "better_id", "winner_pos", "attempt_id", "task_id", "request_uid", "member_key")
  if (!all(needed %in% names(model)) || anyNA(model[, needed, drop = FALSE]) ||
      anyDuplicated(model$pair_uid) || anyDuplicated(model$attempt_id)) fail()
  idx <- match(model$pair_uid, scientific$pair_uid)
  accepted <- which(scientific$status == "accepted")
  if (anyNA(idx) || length(idx) != length(accepted) || !setequal(idx, accepted)) fail()
  for (j in seq_along(idx)) {
    i <- idx[j]
    presented <- scientific$presented_order[[i]]
    links <- Filter(function(x) is.list(x) && identical(x$attempt_id, model$attempt_id[[j]]),
                    imported$crosswalk)
    if (length(links) != 1L ||
        !all(vapply(c("pair_uid", "trait_id", "task_id", "request_uid", "member_key"),
                    function(field) identical(links[[1L]][[field]], model[[field]][[j]]), logical(1L))) ||
        !all(vapply(c("pair_id", "original_order", "presented_order"),
                    function(field) identical(links[[1L]][[field]], schedule[[i]][[field]]), logical(1L)))) fail()
    if (!identical(model$trait_id[[j]], scientific$trait_id[[i]]) ||
        !identical(model$A_id[[j]], presented[[1L]]) ||
        !identical(model$B_id[[j]], presented[[2L]]) ||
        !identical(model$better_id[[j]], scientific$winner_id[[i]]) ||
        !identical(model$attempt_id[[j]], scientific$attempt_id[[i]]) ||
        !identical(model$winner_pos[[j]], scientific$winner_pos[[i]]) ||
        !identical(match(model$better_id[[j]], presented), model$winner_pos[[j]])) fail()
  }
  pairwise_coverage_rows(pairs, schedule, scientific$status, condition)
}

#' @rdname pairwise_batch_coverage
#' @export
pairwise_coverage <- function(pairs, imported, condition = NULL) {
  if (is.list(imported) && is.list(imported$provenance) &&
      isTRUE(imported$provenance$mode %in% c("live", "bulk_live")) &&
      is.data.frame(imported$audit$attempts)) {
    return(pairwise_live_coverage(pairs, imported, condition))
  }
  if (is.list(imported) && !is.null(imported[["crosswalk"]])) {
    return(pairwise_batch_coverage(pairs, imported, condition))
  }
  pairwise_coverage_label(condition)
  fail <- function() stop("Coverage requires the original schedule and consistent scientific and model views from a verified Decisions import.", call. = FALSE)
  if (!is.list(imported) || !is.list(imported$provenance) ||
      !is.list(imported$provenance$source) || !is.list(imported$audit)) fail()
  version <- imported$mapping_version
  source <- imported$provenance$source
  schedule_reader <- if (identical(version, 2L)) pairwise_grouped_decisions_schedule else
    pairwise_decisions_schedule
  expected_role <- if (identical(version, 2L)) "pair_presentations" else "pair"
  if (!(identical(version, 1L) || identical(version, 2L)) ||
      !identical(source[["role"]], expected_role)) fail()
  schedule <- schedule_reader(pairs)
  if (!identical(imported$provenance$manifest$totals[["logical_tasks"]], length(schedule$wires)) ||
      !pairwise_sha256(source$raw_sha256)) fail()
  if (identical(version, 2L)) {
    store <- imported$provenance$store
    if (!pairwise_string(store) || !pairwise_batch_count(source$byte_length) ||
        !isTRUE(source$format %in% c("jsonl", "csv")) ||
        !pairwise_sha256(source$schedule_sha256) ||
        !pairwise_batch_matches_sha(pairwise_decisions_schedule_bytes(schedule, store,
          source$raw_sha256, source$byte_length, source$format), source$schedule_sha256)) fail()
  } else {
    # Ordinary archives verify the original JSONL bytes before decoding. Compare
    # the supplied table to the normalized schedule derived from those bytes.
    expected <- if (isTRUE(imported$provenance$synthetic)) source$normalized_schedule_sha256 else source$raw_sha256
    if (!identical(pairwise_batch_schedule_commitment(schedule$wires)$sha256, expected)) fail()
  }
  schedule <- schedule$wires
  scientific <- imported$scientific
  model <- imported$model
  audit <- imported$audit$questions
  ids <- c("pair_uid", "attempt_id", "task_id", "question_key")
  if (!is.data.frame(scientific) || !is.data.frame(model) || !is.data.frame(audit) ||
      !all(c(names(pairs), ids, "status", "winner_id", "winner_pos") %in% names(scientific)) ||
      !all(c(ids, "trait_id", "A_id", "B_id", "better_id", "winner_pos") %in% names(model)) ||
      !all(c(ids, "disposition") %in% names(audit)) ||
      !identical(schedule_reader(scientific[, names(pairs), drop = FALSE])$wires, schedule) ||
      !is.character(scientific$status) || anyNA(scientific$status)) fail()
  admitted <- which(scientific$status == "accepted")
  idx <- match(model$pair_uid, scientific$pair_uid)
  if (anyNA(idx) || anyDuplicated(idx) || !setequal(idx, admitted)) fail()
  selected <- audit[which(audit$disposition == "selected"), ids, drop = FALSE]
  selected_index <- match(scientific$pair_uid[idx], selected$pair_uid)
  if (nrow(selected) != length(idx) || anyNA(selected_index) || anyDuplicated(selected$pair_uid)) fail()
  if (!pairwise_batch_same(model, selected[selected_index, , drop = FALSE], ids) ||
      !pairwise_batch_same(model, scientific[idx, , drop = FALSE], c(ids, "trait_id", "winner_pos")) ||
      !identical(model$better_id, scientific$winner_id[idx]) ||
      !identical(model$A_id, vapply(pairs$presented_order[idx], `[[`, "", 1L)) ||
      !identical(model$B_id, vapply(pairs$presented_order[idx], `[[`, "", 2L)) ||
      !isTRUE(all(model$better_id == model$A_id | model$better_id == model$B_id)) ||
      !identical(model$winner_pos, 1L + as.integer(model$better_id == model$B_id))) fail()
  pairwise_coverage_rows(pairs, schedule, scientific$status, condition)
}

pairwise_live_coverage <- function(pairs, imported, condition) {
  fail <- function() pairwise_live_import_error("coverage and original schedule")
  pairwise_coverage_label(condition)
  schedule <- pairwise_batch_schedule(pairs)
  scientific <- imported$scientific
  model <- imported$model
  attempts <- imported$audit$attempts
  ids <- c("pair_uid", "attempt_id", "request_uid", "task_id")
  scientific_ids <- c("pair_uid", "attempt_id")
  if (!identical(imported$mapping_version, 1L) ||
      !identical(imported$provenance$schedule_sha256, pairwise_live_schedule_commitment(schedule)$sha256) ||
      !is.data.frame(scientific) || !is.data.frame(model) ||
      !all(c(names(pairs), scientific_ids, "status", "winner_id", "winner_pos") %in% names(scientific)) ||
      !all(c(ids, "trait_id", "A_id", "B_id", "better_id", "winner_pos") %in% names(model)) ||
      !all(ids %in% names(attempts)) || anyDuplicated(attempts$attempt_id) ||
      !is.character(scientific$status) || anyNA(scientific$status)) fail()
  candidate <- scientific[, names(pairs), drop = FALSE]
  if (!identical(as.list(candidate), as.list(pairs)) &&
      !identical(pairwise_batch_schedule(candidate), schedule)) fail()
  idx <- match(model$pair_uid, scientific$pair_uid)
  linked <- match(model$attempt_id, attempts$attempt_id)
  if (anyNA(idx) || anyDuplicated(idx) || anyNA(linked) ||
      !setequal(idx, which(scientific$status == "accepted")) ||
      !pairwise_batch_same(model, attempts[linked, , drop = FALSE], ids) ||
      !pairwise_batch_same(model, scientific[idx, , drop = FALSE],
                           c(scientific_ids, "trait_id", "winner_pos")) ||
      !identical(model$better_id, scientific$winner_id[idx]) ||
      !identical(model$A_id, vapply(pairs$presented_order[idx], `[[`, "", 1L)) ||
      !identical(model$B_id, vapply(pairs$presented_order[idx], `[[`, "", 2L)) ||
      !isTRUE(all(model$better_id == model$A_id | model$better_id == model$B_id)) ||
      !identical(model$winner_pos, 1L + as.integer(model$better_id == model$B_id))) fail()
  pairwise_coverage_rows(pairs, schedule, scientific$status, condition)
}

pairwise_coverage_label <- function(condition) {
  if (!is.null(condition) && (!is.character(condition) || length(condition) != 1L ||
                              is.na(condition) || !nzchar(trimws(condition)))) {
    stop("condition must be a single nonblank label", call. = FALSE)
  }
}

pairwise_coverage_rows <- function(pairs, schedule, status, condition) {
  admitted <- status == "accepted"
  orientation <- vapply(schedule, function(x) if (identical(x$original_order, x$presented_order)) "original" else "reversed", "")
  traits <- unique(pairs$trait_id)
  comparisons <- do.call(rbind, lapply(traits, function(trait) {
    do.call(rbind, lapply(c("original", "reversed"), function(order) {
      take <- pairs$trait_id == trait & orientation == order
      data.frame(trait_id = trait, presentation = order, planned = sum(take), admitted = sum(take & admitted))
    }))
  }))
  essays <- NULL
  if (length(traits)) {
    membership <- data.frame(trait_id = rep(pairs$trait_id, 2L),
                             item_id = c(pairs$left_item_id, pairs$right_item_id))
    groups <- vctrs::vec_group_id(membership)
    essays <- vctrs::vec_unique(membership)
    essays$planned <- tabulate(groups, nrow(essays))
    essays$admitted <- tabulate(groups[rep(admitted, 2L)], nrow(essays))
    essays <- essays[order(match(essays$trait_id, traits), method = "radix"), , drop = FALSE]
    rownames(essays) <- NULL
  }
  gaps <- data.frame(pair_uid = pairs$pair_uid[!admitted], trait_id = pairs$trait_id[!admitted],
                     presentation = orientation[!admitted], status = status[!admitted])
  out <- list(comparisons = comparisons, essays = essays, gaps = gaps)
  if (!is.null(condition)) out <- lapply(out, function(x) { x$condition <- rep(condition, nrow(x)); x })
  out
}
