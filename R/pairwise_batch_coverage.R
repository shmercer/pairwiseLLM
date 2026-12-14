#' Summarize coverage of a comparative Batch import
#'
#' @param pairs The original schedule supplied to [import_pairwise_batch_results()].
#' @param imported The result of that import, including its scientific and model views.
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
#' @seealso [import_pairwise_batch_results()], [build_bt_data()]
#' @family installed backend
#' @export
pairwise_batch_coverage <- function(pairs, imported, condition = NULL) {
  schedule <- pairwise_batch_schedule(pairs)
  fail <- function() stop("Coverage requires the original schedule and consistent scientific and model views from a verified Batch import.", call. = FALSE)
  if (!is.null(condition) && (!is.character(condition) || length(condition) != 1L ||
                              is.na(condition) || !nzchar(trimws(condition)))) {
    stop("condition must be a single nonblank label", call. = FALSE)
  }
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
  admitted <- scientific$status == "accepted"
  orientation <- vapply(schedule, function(x) if (identical(x$original_order, x$presented_order)) "original" else "reversed", "")
  traits <- unique(pairs$trait_id)
  comparisons <- do.call(rbind, lapply(traits, function(trait) {
    do.call(rbind, lapply(c("original", "reversed"), function(order) {
      take <- pairs$trait_id == trait & orientation == order
      data.frame(trait_id = trait, presentation = order, planned = sum(take), admitted = sum(take & admitted))
    }))
  }))
  essays <- do.call(rbind, lapply(traits, function(trait) {
    take <- pairs$trait_id == trait
    ids <- unique(c(pairs$left_item_id[take], pairs$right_item_id[take]))
    do.call(rbind, lapply(ids, function(id) {
      appears <- take & (pairs$left_item_id == id | pairs$right_item_id == id)
      data.frame(trait_id = trait, item_id = id, planned = sum(appears), admitted = sum(appears & admitted))
    }))
  }))
  gaps <- data.frame(pair_uid = pairs$pair_uid[!admitted], trait_id = pairs$trait_id[!admitted],
                     presentation = orientation[!admitted], status = scientific$status[!admitted])
  out <- list(comparisons = comparisons, essays = essays, gaps = gaps)
  if (!is.null(condition)) out <- lapply(out, function(x) { x$condition <- rep(condition, nrow(x)); x })
  out
}
