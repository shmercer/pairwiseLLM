#' Inspect or continue a saved comparative Decisions retry selection
#'
#' @param reference Path to the original managed Decisions run reference.
#' @param selection Character vector of exact saved occurrence IDs. Include
#'   every occurrence in a selected physical group. Omit the selector for all
#'   eligible groups. An empty vector selects no groups.
#' @param executable Optional trusted JudgmentLLM console.
#' @param inspect Logical. Inspect eligibility and group membership offline.
#' @param timeout Optional elapsed time limit in seconds.
#' @param progress Logical or `NULL` for interactive progress.
#' @param action One of `"retry"`, `"new"`, `"resume"` or `"outcome"`.
#' @param selection_file Optional JSON Lines file with one `pair_uid` per object.
#' @param page_size Maximum physical groups on an inspection page.
#' @param cursor Cursor returned by the preceding page.
#' @param operation_id Optional saved operation ID when reading an earlier outcome.
#' @return Eligibility counts and groups, or the saved operation disposition.
#' @details Production Luna, Gemini Decision 1 and JEV retry remains closed.
#'   Eligibility and outcome reads are credential-free. Original recovery uses
#'   [resume_pairwise_decisions_run()]. The synthetic route can retry a fully
#'   eligible group once. Repetition recovers the registered selection.
#'   Use `action = "new"` for a later disjoint selection. When an original cut
#'   ID is returned, pass it to [publish_pairwise_decisions_result_cut()] with
#'   a separate destination. Synthetic cuts can be reopened using their handoff digest.
#'   A settled nonempty operation supplies `operation$result_reference` and
#'   `operation$usage_reference`. Both name the same cut, which includes results
#'   and usage through the saved operation. Use its `cut_id` to publish that cut.
#' @examples
#' # With a saved synthetic comparative Decisions reference:
#' if (exists("decisions_reference", inherits = FALSE)) {
#'   page <- retry_pairwise_decisions(decisions_reference, inspect = TRUE,
#'                                    page_size = 1L)
#'   if (!is.null(page$cursor)) {
#'     next_page <- retry_pairwise_decisions(decisions_reference, inspect = TRUE,
#'                                           cursor = page$cursor)
#'   }
#'   retry_pairwise_decisions(decisions_reference, action = "outcome")
#'   if (any(vapply(page$requests, function(group) {
#'     identical(group$disposition$reason, "eligible_terminal")
#'   }, logical(1)))) {
#'     retried <- retry_pairwise_decisions(decisions_reference)
#'     retry_pairwise_decisions(decisions_reference, action = "resume")
#'     outcome <- retry_pairwise_decisions(decisions_reference, action = "outcome")
#'     if (!is.null(outcome$operation$result_reference)) {
#'       publish_pairwise_decisions_result_cut(reference = decisions_reference,
#'         cut_id = outcome$operation$result_reference$cut_id,
#'         destination = tempfile("decisions-outcome-"))
#'     }
#'   }
#' }
#' @seealso [pairwise_decisions_status()], [publish_pairwise_decisions_result_cut()]
#' @export
retry_pairwise_decisions <- function(reference, selection = NULL, executable = NULL,
                                     inspect = FALSE, timeout = NULL, progress = NULL,
                                     action = "retry", selection_file = NULL,
                                     page_size = 256L, cursor = NULL, operation_id = NULL) {
  pairwise_saved_retry(reference, selection, executable, inspect, timeout, progress, action,
                       selection_file, page_size, cursor, operation_id, decisions = TRUE)
}
