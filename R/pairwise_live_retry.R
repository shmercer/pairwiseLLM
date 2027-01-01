#' Inspect or retry verified managed live comparisons
#'
#' Select exact schedule occurrence IDs, including all occurrences of a
#' physical request if needed. Inspection and saved outcomes are local.
#' @param reference The original saved live run reference.
#' @param selection Character vector of comparison occurrence IDs, or `NULL`
#'   for all eligible requests.
#' @param executable Installed JudgmentLLM executable, or `NULL` for discovery.
#' @param inspect Set to `TRUE` for local eligibility inspection. The
#'   default `FALSE` can send eligible requests and incur provider charges
#'   when retrying. A retry is optional.
#' @param timeout Optional elapsed deadline in seconds.
#' @param progress Enable or suppress progress, or use the interactive default.
#' @param action One of `"retry"`, `"new"`, `"resume"`, or `"outcome"`.
#'   Repeating a selection can advance its saved operation. Use `"new"`
#'   for a disjoint selection after it settles and `"resume"` to continue
#'   an active operation.
#' @param selection_file Optional UTF-8 JSONL file of `pair_uid` selectors.
#' @param page_size Maximum requests per inspection page.
#' @param cursor The continuation cursor from an inspection page with the
#'   same selection.
#' @param operation_id For `action = "outcome"`, the saved ID reported in
#'   `operation$operation_id`. Omit to read the latest operation.
#' @return The verified eligibility or operation report.
#' @details Use a private local directory and the configured original provider credential
#'   when advancing a run. The original cut freezes when the first nonempty retry
#'   is registered. The cumulative cut includes later verified attempts and results.
#'   Inspection `counts` cover all matching requests in the run. The
#'   `requests` list holds only the current page of physical groups.
#' @examples
#' \dontrun{
#' # Run from a new private working directory.
#' responses <- data.frame(item_id = c("001", "002", "003"),
#'                         text = c("Add a bench.", "Plant a tree.", "Fix the path."))
#' criteria <- data.frame(trait_id = "01", name = "Clarity",
#'                        description = "Compare clarity.")
#' pairs <- data.frame(pair_id = c("one", "two"),
#'                     pair_uid = c("001_vs_002", "001_vs_003"),
#'                     left_item_id = "001", right_item_id = c("002", "003"),
#'                     trait_id = "01")
#' pairs$presented_order <- list(c("001", "002"), c("003", "001"))
#' write_pairwise_responses(responses, "responses.jsonl")
#' write_pairwise_pairs(pairs, "pairs.jsonl")
#' spec <- pairwise_spec("openai", "responses", "gpt-6-luna", "responses.jsonl",
#'   criteria, pairs = "pairs.jsonl", prompt = pairwise_prompt(structured_output = "text"),
#'   execution = pairwise_execution(mode = "live", explanations = FALSE))
#' dir.create("comparative", mode = "0700")
#' prepare_pairwise_live(spec, "comparison-01", "comparative", "comparison.json")
#' resume_pairwise_live_run("comparison.json")
#' page <- retry_pairwise_live("comparison.json", inspect = TRUE, page_size = 1L)
#' page$counts
#' page$requests
#' if (!is.null(page$cursor)) {
#'   next_page <- retry_pairwise_live("comparison.json", inspect = TRUE, page_size = 1L,
#'                                    cursor = page$cursor)
#'   next_page$requests
#' }
#' reasons <- c("eligible_pacing", "eligible_terminal")
#' # Opt in only if you intend to send eligible requests and incur charges.
#' retry_requested <- FALSE
#' retried <- NULL
#' if (retry_requested) {
#'   eligible <- Filter(function(group) group$disposition$reason %in% reasons,
#'                      page$requests)
#'   if (length(eligible)) {
#'     members <- unlist(lapply(eligible, `[[`, "members"), recursive = FALSE)
#'     selected <- vapply(members, `[[`, "", "pair_uid")
#'     retried <- retry_pairwise_live("comparison.json", selection = selected)
#'   }
#' }
#' if (!is.null(retried$operation)) {
#'   retry_pairwise_live("comparison.json", action = "outcome",
#'                       operation_id = retried$operation$operation_id)
#' }
#' original <- read_pairwise_live_run("comparison.json", pairs, view = "original")
#' combined <- read_pairwise_live_run("comparison.json", pairs, view = "cumulative")
#' pairwise_request_usage(combined)
#' }
#' @seealso [read_pairwise_live_run()], [pairwise_live_status()]
#' @family saved generative comparisons
#' @export
retry_pairwise_live <- function(reference, selection = NULL, executable = NULL,
                                inspect = FALSE, timeout = NULL, progress = NULL,
                                action = "retry", selection_file = NULL,
                                page_size = 256L, cursor = NULL, operation_id = NULL) {
  pairwise_saved_retry(reference, selection, executable, inspect, timeout, progress, action,
                       selection_file, page_size, cursor, operation_id, decisions = FALSE)
}

pairwise_saved_retry <- function(reference, selection, executable, inspect, timeout, progress,
                                 action, selection_file, page_size, cursor, operation_id,
                                 decisions) {
  deadline <- pairwise_execution_deadline(timeout, reference)
  inspect <- pairwise_value(inspect, "logical", "inspect")
  if (!pairwise_string(action) || !action %in% c("retry", "new", "resume", "outcome")) {
    pairwise_config_error("action", "use retry, new, resume, or outcome")
  }
  if (inspect && action != "retry") {
    pairwise_config_error("action", "inspect requires the default retry action")
  }
  if (!is.null(cursor) && !inspect) {
    pairwise_config_error("cursor", "use a cursor only when inspecting eligibility")
  }
  if (!is.null(operation_id)) {
    if (action != "outcome") {
      pairwise_config_error("operation_id", "use an operation ID only when reading an outcome")
    }
    if (!pairwise_id(operation_id)) {
      pairwise_config_error("operation_id", "supply one saved operation ID")
    }
  }
  if (action %in% c("resume", "outcome") &&
      (!is.null(selection) || !is.null(selection_file))) {
    pairwise_config_error("selection", "use a selector only for inspection, retry, or new")
  }
  if (!is.null(selection) && !is.null(selection_file)) {
    pairwise_config_error("selection", "choose occurrence IDs or a selector file")
  }
  if (!is.null(selection)) {
    if (!is.character(selection) || (!decisions && !length(selection))) {
      pairwise_config_error("selection", "supply a character vector of occurrence IDs")
    }
    staged <- tempfile("pairwise-live-retry-", fileext = ".jsonl")
    on.exit(unlink(staged), add = TRUE)
    if (length(selection)) {
      jsonlite::stream_out(data.frame(pair_uid = selection), file(staged), verbose = FALSE)
    } else file.create(staged)
    selection_file <- staged
  }
  pairwise_check_execution_deadline(deadline)
  report <- pairwise_operation_progress(progress, "Comparison retry")
  if (decisions) {
    reference <- pairwise_project_reference_path(reference, "decisions", executable)
    if (pairwise_has_ordinary_decisions_reference(reference)) {
      intent <- pairwise_read_ordinary_decisions(reference)
      backend <- pairwise_ordinary_decisions_backend(executable, intent,
                                                       execution_deadline = deadline)$backend
      seal <- pairwise_saved_ordinary_decisions_seal(intent)
      pairwise_ordinary_decisions_status(intent, backend, seal, execution_deadline = deadline)
    } else {
      intent <- pairwise_decisions_read_run_ref(reference)
      backend <- pairwise_decisions_run_backend(intent, executable, execution_deadline = deadline)
      pairwise_decisions_run_target(intent, backend, execution_deadline = deadline)
    }
    if (is.null(backend$managed)) {
      pairwise_config_error("reference", "use the original managed Decisions comparison reference")
    }
    operation <- "retry-decisions"
  } else {
    intent <- pairwise_read_original_live(reference, executable)
    if (!isTRUE(intent$managed_live_retry)) {
      pairwise_config_error("reference", "this saved run supports original continuation only")
    }
    backend <- pairwise_original_live_backend(executable, intent, deadline)
    pairwise_original_live_status(intent, backend, deadline, report)
    operation <- "live-retry"
  }
  args <- c("runs", operation, pairwise_native_batch_args(intent), "--json",
            if (inspect) c("--inspect", "--page-size", as.character(page_size)) else paste0("--action=", action),
            if (!is.null(cursor)) c("--cursor", cursor),
            if (!is.null(operation_id)) c("--operation-id", operation_id),
            if (!is.null(selection_file)) c("--selection-file", path.expand(selection_file)))
  remaining <- pairwise_check_execution_deadline(deadline)
  if (decisions && !is.null(remaining)) {
    args <- c(args, "--deadline-seconds", pairwise_encode_json(remaining))
  }
  credential <- function(name) {
    key <- Sys.getenv(name, unset = NA_character_)
    if (!is.na(key) && nzchar(trimws(key))) key
  }
  configured <- !decisions && !inspect && !identical(action, "outcome")
  openai <- if (configured && identical(intent$provider, "openai")) credential("OPENAI_API_KEY")
  anthropic <- if (configured && identical(intent$provider, "anthropic")) credential("ANTHROPIC_API_KEY")
  gemini <- if (configured && identical(intent$provider, "gemini")) {
    vars <- c("GOOGLE_API_KEY", "GEMINI_API_KEY")
    keys <- Sys.getenv(vars, unset = NA_character_, names = TRUE)
    keys[!is.na(keys) & nzchar(trimws(keys))]
  }
  result <- run_backend_process(
    backend$executable, args, timeout = Inf, execution_deadline = deadline,
    openai_key = openai, anthropic_key = anthropic, gemini_env = gemini,
    managed_live_retry = configured,
    wait_callback = if (!is.null(report)) function() report()
  )
  command <- paste("runs", operation)
  reply <- parse_backend_control(result$stdout, command)
  if (!identical(result$status, 0L) || !identical(reply$status, "ok") ||
      !identical(reply$run_id, intent$run_id)) {
    pairwise_backend_command_error(command, result$status, reply$error$category)
  }
  reply$data
}
