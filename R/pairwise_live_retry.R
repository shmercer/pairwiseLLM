#' Inspect or retry verified managed live comparisons
#'
#' Select exact schedule occurrence IDs, including all occurrences of a
#' physical request if needed. Inspection and saved outcomes are local.
#' @param reference The original saved live run reference.
#' @param selection Character vector of comparison occurrence IDs, or `NULL`
#'   for all eligible requests.
#' @param executable Installed JudgmentLLM executable, or `NULL` for discovery.
#' @param inspect Inspect eligibility without dispatch.
#' @param timeout Optional elapsed deadline in seconds.
#' @param progress Enable or suppress progress, or use the interactive default.
#' @param action One of `"retry"`, `"new"`, `"resume"`, or `"outcome"`.
#' @param selection_file Optional UTF-8 JSONL file of `pair_uid` selectors.
#' @param page_size Maximum requests per inspection page.
#' @param cursor The continuation cursor from an inspection page.
#' @return The verified eligibility or operation report.
#' @details Use a private local directory and the configured original provider credential
#'   when advancing a run. The original cut freezes when the first nonempty retry
#'   is registered. The cumulative cut includes later verified attempts and results.
#' @examples
#' \dontrun{
#' # Run from a new private working directory.
#' responses <- data.frame(item_id = c("001", "002"),
#'                         text = c("Add a bench.", "Plant a tree."))
#' criteria <- data.frame(trait_id = "01", name = "Clarity",
#'                        description = "Compare clarity.")
#' pairs <- data.frame(pair_id = "one", pair_uid = "001_vs_002",
#'                     left_item_id = "001", right_item_id = "002", trait_id = "01")
#' pairs$presented_order <- list(c("001", "002"))
#' write_pairwise_responses(responses, "responses.jsonl")
#' write_pairwise_pairs(pairs, "pairs.jsonl")
#' spec <- pairwise_spec("openai", "responses", "gpt-6-luna", "responses.jsonl",
#'   criteria, pairs = "pairs.jsonl", prompt = pairwise_prompt(structured_output = "text"),
#'   execution = pairwise_execution(mode = "live", explanations = FALSE))
#' dir.create("comparative", mode = "0700")
#' prepare_pairwise_live(spec, "comparison-01", "comparative", "comparison.json")
#' resume_pairwise_live_run("comparison.json")
#' eligibility <- retry_pairwise_live("comparison.json", inspect = TRUE)
#' if (!is.null(eligibility$counts$eligible_pacing) ||
#'     !is.null(eligibility$counts$eligible_terminal)) {
#'   retry_pairwise_live("comparison.json", selection = pairs$pair_uid)
#' }
#' retry_pairwise_live("comparison.json", action = "outcome")
#' original <- read_pairwise_live_run("comparison.json", pairs, view = "original")
#' combined <- read_pairwise_live_run("comparison.json", pairs, view = "cumulative")
#' pairwise_request_usage(combined)
#' }
#' @export
retry_pairwise_live <- function(reference, selection = NULL, executable = NULL,
                                inspect = FALSE, timeout = NULL, progress = NULL,
                                action = "retry", selection_file = NULL,
                                page_size = 256L, cursor = NULL) {
  deadline <- pairwise_execution_deadline(timeout, reference)
  intent <- pairwise_read_original_live(reference)
  if (!isTRUE(intent$managed_live_retry)) {
    pairwise_config_error("reference", "this saved run supports original continuation only")
  }
  backend <- pairwise_original_live_backend(executable, intent, deadline)
  report <- pairwise_operation_progress(progress, "Comparison retry")
  pairwise_original_live_status(intent, backend, deadline, report)
  inspect <- pairwise_value(inspect, "logical", "inspect")
  if (!pairwise_string(action) || !action %in% c("retry", "new", "resume", "outcome")) {
    pairwise_config_error("action", "use retry, new, resume, or outcome")
  }
  if (!is.null(selection) && !is.null(selection_file)) {
    pairwise_config_error("selection", "choose occurrence IDs or a selector file")
  }
  if (!is.null(selection)) {
    if (!is.character(selection) || !length(selection)) {
      pairwise_config_error("selection", "supply a character vector of occurrence IDs")
    }
    staged <- tempfile("pairwise-live-retry-", fileext = ".jsonl")
    on.exit(unlink(staged), add = TRUE)
    jsonlite::stream_out(data.frame(pair_uid = selection), file(staged), verbose = FALSE)
    selection_file <- staged
  }
  args <- c("runs", "live-retry", pairwise_native_batch_args(intent), "--json",
            if (inspect) c("--inspect", "--page-size", as.character(page_size)) else paste0("--action=", action),
            if (!is.null(cursor)) c("--cursor", cursor),
            if (!is.null(selection_file)) c("--selection-file", path.expand(selection_file)))
  credential <- function(name) {
    key <- Sys.getenv(name, unset = NA_character_)
    if (!is.na(key) && nzchar(trimws(key))) key
  }
  configured <- !inspect && !identical(action, "outcome")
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
  reply <- parse_backend_control(result$stdout, "runs live-retry")
  if (!identical(result$status, 0L) || !identical(reply$status, "ok") ||
      !identical(reply$run_id, intent$run_id)) {
    pairwise_backend_command_error("runs live-retry", result$status, reply$error$category)
  }
  reply$data
}
