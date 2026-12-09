#' Collect an original OpenAI Responses comparative Batch job
#'
#' @param reference The original reference from [prepare_pairwise_batch()],
#'   retained outside the store with the original R schedule.
#' @param executable Path to the installed JudgmentLLM console from the
#'   package compatibility record. Use `openai_comparative_ordinary` for
#'   ordinary collection and `openai_comparative_collection` for sealed collection.
#' @param wait_seconds Optional finite overall wait in seconds, greater than
#'   zero and at most 86,400. With `NULL`, collect in one pass.
#' @param poll_interval_seconds Positive polling interval in seconds for an
#'   overall wait. JudgmentLLM uses a minimum interval of 30 seconds.
#' @param deadline_seconds Positive time limit per pass in seconds, at most 30.
#' @param max_result_rows Maximum result rows per pass, an integer from 1 to 128.
#' @param credential Use `"keyring"` (the default) for historical sealed jobs
#'   or `"ordinary"` for jobs from [submit_pairwise_batch()].
#' @return A list with the original `reference`, expected `collection_backend`
#'   pin, integer `exit_status`, `status` (`"ok"` or `"partial"`), `run_status`
#'   and public Batch status `data`. Exit 3 means pending or incomplete work.
#'   Exit 0 means the collection pass settled, including any terminal failures.
#'   Refusals and processing errors raise a backend command error.
#' @details This invokes one installed `batch collect` command with the original
#'   run ID and store. JudgmentLLM verifies the original accepted job and its
#'   receipts and owns the wait and provider reads. Keep the original source
#'   files in place. Historical jobs require the preparation seal and original
#'   Linux Secret Service session. Ordinary collection uses the original
#'   configured `OPENAI_API_KEY` and the single-shard Linux study route in
#'   [submit_pairwise_batch()]. The key reaches only the collecting CLI child.
#'   JudgmentLLM refuses a replacement credential before remote reads.
#'   Verify the wheel digest when provisioning the executable, since other
#'   JudgmentLLM builds share its version string.
#'
#'   A bounded wait polls the original job. A one-pass call collects ready
#'   sources. Keep the original reference after pending work or interruption
#'   and call again using that reference. Use [pairwise_batch_status()] for
#'   local inspection and [import_pairwise_batch_results()] with the original
#'   schedule to read a verified cut, including after a partial exit.
#' @seealso [pairwise_batch_status()], [import_pairwise_batch_results()]
#' @family native comparative Batch
#' @export
collect_pairwise_batch <- function(reference, executable = NULL, wait_seconds = NULL,
                                   poll_interval_seconds = 30, deadline_seconds = 30,
                                   max_result_rows = 128L, credential = c("keyring", "ordinary")) {
  credential <- match.arg(credential)
  if (!is.null(wait_seconds) &&
      (!pairwise_number(wait_seconds) || wait_seconds <= 0 || wait_seconds > 86400)) {
    pairwise_config_error("wait_seconds", "supply NULL or a positive wait of at most 86,400 seconds")
  }
  if (!pairwise_number(poll_interval_seconds) || poll_interval_seconds <= 0) {
    pairwise_config_error("poll_interval_seconds", "supply a positive number of seconds")
  }
  if (!pairwise_number(deadline_seconds) || deadline_seconds <= 0 || deadline_seconds > 30) {
    pairwise_config_error("deadline_seconds", "supply a positive pass deadline of at most 30 seconds")
  }
  max_result_rows <- pairwise_value(max_result_rows, "integer", "max_result_rows")
  if (max_result_rows > 128L) {
    pairwise_config_error("max_result_rows", "supply at most 128 result rows per pass")
  }
  ref <- pairwise_verify_native_batch_reference(reference)
  if (!identical(ref$kind, pairwise_native_batch_routes$openai$kind)) {
    pairwise_config_error("reference", "supply an original OpenAI Responses comparative Batch reference")
  }
  pin <- read_backend_pin()
  keyring <- identical(credential, "keyring")
  if (!keyring) pairwise_require_ordinary_batch(ref)
  pin$backend <- if (keyring) pin$openai_comparative_collection else pin$openai_comparative_ordinary
  backend <- check_installed_backend(executable, pin)
  target <- pairwise_native_batch_target(ref, backend)
  if (!keyring) pairwise_verify_ordinary_batch_route(target$manifest)
  seal <- if (keyring) paste0("--openai-keyring-seal=", ref$source_manifest_sha256)
  args <- c("batch", "collect", target$args, seal,
            "--deadline-seconds", pairwise_encode_json(deadline_seconds),
            "--max-result-rows", as.character(max_result_rows))
  if (!is.null(wait_seconds)) {
    args <- c(args, "--wait", "--wait-seconds", pairwise_encode_json(wait_seconds),
              "--poll-interval-seconds", pairwise_encode_json(poll_interval_seconds))
  }
  key <- if (!keyring) pairwise_batch_openai_key()
  if (!keyring && is.null(key)) {
    stop(errorCondition("Configure the original OPENAI_API_KEY for ordinary Batch collection.",
                        class = "pairwisellm_batch_collection_missing_key"))
  }
  # Allow the CLI to finish publishing its bounded pass and control response.
  process <- run_backend_process(backend$executable, args,
    timeout = (wait_seconds %||% deadline_seconds) + 30,
    openai_key = key, openai_batch_keyring = keyring)
  report <- pairwise_native_batch_control(process, "batch collect", ref, target)
  list(reference = ref, collection_backend = pin$backend, exit_status = process$status,
       status = report$status, run_status = report$run_status, data = report$data)
}

pairwise_native_batch_control <- function(process, command, ref, target) {
  report <- parse_backend_control(process$stdout, command)
  ok <- identical(process$status, 0L) && identical(report$status, "ok") && is.null(report$error)
  partial <- identical(process$status, 3L) && identical(report$status, "partial") &&
    identical(report$error$category, "partial_completion") && identical(report$error$retryable, FALSE)
  if (!(ok || partial)) {
    pairwise_backend_command_error(command, process$status, report$error$category)
  }
  if (!identical(report$run_id, ref$run_id) ||
      !identical(report$data[["source_manifest_sha256"]], ref$source_manifest_sha256) ||
      !identical(pairwise_native_batch_directory(report, ref$store), target$directory)) {
    pairwise_native_batch_error(paste("the original run and seal in the", command, "response"))
  }
  pairwise_verify_native_batch_status(report, target$manifest)
  report
}
