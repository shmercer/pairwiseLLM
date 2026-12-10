#' Collect an original OpenAI Responses comparative Batch job
#'
#' @param reference The original reference from [prepare_pairwise_batch()],
#'   retained outside the store with the original R schedule.
#' @param executable Path to the installed JudgmentLLM console from the
#'   package compatibility record. Use `openai_comparative_ordinary` for
#'   ordinary collection, `openai_comparative_collection` for sealed collection
#'   or `openai_comparative_progress` for sealed POSIX collection with progress.
#'   With `NULL`, use the discovery order in [pairwisellm_backend()].
#' @param wait_seconds Optional finite overall wait in seconds, greater than
#'   zero and at most 86,400. With `NULL`, collect in one pass.
#' @param poll_interval_seconds Positive polling interval in seconds for an
#'   overall wait. JudgmentLLM uses a minimum interval of 30 seconds.
#' @param deadline_seconds Positive time limit per pass in seconds, at most 30.
#' @param max_result_rows Maximum result rows per pass, an integer from 1 to 128.
#' @param credential Use `"keyring"` (the default) for historical sealed jobs
#'   or `"ordinary"` for jobs from [submit_pairwise_batch()].
#' @param progress A logical scalar or `NULL` (default). `NULL` shows progress
#'   in interactive POSIX R sessions with a capable console. Use `FALSE` for
#'   quiet collection or `TRUE` to request progress in interactive R or in a
#'   script. `TRUE` requires POSIX and a console advertising `--progress-jsonl`.
#' @return A list with the original `reference`, `collection_backend`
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
#'   Verify the wheel digest when provisioning the executable. Ordinary
#'   collection checks the selected console's installed build fingerprint
#'   in both quiet and progress modes.
#'
#'   A bounded wait polls the original job. A one-pass call collects ready
#'   sources. Progress appears as R messages with elapsed time and available
#'   local counts. During a wait, JudgmentLLM can report at most once per
#'   10 seconds between start and completion. Poll intervals and wait limits
#'   control collection independently of reporting. Progress frames are
#'   best effort. The terminal JSON and exit status determine the result,
#'   including when exit 3 has zero missing local members or exit 0 includes
#'   terminal failures. Keep the original reference after pending work or interruption
#'   and call again using that reference. Use [pairwise_batch_status()] for
#'   local inspection and [import_pairwise_batch_results()] with the original
#'   schedule to read a verified cut, including after a partial exit.
#' @seealso [pairwise_batch_status()], [import_pairwise_batch_results()]
#' @family native comparative Batch
#' @export
collect_pairwise_batch <- function(reference, executable = NULL, wait_seconds = NULL,
                                   poll_interval_seconds = 30, deadline_seconds = 30,
                                   max_result_rows = 128L, credential = c("keyring", "ordinary"),
                                   progress = NULL) {
  credential <- match.arg(credential)
  if (!is.null(progress)) progress <- pairwise_value(progress, "logical", "progress")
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
  backend <- if (keyring) check_installed_backend(executable, pin) else
    pairwise_check_ordinary_batch_backend(executable, pin)
  stream <- pairwise_batch_progress_enabled(progress, backend$executable)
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
  if (stream) args <- c(args, "--progress-jsonl")
  key <- if (!keyring) pairwise_batch_openai_key()
  if (!keyring && is.null(key)) {
    stop(errorCondition("Configure the original OPENAI_API_KEY for ordinary Batch collection.",
                        class = "pairwisellm_batch_collection_missing_key"))
  }
  # Allow the CLI to finish publishing its bounded pass and control response.
  process <- run_backend_process(backend$executable, args,
    timeout = (wait_seconds %||% deadline_seconds) + 30,
    openai_key = key, openai_batch_keyring = keyring,
    stderr_callback = if (stream) pairwise_batch_progress_reader())
  report <- pairwise_native_batch_control(process, "batch collect", ref, target)
  list(reference = ref,
       collection_backend = if (keyring && stream) pin$openai_comparative_progress else pin$backend,
       exit_status = process$status,
       status = report$status, run_status = report$run_status, data = report$data)
}

pairwise_batch_progress_enabled <- function(progress, executable) {
  if (identical(progress, FALSE) || (is.null(progress) && !interactive())) return(FALSE)
  if (.Platform$OS.type == "unix") {
    help <- tryCatch(run_backend_process(executable, c("batch", "collect", "--help"), timeout = 5),
                     pairwisellm_backend_process_error = function(e) NULL)
    if (identical(help$status, 0L) &&
        grepl("(^|[[:space:]])--progress-jsonl([[:space:]]|$)", help$stdout, perl = TRUE)) {
      return(TRUE)
    }
  }
  if (isTRUE(progress)) {
    stop(errorCondition(
      paste("Batch progress requires POSIX and a JudgmentLLM console with --progress-jsonl.",
            "Use the reviewed progress-capable wheel for the selected route or set progress = FALSE."),
      class = "pairwisellm_batch_progress_unavailable"
    ))
  }
  FALSE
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
