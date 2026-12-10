#' Submit or recover an ordinary OpenAI comparative Batch job
#'
#' @param reference The original reference from [prepare_pairwise_batch()],
#'   retained outside the store with the original R schedule.
#' @param executable Installed console from the `openai_comparative_ordinary`
#'   wheel in the package compatibility record. With `NULL`, use the discovery
#'   order in [pairwisellm_backend()]. Verify the wheel digest at installation.
#' @return A list with the original `reference`, verified `submission_backend`
#'   pin, integer `exit_status`, `status` (`"ok"` or `"partial"`), `run_status`,
#'   and public Batch status `data`. Success includes `data$create_receipt`
#'   for the original accepted job. Exit 3 preserves an unresolved outcome.
#' @details This explicitly invokes the installed `batch submit` once on
#'   Linux for an original single-shard OpenAI Responses preparation with
#'   `"gpt-6-luna"` or `"gpt-6.1-terra"`.
#'   The #39 study preparation uses independent forced choices, native
#'   winner output, cache off and an explicit 2,048-token output cap. Keep
#'   the original store, RunSpec and source files in place for the first send.
#'   The selected console must report the reviewed installed build fingerprint.
#'   Use the same install for preparation, submission or recovery, collection
#'   and scientific import. Earlier supported references can be reopened directly.
#'
#'   Set `OPENAI_API_KEY` in the invoking environment for the first send.
#'   The launcher passes it only to the submitting CLI child. This works in
#'   noninteractive scripts. JudgmentLLM journals the upload and create,
#'   verifies the original receipt, and controls whether a first send is allowed.
#'
#'   To recover after a partial or interrupted response, start with the
#'   original reference in a fresh R session with `OPENAI_API_KEY` unset.
#'   Call this function to recover a retained original receipt, including one
#'   written before local projection. JudgmentLLM recovers that receipt
#'   without credential lookup or provider requests. A consumed send with
#'   unclear acceptance and no verified original receipt stays unresolved.
#'   The R wrapper makes a single CLI call for submission or receipt recovery.
#'
#'   Use [pairwise_batch_status()] for local status and
#'   [collect_pairwise_batch()] with `credential = "ordinary"` and the
#'   original credential to collect. Use [import_pairwise_batch_results()]
#'   with the original R schedule and `backend_pin = "openai_comparative_ordinary"`
#'   to admit scientific results.
#' @seealso [prepare_pairwise_batch()], [pairwise_batch_status()]
#' @family native comparative Batch
#' @export
submit_pairwise_batch <- function(reference, executable = NULL) {
  ref <- pairwise_verify_native_batch_reference(reference)
  pairwise_require_ordinary_batch(ref)
  pin <- read_backend_pin()
  backend <- pairwise_check_ordinary_batch_backend(executable, pin)
  target <- pairwise_native_batch_target(ref, backend)
  pairwise_verify_ordinary_batch_route(target$manifest)
  command <- "batch submit"
  lost <- function(e) {
    stop(errorCondition(
      paste("The Batch submit response is unavailable.",
            "Use the original reference and unset OPENAI_API_KEY for local receipt recovery."),
      class = "pairwisellm_batch_submit_response_lost", reference = ref
    ))
  }
  process <- tryCatch(
    run_backend_process(backend$executable, c("batch", "submit", target$args),
                        timeout = 60, openai_key = pairwise_batch_openai_key()),
    pairwisellm_backend_process_error = lost
  )
  report <- tryCatch(pairwise_native_batch_control(process, command, ref, target),
                     pairwisellm_invalid_backend_control = lost)
  receipt <- report$data[["create_receipt"]]
  if (identical(report$status, "ok") || !is.null(receipt)) {
    if (!backend_json_object(receipt) ||
        !pairwise_sha256(receipt[["instance_id"]]) || !pairwise_sha256(receipt[["intent_sha256"]]) ||
        !identical(receipt[["outcome"]], "accepted") || !pairwise_id(receipt[["remote_id"]]) ||
        !is.null(receipt[["fence"]]) || !identical(report$data$batch$accepted_jobs, 1L)) {
      pairwise_native_batch_error("the original accepted create receipt")
    }
  }
  list(reference = ref, submission_backend = pin$openai_comparative_ordinary, exit_status = process$status,
       status = report$status, run_status = report$run_status, data = report$data)
}

pairwise_check_ordinary_batch_backend <- function(executable, pin) {
  pairwise_check_batch_backend_identity(executable, pin, "openai_comparative_ordinary",
                                        "ordinary comparative Batch")$backend
}

pairwise_check_batch_backend_identity <- function(executable, pin, role, purpose) {
  pin$backend <- expected <- pin[[role]]
  backend <- check_installed_backend(executable, pin)
  command <- "installed-identity"
  report <- tryCatch({
    result <- run_backend_process(backend$executable, c(command, "--json"),
                                  timeout = 5, max_output_bytes = 4096L)
    if (identical(result$status, 0L)) parse_backend_control(result$stdout, command)
  }, pairwisellm_backend_process_error = function(e) NULL,
     pairwisellm_invalid_backend_control = function(e) NULL,
     pairwisellm_unsupported_backend_schema = function(e) NULL)
  reinstall <- paste0("Install the reviewed ", role, " wheel ",
                      "from judgmentllm-compatibility.json and select its console ",
                      "with `executable` or the pairwisellm.backend option.")
  data <- report$data
  if (!identical(report$status, "ok") || !is.null(report$error) ||
      !is.null(report$run_id) || !is.null(report$run_status) || length(report$artifacts) ||
      !identical(data[["installed_identity_version"]], expected$installed_identity_version) ||
      !identical(data[["package_version"]], backend$version) ||
      !pairwise_sha256(data[["package_payload_sha256"]])) {
    stop(errorCondition(
      paste0("Could not verify the installed JudgmentLLM build for ", purpose, ". ", reinstall),
      class = "pairwisellm_batch_backend_identity_unavailable"
    ))
  }
  observed <- data[["package_payload_sha256"]]
  if (!identical(observed, expected$package_payload_sha256)) {
    stop(errorCondition(
      sprintf("Wrong JudgmentLLM build for %s at version %s. %s", purpose, backend$version, reinstall),
      class = "pairwisellm_batch_backend_build_mismatch", package_version = backend$version,
      expected_payload_sha256 = expected$package_payload_sha256, observed_payload_sha256 = observed
    ))
  }
  list(backend = backend, identity = data)
}

pairwise_batch_openai_key <- function() {
  key <- Sys.getenv("OPENAI_API_KEY")
  if (nzchar(trimws(key))) key
}

pairwise_require_ordinary_batch <- function(ref) {
  if (!identical(Sys.info()[["sysname"]], "Linux") ||
      !identical(ref$kind, pairwise_native_batch_routes$openai$kind)) {
    pairwise_config_error("reference", "use the original OpenAI Responses comparative Batch preparation on Linux")
  }
}

pairwise_ordinary_batch_models <- c("gpt-6-luna", "gpt-6.1-terra")

pairwise_verify_ordinary_batch_route <- function(manifest) {
  if (!manifest$generation$model %in% pairwise_ordinary_batch_models ||
      !identical(manifest$batch_shard_count, 1L)) {
    pairwise_config_error("reference",
      "use a single-shard OpenAI Responses comparative Batch preparation for gpt-6-luna or gpt-6.1-terra")
  }
}
