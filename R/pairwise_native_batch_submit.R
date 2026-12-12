#' Submit or recover an ordinary native comparative Batch job
#'
#' @param reference The original reference from [prepare_pairwise_batch()],
#'   retained outside the store with the original R schedule.
#' @param executable Installed console from the `openai_comparative_ordinary`,
#'   `anthropic_comparative_lifecycle` or earlier `anthropic_comparative_ordinary`
#'   wheel in the package compatibility record. With `NULL`, use the discovery
#'   order in [pairwisellm_backend()].
#'   Verify the wheel digest at installation.
#' @param pairs The original scientific schedule, required for Anthropic
#'   Messages. Its row order, occurrence IDs, presentation and lineage must
#'   match the saved preparation.
#' @return A list with the original `reference`, verified `submission_backend`
#'   pin, integer `exit_status`, `status` (`"ok"` or `"partial"`), `run_status`,
#'   and public Batch status `data`. Success includes `data$create_receipt`
#'   for the original accepted job. Anthropic also returns `data$create_proof`
#'   with the complete receipt and its commitment. Save it with the original
#'   reference and schedule. Exit 3 preserves an unresolved outcome.
#' @details This explicitly invokes the installed `batch submit` once on
#'   Linux for an original single-shard OpenAI Responses preparation with
#'   `"gpt-6-luna"` or `"gpt-6.1-terra"`, or for a bounded Anthropic Messages
#'   preparation with `"claude-haiku-5-5"` or `"claude-sonnet-5-5"`.
#'   See [prepare_pairwise_batch()] for the admitted study settings. Keep
#'   the original store, RunSpec and source files in place for the first send.
#'   The selected console must report the reviewed installed build fingerprint.
#'   Use the same install for preparation, submission or recovery, collection
#'   and scientific import. Earlier supported references can be reopened directly.
#'
#'   Set `OPENAI_API_KEY` or the workspace-scoped `ANTHROPIC_API_KEY` in the
#'   invoking environment for the first send. The launcher passes the selected
#'   key only to the submitting CLI child. JudgmentLLM journals the create,
#'   verifies the original receipt and controls whether a first send is allowed.
#'
#'   To recover after a partial or interrupted response, start with the
#'   original reference in a fresh R session with the route's key unset.
#'   Call this function to recover a retained original receipt, including one
#'   written before local projection. JudgmentLLM recovers that receipt
#'   without credential lookup or provider requests. A consumed send with
#'   unclear acceptance and no verified original receipt stays unresolved.
#'   The R wrapper makes one submit call. For Anthropic it uses the local
#'   read-only proof to check for and verify the original receipt.
#'   For Anthropic, [recover_pairwise_batch_receipt()] provides a dedicated
#'   read-only recovery entry point after a lost submit reply.
#'
#'   Use [pairwise_batch_status()] for local status and
#'   [collect_pairwise_batch()] with `credential = "ordinary"` and the
#'   original credential to collect. For Anthropic, supply the same schedule
#'   and saved create proof to collection. Use [import_pairwise_batch_results()]
#'   with the original schedule and selected result cut to admit scientific evidence.
#' @seealso [prepare_pairwise_batch()], [pairwise_batch_status()]
#' @family native comparative Batch
#' @export
submit_pairwise_batch <- function(reference, executable = NULL, pairs = NULL) {
  ref <- pairwise_verify_native_batch_reference(reference)
  anthropic <- pairwise_is_anthropic_batch(ref)
  pin <- read_backend_pin()
  if (anthropic) {
    schedule <- pairwise_anthropic_batch_schedule(pairs, ref)
    checked <- pairwise_check_anthropic_batch_backend(executable, pin, ref)
    chosen <- checked$pin
    backend <- checked$backend
  } else {
    pairwise_require_ordinary_batch(ref)
    chosen <- pin$openai_comparative_ordinary
    backend <- pairwise_check_ordinary_batch_backend(executable, pin)
  }
  target <- pairwise_native_batch_target(ref, backend)
  if (anthropic) {
    pairwise_verify_anthropic_batch_scope(target$manifest)
    pairwise_batch_verify_schedule(target$manifest, schedule)
    original <- pairwise_anthropic_batch_proof(backend, ref, chosen$create_proof_version, target)
  } else pairwise_verify_ordinary_batch_route(target$manifest)
  key_name <- if (anthropic) "ANTHROPIC_API_KEY" else "OPENAI_API_KEY"
  command <- "batch submit"
  lost <- function(e) {
    stop(errorCondition(
      paste("The Batch submit response is unavailable.",
            if (anthropic && !is.null(pin$anthropic_comparative_create_proof_recovery))
              "For local recovery, use recover_pairwise_batch_receipt() with the original reference."
            else sprintf("Use the original reference and unset %s for local receipt recovery.", key_name)),
      class = "pairwisellm_batch_submit_response_lost", reference = ref
    ))
  }
  args <- c("batch", "submit", target$args)
  process <- tryCatch(
    if (anthropic) {
      key <- if (is.null(original)) pairwise_batch_key(key_name)
      run_backend_process(backend$executable, args, timeout = 60, anthropic_key = key)
    } else run_backend_process(backend$executable, args,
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
    if (anthropic) {
      proof <- pairwise_anthropic_batch_proof(backend, ref, chosen$create_proof_version, target, original)
      if (is.null(proof) || !pairwise_batch_json_same(receipt, proof$acceptance$create_receipt)) {
        pairwise_native_batch_error("the original accepted create receipt against its proof")
      }
      report$data$create_proof <- proof
    }
  }
  list(reference = ref, submission_backend = chosen, exit_status = process$status,
       status = report$status, run_status = report$run_status, data = report$data)
}

pairwise_check_ordinary_batch_backend <- function(executable, pin) {
  pairwise_check_batch_backend_identity(executable, pin, "openai_comparative_ordinary",
                                        "ordinary comparative Batch")$backend
}

pairwise_check_batch_backend_identity <- function(executable, pin, role, purpose,
                                                   allow_legacy_preparation = FALSE) {
  pairwise_check_backend_identity(executable, pin, role, purpose, "pairwisellm_batch_backend",
                                   allow_legacy_preparation = allow_legacy_preparation)
}

pairwise_batch_openai_key <- function() pairwise_batch_key("OPENAI_API_KEY")

pairwise_batch_key <- function(name) {
  key <- Sys.getenv(name)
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
