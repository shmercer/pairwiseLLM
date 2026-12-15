pairwise_anthropic_batch_roles <- function(pin, ref = NULL, legacy) {
  retry <- "anthropic_comparative_expiration_retry"
  lifecycle <- "anthropic_comparative_lifecycle"
  if (pairwise_is_anthropic_retry_batch(ref, pin)) return(retry)
  if (identical(ref$backend, pin[[lifecycle]])) return(lifecycle)
  c(legacy, lifecycle, if (is.null(ref)) retry)
}

pairwise_is_ordinary_anthropic_batch <- function(ref, pin) {
  pairwise_is_anthropic_batch(ref) &&
    (identical(ref$backend, pin$anthropic_comparative_ordinary) ||
     identical(ref$backend, pin$anthropic_comparative_lifecycle) ||
     pairwise_is_anthropic_retry_batch(ref, pin))
}

pairwise_is_anthropic_retry_batch <- function(ref, pin) {
  pairwise_is_anthropic_batch(ref) &&
    identical(ref$backend, pin$anthropic_comparative_expiration_retry)
}

pairwise_check_anthropic_batch_backend <- function(executable, pin, ref = NULL,
                                                    allow_legacy_preparation = FALSE,
                                                    retry = FALSE) {
  roles <- if (retry) "anthropic_comparative_expiration_retry" else
    pairwise_anthropic_batch_roles(pin, ref, "anthropic_comparative_ordinary")
  pairwise_check_batch_backend_identity(executable, pin, roles, "ordinary Anthropic comparative Batch",
                                        allow_legacy_preparation = allow_legacy_preparation)
}

#' Recover the original Anthropic comparative Batch receipt locally
#'
#' @param reference The original reference from [prepare_pairwise_batch()],
#'   saved outside the execution store before submission.
#' @param executable Installed console from the saved retry or lifecycle pin,
#'   or the earlier `anthropic_comparative_create_proof_recovery` wheel
#'   for compatible saved references. With `NULL`, use the discovery order in
#'   [pairwisellm_backend()]. Verify the wheel digest at installation.
#' @return The complete accepted create proof, including
#'   `acceptance$create_receipt` and `create_proof_sha256`. Save the proof with
#'   the original reference and schedule.
#' @details Use this after losing a submit reply for an original ordinary
#'   Anthropic Messages comparative Batch. The verified installed console
#'   reads the original run, preparation seal, shard and committed receipt
#'   using `batch create-proof`. Recovery can succeed before local Batch
#'   status shows an accepted job. The operation is read-only and runs
#'   offline with credentials excluded from the child environment.
#'   Unresolved, mismatched or missing evidence raises an error.
#'
#'   Supply the returned proof as `create_proof` to [collect_pairwise_batch()]
#'   with the same console, original reference and schedule, and
#'   `credential = "ordinary"`. Collection is a separate operation that
#'   needs the original credential. A collection response is attributable
#'   to the recovered receipt when it echoes the verified proof digest.
#' @seealso [prepare_pairwise_batch()], [pairwise_batch_status()]
#' @family native comparative Batch
#' @export
recover_pairwise_batch_receipt <- function(reference, executable = NULL) {
  ref <- pairwise_verify_native_batch_reference(reference)
  if (!pairwise_is_anthropic_batch(ref)) {
    pairwise_config_error("reference", "supply an original Anthropic Messages comparative Batch reference")
  }
  pin <- read_backend_pin()
  legacy <- "anthropic_comparative_create_proof_recovery"
  roles <- pairwise_anthropic_batch_roles(pin, ref, if (!is.null(pin[[legacy]])) legacy)
  if (!length(roles)) {
    stop(errorCondition(
      "Local Anthropic Batch receipt recovery requires a reviewed JudgmentLLM pin.",
      class = "pairwisellm_batch_recovery_backend_unavailable"
    ))
  }
  checked <- pairwise_check_batch_backend_identity(executable, pin, roles,
                                                     "local Anthropic Batch receipt recovery")
  proof <- pairwise_anthropic_batch_proof(checked$backend, ref, checked$pin$create_proof_version)
  if (is.null(proof)) pairwise_native_batch_error("an accepted original Anthropic create proof")
  proof
}

pairwise_is_anthropic_batch <- function(ref) {
  identical(ref$kind, pairwise_native_batch_routes$anthropic$kind)
}

pairwise_anthropic_batch_settings <- function(settings) {
  if (!is.list(settings) || !backend_json_object(settings) ||
      !all(names(settings) %in% c("max_output_tokens", "reasoning"))) return(FALSE)
  cap <- settings[["max_output_tokens"]]
  reasoning <- settings[["reasoning"]]
  pairwise_batch_count(cap) && cap >= 1L && cap <= 2048L &&
    (is.null(reasoning) ||
     (is.list(reasoning) && backend_json_object(reasoning) && all(names(reasoning) %in% c("effort", "mode")) &&
      (is.null(reasoning[["effort"]]) ||
       (pairwise_string(reasoning[["effort"]]) &&
        reasoning[["effort"]] %in% c("low", "medium", "high", "xhigh", "max"))) &&
      (is.null(reasoning[["mode"]]) || identical(reasoning[["mode"]], "adaptive"))))
}

pairwise_verify_anthropic_batch_scope <- function(manifest) {
  if (!identical(manifest$batch_shard_count, 1L) ||
      manifest$batch_member_count < 1L || manifest$batch_member_count > 27L) {
    pairwise_config_error("reference", "use one original Anthropic Messages shard with 1 to 27 comparisons")
  }
}

pairwise_anthropic_batch_schedule <- function(pairs, ref) {
  if (is.null(pairs)) pairwise_config_error("pairs", "supply the original Anthropic Batch schedule")
  schedule <- pairwise_batch_schedule(pairs)
  commitment <- pairwise_batch_schedule_commitment(schedule)
  if (!identical(commitment$sha256, ref$schedule_sha256)) pairwise_batch_schedule_error("batch_native")
  schedule
}

pairwise_anthropic_batch_proof <- function(backend, ref, version, target = NULL, saved = NULL) {
  fail <- function() pairwise_native_batch_error("the original Anthropic create proof")
  expected <- NULL
  if (!is.null(saved)) {
    if (!is.list(saved) || !backend_json_object(saved) ||
        !pairwise_sha256(saved[["create_proof_sha256"]])) fail()
    expected <- paste0("--expected-create-proof-sha256=", saved$create_proof_sha256)
  }
  report <- pairwise_batch_query(backend, c("batch", "create-proof"),
    c(pairwise_native_batch_args(ref), paste0("--manifest-sha256=", ref$source_manifest_sha256), expected),
    ref$run_id, pairwise_native_batch_error)
  proof <- report$data
  if (!is.null(report$run_status) || length(report$artifacts) ||
      !setequal(names(proof), c("proof_version", "source_manifest_sha256", "state",
                               "acceptance", "create_proof_sha256")) ||
      !identical(proof$proof_version, version) ||
      !identical(proof$source_manifest_sha256, ref$source_manifest_sha256)) fail()
  if (identical(proof$state, "unresolved") && is.null(proof$acceptance) &&
      is.null(proof$create_proof_sha256) && is.null(saved)) return(NULL)
  acceptance <- proof$acceptance
  receipt <- if (is.list(acceptance)) acceptance[["create_receipt"]]
  if (!is.null(target)) {
    original <- Filter(function(link) identical(link$attempt_number, 1L), target$status$crosswalk)
    original_shards <- unique(vapply(original, `[[`, "", "shard_id"))
  }
  if (!identical(proof$state, "accepted") || !pairwise_sha256(proof$create_proof_sha256) ||
      !is.list(acceptance) || !backend_json_object(acceptance) ||
      !setequal(names(acceptance), c("schema_version", "run_id", "source_manifest_sha256",
                                    "shard_id", "submission_id", "create_receipt")) ||
      !identical(acceptance$schema_version, 1L) ||
      !pairwise_batch_same(acceptance, ref, c("run_id", "source_manifest_sha256")) ||
      !pairwise_id(acceptance$shard_id) ||
      (!is.null(target) && !identical(acceptance$shard_id, original_shards)) ||
      !is.list(receipt) || !backend_json_object(receipt) ||
      !setequal(names(receipt), c("schema_version", "instance_id", "intent_sha256", "outcome",
                                "remote_id", "fence", "created_at", "expires_at")) ||
      !identical(receipt$schema_version, 1L) || !pairwise_sha256(receipt$instance_id) ||
      !identical(acceptance$submission_id, receipt$instance_id) ||
      !pairwise_sha256(receipt$intent_sha256) || !identical(receipt$outcome, "accepted") ||
      !pairwise_id(receipt$remote_id) || !is.null(receipt$fence) ||
      !pairwise_id(receipt$created_at) || !pairwise_id(receipt$expires_at) ||
      (!is.null(saved) && !pairwise_batch_json_same(proof, saved))) fail()
  proof
}
