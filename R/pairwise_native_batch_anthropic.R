pairwise_check_anthropic_batch_backend <- function(executable, pin) {
  pairwise_check_batch_backend_identity(executable, pin, "anthropic_comparative_ordinary",
                                        "ordinary Anthropic comparative Batch")$backend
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

pairwise_anthropic_batch_proof <- function(backend, ref, target, version, saved = NULL) {
  fail <- function() pairwise_native_batch_error("the original Anthropic create proof")
  expected <- NULL
  if (!is.null(saved)) {
    if (!is.list(saved) || !backend_json_object(saved) ||
        !pairwise_sha256(saved[["create_proof_sha256"]])) fail()
    expected <- paste0("--expected-create-proof-sha256=", saved$create_proof_sha256)
  }
  report <- pairwise_batch_query(backend, c("batch", "create-proof"),
    c(target$args, paste0("--manifest-sha256=", ref$source_manifest_sha256), expected),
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
  if (!identical(proof$state, "accepted") || !pairwise_sha256(proof$create_proof_sha256) ||
      !backend_json_object(acceptance) ||
      !identical(acceptance$schema_version, 1L) ||
      !pairwise_batch_same(acceptance, ref, c("run_id", "source_manifest_sha256")) ||
      !identical(acceptance$shard_id,
                 unique(vapply(target$status$crosswalk, `[[`, "", "shard_id"))) ||
      !pairwise_sha256(acceptance$submission_id) ||
      !backend_json_object(acceptance$create_receipt) ||
      !identical(acceptance$submission_id, acceptance$create_receipt$instance_id) ||
      (!is.null(saved) && !pairwise_batch_json_same(proof, saved))) fail()
  proof
}
