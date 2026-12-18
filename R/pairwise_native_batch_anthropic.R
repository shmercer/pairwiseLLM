pairwise_anthropic_large_input_role <- "anthropic_comparative_large_input_waves"
pairwise_anthropic_large_retry_role <- "anthropic_comparative_large_input_retry"
pairwise_anthropic_large_retry_wait_role <- "anthropic_comparative_large_input_retry_wait"
pairwise_anthropic_original_640_role <- "anthropic_comparative_original_waves_640"
pairwise_anthropic_original_only_roles <- c(pairwise_anthropic_large_input_role,
                                            pairwise_anthropic_original_640_role)
pairwise_anthropic_large_roles <- c(pairwise_anthropic_original_only_roles,
                                    pairwise_anthropic_large_retry_role)
pairwise_anthropic_expanded_role <- "anthropic_comparative_expanded_waves"
pairwise_anthropic_wave_retry_role <- "anthropic_comparative_wave_retry"
pairwise_anthropic_retry_wave_wait_roles <- c("anthropic_comparative_wave_wait",
                                              "anthropic_comparative_retry_wait",
                                              "anthropic_comparative_retry_wait_274")
pairwise_anthropic_verified_wave_wait_roles <- c(pairwise_anthropic_retry_wave_wait_roles,
                                                 pairwise_anthropic_original_640_role)
pairwise_anthropic_partitioned_retry_roles <- c(pairwise_anthropic_large_retry_role,
                                                 "anthropic_comparative_partitioned_retry",
                                                 "anthropic_comparative_portable_retry",
                                                 pairwise_anthropic_retry_wave_wait_roles)
pairwise_anthropic_wave_retry_roles <- c(pairwise_anthropic_wave_retry_role,
                                        pairwise_anthropic_partitioned_retry_roles)
pairwise_anthropic_retry_roles <- c("anthropic_comparative_expiration_retry",
                                   pairwise_anthropic_wave_retry_roles)
pairwise_anthropic_expanded_roles <- c(pairwise_anthropic_expanded_role,
                                     pairwise_anthropic_original_only_roles,
                                     pairwise_anthropic_wave_retry_roles)
pairwise_anthropic_wave_requests <- c(anthropic_comparative_original_waves = 27L,
                                      anthropic_comparative_expanded_waves = 512L,
                                      anthropic_comparative_large_input_waves = 512L,
                                      anthropic_comparative_original_waves_640 = 640L,
                                      anthropic_comparative_large_input_retry = 512L,
                                      anthropic_comparative_wave_retry = 512L,
                                      anthropic_comparative_partitioned_retry = 512L,
                                      anthropic_comparative_portable_retry = 512L,
                                      anthropic_comparative_wave_wait = 512L,
                                      anthropic_comparative_retry_wait = 512L,
                                      anthropic_comparative_retry_wait_274 = 512L)
pairwise_anthropic_max_jobs <- 32L

pairwise_anthropic_wave_role <- function(backend, pin) {
  if (is.null(backend)) return(NULL)
  for (role in names(pairwise_anthropic_wave_requests)) {
    if (identical(backend, pin[[role]])) return(role)
  }
  NULL
}

pairwise_anthropic_reference_wave_role <- function(ref, pin) {
  if (pairwise_is_anthropic_batch(ref)) pairwise_anthropic_wave_role(ref$backend, pin)
}

pairwise_anthropic_batch_roles <- function(pin, ref = NULL, legacy, allow_large_retry_wait = FALSE) {
  lifecycle <- "anthropic_comparative_lifecycle"
  wave <- pairwise_anthropic_reference_wave_role(ref, pin)
  if (!is.null(wave)) {
    return(c(wave, if (allow_large_retry_wait && identical(wave, pairwise_anthropic_large_retry_role))
      pairwise_anthropic_large_retry_wait_role))
  }
  if (pairwise_is_anthropic_retry_batch(ref, pin)) return("anthropic_comparative_expiration_retry")
  if (identical(ref$backend, pin[[lifecycle]])) return(lifecycle)
  c(legacy, lifecycle, if (is.null(ref)) "anthropic_comparative_expiration_retry")
}

pairwise_is_ordinary_anthropic_batch <- function(ref, pin) {
  pairwise_is_anthropic_batch(ref) &&
    (identical(ref$backend, pin$anthropic_comparative_ordinary) ||
     identical(ref$backend, pin$anthropic_comparative_lifecycle) ||
     pairwise_is_anthropic_retry_batch(ref, pin) ||
     !is.null(pairwise_anthropic_reference_wave_role(ref, pin)))
}

pairwise_is_anthropic_retry_batch <- function(ref, pin) {
  pairwise_is_anthropic_batch(ref) &&
    any(vapply(pin[pairwise_anthropic_retry_roles], identical, logical(1L), ref$backend))
}

pairwise_check_anthropic_batch_backend <- function(executable, pin, ref = NULL,
                                                    allow_legacy_preparation = FALSE,
                                                    role = NULL) {
  roles <- role %||%
    pairwise_anthropic_batch_roles(pin, ref, "anthropic_comparative_ordinary")
  if (allow_legacy_preparation && is.null(ref)) {
    roles <- c(roles, setdiff(names(pairwise_anthropic_wave_requests), pairwise_anthropic_large_retry_role))
  }
  pairwise_check_batch_backend_identity(executable, pin, roles, "ordinary Anthropic comparative Batch",
                                        allow_legacy_preparation = allow_legacy_preparation)
}

#' Recover original Anthropic comparative Batch receipts locally
#'
#' @param reference The original reference from [prepare_pairwise_batch()],
#'   saved outside the execution store before submission.
#' @param executable Installed console from the saved wave, retry or lifecycle pin,
#'   or the earlier `anthropic_comparative_create_proof_recovery` wheel
#'   for compatible saved references. With `NULL`, use the discovery order in
#'   [pairwisellm_backend()]. Verify the wheel digest at installation.
#' @return For an unpartitioned job, the complete accepted create proof, including
#'   `acceptance$create_receipt` and `create_proof_sha256`. For a partitioned
#'   run, including an expanded partition with one job, a list with the
#'   original `reference` and `create_proofs` for accepted
#'   jobs in sealed order. Each proof names its original shard. Use
#'   [pairwise_batch_status()] for the state of each job.
#' @details Use this after losing a submit reply for an original ordinary
#'   Anthropic Messages comparative Batch. The verified installed console
#'   reads the original run, preparation seal, shard and committed receipt
#'   using `batch create-proof`. Recovery can succeed before local Batch
#'   status shows an accepted job. The operation is read-only and runs
#'   offline with credentials excluded from the child environment.
#'   An unaccepted job has a state and no proof. Recovery requires at least one
#'   verified accepted receipt, and mismatched evidence raises an error.
#'
#'   With an earlier Anthropic pin, supply the returned proof as `create_proof`
#'   to [collect_pairwise_batch()]
#'   with the same console, original reference and schedule, and
#'   `credential = "ordinary"`. Collection is a separate operation that
#'   needs the original credential. A collection response is attributable
#'   to the recovered receipt when it echoes the verified proof digest. On a
#'   partitioned run, collection verifies the original receipts internally.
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
  shards <- ref[["original_shards"]]
  if (!is.null(shards)) {
    proofs <- lapply(shards, function(shard_id) {
      pairwise_anthropic_batch_proof(checked$backend, ref, checked$pin$create_proof_version,
                                    shard_id = shard_id)
    })
    accepted <- Filter(Negate(is.null), proofs)
    if (!length(accepted)) pairwise_native_batch_error("an accepted original Anthropic create proof")
    return(list(reference = ref, create_proofs = accepted))
  }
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

pairwise_verify_anthropic_batch_scope <- function(manifest, wave_role = NULL) {
  partition <- manifest[["ordinary_partition"]]
  if (!is.null(wave_role) && !identical(manifest$capture, "full") &&
      (!is.null(partition) || !identical(wave_role, pairwise_anthropic_wave_retry_role))) {
    pairwise_native_batch_error("the full-capture Anthropic preparation")
  }
  large_retry <- identical(wave_role, pairwise_anthropic_large_retry_role)
  original_640 <- identical(wave_role, pairwise_anthropic_original_640_role)
  if ((large_retry || original_640) && is.null(partition)) {
    pairwise_native_batch_error("the sealed large-input Anthropic job partition")
  }
  if (!is.null(partition)) {
    expanded <- !is.null(wave_role) && wave_role %in% pairwise_anthropic_expanded_roles
    fields <- c("schema_version", "max_requests", "max_input_bytes",
                if (expanded) "max_result_source_bytes")
    min_jobs <- if (expanded) 1L else 2L
    max_input <- if (isTRUE(wave_role %in% pairwise_anthropic_large_roles)) {
      33554432L
    } else if (expanded) 4194304L else 100000L
    fail <- function() pairwise_native_batch_error("the sealed ordinary Anthropic job partition")
    if (is.null(wave_role) || !backend_json_object(partition) ||
        !setequal(names(partition), fields) || !identical(partition$schema_version, 1L) ||
        !all(vapply(partition, pairwise_batch_count, logical(1L))) ||
        partition$max_requests < 1L ||
        partition$max_requests > pairwise_anthropic_wave_requests[[wave_role]] ||
        partition$max_input_bytes < 1L || partition$max_input_bytes > max_input ||
        (large_retry && partition$max_input_bytes <= 4194304L) ||
        manifest$batch_shard_count < min_jobs ||
        manifest$batch_shard_count > pairwise_anthropic_max_jobs ||
        manifest$batch_member_count < manifest$batch_shard_count ||
        manifest$batch_member_count > manifest$batch_shard_count * partition$max_requests) fail()
    max_result_source <- if (original_640) 41943040L else 33554432L
    if (expanded && (partition$max_result_source_bytes < partition$max_requests * 65536L ||
                     partition$max_result_source_bytes > max_result_source)) fail()
    return(invisible(NULL))
  }
  if (!identical(manifest$batch_shard_count, 1L) ||
      manifest$batch_member_count < 1L || manifest$batch_member_count > 27L) {
    pairwise_config_error("reference", "use one original Anthropic Messages shard with 1 to 27 comparisons")
  }
}

# Resolve the public run-relative manifest without trusting the R receipt
# to identify the provider or envelope and without opening the backend registry.
pairwise_batch_preverify_source <- function(store, run_id, seal, pin, ref = NULL) {
  directory <- pairwise_batch_run_directory(store, run_id)
  manifest <- pairwise_batch_source_manifest(directory, run_id, seal,
    seal_mismatch = function() pairwise_batch_import_error("audit cut and preparation seal"))$manifest
  partition <- manifest[["ordinary_partition"]]
  above_legacy_bound <- function(field, limit) {
    value <- if (backend_json_object(partition)) partition[[field]]
    pairwise_batch_count(value) && value > limit
  }
  wave_role <- pairwise_anthropic_reference_wave_role(ref, pin)
  original_640 <- identical(wave_role, pairwise_anthropic_original_640_role)
  extended_seal <- above_legacy_bound("max_requests", 512L) ||
    above_legacy_bound("max_result_source_bytes", 33554432L)
  large_input <- (identical(manifest[["generation"]][["provider"]], "anthropic") &&
                    (above_legacy_bound("max_input_bytes", 4194304L) ||
                     extended_seal)) ||
    isTRUE(wave_role %in% pairwise_anthropic_large_roles)
  if (large_input) {
    if (!isTRUE(wave_role %in% pairwise_anthropic_large_roles) ||
        !identical(ref[["run_id"]], run_id) || !identical(ref[["source_manifest_sha256"]], seal)) {
      build <- if (extended_seal || original_640) "#280" else "#276"
      pairwise_native_batch_error(paste("the saved JudgmentLLM", build, "original-wave reference"))
    }
    pairwise_verify_native_batch_manifest(manifest, ref$kind)
    pairwise_verify_anthropic_batch_scope(manifest, wave_role)
  }
  list(run_directory = directory, manifest = manifest, large_input = large_input,
       large_retry = identical(wave_role, pairwise_anthropic_large_retry_role),
       original_640 = original_640)
}

pairwise_require_registered_large_retry <- function(target, argument) {
  if (!identical(target$status$data$batch$jobs, target$manifest$batch_shard_count + 1L)) {
    pairwise_config_error(argument, paste(
      "Use a saved run with one registered Anthropic follow-up job.",
      "To register a selection, call retry_pairwise_batch() with #276 and omit wait_seconds."))
  }
}

pairwise_verify_anthropic_original_cut <- function(audit, manifest) {
  pairwise_verify_original_cut(audit, manifest, "Anthropic")
}

pairwise_verify_anthropic_cut_scope <- function(audit, manifest, include_retries) {
  if (!include_retries) return(pairwise_verify_anthropic_original_cut(audit, manifest))
  files <- c("jobs.jsonl", "members.jsonl")
  counts <- c(manifest$batch_shard_count, manifest$batch_member_count)
  for (i in seq_along(files)) {
    entries <- Filter(function(x) identical(x[["name"]], files[[i]]), audit$files)
    if (length(entries) != 1L || !pairwise_batch_count(entries[[1L]][["rows"]]) ||
        entries[[1L]][["rows"]] <= counts[[i]]) {
      pairwise_batch_import_error("cumulative Anthropic jobs and members")
    }
  }
}

pairwise_anthropic_batch_schedule <- function(pairs, ref) {
  if (is.null(pairs)) pairwise_config_error("pairs", "supply the original Anthropic Batch schedule")
  schedule <- pairwise_batch_schedule(pairs)
  commitment <- pairwise_batch_schedule_commitment(schedule)
  if (!identical(commitment$sha256, ref$schedule_sha256)) pairwise_batch_schedule_error("batch_native")
  schedule
}

pairwise_anthropic_batch_proof <- function(backend, ref, version, target = NULL, saved = NULL,
                                          shard_id = NULL) {
  fail <- function() pairwise_native_batch_error("the original Anthropic create proof")
  expected <- NULL
  if (!is.null(saved)) {
    if (!is.list(saved) || !backend_json_object(saved) ||
        !pairwise_sha256(saved[["create_proof_sha256"]])) fail()
    expected <- saved$create_proof_sha256
  }
  report <- pairwise_batch_query(backend, c("batch", "create-proof"),
    c(pairwise_native_batch_args(ref), paste0("--manifest-sha256=", ref$source_manifest_sha256),
      if (!is.null(shard_id)) paste0("--shard-id=", shard_id),
      if (!is.null(expected)) paste0("--expected-create-proof-sha256=", expected)),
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
      (!is.null(shard_id) && !identical(acceptance$shard_id, shard_id)) ||
      (!is.null(expected) && !identical(proof$create_proof_sha256, expected)) ||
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

pairwise_anthropic_wave_progress <- function(data) {
  states <- vapply(data[["original_jobs"]], `[[`, "", "state")
  message(sprintf(paste("Anthropic Batch: %d prepared jobs, %d with verified create receipts,",
                        "%d waiting for capacity, %d uncertain, %d members without a local result."),
    data$batch$jobs, if (length(states)) sum(states == "accepted") else data$batch$accepted_jobs,
    sum(states == "capacity_waiting"), sum(states == "acceptance_uncertain"), data$batch$missing_members))
}
