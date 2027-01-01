pairwise_storage_size <- function(bytes) {
  if (bytes >= 1e9) return(sprintf("%.2f GB", bytes / 1e9))
  if (bytes >= 1e6) return(sprintf("%.2f MB", bytes / 1e6))
  sprintf("%.0f bytes", bytes)
}

pairwise_storage_advisory <- function(estimate) {
  if (is.list(estimate) && identical(estimate$storage_estimate_version, 1L) &&
      isTRUE(estimate$forecast_shortage) && pairwise_batch_count(estimate$available_bytes) &&
      pairwise_batch_count(estimate$estimated_peak_additional_bytes)) {
    message(sprintf(
      paste("Estimated peak additional storage is %s with %s available.",
            "Free space before collection or publication if needed."),
      pairwise_storage_size(estimate$estimated_peak_additional_bytes),
      pairwise_storage_size(estimate$available_bytes)
    ))
  }
}

pairwise_storage_guidance <- function(failure) {
  if (!is.list(failure) || !pairwise_string(failure$phase) ||
      !pairwise_string(failure$location)) return(NULL)
  available <- if (pairwise_batch_count(failure$available_bytes)) {
    sprintf(" %s available.", pairwise_storage_size(failure$available_bytes))
  } else ""
  paste0("Storage stopped while ", failure$phase, " at ", failure$location,
         ".", available, " Free space and continue with the original saved run.")
}

pairwise_storage_identity_guidance <- function(identity) {
  if (!backend_json_object(identity) || !setequal(names(identity), c("schema_version", "code")) ||
      !identical(identity$schema_version, 1L) || !pairwise_string(identity$code)) return(NULL)
  lead <- switch(identity$code,
    original_storage_unavailable = "Original managed storage is unavailable or its identity could not be read.",
    original_storage_legacy_binding = "The older APFS binding could not verify the original managed storage.",
    original_storage_changed = "The original managed storage or its authority files could not be verified.",
    original_executor_lock_changed = "The original managed executor lock could not be verified.")
  if (!is.null(lead)) paste(lead, "Keep the saved run. Reopen from its original storage or seek recovery assistance.")
}

pairwise_storage_failure <- function(report, command, status, reference = NULL, run_id = reference$run_id) {
  identity <- report$data[["storage_identity"]]
  if (identical(status, 1L) && identical(report$status, "error") &&
      identical(report$error$category, "execution") && identical(report$error$retryable, FALSE) &&
      is.null(report$run_status) && !length(report$artifacts) &&
      identical(names(report$data), "storage_identity") &&
      (is.null(report$run_id) || identical(report$run_id, run_id))) {
    guidance <- pairwise_storage_identity_guidance(identity)
    if (!is.null(guidance)) {
      stop(errorCondition(guidance,
        class = c("pairwisellm_storage_identity_error", "pairwisellm_backend_command_error"),
        command = command, exit_status = status, category = report$error$category,
        reference = reference, storage_identity_code = identity$code))
    }
  }
  failure <- report$data$storage_failure
  guidance <- pairwise_storage_guidance(failure)
  if (!is.null(guidance)) {
    stop(errorCondition(guidance,
      class = "pairwisellm_backend_command_error", command = command,
      exit_status = status, category = report$error$category,
      reference = reference, run_status = report$run_status, storage_failure = failure))
  }
}
