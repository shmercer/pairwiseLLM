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

pairwise_storage_failure <- function(report, command, status, reference = NULL) {
  failure <- report$data$storage_failure
  guidance <- pairwise_storage_guidance(failure)
  if (!is.null(guidance)) {
    stop(errorCondition(guidance,
      class = "pairwisellm_backend_command_error", command = command,
      exit_status = status, category = report$error$category,
      reference = reference, run_status = report$run_status, storage_failure = failure))
  }
}
