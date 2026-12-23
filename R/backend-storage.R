pairwise_storage_advisory <- function(estimate) {
  if (is.list(estimate) && identical(estimate$storage_estimate_version, 1L) &&
      isTRUE(estimate$forecast_shortage) && pairwise_batch_count(estimate$available_bytes) &&
      pairwise_batch_count(estimate$estimated_peak_additional_bytes)) {
    message(sprintf(
      paste("Estimated peak additional storage is %.0f bytes with %.0f bytes available.",
            "Free space before collection or publication if needed."),
      estimate$estimated_peak_additional_bytes, estimate$available_bytes
    ))
  }
}

pairwise_storage_failure <- function(report, command, status, reference = NULL) {
  failure <- report$data$storage_failure
  if (is.list(failure) && pairwise_string(failure$phase) && pairwise_string(failure$location)) {
    available <- if (pairwise_batch_count(failure$available_bytes)) {
      sprintf(" %.0f bytes available.", failure$available_bytes)
    } else ""
    stop(errorCondition(paste0("Storage stopped while ", failure$phase, " at ", failure$location,
      ".", available, " Free space and continue with the original saved run."),
      class = "pairwisellm_backend_command_error", command = command,
      exit_status = status, category = report$error$category,
      reference = reference, storage_failure = failure))
  }
}
