# POSIX progress frames are LF-terminated and at most 512 bytes including LF.
# Once a line exceeds that bound, discard its bytes through the next LF.
pairwise_batch_progress_reader <- function() {
  pending <- raw()
  discarding <- FALSE
  function(bytes) {
    start <- 1L
    for (end in c(which(bytes == as.raw(10L)), length(bytes) + 1L)) {
      size <- end - start
      if (!discarding && size > 0L) {
        discarding <<- length(pending) + size > 511L
        pending <<- if (discarding) raw() else c(pending, bytes[seq.int(start, end - 1L)])
      }
      if (end <= length(bytes)) {
        if (!discarding && length(pending)) pairwise_render_batch_progress(pending)
        pending <<- raw()
        discarding <<- FALSE
      }
      start <- end + 1L
    }
    invisible(NULL)
  }
}

pairwise_render_batch_progress <- function(bytes) {
  # The V1 writer emits ASCII. All strings are fixed keys or enums.
  if (any(bytes < as.raw(32L) | bytes > as.raw(126L) | bytes == as.raw(92L))) return()
  event <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
  fields <- c("schema_version", "event", "mode", "stage", "elapsed_seconds", "wait_seconds", "local")
  labels <- c(started = "Collection started", pending = "Collection pending",
              heartbeat = "Still collecting", settled = "Collection settled",
              partial = "Collection returned partial results",
              deadline_expired = "Collection wait deadline reached",
              approval_expired = "Collection approval expired",
              interrupted = "Collection interrupted", failed = "Collection failed")
  counter <- function(x) is.integer(x) && pairwise_batch_count(x)
  choice <- function(x, choices) backend_json_string(x) && x %in% choices
  if (!backend_json_object(event) || !setequal(names(event), fields) ||
      !identical(event$schema_version, 1L) || !identical(event$event, "batch_progress") ||
      !choice(event$mode, c("collect", "wait", "extended_wait")) ||
      !choice(event$stage, names(labels)) || !counter(event$elapsed_seconds) ||
      !(is.null(event$wait_seconds) ||
        (pairwise_number(event$wait_seconds) && event$wait_seconds > 0 && event$wait_seconds <= 86400))) {
    return()
  }

  local <- event$local
  counts <- c(prepared_jobs = "prepared jobs", accepted_jobs = "accepted jobs",
              missing_members = "members without a local result")
  summary <- ""
  if (!is.null(local)) {
    if (!backend_json_object(local) || !setequal(names(local), names(counts)) ||
        !all(vapply(local, function(x) is.null(x) || counter(x), logical(1L)))) return()
    available <- names(counts)[!vapply(local[names(counts)], is.null, logical(1L))]
    if (length(available)) {
      fields <- sprintf("%s = %d", counts[available], unlist(local[available], use.names = FALSE))
      summary <- paste0(". Local counts (", paste(fields, collapse = ", "), ")")
    }
  }
  message(sprintf("Batch: %s (%d s)%s.", labels[[event$stage]], event$elapsed_seconds, summary))
}
