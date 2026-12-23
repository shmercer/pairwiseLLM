# POSIX progress frames are LF-terminated and at most 512 bytes including LF.
# Once a line exceeds that bound, discard its bytes through the next LF.
pairwise_batch_progress_reader <- function(progress = NULL) {
  render <- if (is.null(progress)) pairwise_render_batch_progress else function(bytes) {
    withCallingHandlers(pairwise_render_batch_progress(bytes), message = function(e) progress(activity = TRUE))
  }
  backend_stderr_line_reader(render, max_bytes = 511L)
}

pairwise_render_batch_progress <- function(bytes) {
  # The V1 writer emits ASCII. All strings are fixed keys or enums.
  if (any(bytes < as.raw(32L) | bytes > as.raw(126L) | bytes == as.raw(92L))) return()
  event <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
  if (is.list(event) && !is.null(event$collection)) return(render_batch_collection_progress(event))
  fields <- c("schema_version", "event", "mode", "stage", "elapsed_seconds", "wait_seconds", "local")
  labels <- c(started = "Collection started", pending = "Collection pending",
              heartbeat = "Still collecting", settled = "Collection settled",
              partial = "Collection returned partial results",
              deadline_expired = "Collection wait deadline reached",
              approval_expired = "Collection approval expired",
              interrupted = "Collection interrupted", failed = "Collection failed")
  if (backend_json_object(event) && identical(event$mode, "prepare")) {
    labels <- c(started = "Preparation started", indexing_inputs = "Indexing inputs",
                building_shards = "Building original jobs", prepared = "Preparation complete",
                interrupted = "Preparation interrupted", failed = "Preparation failed")
  }
  counter <- function(x) is.integer(x) && pairwise_batch_count(x)
  choice <- function(x, choices) backend_json_string(x) && x %in% choices
  if (!backend_json_object(event) || !setequal(names(event), fields) ||
      !identical(event$schema_version, 1L) || !identical(event$event, "batch_progress") ||
      !choice(event$mode, c("prepare", "collect", "wait", "extended_wait")) ||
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

render_batch_collection_progress <- function(event) {
  counts <- event$collection
  labels <- c(waiting = "Checking provider jobs", acquiring = "Acquiring a result source",
              processing = "Validating and saving results", verifying = "Verifying saved results",
              publishing = "Publishing a verified result cut", finished = "Collection finished")
  endings <- c(partial = "Collection returned partial results", interrupted = "Collection interrupted",
               failed = "Collection failed", deadline_expired = "Collection wait deadline reached",
               approval_expired = "Collection approval expired")
  fields <- c("phase", "expected", "saved", "new", "failed", "jobs", "accepted", "ready",
              "source_bytes", "source_total", "rate", "eta_seconds")
  number <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0
  count <- function(x) number(x) && x == floor(x) && x <= .Machine$integer.max
  envelope <- c("schema_version", "event", "mode", "stage", "elapsed_seconds", "wait_seconds",
                "local", "collection")
  choice <- function(x, allowed) is.character(x) && length(x) == 1L && x %in% allowed
  if (anyDuplicated(names(event)) || !setequal(names(event), envelope) ||
      !identical(event$schema_version, 1L) || !identical(event$event, "batch_progress") ||
      !choice(event$mode, c("collect", "wait", "extended_wait")) ||
      !choice(event$stage, c("pending", "settled", names(endings))) ||
      !is.null(event$local) || !count(event$elapsed_seconds) || !is.list(counts) || anyDuplicated(names(counts)) ||
      !setequal(names(counts), fields) || !is.character(counts$phase) ||
      length(counts$phase) != 1L || !counts$phase %in% names(labels) ||
      !all(vapply(counts[c("expected", "saved", "new", "failed", "jobs", "accepted", "ready")],
                  count, logical(1L))) ||
      !all(vapply(counts[c("source_bytes", "source_total")],
                  function(x) is.null(x) || number(x), logical(1L))) ||
      !(is.null(counts$eta_seconds) || count(counts$eta_seconds)) ||
      !(is.null(counts$rate) || (number(counts$rate) && counts$rate > 0))) return()
  elapsed <- function(seconds) sprintf("%02d:%02d:%02d",
    seconds %/% 3600L, (seconds %/% 60L) %% 60L, seconds %% 60L)
  durable <- as.double(counts$saved) + counts$new
  label <- labels[[counts$phase]]
  if (event$stage %in% names(endings)) {
    label <- endings[[event$stage]]
  }
  parts <- c(label,
    sprintf("provider jobs settled %d/%d (%d accepted)", counts$ready, counts$jobs, counts$accepted),
    sprintf("%.0f/%d physical results saved (%.1f%%)", durable, counts$expected,
            if (counts$expected) min(100, 100 * durable / counts$expected) else 0),
    sprintf("%d already saved, %d this collection, %d saved outcomes unsuccessful", counts$saved,
            counts$new, counts$failed))
  if (!is.null(counts$source_bytes) && counts$phase %in% c("acquiring", "processing")) {
    downloaded <- sprintf("source %.2f MiB", counts$source_bytes / 1024^2)
    if (!is.null(counts$source_total)) {
      downloaded <- paste0(downloaded, sprintf("/%.2f MiB", counts$source_total / 1024^2))
    }
    parts <- c(parts, downloaded)
  }
  if (!is.null(counts$rate)) parts <- c(parts, sprintf("%.2f results/s recently", counts$rate))
  parts <- c(parts, paste(elapsed(event$elapsed_seconds), "elapsed"))
  if (!is.null(counts$eta_seconds) && counts$phase %in% c("acquiring", "processing") &&
      durable < counts$expected) parts <- c(parts, paste("about", elapsed(counts$eta_seconds), "remaining"))
  message(paste(c("Batch", parts), collapse = " | "))
}

pairwise_progress_enabled <- function(progress) {
  if (is.null(progress)) return(interactive())
  pairwise_value(progress, "logical", "progress")
}

pairwise_operation_progress <- function(progress, label, clock = proc.time) {
  if (!pairwise_progress_enabled(progress)) return(NULL)
  started <- last <- clock()[["elapsed"]]
  phase <- NULL
  function(stage = NULL, completed = NULL, total = NULL, activity = FALSE) {
    now <- clock()[["elapsed"]]
    if (activity) last <<- now
    changed <- !is.null(stage) && !identical(stage, phase)
    if (changed) phase <<- stage
    if (!is.null(phase) && (changed || now - last >= 15)) {
      detail <- if (!is.null(completed)) {
        if (is.null(total)) sprintf(" (%.0f checked)", completed) else
          sprintf(" (%.0f/%.0f records)", completed, total)
      }
      message(sprintf("%s | %s%s. %.0f s elapsed.", label, phase, detail %||% "", now - started))
      last <<- now
    }
    invisible(NULL)
  }
}

pairwise_batch_read_progress <- function(progress, clock = proc.time) {
  pairwise_operation_progress(progress, "Batch", clock)
}
