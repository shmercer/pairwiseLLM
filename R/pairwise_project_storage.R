pairwise_project_call <- function(backend, command, store, extra = character(), deadline = NULL) {
  args <- c("runs", command, paste0("--store=", store), "--run=pairwise", extra, "--json")
  process <- run_backend_process(backend$executable, args, timeout = 30,
                                 execution_deadline = deadline)
  response <- tryCatch(parse_backend_control(process$stdout, paste("runs", command)),
                       pairwisellm_invalid_backend_control = function(e) NULL)
  if (!identical(process$status, 0L) || !identical(response$status, "ok")) {
    code <- response$data$project_storage$code
    hints <- c(
      project_authority_unavailable = "The private run storage is unavailable. Reopen the saved original when its storage is available.",
      project_reference_missing = "The project reference is missing. Open the saved original or repeat the same preparation to restore it.",
      project_binding_conflict = "This location conflicts with a saved run. Open the original to verify its reference.",
      project_publication_failed = "The local run is saved. Reopen it to finish writing the project reference.",
      project_preparation_incomplete = "The original preparation has no verified seal. Check the saved run before preparing again."
    )
    message <- if (pairwise_string(code) && code %in% names(hints)) unname(hints[[code]]) else
      "Project storage could not be verified. Check access to the location and the saved run."
    stop(errorCondition(message, class = "pairwisellm_project_storage_error", code = code))
  }
  response$data
}

pairwise_project_location <- function(store, backend = NULL, prepare = FALSE, reference = NULL,
                                      deadline = NULL) {
  store <- pairwise_path(store, "store")
  has_marker <- dir.exists(file.path(store, ".judgmentllm-project-v1"))
  if (!has_marker && any(vapply(file.path(store, c("authority.sqlite3", "registry.sqlite3")),
                               function(path) file.exists(path) && !dir.exists(path), logical(1)))) {
    return(NULL)
  }
  backend <- if (!is.null(backend)) backend else if (prepare || has_marker) {
    pairwise_current_managed_backend(execution_deadline = deadline)
  } else tryCatch(pairwise_current_managed_backend(execution_deadline = deadline),
                  error = function(e) NULL)
  if (is.null(backend)) return(NULL)
  features <- pairwise_ordinary_backend_features(backend, deadline)
  if (!("private-project-storage-v1" %in% features)) {
    if (has_marker) pairwise_config_error("store", "use a backend that supports this project reference")
    return(NULL)
  }
  if (prepare) {
    args <- if (!is.null(reference)) paste0("--reference=", reference)
    location <- pairwise_project_call(backend, "project-reserve", store, args, deadline)
  } else {
    location <- pairwise_project_call(backend, "project-find", store, deadline = deadline)$location
  }
  if (is.null(location)) return(NULL)
  if (!identical(location$project_storage_version, 1L) ||
      !pairwise_string(location$workspace) || !pairwise_string(location$project)) {
    pairwise_config_error("store", "the saved project run location could not be verified")
  }
  list(location = location, backend = backend)
}

pairwise_publish_project <- function(project, catalog, run_id, deadline = NULL) {
  if (!is.null(project)) {
    pairwise_project_call(project$backend, "project-publish", project$location$project,
      c(paste0("--catalog=", catalog), paste0("--original-run=", run_id)), deadline)
  }
  invisible(NULL)
}

pairwise_project_reference_path <- function(reference, kind, executable = NULL) {
  reference <- pairwise_path(reference, "reference")
  if (dir.exists(reference)) {
    backend <- pairwise_current_managed_backend(executable)
    project <- pairwise_project_location(reference, backend)
    location <- project$location
  } else {
    location <- pairwise_locate_project_reference(reference, executable)
  }
  if (is.null(location)) return(reference)
  paste0(location$workspace, if (kind == "live") ".live.json" else ".decisions.json")
}

pairwise_locate_project_reference <- function(reference, executable = NULL) {
  # Only the protected registry resolves an opaque locator. Earlier references
  # remain with their original readers.
  info <- file.info(reference)
  if (is.na(info$size) || info$size > 256L || isTRUE(info$isdir)) return(NULL)
  locator <- tryCatch(pairwise_decisions_read_manifest(reference, limit = 256L),
                      error = function(e) NULL)
  if (!is.list(locator) || !setequal(names(locator), c("version", "reference")) ||
      !identical(locator$version, 1L) || !pairwise_id(locator$reference)) return(NULL)
  backend <- pairwise_current_managed_backend(executable)
  if (!("private-project-storage-v1" %in% pairwise_ordinary_backend_features(backend))) {
    pairwise_config_error("reference", "use a backend that supports this project reference")
  }
  process <- run_backend_process(backend$executable,
    c("runs", "project-reference", paste0("--reference=", reference), "--json"), timeout = 30)
  response <- tryCatch(parse_backend_control(process$stdout, "runs project-reference"),
                       pairwisellm_invalid_backend_control = function(e) NULL)
  location <- response$data$location
  if (!identical(process$status, 0L) || !identical(response$status, "ok") ||
      !identical(location$project_storage_version, 1L) || !pairwise_string(location$workspace)) {
    pairwise_config_error("reference", "open the original through the local saved-run list")
  }
  location
}

pairwise_snapshot_project_sources <- function(wire, workspace) {
  directory <- paste0(workspace, ".inputs")
  dir.create(directory, mode = "0700", showWarnings = FALSE)
  copy_source <- function(path) {
    if (!pairwise_string(path)) return(path)
    draft <- tempfile(".source-", tmpdir = directory)
    on.exit(unlink(draft), add = TRUE)
    if (!file.copy(path, draft) || !identical(judgment_hash(path), judgment_hash(draft))) {
      pairwise_config_error("spec", "an authored input changed or could not be read during preparation")
    }
    hash <- judgment_hash(draft)
    target <- file.path(directory, paste0(hash, ".", tools::file_ext(path)))
    if (!file.exists(target) && !file.rename(draft, target)) {
      pairwise_config_error("store", "could not retain the authored input in the private run")
    }
    if (!identical(judgment_hash(target), hash)) {
      pairwise_config_error("store", "the saved private input is unavailable")
    }
    target
  }
  for (name in c("input", "criteria", "pairs", "pair_presentations", "exemplars", "schedule")) {
    value <- wire[[name]]
    if (pairwise_string(value)) wire[[name]] <- copy_source(value)
    else if (is.list(value) && pairwise_string(value$path)) wire[[name]]$path <- copy_source(value$path)
  }
  if (pairwise_string(wire$prompt$file)) wire$prompt$file <- copy_source(wire$prompt$file)
  wire
}

pairwise_project_rows <- function(path, backend) {
  selected <- if (is.list(backend)) backend$executable else backend
  selected <- tryCatch(pairwise_current_managed_backend(selected), error = function(e) NULL)
  empty <- pairwise_saved_run_row()[FALSE, ]
  if (is.null(selected) ||
      !("private-project-storage-v1" %in% pairwise_ordinary_backend_features(selected))) return(empty)
  process <- run_backend_process(selected$executable,
    c("runs", "project-list", if (!is.null(path)) paste0("--store=", path), "--json"), timeout = 30)
  reply <- tryCatch(parse_backend_control(process$stdout, "runs project-list"),
                    pairwisellm_invalid_backend_control = function(e) NULL)
  if (!identical(process$status, 0L) || !identical(reply$status, "ok")) {
    return(pairwise_saved_run_row(path %||% NA_character_, "unavailable", "Private run storage is unavailable."))
  }
  rows <- lapply(Filter(function(item) identical(item$slot, "pairwise"), reply$data$runs), function(item) {
    location <- item$reference %||% item$project
    summary <- pairwise_saved_run_row(location, item$state)
    if (pairwise_id(item$run_id)) summary$run_id <- item$run_id
    if (identical(item$state, "retired")) return(summary)
    candidates <- c(file.path(item$workspace, "pairwise-batch.json"),
                    paste0(item$workspace, c(".live.json", ".decisions.json.prepare.json")))
    saved <- candidates[file.exists(candidates)]
    if (length(saved) != 1L) return(summary)
    row <- tryCatch(pairwise_saved_run_inspect(saved, item$workspace, selected), error = function(e) NULL)
    if (is.null(row)) return(summary)
    row$location <- location
    if (identical(item$state, "missing_reference")) row$detail <- "The project reference is missing."
    row
  })
  if (length(rows)) do.call(rbind, rows) else empty
}
