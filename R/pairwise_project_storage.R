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
      response$error$message %||% "Project storage could not be verified. Check access to the location and the saved run."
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
  location <- pairwise_project_paths(location)
  list(location = location, backend = backend)
}

pairwise_publish_project <- function(project, catalog, run_id, deadline = NULL) {
  if (!is.null(project)) {
    pairwise_project_call(project$backend, "project-publish", project$location$project,
      c(paste0("--catalog=", catalog), paste0("--original-run=", run_id)), deadline)
  }
  invisible(NULL)
}

pairwise_project_reference_path <- function(reference, kind, executable = NULL, historical_cut = FALSE) {
  reference <- pairwise_path(reference, "reference")
  if (dir.exists(reference)) {
    backend <- pairwise_current_managed_backend(executable)
    project <- pairwise_project_location(reference, backend)
    location <- project$location
  } else {
    location <- pairwise_locate_project_reference(reference, executable, historical_cut = historical_cut)
  }
  if (is.null(location)) return(reference)
  paste0(location$workspace, if (kind == "live") ".live.json" else ".decisions.json")
}

pairwise_locate_project_reference <- function(reference, executable = NULL, preparing = FALSE,
                                              historical_cut = FALSE) {
  # A legacy record remains with its original reader. Missing or damaged
  # locators still have a registered address that only the backend can check.
  info <- file.info(reference)
  short <- !is.na(info$size) && !isTRUE(info$isdir) && info$size <= 256L
  external <- direct <- FALSE
  if (!is.na(info$size) && !short && info$size <= 16384L &&
      isTRUE(backend_file_type(reference) == "file")) {
    saved <- tryCatch(pairwise_decisions_read_manifest(reference, limit = 16384L),
                      error = function(e) NULL)
    direct <- backend_json_object(saved) && pairwise_string(saved$store) &&
      (identical(saved$reference, reference) ||
       identical(saved$kind, "pairwise_grouped_decisions_run"))
    if (direct) {
      paths <- file.path(saved$store, c("authority.sqlite3", "registry.sqlite3"))
      direct <- any(file.exists(paths) & !dir.exists(paths))
    }
    external <- historical_cut && !preparing && backend_json_object(saved) &&
      identical(saved$kind, "pairwise_grouped_decisions_result_cut") &&
      identical(saved$schema_version, 2L) && pairwise_string(saved$destination) &&
      backend_json_object(saved$run) &&
      setequal(names(saved$run), c("run_id", "store", "source_manifest_sha256", "schedule_file",
                                   "configuration_sha256", "schedule_sha256"))
  }
  backend <- if (direct || external) pairwise_compatible_project_registry_backend(executable) else
    if (!is.null(executable) || short) pairwise_current_managed_backend(executable) else
    tryCatch(pairwise_current_managed_backend(), error = function(e) NULL)
  if (is.null(backend) ||
      !("private-project-storage-v1" %in% pairwise_ordinary_backend_features(backend))) return(NULL)
  process <- run_backend_process(backend$executable,
    c("runs", "project-reference", paste0("--reference=", reference),
      if (preparing) "--preparing", "--json"), timeout = 30)
  response <- tryCatch(parse_backend_control(process$stdout, "runs project-reference"),
                       pairwisellm_invalid_backend_control = function(e) NULL)
  if (!identical(process$status, 0L) || !identical(response$status, "ok")) {
    stop(errorCondition(response$error$message %||% "Open the original through the local saved-run list.",
      class = "pairwisellm_project_storage_error", code = response$data$project_storage$code))
  }
  location <- response$data$location
  if (is.null(location)) return(NULL)
  if (!identical(location$project_storage_version, 1L) ||
      !pairwise_string(location$workspace) || !pairwise_string(location$project)) {
    pairwise_config_error("reference", "open the original through the local saved-run list")
  }
  pairwise_project_paths(location)
}

pairwise_compatible_project_registry_backend <- function(executable) {
  candidates <- pairwise_backend_path_candidates()
  # A current console decides whether the address is reserved, even when
  # a different compatible installation is needed to read the saved data.
  for (candidate in unique(c(list(executable, NULL), as.list(candidates)))) {
    path <- if (is.null(candidate) || identical(candidate, executable)) candidate else
      judgment_automatic_console(candidate, candidates)
    if (is.null(path) && !is.null(candidate)) next
    backend <- pairwise_probe_current_managed_backend(path, read_backend_pin())
    if (!is.null(backend) &&
        "private-project-storage-v1" %in% pairwise_ordinary_backend_features(backend)) return(backend)
  }
  NULL
}

pairwise_project_paths <- function(location) {
  # The backend returns OS-native separators. Saved R records use R paths.
  for (field in c("project", "workspace", "reference")) {
    if (pairwise_string(location[[field]])) {
      location[[field]] <- pairwise_path(location[[field]], field)
    }
  }
  location
}

pairwise_snapshot_project_sources <- function(wire, workspace, retain = TRUE) {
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
    if (!file.exists(target) && !retain) return(target)
    if (!file.exists(target) && !file.rename(draft, target)) {
      pairwise_config_error("store", "could not retain the authored input in the private run")
    }
    if (!identical(judgment_hash(target), hash)) {
      pairwise_config_error("store", "the saved private input is unavailable")
    }
    target
  }
  for (name in c("input", "criteria", "pairs", "pair_presentations", "exemplars")) {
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
  items <- list()
  cursor <- NULL
  repeat {
    process <- run_backend_process(selected$executable,
      c("runs", "project-list", if (!is.null(path)) paste0("--store=", path),
        if (!is.null(cursor)) paste0("--cursor=", cursor), "--json"), timeout = 30)
    reply <- tryCatch(parse_backend_control(process$stdout, "runs project-list"),
                      pairwisellm_invalid_backend_control = function(e) NULL)
    if (!identical(process$status, 0L) || !identical(reply$status, "ok")) {
      return(pairwise_saved_run_row(path %||% NA_character_, "unavailable", "Private run storage is unavailable."))
    }
    items <- c(items, reply$data$runs)
    cursor <- reply$data$next_cursor
    if (is.null(cursor)) break
  }
  rows <- lapply(Filter(function(item) identical(item$slot, "pairwise"), items), function(item) {
    item <- pairwise_project_paths(item)
    location <- item$reference %||% item$project
    summary <- pairwise_saved_run_row(location, item$state)
    if (pairwise_id(item$run_id)) summary$run_id <- item$run_id
    summary$saved_original <- item$original
    summary$authority_bytes <- item$authority_bytes %||% NA_real_
    if (item$state %in% c("retired", "unavailable")) return(summary)
    candidates <- c(file.path(item$workspace, "pairwise-batch.json"),
                    paste0(item$workspace, c(".live.json", ".decisions.json.prepare.json")))
    saved <- candidates[file.exists(candidates)]
    if (length(saved) != 1L) return(summary)
    row <- tryCatch(pairwise_saved_run_inspect(saved, item$workspace, selected), error = function(e) NULL)
    if (is.null(row)) return(summary)
    row$location <- location
    row$saved_original <- summary$saved_original
    row$authority_bytes <- summary$authority_bytes
    if (!pairwise_id(row$run_id)) row$run_id <- summary$run_id
    if (pairwise_string(item$recovery_path) && identical(row$verification, "verified")) {
      row$recovery_path <- sub("[.]prepare[.]json$", "", saved)
    }
    if (identical(item$state, "missing_reference")) {
      row$verification <- "missing_reference"
      row$detail <- "The project reference is missing. Reopen using recovery_path."
    }
    if (identical(item$state, "conflicting")) {
      row$verification <- "conflicting"
      row$detail <- if (pairwise_string(row$recovery_path)) {
        "The project reference conflicts with the saved original. Reopen using recovery_path."
      } else "The project reference conflicts and the private original could not be verified."
    }
    row
  })
  if (length(rows)) do.call(rbind, rows) else empty
}
