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
                                      deadline = NULL, allow_new = TRUE, require_managed = TRUE,
                                      batch = FALSE) {
  store <- pairwise_path(store, "store")
  existing_only <- FALSE
  has_marker <- dir.exists(file.path(store, ".judgmentllm-project-v1"))
  if (prepare) {
    if (!has_marker && any(vapply(file.path(store, c("authority.sqlite3", "registry.sqlite3")),
                                 function(path) file.exists(path) && !dir.exists(path), logical(1)))) {
      return(NULL)
    }
    executable <- if (is.list(backend)) backend$executable else backend
    pin <- read_backend_pin()[[pairwise_managed_backend_role]]
    registry <- if (is.list(backend) && identical(backend$managed$package_payload_sha256,
                                                  pin$package_payload_sha256)) backend else
      pairwise_compatible_project_registry_backend(executable, deadline, preparing = TRUE)
    args <- if (!is.null(reference)) paste0("--reference=", reference)
    explicit <- pairwise_backend_explicit(executable)
    current <- !is.null(registry) && (!explicit || identical(
      registry$executable, find_backend_executable(executable)))
    old_launcher <- current && !judgment_selected_kit(registry$executable) %in% c("current", "external")
    if (current && allow_new && !old_launcher) {
      backend <- registry
      if (batch) {
        target <- pairwise_project_call(registry, "project-find", store,
                                        "--for-batch-preparation", deadline)
        if (is.null(target$original)) {
          if (!pairwise_string(target$selection)) pairwise_project_registry_unavailable()
          return(list(selection = target$selection, path = store, registry = registry,
                      backend = backend, existing_only = FALSE))
        }
        if (!pairwise_string(target$original)) pairwise_project_registry_unavailable()
        args <- c(args, paste0("--expected-original=", target$original))
      }
      location <- pairwise_project_call(registry, "project-reserve", store, args, deadline)
    } else {
      existing_only <- TRUE
      location <- if (!is.null(registry)) tryCatch(
        pairwise_project_call(registry, "project-reserve", store, c(args, "--existing-only"), deadline),
        pairwisellm_project_storage_error = function(e) {
          if (!identical(e$code, "project_no_saved_original")) stop(e)
          NULL
        }
      ) else if (has_marker) {
        registry <- pairwise_compatible_project_registry_backend(executable, deadline)
        if (is.null(registry)) pairwise_project_registry_unavailable()
        pairwise_project_call(registry, "project-find", store, deadline = deadline)$location
      }
      if (is.null(location) && allow_new && old_launcher) {
        stop(errorCondition(judgment_launcher_update(), class = "pairwisellm_managed_backend_unavailable"))
      }
      if (is.null(location) && allow_new && require_managed) pairwise_managed_upgrade()
    }
  } else {
    executable <- if (is.list(backend)) backend$executable else backend
    registry <- pairwise_compatible_project_registry_backend(executable, deadline)
    if (is.null(registry)) {
      if (has_marker) pairwise_project_registry_unavailable()
      return(NULL)
    }
    location <- pairwise_project_call(registry, "project-find", store, deadline = deadline)$location
  }
  if (is.null(location)) return(NULL)
  if (!identical(location$project_storage_version, 1L) ||
      !pairwise_string(location$workspace) || !pairwise_string(location$project)) {
    pairwise_config_error("store", "the saved project run location could not be verified")
  }
  location <- pairwise_project_paths(location)
  list(location = location, backend = backend, registry = registry,
       existing_only = existing_only)
}

pairwise_reserve_validated_batch <- function(project, wire, run_id, options, schedule_bytes) {
  stage <- pairwise_tempdir()
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  config <- file.path(stage, "batch.json")
  write_pairwise_wire(wire, config)
  args <- c("batch", "prepare", "--json", paste0("--config=", config),
            paste0("--store=", project$path), paste0("--run=", run_id),
            "--reserve-project-slot=pairwise", paste0("--project-selection=", project$selection),
            paste0("--project-pairs-sha256=", digest::digest(schedule_bytes, algo = "sha256", serialize = FALSE)),
            options)
  result <- run_backend_process(project$registry$executable, args, timeout = Inf)
  report <- parse_backend_control(result$stdout, "batch prepare")
  if (!identical(result$status, 0L) || !identical(report$status, "ok")) {
    stop(errorCondition(report$error$message %||% "Could not validate the Batch preparation.",
      class = "pairwisellm_backend_command_error", command = "batch prepare",
      category = report$error$category, code = report$data$project_storage$code))
  }
  location <- report$data
  if (!identical(location$project_storage_version, 1L) ||
      !identical(location$owner, "pairwise") || !identical(location$slot, "pairwise") ||
      !identical(location$state, "reserved") || !pairwise_string(location$workspace) ||
      !identical(location$admitted_run_id, run_id) ||
      !pairwise_string(location$original) || !pairwise_string(location$project)) {
    pairwise_project_registry_unavailable()
  }
  project$location <- pairwise_project_paths(location)
  project$selection <- NULL
  project
}

pairwise_claim_ordinary_stage <- function(store, backend, existing = FALSE) {
  registry <- pairwise_compatible_project_registry_backend(backend$executable, preparing = TRUE)
  if (!is.null(registry)) {
    claim <- pairwise_project_call(registry, "project-claim-ordinary", store,
                                  if (existing) "--existing-store")
    if (!identical(pairwise_base_dir(claim$store), pairwise_base_dir(store))) {
      pairwise_project_registry_unavailable()
    }
    return(invisible(NULL))
  }
  if (pairwise_may_have_project_profile()) pairwise_project_registry_unavailable()
  if (!existing && !dir.create(pairwise_os_path(store), mode = "0700", showWarnings = FALSE)) {
    pairwise_config_error("store", "supply a new directory in an existing parent")
  }
  claim <- file.path(store, ".judgmentllm-ordinary-claim-v1")
  info <- fs::file_info(claim, follow = FALSE, fail = FALSE)
  managed <- file.path(store, c("authority.lock", "authority-v1.json", "authority.sqlite3",
                                ".judgmentllm-project-v1", "authority/authority.sqlite3"))
  if (any(file.exists(managed)) || dir.exists(file.path(store, "registry.sqlite3")) ||
      (!is.na(info$type) && !(isTRUE(info$type == "file") && isTRUE(info$size == 0)))) {
    pairwise_config_error("store", "open the original saved run at this location")
  }
  draft <- tempfile(".pairwise-ordinary-", tmpdir = store)
  on.exit(unlink(pairwise_os_path(draft)), add = TRUE)
  if (is.na(info$type) && (!file.create(pairwise_os_path(draft)) ||
      !suppressWarnings(file.link(pairwise_os_path(draft), pairwise_os_path(claim))))) {
    pairwise_config_error("store", "the selected directory could not safely claim the ordinary run")
  }
  if (pairwise_may_have_project_profile()) pairwise_project_registry_unavailable()
}

pairwise_may_have_project_profile <- function() {
  base <- if (.Platform$OS.type == "windows") {
    powershell <- file.path(Sys.getenv("SystemRoot"), "System32", "WindowsPowerShell", "v1.0", "powershell.exe")
    result <- tryCatch(processx::run(powershell,
      c("-NoLogo", "-NoProfile", "-NonInteractive", "-Command",
        "[Environment]::GetFolderPath([Environment+SpecialFolder]::LocalApplicationData)"),
      env = backend_process_env(), timeout = 5, error_on_status = FALSE), error = function(e) NULL)
    if (is.null(result) || result$status != 0L) return(TRUE)
    trimws(result$stdout)
  } else {
    account <- Sys.info()[["effective_user"]]
    if (!pairwise_string(account) || !nzchar(account)) return(TRUE)
    path.expand(paste0("~", account))
  }
  if (!pairwise_string(base) || !fs::is_absolute_path(base) || !dir.exists(base) ||
      file.access(base, 4L) != 0L || (.Platform$OS.type == "unix" && file.access(base, 1L) != 0L)) {
    return(TRUE)
  }
  !is.na(fs::file_info(file.path(base, ".judgmentllm-projects"), follow = FALSE, fail = FALSE)$type)
}

pairwise_publish_project <- function(project, catalog, run_id, deadline = NULL) {
  if (!is.null(project) && !isTRUE(project$existing_only)) {
    pairwise_project_call(project$registry, "project-publish", project$location$project,
      c(paste0("--catalog=", catalog), paste0("--original-run=", run_id)), deadline)
  }
  invisible(NULL)
}

pairwise_project_reference_path <- function(reference, kind, executable = NULL) {
  pairwise_project_reference_details(reference, kind, executable)$reference
}

pairwise_project_reference_details <- function(reference, kind, executable = NULL, deadline = NULL) {
  pairwise_check_execution_deadline(deadline)
  reference <- pairwise_path(reference, "reference")
  if (dir.exists(reference)) {
    project <- pairwise_project_location(reference, executable, deadline = deadline)
    location <- project$location
    registry <- project$registry
  } else {
    project <- pairwise_locate_project_reference(reference, executable, deadline = deadline,
                                                 with_registry = TRUE)
    location <- project$location
    registry <- project$registry
  }
  if (!is.null(location)) {
    reference <- paste0(location$workspace, if (kind == "live") ".live.json" else ".decisions.json")
  }
  list(reference = reference, registry = registry)
}

pairwise_project_registry_unavailable <- function() {
  stop(errorCondition("Select a compatible JudgmentLLM installation to verify the saved project reference.",
    class = "pairwisellm_project_storage_error", code = "project_authority_unavailable"))
}

pairwise_locate_project_reference <- function(reference, executable = NULL, preparing = FALSE,
                                              deadline = NULL, with_registry = FALSE) {
  backend <- pairwise_compatible_project_registry_backend(executable, deadline, preparing)
  if (is.null(backend)) {
    info <- file.info(reference)
    if (!is.na(info$size) && !isTRUE(info$isdir) && info$size <= 256L) {
      pairwise_project_registry_unavailable()
    }
    return(NULL)
  }
  process <- run_backend_process(backend$executable,
    c("runs", "project-reference", paste0("--reference=", reference),
      if (preparing) "--preparing", "--json"), timeout = 30, execution_deadline = deadline)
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
  location <- pairwise_project_paths(location)
  if (with_registry) list(location = location, registry = backend) else location
}

pairwise_compatible_project_registry_backend <- function(executable, deadline = NULL,
                                                         preparing = FALSE) {
  pin <- read_backend_pin()
  candidates <- pairwise_backend_path_candidates()
  configured <- if (pairwise_backend_explicit(NULL)) {
    tryCatch(find_backend_executable(), pairwisellm_backend_not_found = function(e) NULL)
  }
  selected <- c(executable, configured)
  roles <- c(pairwise_managed_backend_role,
             if (!preparing) c(pairwise_batch_controls_project_backend_role,
                               "managed_project_storage_s2_predecessor", "managed_project_storage_a4",
                               "managed_project_storage_d2",
                               "managed_project_storage_study_frozen", "managed_project_storage_study_composed",
                               "managed_project_storage_study_rehearsal",
                               "managed_project_storage_d2_rehearsal",
                               "managed_project_storage_d2_predecessor",
                               "managed_project_storage_4f40452", "managed_project_storage_4d03baa", "managed_project_storage_a3",
                               "managed_project_storage_preceding"))
  roles <- intersect(roles, names(pin))
  previous <- NULL
  seen <- character()
  for (candidate in unique(c(selected, candidates))) {
    path <- if (candidate %in% selected) candidate else judgment_automatic_console(candidate, candidates)
    if (is.null(path) || path %in% seen) next
    seen <- c(seen, path)
    backend <- tryCatch(pairwise_check_backend_identity(path, pin, roles,
      "project reference lookup", "pairwisellm_project_registry",
      execution_deadline = deadline)$backend,
      error = function(e) {
        if (inherits(e, "pairwisellm_execution_deadline")) stop(e)
        NULL
      })
    if (is.null(backend) ||
        !("private-project-storage-v1" %in% pairwise_ordinary_backend_features(backend, deadline))) next
    if (identical(backend$managed$package_payload_sha256,
                  pin[[pairwise_managed_backend_role]]$package_payload_sha256)) return(backend)
    if (is.null(previous)) previous <- backend
  }
  previous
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
  executable <- if (is.list(backend)) backend$executable else backend
  registry <- pairwise_compatible_project_registry_backend(executable)
  empty <- pairwise_saved_run_row()[FALSE, ]
  if (is.null(registry)) return(empty)
  items <- list()
  cursor <- NULL
  repeat {
    process <- run_backend_process(registry$executable,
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
  automatic <- !pairwise_backend_explicit(executable)
  reader <- if (automatic) registry else tryCatch(pairwisellm_backend(executable), error = identity)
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
    row <- tryCatch(pairwise_saved_run_inspect(saved, item$workspace, reader, automatic),
                    error = function(e) NULL)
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
