pairwise_managed_backend_role <- "managed_project_storage_candidate"
pairwise_batch_controls_project_backend_role <- "managed_project_storage_batch_controls"
pairwise_current_managed_roles <- c(pairwise_managed_backend_role, "managed_study_backend_h_release", "managed_study_backend_h_release_preview", "managed_study_backend_h", "managed_study_backend_g3",
                                    "managed_study_backend_package_g")
pairwise_managed_backend_roles <- c(pairwise_current_managed_roles,
                                   pairwise_batch_controls_project_backend_role,
                                   "managed_project_storage_s2_predecessor", "managed_project_storage_a4",
                                   "managed_project_storage_d2",
                                   "managed_project_storage_study_frozen", "managed_project_storage_study_composed",
                                   "managed_project_storage_study_rehearsal",
                                   "managed_project_storage_d2_rehearsal",
                                 "managed_project_storage_d2_predecessor", "managed_project_storage_4f40452", "managed_project_storage_4d03baa",
                                   "managed_project_storage_a3",
                                   "managed_project_storage_preceding",
                                   "managed_project_storage_reviewed",
                                   "managed_study_backend_h_36989eb",
                                   "managed_study_backend_h_c17e829",
                                   "managed_study_backend_g4",
                                   "managed_study_backend",
                                   "managed_study_backend_g2_padded_qualification",
                                   "managed_study_backend_g2_qualification",
                                   "managed_study_backend_g2_original",
                                   "managed_study_backend_package_f",
                                   "managed_study_backend_package_e")

pairwise_ordinary_backend_features <- function(backend, execution_deadline = NULL) {
  if (is.null(backend$managed) ||
      !identical(backend$ordinary_capability_contract_version, 1L)) return(character())
  process <- run_backend_information(backend$executable, c("capabilities", "--json"), timeout = 5,
                                 execution_deadline = execution_deadline)
  if (!identical(process$status, 0L)) return(character())
  report <- tryCatch(parse_backend_control(process$stdout, "capabilities"),
                     pairwisellm_invalid_backend_control = function(e) NULL)
  data <- report$data
  if (!identical(report$status, "ok") || !is.null(report$error) ||
      !identical(data$capability_contract_version, 1L) ||
      !pairwise_batch_array(data$features) ||
      !all(vapply(data$features, pairwise_id, logical(1L)))) return(character())
  unlist(data$features, use.names = FALSE)
}

pairwise_ordinary_cache_feature <- function(provider, mode) {
  paste0(provider, "-explicit-cache-", mode)
}

pairwise_verify_managed_backend <- function(backend, pin = read_backend_pin()[[pairwise_managed_backend_role]],
                                             execution_deadline = NULL) {
  process <- run_backend_information(backend$executable, c("installed-identity", "--managed", "--json"),
                                 timeout = 30, max_output_bytes = 4096L,
                                 execution_deadline = execution_deadline)
  report <- if (identical(process$status, 0L)) {
    tryCatch(parse_backend_control(process$stdout, "installed-identity"),
             pairwisellm_invalid_backend_control = function(e) NULL)
  }
  identity <- report$data
  platform <- switch(unname(Sys.info()[["sysname"]]), Linux = "linux", Darwin = "darwin",
                     Windows = "win32", "unsupported")
  runtime <- pin$runtimes[[platform]]
  exact <- identical(identity$managed_installation_version, pin$managed_installation_version) &&
    !is.null(runtime) && identical(identity$managed_runtime_profile_id, runtime$profile_id) &&
    identical(identity$runtime_archive_sha256, runtime$archive_sha256)
  compatible <- identical(pin$managed_runtime_contract_version, 1L) &&
    identical(identity$managed_installation_version, 2L) &&
    identical(identity$managed_runtime_contract_version, 1L) &&
    pairwise_sha256(identity$managed_runtime_profile_id) &&
    "runtime_archive_sha256" %in% names(identity) && is.null(identity$runtime_archive_sha256) &&
    all(vapply(identity[c("runtime_architecture", "runtime_python_version", "runtime_sqlite_version",
                          "runtime_filesystem")], pairwise_id, logical(1L))) &&
    all(c("runtime_architecture", "runtime_python_version", "runtime_sqlite_version",
          "runtime_filesystem") %in% names(identity))
  if (!identical(report$status, "ok") || !is.null(report$error) || !is.null(report$run_id) ||
      !is.null(report$run_status) || length(report$artifacts) || !(exact || compatible) ||
      !identical(identity$package_version, pin$version) ||
      !identical(identity$package_payload_sha256, pin$package_payload_sha256) ||
      !identical(identity$runtime_platform, platform)) {
    stop(errorCondition(
      paste("Select a compatible JudgmentLLM installation.",
            "See the ordinary setup guide for the supported fallback."),
      class = "pairwisellm_managed_backend_unavailable"))
  }
  identity
}

pairwise_initialize_managed_store <- function(backend, store) {
  pairwise_check_managed_storage(backend, store, "init")
}

pairwise_prepare_managed_decisions_store <- function(backend, store, execution_deadline = NULL) {
  action <- if (length(list.files(store, all.files = TRUE, no.. = TRUE))) "storage" else "init"
  pairwise_check_managed_storage(backend, store, action, execution_deadline)
}

pairwise_check_managed_storage <- function(backend, store, action, execution_deadline = NULL) {
  process <- run_backend_process(backend$executable, c("runs", action, paste0("--store=", store), "--json"),
                                 timeout = 30, max_output_bytes = 4096L,
                                 execution_deadline = execution_deadline)
  command <- if (identical(action, "init")) "runs" else "runs storage"
  report <- parse_backend_control(process$stdout, command)
  if (identical(process$status, 2L) && identical(report$status, "error") &&
      is.null(report$run_id) && is.null(report$run_status) &&
      !length(report$artifacts) && !length(report$data) &&
      identical(report$error$category, "unsupported_capability") &&
      identical(report$error$retryable, FALSE)) {
    stop(errorCondition(report$error$message,
      class = c("pairwisellm_managed_storage_unsupported", "pairwisellm_backend_command_error"),
      command = paste("runs", action), exit_status = process$status, category = report$error$category,
      retryable = report$error$retryable, store = store))
  }
  if (!identical(process$status, 0L) || !identical(report$status, "ok") || !is.null(report$error) ||
      !is.null(report$run_id) || !is.null(report$run_status) ||
      !identical(report$data$storage_report_version, 1L)) {
    pairwise_backend_command_error(paste("runs", action), process$status, report$error$category)
  }
}

pairwise_managed_decisions_source <- function(source, manifest, provider) {
  source$mode <- manifest$execution$mode
  source$bound_jev <- identical(provider, "typesafe")
  source$bound_gemini <- identical(provider, "gemini")
  source$independent <- identical(manifest$execution$request_grouping$mode, "single")
  source
}


pairwise_managed_decisions_publication <- function(ref, backend, destination, cut_id = NULL,
                                                   reference = ref, wait_callback = NULL,
                                                   execution_deadline = NULL, recover_bound = FALSE) {
  args <- c(paste0("--run=", ref$run_id), paste0("--store=", ref$store),
            paste0("--destination=", destination),
            if (recover_bound) "--recover" else if (is.null(cut_id)) "--snapshot" else
              paste0("--cut-id=", cut_id), "--json")
  on_error <- function(report, status) {
    if (identical(status, 2L) && identical(report$status, "error") &&
        identical(report$run_id, ref$run_id) && identical(report$error$category, "validation") &&
        pairwise_string(report$error$message) &&
        startsWith(report$error$message, "Decisions export directory is not trusted.")) {
      stop(errorCondition(
        paste("The export folder or a parent failed a permission or link check.",
              "Keep the original run and receipt. For a new export use a private folder.",
              "For an existing export, keep the files unchanged and ask for recovery help."),
        class = "pairwisellm_backend_command_error", command = "results publish-decisions",
        exit_status = status, category = "validation", reference = reference,
        run_id = ref$run_id, store = ref$store, destination = destination))
    }
    if (!identical(status, 1L) || !identical(report$status, "error") ||
        !identical(report$error$category, "execution") || !identical(report$run_id, ref$run_id)) return()
    failure <- if (is.list(report$data)) report$data$storage_failure
    guidance <- pairwise_storage_guidance(failure)
    message <- report$error$message
    prefix <- "Decisions export publication did not complete. Recover cut "
    tails <- c(" with --cut-id and use a new destination if it contains another cut.",
               " with --recover at the original destination.")
    tail <- if (pairwise_string(message)) tails[endsWith(message, tails)][1L] else NA_character_
    id <- if (!is.null(guidance) && pairwise_sha256(failure$cut_id)) {
      failure$cut_id
    } else if (pairwise_string(message) && startsWith(message, prefix) && !is.na(tail)) {
      substr(message, nchar(prefix) + 1L, nchar(message) - nchar(tail))
    }
    if (pairwise_sha256(id) && (is.null(cut_id) || identical(id, cut_id))) {
      hint <- sprintf("Publication did not complete. Recover the sealed cut with cut_id = \"%s\".", id)
      stop(errorCondition(paste(c(guidance, hint), collapse = " "),
        class = c("pairwisellm_decisions_publication_incomplete", "pairwisellm_backend_command_error"),
        cut_id = id, reference = reference, run_id = ref$run_id, store = ref$store,
        destination = destination, exit_status = status, category = report$error$category,
        storage_failure = if (!is.null(guidance)) failure))
    }
  }
  pairwise_batch_query(backend, c("results", "publish-decisions"), args, ref$run_id,
                       pairwise_decisions_run_error, timeout = 3600, on_error = on_error,
                       wait_callback = wait_callback, execution_deadline = execution_deadline)
}

pairwise_publish_managed_decisions <- function(ref, backend, destination, cut_id = NULL,
                                                reference = ref, wait_callback = NULL,
                                                execution_deadline = NULL) {
  destination <- pairwise_external_decisions_destination(destination, ref$store)
  reply <- pairwise_managed_decisions_publication(ref, backend, destination, cut_id, reference,
                                                   wait_callback, execution_deadline)
  digest <- reply$data$handoff_sha256
  version <- ref$backend$decisions_snapshot_version
  pairwise_open_decisions_result_cut(ref, digest, backend, version,
    provider = pairwise_decisions_run_provider(ref), destination = destination,
    execution_deadline = execution_deadline)
}


pairwise_managed_cut_reference <- function(path, ref, opened) {
  path <- pairwise_path(path, "reference_out")
  pairwise_batch_outside_store(path, ref$store, "reference_out")
  pairwise_batch_outside_store(path, opened$cut$directory, "reference_out")
  record <- list(kind = "pairwise_managed_decisions_result_cut", schema_version = 1L,
    run = ref, destination = opened$cut$directory, handoff_sha256 = opened$handoff_sha256,
    bundle_id = opened$receipt$bundle_id)
  pairwise_write_decisions_record(path, record)
}


pairwise_managed_saved_cut_payload <- function(payload) {
  roles <- c(pairwise_managed_backend_role, pairwise_batch_controls_project_backend_role,
             "managed_project_storage_s2_predecessor", "managed_project_storage_a4",
             "managed_project_storage_d2",
             "managed_project_storage_study_frozen", "managed_project_storage_study_composed",
             "managed_project_storage_study_rehearsal",
             "managed_project_storage_d2_rehearsal",
             "managed_project_storage_d2_predecessor", "managed_project_storage_4f40452", "managed_project_storage_4d03baa",
             "managed_project_storage_a3", "managed_project_storage_preceding",
             "managed_project_storage_reviewed", "managed_study_backend_h_release")
  pins <- read_backend_pin()
  any(vapply(pins[intersect(roles, names(pins))], function(pin) {
    identical(payload, pin$package_payload_sha256)
  }, logical(1)))
}
