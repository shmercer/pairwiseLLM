#' Check the installed JudgmentLLM backend
#'
#' Looks for the JudgmentLLM console using `executable` first, followed by
#' the `pairwisellm.backend` R option, the `PAIRWISELLM_BACKEND` environment
#' variable, and `judgmentllm` on `PATH` (`judgmentllm.exe` on Windows).
#' An empty environment variable is ignored. An invalid configured path
#' reports the source of the setting and stops discovery.
#' Managed discovery without an explicit selection looks for the current
#' reviewed build on PATH, then uses the supported exact fallback when found.
#'
#' @param executable `NULL` to discover the console, or a single absolute or
#'   explicit relative file path such as `./.venv/bin/judgmentllm`. On
#'   Windows, select the installed console `.exe`.
#' @param managed Require a reviewed managed backend and a compatible runtime.
#' @return A list containing the resolved absolute `executable`, its checked
#'   `version`, and the `schemas` supported by the integration pin.
#' @details Install the reviewed wheel in a trusted local environment and
#'   install the optional R packages fs and processx. This function runs
#'   `judgmentllm --version` locally with a five-second timeout, a 4 KiB
#'   limit per output stream, and a restricted child environment. The
#'   version establishes compatibility. Use the bundled
#'   `judgmentllm-compatibility.json` to verify the wheel's provenance
#'   separately. Scientific workflows can run without JudgmentLLM.
#' @seealso [llm_compare_pair()] for the existing comparison interface.
#' @family installed backend
#' @md
#' @export
pairwisellm_backend <- function(executable = NULL, managed = FALSE) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  managed <- pairwise_value(managed, "logical", "managed")
  pin <- read_backend_pin()
  if (managed) {
    return(pairwise_current_managed_backend(executable, pin))
  }
  backend <- check_installed_backend(executable, pin, versions = pairwise_supported_backend_versions(pin))
  backend
}

pairwise_current_managed_backend <- function(executable, pin = read_backend_pin(), payload = NULL,
                                               execution_deadline = NULL) {
  roles <- pairwise_saved_backend_roles(pin, payload)
  preferred <- function(backend) {
    identical(backend$managed$package_payload_sha256, pin[[roles[[1L]]]]$package_payload_sha256)
  }
  pairwise_discover_managed_backend(executable, function(path) {
    pairwise_check_backend_identity(path, pin, roles, "managed execution", "pairwisellm_managed_backend",
      execution_deadline = execution_deadline)$backend
  }, preferred)
}

pairwise_saved_backend_roles <- function(pin, payload) {
  roles <- intersect(pairwise_current_managed_roles, names(pin))
  if (!is.null(payload)) {
    roles <- intersect(pairwise_managed_backend_roles, names(pin))
    roles <- roles[vapply(pin[roles], function(record) identical(record$package_payload_sha256, payload), logical(1L))]
    if (!length(roles)) pairwise_original_live_error("backend identity")
  }
  roles
}

pairwise_managed_upgrade <- function() {
  issue <- judgment_install_problem()
  if (!is.null(issue)) stop(errorCondition(issue, class = "pairwisellm_managed_backend_unavailable"))
  stop(errorCondition(paste(
    "New managed comparisons require the current JudgmentLLM backend.",
    "Run pairwiseLLM::install_backend() and remove or update any older explicit executable selection."
  ), class = "pairwisellm_managed_backend_unavailable"))
}

pairwise_new_managed_backend <- function(executable, pin = read_backend_pin(),
                                         execution_deadline = NULL) {
  tryCatch(pairwise_discover_managed_backend(executable, function(path) {
    pairwise_check_backend_identity(path, pin, pairwise_managed_backend_role,
      "managed preparation", "pairwisellm_managed_backend",
      execution_deadline = execution_deadline)$backend
  }), error = function(e) {
    if (inherits(e, "pairwisellm_execution_deadline")) stop(e)
    pairwise_managed_upgrade()
  })
}

pairwise_probe_current_managed_backend <- function(executable, pin, execution_deadline = NULL) {
  backend <- tryCatch(pairwise_current_managed_backend(executable, pin, execution_deadline = execution_deadline),
    pairwisellm_backend_not_found = function(e) NULL,
    pairwisellm_backend_process_error = function(e) NULL,
    pairwisellm_backend_version_failed = function(e) NULL,
    pairwisellm_invalid_backend_version = function(e) NULL,
    pairwisellm_unsupported_backend_version = function(e) NULL,
    pairwisellm_managed_backend_unavailable = function(e) NULL,
    pairwisellm_managed_backend_identity_unavailable = function(e) NULL,
    pairwisellm_managed_backend_build_mismatch = function(e) NULL)
  pairwise_check_execution_deadline(execution_deadline)
  backend
}

pairwise_supported_backend_versions <- function(pin) {
  unique(c(pin[[pairwise_managed_backend_role]]$version, pin$backend$version))
}

check_installed_backend <- function(executable, pin, execution_deadline = NULL,
                                    versions = pin$backend$version) {
  executable <- find_backend_executable(executable)
  version <- probe_backend_version(executable, versions, execution_deadline)
  list(executable = executable, version = version, schemas = pin$schemas)
}

probe_backend_version <- function(executable, expected, execution_deadline = NULL) {
  result <- run_backend_information(
    executable, "--version", timeout = 5, max_output_bytes = 4096L,
    execution_deadline = execution_deadline
  )
  if (!identical(result$status, 0L)) {
    stop(errorCondition(
      "JudgmentLLM's version check failed. Check the installation of the reviewed wheel.",
      class = "pairwisellm_backend_version_failed", status = result$status
    ))
  }
  check_backend_version(result$stdout, expected)
}

pairwise_check_backend_identity <- function(executable, pin, role, purpose, error_class,
                                             allow_legacy_preparation = FALSE, execution_deadline = NULL) {
  pairwise_check_execution_deadline(execution_deadline)
  expected <- lapply(role, function(name) pin[[name]])
  if (!pairwise_backend_explicit(executable) &&
      any(vapply(expected, function(x) !is.null(x$managed_installation_version), logical(1L)))) {
    return(pairwise_discover_managed_backend(executable, function(path) {
      pairwise_check_backend_identity(path, pin, role, purpose, error_class,
                                      allow_legacy_preparation, execution_deadline)
    }))
  }
  pin$backend <- expected[[1L]]
  pin$backend$version <- unique(vapply(expected, `[[`, "", "version"))
  backend <- check_installed_backend(executable, pin, execution_deadline)
  report <- probe_backend_identity(backend$executable, allow_legacy_preparation, execution_deadline)
  reinstall <- paste0("Install the reviewed ", paste(role, collapse = " or "), " wheel ",
                      "from judgmentllm-compatibility.json and select its console ",
                      "with `executable` or the pairwisellm.backend option.")
  data <- report$data
  # Older offline preparation consoles predate installed-identity. Only their
  # unknown-command response can select the version-only preparation path.
  if (allow_legacy_preparation && legacy_backend_identity(report)) {
    return(list(backend = backend, pin = NULL))
  }
  if (!valid_backend_identity(report, backend$version, expected)) {
    stop(errorCondition(
      paste0("Could not verify the installed JudgmentLLM build for ", purpose, ". ", reinstall),
      class = paste0(error_class, "_identity_unavailable")
    ))
  }
  observed <- data[["package_payload_sha256"]]
  digests <- vapply(expected, `[[`, "", "package_payload_sha256")
  selected <- match(observed, digests)
  if (is.na(selected) || !identical(expected[[selected]]$version, backend$version)) {
    stop(errorCondition(
      sprintf("Wrong JudgmentLLM build for %s at version %s. %s", purpose, backend$version, reinstall),
      class = paste0(error_class, "_build_mismatch"), package_version = backend$version,
      expected_payload_sha256 = digests, observed_payload_sha256 = observed
    ))
  }
  selected_pin <- expected[[selected]]
  if (!is.null(selected_pin$managed_installation_version)) {
    backend$managed <- pairwise_verify_managed_backend(backend, selected_pin, execution_deadline)
    backend$ordinary_capability_contract_version <- selected_pin$ordinary_capability_contract_version
  }
  list(backend = backend, identity = data, pin = selected_pin)
}

probe_backend_identity <- function(executable, include_unknown = FALSE, execution_deadline = NULL) {
  command <- "installed-identity"
  report <- tryCatch({
    result <- run_backend_information(executable, c(command, "--json"),
                                  timeout = 5, max_output_bytes = 4096L,
                                  execution_deadline = execution_deadline)
    if (identical(result$status, 0L)) {
      parse_backend_control(result$stdout, command)
    } else if (include_unknown && identical(result$status, 2L)) {
      parse_backend_control(result$stdout, "unknown")
    }
  }, pairwisellm_backend_process_error = function(e) NULL,
     pairwisellm_invalid_backend_control = function(e) NULL,
     pairwisellm_unsupported_backend_schema = function(e) NULL)
  pairwise_check_execution_deadline(execution_deadline)
  report
}

legacy_backend_identity <- function(report) {
  identical(report$command, "unknown") && identical(report$status, "error") &&
    identical(report$error$category, "usage") && is.null(report$run_id) &&
    is.null(report$run_status) && !length(report$artifacts) && !length(report$data)
}

valid_backend_identity <- function(report, version, expected) {
  data <- report$data
  identical(report$status, "ok") && is.null(report$error) &&
    is.null(report$run_id) && is.null(report$run_status) && !length(report$artifacts) &&
    any(vapply(expected, function(x) {
      identical(data[["installed_identity_version"]], x$installed_identity_version)
    }, logical(1L))) &&
    identical(data[["package_version"]], version) &&
    pairwise_sha256(data[["package_payload_sha256"]])
}

read_backend_pin <- function() {
  path <- system.file("judgmentllm-compatibility.json", package = "pairwiseLLM",
                      mustWork = TRUE)
  jsonlite::read_json(path)
}

require_backend_package <- function(package, version = NULL) {
  if (!requireNamespace(package, quietly = TRUE) ||
      (!is.null(version) && utils::packageVersion(package) < version)) {
    minimum <- if (is.null(version)) "" else paste0(" >= ", version)
    stop(errorCondition(
      sprintf("Install the optional R package %s%s to use JudgmentLLM.", package, minimum),
      class = "pairwisellm_backend_dependency_missing"
    ))
  }
}

find_backend_executable <- function(executable = NULL) {
  require_backend_package("fs")
  source <- "the `executable` argument"
  if (is.null(executable)) {
    executable <- getOption("pairwisellm.backend")
    source <- "the `pairwisellm.backend` option"
  }
  if (is.null(executable)) {
    executable <- Sys.getenv("PAIRWISELLM_BACKEND")
    source <- "`PAIRWISELLM_BACKEND`"
    if (!nzchar(executable)) executable <- NULL
  }

  if (is.null(executable)) {
    source <- "`PATH`"
    candidates <- pairwise_backend_path_candidates()
    for (candidate in candidates) {
      resolved <- judgment_automatic_console(candidate, candidates)
      if (!is.null(resolved)) return(resolved)
    }
  } else {
    resolved <- resolve_backend_file(executable)
    if (!is.null(resolved)) {
      return(tryCatch(
        judgment_check_selected(executable, resolved),
        error = function(e) stop(errorCondition(
          "The selected JudgmentLLM installation failed verification. Run install_backend() and clear the old selection. Keep your saved runs.",
          source = source, installation = TRUE, class = "pairwisellm_backend_not_found"
        ))
      ))
    }
  }

  issue <- if (identical(source, "`PATH`")) judgment_install_problem()
  if (!is.null(issue)) stop(errorCondition(issue, source = source, installation = TRUE,
    class = "pairwisellm_backend_not_found"))
  stop(errorCondition(
    sprintf(paste0("No usable JudgmentLLM executable found via %s. ",
                   "Set `pairwisellm_backend(executable = ...)` to the console ",
                   "from the reviewed JudgmentLLM wheel."), source),
    class = "pairwisellm_backend_not_found", source = source
  ))
}

pairwise_backend_explicit <- function(executable) {
  !is.null(executable) || !is.null(getOption("pairwisellm.backend")) ||
    nzchar(Sys.getenv("PAIRWISELLM_BACKEND"))
}

pairwise_backend_path_candidates <- function() {
  directories <- strsplit(Sys.getenv("PATH"), .Platform$path.sep, fixed = TRUE)[[1L]]
  windows <- .Platform$OS.type == "windows"
  command <- if (windows) "judgmentllm.exe" else "judgmentllm"
  user_install <- file.path(tools::R_user_dir("judgmentllm", "data"), "local-backend",
                            if (windows) "Scripts" else "bin")
  judgment_backend_candidates(file.path(c(user_install, directories[nzchar(directories)]), command))
}

pairwise_discover_managed_backend <- function(executable, check, preferred = NULL) {
  if (pairwise_backend_explicit(executable)) return(check(executable))
  require_backend_package("fs")
  first_failure <- fallback <- NULL
  candidates <- pairwise_backend_path_candidates()
  for (candidate in candidates) {
    path <- judgment_automatic_console(candidate, candidates)
    if (is.null(path)) next
    result <- tryCatch(check(path), error = function(e) {
      if (inherits(e, "pairwisellm_execution_deadline")) stop(e)
      if (!inherits(e, c("pairwisellm_backend_process_error", "pairwisellm_backend_version_failed",
        "pairwisellm_invalid_backend_version", "pairwisellm_unsupported_backend_version",
        "pairwisellm_managed_backend_unavailable")) &&
        !any(endsWith(class(e), "_build_mismatch") | endsWith(class(e), "_identity_unavailable"))) {
        stop(e)
      }
      e
    })
    if (inherits(result, "error")) {
      first_failure <- first_failure %||% result
    } else {
      if (is.null(preferred) || preferred(result)) return(result)
      fallback <- fallback %||% result
    }
  }
  if (!is.null(fallback)) return(fallback)
  if (!is.null(first_failure)) stop(first_failure)
  check(find_backend_executable())
}

resolve_backend_file <- function(path) {
  windows <- .Platform$OS.type == "windows"
  separator <- if (windows) "[/\\\\]" else "/"
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !grepl(separator, path, useBytes = TRUE)) return(NULL)

  tryCatch({
    if (!windows) path <- judgment_posix_path(path)
    path <- path.expand(path)
    if (windows && !grepl("\\.exe$", path, ignore.case = TRUE, useBytes = TRUE)) return(NULL)
    type <- backend_file_type(path)
    if (!type %in% c("file", "symlink")) return(NULL)
    resolved <- normalizePath(path, winslash = "/", mustWork = TRUE)
    if (backend_file_is_executable(resolved)) resolved
  }, warning = function(w) NULL, error = function(e) NULL)
}

backend_file_type <- function(path) {
  # fs converts unmarked paths to UTF-8. On POSIX give its stat call bytes.
  if (.Platform$OS.type == "unix") Encoding(path) <- "bytes"
  native <- windows_retained_path(path)
  if (!identical(native, path)) {
    return(if (windows_retained_regular(native)) "file" else NA_character_)
  }
  fs::file_info(path, fail = FALSE, follow = FALSE)$type
}

backend_file_is_executable <- function(path) {
  isTRUE(backend_file_type(path) == "file") && file.access(path, mode = 1L) == 0L
}

# The version string verifies the CLI protocol. The wheel hash verifies the artifact.
check_backend_version <- function(stdout, expected) {
  pattern <- "\\Ajudgmentllm ([0-9][0-9A-Za-z.+!-]*)(?:\\r?\\n)?\\z"
  if (!grepl(pattern, stdout, perl = TRUE, useBytes = TRUE)) {
    stop(errorCondition(
      "Expected one version line from `judgmentllm --version`. Check the reviewed wheel.",
      class = "pairwisellm_invalid_backend_version"
    ))
  }
  version <- sub(pattern, "\\1", stdout, perl = TRUE, useBytes = TRUE)
  if (!version %in% expected) {
    # Only conventional release versions belong in public diagnostics.
    public_version <- grepl(
      "\\A[0-9]{1,3}(?:\\.[0-9]{1,3}){1,3}(?:(?:a|b|rc)[0-9]{1,3})?\\z",
      version, perl = TRUE, useBytes = TRUE
    )
    stop(errorCondition(
      sprintf("Unsupported JudgmentLLM version. Use a reviewed JudgmentLLM wheel for %s.",
              paste(expected, collapse = " or ")),
      class = "pairwisellm_unsupported_backend_version", expected_version = expected,
      version = if (public_version) version
    ))
  }
  version
}

backend_json_object <- function(value) {
  !is.null(names(value)) && !anyDuplicated(names(value))
}

backend_json_string <- function(value) {
  is.character(value) && length(value) == 1L
}

# Decode the common control envelope. Command-specific payloads belong to
# their callers. Keep exit status and stderr in the separate process result.
parse_backend_control <- function(stdout, command) {
  envelope <- tryCatch(
    jsonlite::parse_json(stdout),
    error = function(e) NULL
  )
  expected <- read_backend_pin()$schemas$control_envelope
  if ("schema_version" %in% names(envelope) &&
      !identical(envelope$schema_version, expected)) {
    stop(errorCondition(
      sprintf("Unsupported JudgmentLLM control schema. Expected schema %s.", expected),
      class = "pairwisellm_unsupported_backend_schema", expected_schema = expected
    ))
  }
  invalid_control <- function() {
    stop(errorCondition(
      "JudgmentLLM returned an invalid control response.",
      class = "pairwisellm_invalid_backend_control"
    ))
  }
  fields <- c("schema_version", "command", "status", "run_id", "run_status",
              "artifacts", "data", "error")
  run_states <- c("created", "submitted", "running", "completed", "partial", "failed", "cancelled")
  if (!backend_json_object(envelope) ||
      !setequal(names(envelope), fields) ||
      !backend_json_string(envelope$command) ||
      !identical(envelope$command, command) ||
      !backend_json_string(envelope$status) ||
      !envelope$status %in% c("ok", "partial", "error") ||
      !(is.null(envelope$run_id) || backend_json_string(envelope$run_id)) ||
      !(is.null(envelope$run_status) ||
        (backend_json_string(envelope$run_status) && envelope$run_status %in% run_states)) ||
      !backend_json_object(envelope$artifacts) || !backend_json_object(envelope$data)) {
    invalid_control()
  }
  # Artifact references are nullable absolute paths on POSIX or Windows.
  absolute_path <- r"{^(/|[A-Za-z]:[/\\]|\\\\[^/\\]+[/\\][^/\\]+)}"
  valid_artifacts <- vapply(envelope$artifacts, function(path) {
    is.null(path) || (backend_json_string(path) && grepl(absolute_path, path, useBytes = TRUE))
  }, logical(1L))
  if (!all(valid_artifacts)) invalid_control()

  error <- envelope$error
  if (!is.null(error)) {
    categories <- c("usage", "validation", "unsupported_capability", "not_found", "execution",
                    "partial_completion", "interrupted", "internal", "retry_account_unverified")
    if (!backend_json_object(error) ||
        !setequal(names(error), c("category", "message", "retryable")) ||
        !backend_json_string(error$category) || !error$category %in% categories ||
        !backend_json_string(error$message) ||
        !is.logical(error$retryable) || length(error$retryable) != 1L) {
      invalid_control()
    }
  }
  envelope
}
