#' Check your local JudgmentLLM setup
#'
#' Find the selected console offline and check its version and installed build
#' identity. Use a trusted installation. Discovery follows
#' [pairwisellm_backend()] and keeps an explicit selection when a probe fails.
#' Without a selection, it prefers a trusted managed installation.
#' An installed JudgmentLLM 0.1.0a3 can still be selected for an earlier run.
#'
#' @param provider Optional provider ID for a local API-key presence check.
#'   Use `"openai"`, `"anthropic"`, `"gemini"`, `"vertex"`, `"together"`,
#'   `"typesafe"`, or `"ollama"`. See [check_llm_api_keys()] for the primary
#'   variables used by pairwiseLLM. The Gemini Developer check includes
#'   `GOOGLE_API_KEY` and `GEMINI_API_KEY`. The Vertex check covers the
#'   pairwiseLLM API-key variable `VERTEX_API_KEY`. Ollama has no key variable.
#' @param executable Optional path to the console, as in [pairwisellm_backend()].
#' @param quiet Suppress messages. Defaults to `TRUE` in noninteractive R.
#' @param details Include the resolved console path, reported package payload
#'   fingerprint and matching compatibility record names when available.
#' @return Invisibly, a list of diagnostics. Each includes a `status`
#'   and a `message` (`NULL` for a skipped check).
#'   \describe{
#'     \item{`backend`}{`available`, `missing`, `unusable` or `incompatible`.
#'     Includes the reported `version` when safe to display. For incompatible
#'     versions, only conventional release and prerelease numbers are shown.}
#'     \item{`build`}{`verified` for a reviewed package payload,
#'     `unrecognized` for a compatible identity with no fingerprint match,
#'     `unavailable` when the console cannot supply a usable identity, or
#'     `not_checked` when the version check did not pass.}
#'     \item{`credentials`}{`present`, `missing`, `not_applicable` or
#'     `not_checked`. Includes the selected `provider`, named logical
#'     `presence` flags, and `authentication` and `route_access` fields
#'     that remain `"unknown"`.}
#'   }
#' @details When a console is available, `backend$kit` identifies the launcher.
#'   `current` means the verified installation matches this platform's release.
#'   Other values are `superseded`, `historical`, `external` and `unverified`.
#'   Build verification compares the installed package payload
#'   reported by the console with the bundled `judgmentllm-compatibility.json`
#'   records. Wheel integrity and workflow-specific compatibility require
#'   their own checks. Older consoles may support only the version check.
#'
#'   To select the reviewed console for your workflow, pass its path as `executable` to
#'   check it once. To select it for subsequent calls in the current R session,
#'   set `options(pairwisellm.backend = "/path/to/judgmentllm")`. Then run
#'   `check_setup(quiet = FALSE)` again to confirm the fingerprint matches a
#'   reviewed build. The returned report gives this result as
#'   `build$status = "verified"`. On Windows, use the path to the console `.exe`.
#'   The installed study handoff guide describes how to install and select the
#'   supported fallback. Open it with
#'   `system.file("examples", "study-handoff", "README.md", package = "pairwiseLLM")`.
#'
#'   Credential checks inspect nonblank variables in the current R session.
#'   Keyrings, cloud identity, provider authentication and route access are
#'   outside this check. The diagnostic runs without credential handoff,
#'   provider requests or changes to installation or configuration.
#' @examples
#' \dontrun{
#' check_setup(provider = "openai", quiet = FALSE)
#' report <- check_setup(provider = "openai")
#' report$build$status
#' }
#' @seealso [check_llm_api_keys()]
#' @family installed backend
#' @export
check_setup <- function(provider = NULL, executable = NULL,
                        quiet = !interactive(), details = FALSE) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  if (!is.null(provider) &&
      !(backend_json_string(provider) && provider %in% c(names(llm_api_key_variables), "ollama"))) {
    stop("Select one exact provider ID. See ?check_setup for the available IDs.", call. = FALSE)
  }
  if (!identical(quiet, TRUE) && !identical(quiet, FALSE)) {
    stop("`quiet` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!identical(details, TRUE) && !identical(details, FALSE)) {
    stop("`details` must be TRUE or FALSE.", call. = FALSE)
  }

  pin <- read_backend_pin()
  resolved <- NULL
  version <- tryCatch({
    managed <- if (!pairwise_backend_explicit(executable)) {
      pairwise_probe_current_managed_backend(executable, pin)
    }
    resolved <- managed$executable %||% find_backend_executable(executable)
    managed$version %||% probe_backend_version(resolved, pairwise_supported_backend_versions(pin))
  }, pairwisellm_backend_not_found = identity,
     pairwisellm_backend_dependency_missing = identity,
     pairwisellm_backend_process_error = identity,
     pairwisellm_backend_version_failed = identity,
     pairwisellm_invalid_backend_version = identity,
     pairwisellm_unsupported_backend_version = identity)

  backend <- setup_backend_status(version)
  if (backend$status == "missing" && dir.exists(judgment_install_root()) &&
      length(list.dirs(judgment_install_root(), recursive = FALSE))) {
    backend$status <- "unusable"
    backend$message <- paste("The per-user JudgmentLLM installation is incomplete or unusable.",
                             "Run pairwiseLLM::install_backend() to repair it.")
  }
  if (details && !is.null(resolved)) backend$executable <- resolved
  build <- if (identical(backend$status, "available")) {
    backend$kit <- judgment_selected_kit(resolved)
    if (identical(backend$kit, "superseded")) backend$message <- judgment_launcher_update()
    setup_build_status(resolved, version, pin, details)
  } else {
    list(status = "not_checked", message = NULL)
  }
  platform <- judgment_platform()
  report <- list(
    package = list(status = "available", version = as.character(utils::packageVersion("pairwiseLLM")),
                   message = paste("pairwiseLLM", utils::packageVersion("pairwiseLLM"))),
    platform = list(status = if (!platform$recognized) "unsupported" else if (platform$asset_available) "supported" else "asset_unavailable",
                    target = platform$target, r_architecture = platform$r,
                    native_architecture = platform$native, asset_available = platform$asset_available,
                    message = if (!platform$recognized) "Use a supported native R installation."
                      else if (!platform$asset_available) "This R build has no pinned backend asset for your platform."),
    backend = backend, build = build, credentials = setup_credential_status(provider))

  if (!quiet) {
    for (diagnostic in report) {
      if (!is.null(diagnostic$message)) message(diagnostic$message)
    }
  }
  invisible(report)
}

setup_backend_status <- function(version) {
  if (!inherits(version, "error")) {
    return(list(status = "available", message = paste("Found JudgmentLLM", version),
                version = version))
  }
  if (inherits(version, "pairwisellm_backend_not_found")) {
    if (isTRUE(version$installation)) {
      return(list(status = "unusable", message = conditionMessage(version), version = NULL))
    }
    missing <- identical(version$source, "`PATH`")
    description <- if (missing) {
      "No JudgmentLLM installation was found."
    } else {
      paste("The JudgmentLLM selection from", version$source, "is not usable.")
    }
    return(list(
      status = if (missing) "missing" else "unusable",
      message = paste(description,
                      "Run pairwiseLLM::install_backend() once, then check_setup() again. See the README for offline setup."),
      version = NULL
    ))
  }
  incompatible <- inherits(version, "pairwisellm_unsupported_backend_version")
  status <- if (incompatible) "incompatible" else "unusable"
  message <- conditionMessage(version)
  observed <- version$version
  if (incompatible && !is.null(observed)) {
    message <- paste0("Found JudgmentLLM ", observed, ". ", message)
  }
  list(status = status, message = message, version = observed)
}

setup_build_status <- function(executable, version, pin, details) {
  expected <- Filter(function(record) {
    is.list(record) && identical(record$name, "judgmentllm") &&
      identical(record$version, version) && !is.null(record$installed_identity_version) &&
      pairwise_sha256(record$package_payload_sha256)
  }, pin)
  report <- probe_backend_identity(executable, include_unknown = TRUE)
  guidance <- paste("Select the reviewed console for your workflow.",
                    "See ?check_setup for how to select it.")
  if (!valid_backend_identity(report, version, expected)) {
    description <- if (legacy_backend_identity(report)) {
      "This console supports the version check only. It does not provide installed build identity."
    } else {
      "This console could not supply a usable installed build identity."
    }
    return(list(status = "unavailable", message = paste(description, guidance)))
  }

  data <- report$data
  roles <- names(expected)[vapply(expected, function(record) {
    identical(data$installed_identity_version, record$installed_identity_version) &&
      identical(data$package_payload_sha256, record$package_payload_sha256)
  }, logical(1L))]
  result <- if (length(roles)) {
    message <- if ("anthropic_comparative_haiku_reader" %in% roles) {
      paste("Verified for read-only access to named V3 audits for Haiku comparative Messages Batch",
            "prepared with the reviewed JudgmentLLM #219 wheel.",
            "Use the reviewed workflow build for receipt recovery, preparation, submission and collection.")
    } else {
      paste("The installed package fingerprint matches a reviewed JudgmentLLM build.",
            "See your workflow guide for supported actions.")
    }
    list(status = "verified", message = message)
  } else {
    list(status = "unrecognized",
         message = paste("The installed package fingerprint matches no reviewed JudgmentLLM build.",
                         guidance))
  }
  managed_roles <- intersect(pairwise_managed_backend_roles, roles)
  if (length(managed_roles) == 1L) {
    managed <- tryCatch(pairwise_verify_managed_backend(list(executable = executable),
                                                        pin[[managed_roles[[1L]]]]),
      pairwisellm_managed_backend_unavailable = function(e) NULL,
      pairwisellm_backend_process_error = function(e) NULL,
      pairwisellm_invalid_backend_control = function(e) NULL)
    if (is.null(managed)) {
      result$status <- "unavailable"
      result$message <- paste("The managed JudgmentLLM runtime could not be verified.",
                              "See the installed study handoff guide for the supported setup.")
    } else if (identical(managed_roles, "managed_study_backend_package_g")) {
      result$message <- paste("The supported exact JudgmentLLM fallback is available.",
                              "Use the current reviewed build for newly supported capabilities.")
    }
    if (details) result$managed <- managed
  }
  if (details) {
    result$package_payload_sha256 <- data$package_payload_sha256
    result$roles <- roles
  }
  result
}

setup_credential_status <- function(provider) {
  result <- list(status = "not_checked", message = NULL, provider = provider,
                 presence = stats::setNames(logical(), character()),
                 authentication = "unknown", route_access = "unknown")
  if (is.null(provider)) return(result)
  unknown <- "Provider authentication and route access are unknown."
  if (identical(provider, "ollama")) {
    result$status <- "not_applicable"
    result$message <- paste("Ollama has no API-key variable.", unknown)
    return(result)
  }
  variables <- llm_api_key_variables[[provider]]
  if (identical(provider, "gemini")) variables <- c("GOOGLE_API_KEY", variables)
  result$presence <- vapply(variables, function(name) !is.null(pairwise_batch_key(name)), logical(1L))
  result$status <- if (any(result$presence)) "present" else "missing"
  flags <- paste0(variables, " ", ifelse(result$presence, "is nonblank", "is unset or blank"))
  result$message <- paste0(paste(flags, collapse = ", "), ". ", unknown)
  result
}
