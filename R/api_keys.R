#' Internal: resolve API key with helpful guidance
#'
#' This helper is used by backend-specific functions such as
#' `.openai_api_key()` and `.anthropic_api_key()` to retrieve an API key from
#' either an explicit argument or an environment variable. If no key can be
#' found, it throws an informative error describing how to set the key.
#'
#' @param api_key Optional key value supplied directly by the user. If this is a
#'   non-empty character scalar, it is returned as-is.
#' @param env_var Name of the environment variable to use when `api_key` is
#'   `NULL` or empty.
#' @param service Human-readable service name used in the error message (for
#'   example `"OpenAI"` or `"Anthropic"`).
#'
#' @keywords internal
#' @noRd
.get_api_key <- function(api_key = NULL, env_var, service = env_var) {
  # 1) Use explicit api_key if supplied and non-empty
  if (!is.null(api_key) &&
    is.character(api_key) &&
    length(api_key) == 1L &&
    nzchar(api_key)) {
    return(api_key)
  }

  # 2) Fall back to environment variable
  key <- Sys.getenv(env_var, unset = "")
  if (nzchar(key)) {
    return(key)
  }

  # 3) Informative error if nothing was found
  stop(
    "No API key found for ", service, ".\n",
    "Please either:\n",
    "  - Set the ", env_var, " environment variable, or\n",
    "  - Supply `api_key` explicitly to the function you are calling.\n\n",
    "Common ways to set a key in R:\n",
    "  - For the current session only:\n",
    "      Sys.setenv(", env_var, ' = "YOUR_KEY_HERE")\n',
    "  - Persistently (recommended):\n",
    "      usethis::edit_r_environ()\n",
    "    and add a line such as:\n",
    "      ", env_var, ' = "YOUR_KEY_HERE"\n\n',
    "After editing .Renviron, restart R (Session -> Restart R in RStudio) ",
    "so the change takes effect.",
    call. = FALSE
  )
}

llm_api_key_variables <- c(
  openai = "OPENAI_API_KEY",
  anthropic = "ANTHROPIC_API_KEY",
  gemini = "GEMINI_API_KEY",
  vertex = "VERTEX_API_KEY",
  together = "TOGETHER_API_KEY",
  typesafe = "TYPESAFE_API_KEY"
)

#' Check configured API keys for LLM backends
#'
#' This function inspects the current R session for configured API keys
#' used by pairwiseLLM. It checks for known environment variables such as
#' `OPENAI_API_KEY`, `ANTHROPIC_API_KEY`, `GEMINI_API_KEY`, `VERTEX_API_KEY`,
#' `TOGETHER_API_KEY`, and `TYPESAFE_API_KEY`, and returns a small tibble
#' summarising which keys are available.
#'
#' It does **not** print or return the key values themselves - only whether
#' each key is present. This makes it safe to run in logs, scripts, and
#' shared environments.
#'
#' @param verbose Logical; if `TRUE` (default), prints a human-readable
#'   summary to the console describing which keys are set and how to
#'   configure missing ones.
#'
#' @return A tibble (data frame) with one row per backend and columns:
#' \describe{
#'   \item{backend}{Short backend identifier, e.g. `"openai"`, `"anthropic"`,
#'   `"gemini"`, `"vertex"`, `"together"`, `"typesafe"`.}
#'   \item{service}{Human-readable service name, e.g. `"OpenAI"`,
#'   `"Anthropic"`, `"Google Gemini"`, `"Vertex AI Gemini API"`,
#'   `"Together.ai"`, `"TypeSafe"`.}
#'   \item{env_var}{Name of the environment variable that is checked.}
#'   \item{has_key}{Logical flag indicating whether the key is set and
#'   non-empty.}
#' }
#'
#' @examples
#' # In an interactive session, quickly check which keys are configured:
#' check_llm_api_keys()
#'
#' # In non-interactive scripts, you can disable messages and just use the
#' # result:
#' status <- check_llm_api_keys(verbose = FALSE)
#' status
#'
#' @seealso [llm_compare_pair()], [submit_llm_pairs()], [typesafe_compare_pair_live()]
#' @family live backends
#' @export
check_llm_api_keys <- function(verbose = TRUE) {
  backends <- names(llm_api_key_variables)
  services <- c(
    "OpenAI",
    "Anthropic",
    "Google Gemini",
    "Vertex AI Gemini API",
    "Together.ai",
    "TypeSafe"
  )
  env_vars <- unname(llm_api_key_variables)

  values <- vapply(
    env_vars,
    function(v) Sys.getenv(v, unset = ""),
    FUN.VALUE = character(1L)
  )
  has_key <- nzchar(values)

  res <- tibble::tibble(
    backend = backends,
    service = services,
    env_var = env_vars,
    has_key = has_key
  )

  if (isTRUE(verbose)) {
    any_set <- any(has_key)
    all_set <- all(has_key)
    none_set <- !any_set

    if (all_set) {
      message(
        "All known LLM API keys are set: ",
        paste(env_vars, collapse = ", "),
        "."
      )
    } else if (none_set) {
      message(
        "No LLM API keys are currently set for known backends:\n",
        "  - OpenAI:         OPENAI_API_KEY\n",
        "  - Anthropic:      ANTHROPIC_API_KEY\n",
        "  - Google Gemini:  GEMINI_API_KEY\n",
        "  - Vertex AI:      VERTEX_API_KEY\n",
        "  - Together.ai:    TOGETHER_API_KEY\n",
        "  - TypeSafe:       TYPESAFE_API_KEY\n",
        "\n",
        "Use `usethis::edit_r_environ()` to add the keys persistently, e.g.:\n",
        '  OPENAI_API_KEY    = "YOUR_OPENAI_KEY_HERE"\n',
        '  ANTHROPIC_API_KEY = "YOUR_ANTHROPIC_KEY_HERE"\n',
        '  GEMINI_API_KEY    = "YOUR_GEMINI_KEY_HERE"\n',
        '  VERTEX_API_KEY    = "YOUR_VERTEX_KEY_HERE"\n',
        '  TOGETHER_API_KEY  = "YOUR_TOGETHER_KEY_HERE"\n',
        '  TYPESAFE_API_KEY  = "YOUR_TYPESAFE_KEY_HERE"'
      )
    } else {
      message("Some LLM API keys are not set:")
      for (i in seq_along(env_vars)) {
        if (has_key[i]) {
          message(
            "- ", services[i], " (", backends[i], "): ",
            env_vars[i], " is set."
          )
        } else {
          msg <- paste0(
            "- ", services[i], " (", backends[i], "): ", env_vars[i],
            " is not set.\n",
            "  Set it for this session with:\n",
            "    Sys.setenv(", env_vars[i], ' = "YOUR_KEY_HERE")\n',
            "  Or persistently via:\n",
            "    usethis::edit_r_environ()\n",
            "  and add a line like:\n",
            "    ", env_vars[i], ' = "YOUR_KEY_HERE"'
          )
          message(msg)
        }
      }
    }
  }

  res
}

# TypeSafe validates header-safe keys without changing other providers' behavior.
.typesafe_api_key <- function(api_key = NULL) {
  valid <- function(key) {
    .decision_string(key) && !grepl("[[:space:][:cntrl:]]", key)
  }
  if (!is.null(api_key) && !identical(api_key, "") && !valid(api_key)) {
    rlang::abort("`api_key` must be a nonempty character scalar without whitespace or control characters.")
  }
  key <- .get_api_key(api_key, env_var = "TYPESAFE_API_KEY", service = "TypeSafe")
  if (!valid(key)) rlang::abort("TYPESAFE_API_KEY must not contain whitespace or control characters.")
  key
}

#' Internal: Google Gemini API key helper
#'
#' This is a thin wrapper around `.get_api_key()` for the Google Gemini backend.
#' It looks for a `GEMINI_API_KEY` environment variable by default and can be
#' overridden explicitly via the `api_key` argument.
#'
#' @param api_key Optional character scalar. If `NULL` or an empty string, the
#'   helper falls back to `Sys.getenv("GEMINI_API_KEY")`.
#'
#' @keywords internal
.gemini_api_key <- function(api_key = NULL) {
  .get_api_key(
    api_key = api_key,
    env_var = "GEMINI_API_KEY",
    service = "Google Gemini"
  )
}

#' Internal: Vertex AI Gemini API key helper
#'
#' This is a thin wrapper around `.get_api_key()` for the Vertex AI Gemini
#' backend. It looks for a `VERTEX_API_KEY` environment variable by default and
#' can be overridden explicitly via the `api_key` argument.
#'
#' @param api_key Optional character scalar. If `NULL` or an empty string, the
#'   helper falls back to `Sys.getenv("VERTEX_API_KEY")`.
#'
#' @keywords internal
.vertex_api_key <- function(api_key = NULL) {
  .get_api_key(
    api_key = api_key,
    env_var = "VERTEX_API_KEY",
    service = "Vertex AI Gemini API"
  )
}

#' Internal: Together.ai API key helper
#'
#' This is a thin wrapper around `.get_api_key()` for the Together.ai backend.
#' It looks for a `TOGETHER_API_KEY` environment variable by default and can be
#' overridden explicitly via the `api_key` argument.
#'
#' @param api_key Optional character scalar. If `NULL` or an empty string, the
#'   helper falls back to `Sys.getenv("TOGETHER_API_KEY")`.
#'
#' @keywords internal
.together_api_key <- function(api_key = NULL) {
  .get_api_key(
    api_key = api_key,
    env_var = "TOGETHER_API_KEY",
    service = "Together.ai"
  )
}
