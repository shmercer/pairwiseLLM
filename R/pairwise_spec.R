#' Configure offline pairwise JudgmentLLM work
#'
#' @param provider,endpoint,model Exact JudgmentLLM route and model IDs.
#' @param input Response CSV or JSONL path, or a named list with `path` and
#'   optional `format` and `allow_empty_text`. An ordinary Decisions
#'   specification also accepts a data frame with character `item_id`
#'   and `text` columns.
#' @param criteria A data frame with character columns `trait_id`, `name` and
#'   `description` in criterion order, or a backend criteria JSON/YAML path.
#' @param pairs,pair_presentations Path to scheduled pair rows, or for V4
#'   a path to the backend's explicit presentation sources. In an ordinary
#'   Decisions specification, supply a [make_pairwise_decisions_design()]
#'   result as `pair_presentations`. Supply exactly one source.
#' @param schema_version `3` for generative comparisons or `4` for Decisions.
#'   When omitted, supplying `pair_presentations` selects Decisions.
#' @param prompt,generation,execution Controls from [pairwise_prompt()],
#'   [pairwise_generation()] and [pairwise_execution()]. V3 requires a prompt
#'   with a structured-output policy or a native mechanism.
#' @param exemplars Optional path to a backend exemplar JSON/YAML document.
#' @param capture Optional `"full"` or `"minimal"` evidence capture policy.
#' @param account_scope Optional nonsecret V3 account scope label for supported routes.
#' @param seed Optional whole-number pairing seed. Existing scheduled rows
#'   retain their recorded presentation order.
#' @param strict_capabilities,allow_ties Optional logical controls. V4 only
#'   permits `FALSE` for ties. V3 ties require a custom template.
#' @param probability_sum_tolerance Optional finite number in `[0, 1)`.
#' @param output_path Optional backend output path.
#' @param base_dir Existing directory against which to resolve relative paths.
#'   Defaults to the working directory when the configuration is constructed.
#' @param spec A configuration made with `pairwise_spec()`.
#' @param path Destination JSON file. Its parent must exist.
#' @return A typed configuration, one JSON document from `pairwise_spec_json()`,
#'   or the written path invisibly from `write_pairwise_spec()`.
#' @details These functions work without JudgmentLLM. They check types and
#'   contradictions. Use [validate_pairwise()] to check source contents,
#'   rendering safeguards and exact route/model admission. Serialized paths
#'   are absolute because the CLI resolves paths relative to the config file.
#'   Persist an inline template explicitly with [write_pairwise_template()]
#'   and refer to its file for standalone JSON export.
#'   For Decisions with data-frame responses and a fixed design, use
#'   [preview_pairwise()] or [prepare_pairwise_decisions_run()] to let the
#'   package materialize the inputs.
#' @examples
#' spec <- pairwise_spec("openai", "responses", "gpt-6-luna",
#'   input = "responses.jsonl", criteria = "criteria.json", pairs = "pairs.jsonl",
#'   prompt = pairwise_prompt(structured_output = "text"),
#'   execution = pairwise_execution(mode = "batch_native"))
#' cat(pairwise_spec_json(spec))
#' @seealso [write_pairwise_responses()], [preview_pairwise()]
#' @family installed backend
#' @export
pairwise_spec <- function(provider, endpoint, model, input, criteria, pairs = NULL,
                          schema_version = 3L, prompt = NULL, generation = NULL,
                          execution = NULL, pair_presentations = NULL, exemplars = NULL,
                          capture = NULL, account_scope = NULL, seed = NULL, strict_capabilities = NULL,
                          allow_ties = NULL, probability_sum_tolerance = NULL,
                          output_path = NULL, base_dir = getwd()) {
  if (missing(schema_version) && !is.null(pair_presentations)) schema_version <- 4L
  fields <- as.list(environment())
  fields$base_dir <- pairwise_base_dir(base_dir)
  spec <- structure(fields, class = "pairwise_spec")
  if (pairwise_has_decisions_design(spec)) {
    pairwise_decisions_data_spec(spec)
  } else {
    pairwise_spec_wire(spec)
  }
  spec
}

#' @rdname pairwise_spec
#' @export
pairwise_spec_json <- function(spec) {
  if (pairwise_has_decisions_design(spec)) {
    pairwise_config_error("spec", "use prepare_pairwise_decisions_run() with this in-memory design")
  }
  wire <- pairwise_spec_wire(spec)
  if (!is.null(wire$prompt$template)) {
    pairwise_config_error("prompt.template", "save it explicitly and set prompt.file for JSON export")
  }
  pairwise_encode_json(wire)
}

#' @rdname pairwise_spec
#' @export
write_pairwise_spec <- function(spec, path) {
  json <- pairwise_spec_json(spec)
  pairwise_write_file(path, function(con) writeBin(charToRaw(paste0(json, "\n")), con))
}

#' Typed JudgmentLLM pairwise controls
#'
#' @param temperature,top_p Optional finite sampling controls. Temperature
#'   is nonnegative and top-p is in `[0, 1]`. The wire preserves integer
#'   and floating-point sampling values, including zero.
#' @param max_output_tokens Optional positive whole-number output cap.
#' @param effort,reasoning_mode Optional V3 reasoning effort and mode strings.
#'   `"none"` is an explicit effort. The backend checks exact model support.
#' @param mode Optional `"live"`, `"bulk_live"` or V3 `"batch_native"`.
#' @param grouping Optional explicit V3 `"independent"` grouping.
#' @param explanations Optional logical. V4 permits only `FALSE`.
#' @param concurrency,requests_per_minute Optional positive whole-number
#'   limits. Requests per minute requires `"bulk_live"`.
#'   For managed Anthropic Messages Batch, concurrency limits outstanding
#'   original jobs in the saved run. Omitting it uses one outstanding job.
#' @param tier Optional V3 service tier. The backend checks route support.
#' @param cache_policy Optional `"off"`, the backend default for new runs,
#'   or `"explicit"` for a supported provider and execution mode. The installed
#'   backend validates the requested model, mode and settings.
#' @param cache_breakpoints Optional ordered list of one to four semantic
#'   selectors with `after` equal to `"assessment"`, `"output_instructions"`
#'   or `"exemplar"`. Exemplar selectors also require `exemplar_id`.
#' @param anthropic_cache_ttl Optional `"5m"` or `"1h"` for explicit Messages caching.
#' @param gemini_cache_ttl_seconds Optional positive lifetime in seconds for
#'   an explicit Gemini Developer named cache.
#' @param gemini_cache_max_creates Optional positive limit on named-cache
#'   creation attempts across a saved Gemini Developer run. Rejected and
#'   uncertain attempts count toward the limit, along with confirmed resources.
#' @param request_grouping Optional V4 list with `mode` (`"single"` or `"auto"`)
#'   optional `grouping_version = 1` and `max_questions_per_request`
#'   (positive and required for auto, 1 for
#'   single). Scheduled criterion rows remain singletons. Auto requires
#'   explicit presentation sources.
#' @param preset,file,template Optional V3 `"pairwise_forced_choice"` preset,
#'   a custom template file path, or an inline [pairwise_template()] object.
#'   Supply at most one. Omission uses the backend default for the task.
#' @param advanced Optional logical for a custom file template. For inline
#'   templates, set it in [pairwise_template()].
#' @param limits Optional named list of positive whole-number limits for
#'   `max_source_bytes`, `max_ast_nodes`, `max_ast_depth`,
#'   `max_loop_iterations` and `max_output_bytes`.
#' @param structured_output,native_mechanism Optional V3 output policy
#'   (`"text"`, `"auto"` or `"native"`) and the pinned CLI mechanism ID.
#'   Auto (also the backend default when omitted) and native require a
#'   mechanism. The backend checks mechanism and route compatibility.
#' @param output_order Optional explicit V3 `"together"` output layout.
#' @param output_instructions Optional V4 nonblank replacement text.
#'   `NULL` requests the backend default.
#' @param exemplar_ids_by_trait Optional V4 named list of ordered character
#'   vectors, one per criterion when exemplars are supplied. Use
#'   `character()` for an explicit empty selection.
#' @return Typed controls for [pairwise_spec()]. Omission and `NULL` leave
#'   controls unset. Empty generation and reasoning sections are omitted.
#' @seealso [pairwise_spec()], [validate_pairwise()]
#' @family installed backend
#' @export
pairwise_generation <- function(temperature = NULL, top_p = NULL, max_output_tokens = NULL,
                                effort = NULL, reasoning_mode = NULL) {
  fields <- list(temperature = temperature, top_p = top_p, max_output_tokens = max_output_tokens)
  fields$reasoning <- pairwise_present(list(effort = effort, mode = reasoning_mode))
  pairwise_section(fields, "generation")
}

#' @rdname pairwise_generation
#' @export
pairwise_execution <- function(mode = NULL, explanations = NULL, concurrency = NULL,
                               requests_per_minute = NULL, tier = NULL, cache_policy = NULL,
                               request_grouping = NULL, grouping = NULL) {
  fields <- list(mode = mode, explanations = explanations, concurrency = concurrency,
                 tier = tier, cache_policy = cache_policy, request_grouping = request_grouping,
                 grouping = grouping)
  if (!is.null(requests_per_minute)) {
    fields$bulk_limits <- list(requests_per_minute = requests_per_minute)
  }
  pairwise_section(fields, "execution")
}

#' @rdname pairwise_generation
#' @export
pairwise_prompt <- function(preset = NULL, file = NULL, template = NULL, advanced = NULL,
                            limits = NULL, structured_output = NULL, native_mechanism = NULL,
                            output_instructions = NULL, exemplar_ids_by_trait = NULL,
                            output_order = NULL, cache_breakpoints = NULL, anthropic_cache_ttl = NULL,
                            gemini_cache_ttl_seconds = NULL, gemini_cache_max_creates = NULL) {
  pairwise_section(as.list(environment()), "prompt")
}

pairwise_config_error <- function(field, message) {
  stop(errorCondition(sprintf("Invalid pairwise %s. %s.", field, message),
                      class = "pairwisellm_invalid_spec", field = field))
}

pairwise_present <- function(fields) {
  Filter(Negate(is.null), fields)
}

pairwise_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.object(x) && is.null(dim(x)) &&
    !is.na(x) && Encoding(x) != "bytes" && !is.na(iconv(x, to = "UTF-8"))
}

pairwise_id <- function(x) {
  pairwise_string(x) && nzchar(x) && identical(trimws(x), x) &&
    !grepl("[\\x00-\\x1f\\x7f]", x, perl = TRUE, useBytes = TRUE)
}

pairwise_number <- function(x) {
  (is.double(x) || is.integer(x)) && !is.object(x) && is.null(dim(x)) &&
    length(x) == 1L && is.finite(x)
}

pairwise_object <- function(x, field, required = character(), optional = character()) {
  keys <- names(x)
  if (!is.list(x) || is.object(x) ||
      (length(x) && (is.null(keys) || anyNA(keys) || anyDuplicated(keys))) ||
      !all(required %in% keys) || !all(keys %in% c(required, optional))) {
    pairwise_config_error(field, "expected an object with the documented fields")
  }
}

pairwise_value <- function(x, rule, field) {
  valid <- switch(rule[1L],
    id = pairwise_id(x),
    text = pairwise_string(x),
    nonblank = pairwise_string(x) && nzchar(trimws(x)),
    logical = is.logical(x) && length(x) == 1L && is.null(dim(x)) && !is.na(x),
    integer = pairwise_number(x) && x >= 1 && x <= .Machine$integer.max && x == floor(x),
    nonnegative_integer = pairwise_number(x) && x >= 0 && x <= .Machine$integer.max && x == floor(x),
    seed = pairwise_number(x) && abs(x) <= .Machine$integer.max && x == floor(x),
    temperature = pairwise_number(x) && x >= 0,
    top_p = pairwise_number(x) && x >= 0 && x <= 1,
    tolerance = pairwise_number(x) && x >= 0 && x < 1,
    choice = pairwise_string(x) && x %in% rule[-1L]
  )
  if (!isTRUE(valid)) pairwise_config_error(field, "expected a value of the documented type and range")
  if (rule[1L] %in% c("integer", "nonnegative_integer", "seed")) return(as.integer(x))
  if (is.character(x)) return(iconv(unname(x), to = "UTF-8"))
  unname(x)
}

pairwise_fields <- function(x, rules, field, required = character()) {
  pairwise_object(x, field, required, names(rules))
  for (key in names(x)) {
    x[[key]] <- pairwise_value(x[[key]], rules[[key]], paste(field, key, sep = "."))
  }
  x
}

pairwise_section <- function(fields, section) {
  fields <- pairwise_present(fields)
  if (identical(section, "generation") && !length(fields$reasoning)) fields$reasoning <- NULL
  value <- structure(fields, class = paste0("pairwise_", section))
  pairwise_section_wire(value, section)
  value
}

pairwise_section_wire <- function(value, section) {
  if (is.null(value)) return(NULL)
  if (!identical(class(value), paste0("pairwise_", section))) {
    pairwise_config_error(section, "use the corresponding typed constructor")
  }
  fields <- unclass(value)
  switch(section,
    generation = {
      rules <- list(temperature = "temperature", top_p = "top_p", max_output_tokens = "integer")
      pairwise_object(fields, section, optional = c(names(rules), "reasoning"))
      out <- pairwise_fields(fields[intersect(names(rules), names(fields))], rules, section)
      if ("reasoning" %in% names(fields)) {
        out$reasoning <- pairwise_fields(fields$reasoning, list(effort = "id", mode = "id"),
                                         "generation.reasoning")
        if (!length(out$reasoning)) out$reasoning <- NULL
      }
      out
    },
    execution = {
      rules <- list(mode = c("choice", "live", "bulk_live", "batch_native"),
                    explanations = "logical", concurrency = "integer", tier = "id",
                    cache_policy = c("choice", "off", "explicit"), grouping = c("choice", "independent"))
      pairwise_object(fields, section, optional = c(names(rules), "bulk_limits", "request_grouping"))
      out <- pairwise_fields(fields[intersect(names(rules), names(fields))], rules, section)
      if ("bulk_limits" %in% names(fields)) {
        if (!identical(out$mode, "bulk_live")) {
          pairwise_config_error("execution.bulk_limits", "requests_per_minute requires bulk_live")
        }
        out$bulk_limits <- pairwise_fields(fields$bulk_limits, list(requests_per_minute = "integer"),
                                            "execution.bulk_limits", required = "requests_per_minute")
      }
      if ("request_grouping" %in% names(fields)) {
        grouping <- pairwise_fields(fields$request_grouping,
          list(mode = c("choice", "single", "auto"), max_questions_per_request = "integer",
               grouping_version = "integer"),
          "execution.request_grouping", required = "mode")
        limit <- grouping$max_questions_per_request
        if (!is.null(grouping$grouping_version) && grouping$grouping_version != 1L) {
          pairwise_config_error("execution.request_grouping", "use grouping version 1")
        }
        if ((identical(grouping$mode, "single") && !is.null(limit) && limit != 1L) ||
            (identical(grouping$mode, "auto") && is.null(limit))) {
          pairwise_config_error("execution.request_grouping", "single uses 1 and auto requires a limit")
        }
        out$request_grouping <- grouping
      }
      out
    },
    prompt = pairwise_prompt_wire(fields)
  )
}

pairwise_prompt_wire <- function(fields) {
  mechanisms <- c("openai.responses.text.format", "openai.chat.response_format",
                  "anthropic.messages.output_config.format", "gemini.generate_content.response_schema",
                  "gemini.generate_content.response_json_schema", "vertex.generate_content.response_schema",
                  "vertex.generate_content.response_json_schema", "together.chat.response_format",
                  "ollama.chat.format")
  rules <- list(preset = c("choice", "pairwise_forced_choice"), file = "nonblank",
                advanced = "logical", structured_output = c("choice", "text", "auto", "native"),
                native_mechanism = c("choice", mechanisms), output_instructions = "nonblank",
                output_order = c("choice", "together"), anthropic_cache_ttl = c("choice", "5m", "1h"),
                gemini_cache_ttl_seconds = "integer", gemini_cache_max_creates = "integer")
  pairwise_object(fields, "prompt", optional = c(names(rules), "template", "limits",
                                                "exemplar_ids_by_trait", "cache_breakpoints"))
  out <- pairwise_fields(fields[intersect(names(rules), names(fields))], rules, "prompt")
  if (sum(c("preset", "file", "template") %in% names(fields)) > 1L ||
      (isTRUE(out$advanced) && is.null(out$file)) ||
      ("template" %in% names(fields) && "advanced" %in% names(fields))) {
    pairwise_config_error("prompt", "choose one template source and set advanced on that source")
  }
  if ("cache_breakpoints" %in% names(fields)) {
    marks <- fields$cache_breakpoints
    if (!pairwise_batch_array(marks) || !length(marks) || length(marks) > 4L) {
      pairwise_config_error("prompt.cache_breakpoints", "supply one to four ordered semantic selectors")
    }
    out$cache_breakpoints <- lapply(marks, function(mark) {
      mark <- pairwise_fields(mark, list(after = c("choice", "assessment", "exemplar", "output_instructions"),
        exemplar_id = "id"), "prompt.cache_breakpoints", required = "after")
      if (identical(mark$after, "exemplar") != !is.null(mark$exemplar_id)) {
        pairwise_config_error("prompt.cache_breakpoints", "only exemplar selectors require exemplar_id")
      }
      mark
    })
    if (anyDuplicated(out$cache_breakpoints)) pairwise_config_error("prompt.cache_breakpoints", "use distinct selectors")
  }
  if ("template" %in% names(fields)) out$template <- validate_pairwise_template(fields$template)
  if ("limits" %in% names(fields)) {
    limits <- c("max_source_bytes", "max_ast_nodes", "max_ast_depth",
                "max_loop_iterations", "max_output_bytes")
    rules <- stats::setNames(rep(list("integer"), length(limits)), limits)
    out$limits <- pairwise_fields(fields$limits, rules, "prompt.limits")
    if (!length(out$limits)) out$limits <- NULL
  }
  if ("exemplar_ids_by_trait" %in% names(fields)) {
    ids <- fields$exemplar_ids_by_trait
    if (!is.list(ids) || is.null(names(ids)) || anyDuplicated(names(ids)) ||
        !all(vapply(names(ids), pairwise_id, logical(1L)))) {
      pairwise_config_error("prompt.exemplar_ids_by_trait", "supply a named list keyed by criterion ID")
    }
    out$exemplar_ids_by_trait <- lapply(ids, function(value) {
      if (!is.character(value) || is.object(value) || !is.null(dim(value)) || anyDuplicated(value) ||
          !all(vapply(value, pairwise_id, logical(1L)))) {
        pairwise_config_error("prompt.exemplar_ids_by_trait", "use ordered distinct character IDs")
      }
      as.list(enc2utf8(unname(value)))
    })
  }
  out
}

pairwise_spec_wire <- function(spec) {
  if (!identical(class(spec), "pairwise_spec")) pairwise_config_error("spec", "use pairwise_spec()")
  spec <- unclass(spec)
  root <- list(provider = "id", endpoint = "id", model = "id", capture = c("choice", "full", "minimal"),
               seed = "seed", strict_capabilities = "logical", allow_ties = "logical",
               account_scope = "id")
  required <- c("schema_version", "provider", "endpoint", "model", "input", "criteria", "base_dir")
  pairwise_object(spec, "spec", required, c(names(root), "prompt", "execution", "generation",
    "pairs", "pair_presentations", "exemplars", "output_path", "probability_sum_tolerance"))
  version <- pairwise_value(spec$schema_version, "integer", "schema_version")
  if (!version %in% c(3L, 4L)) pairwise_config_error("schema_version", "use version 3 or 4")
  if (sum(!vapply(spec[c("pairs", "pair_presentations")], is.null, logical(1L))) != 1L) {
    pairwise_config_error("sources", "supply exactly one of pairs or pair_presentations")
  }
  wire <- c(list(schema_version = version, task_kind = "pairwise"),
            pairwise_fields(pairwise_present(spec[intersect(names(root), names(spec))]), root, "spec",
                             required = c("provider", "endpoint", "model")))
  base_dir <- pairwise_base_dir(spec$base_dir)
  wire$input <- if (is.character(spec$input)) {
    pairwise_path(spec$input, "input", base_dir)
  } else {
    input <- pairwise_fields(spec$input,
      list(path = "nonblank", format = c("choice", "csv", "jsonl"), allow_empty_text = "logical"),
      "input", required = "path")
    input$path <- pairwise_path(input$path, "input.path", base_dir)
    input
  }
  wire$criteria <- if (is.character(spec$criteria)) pairwise_path(spec$criteria, "criteria", base_dir) else
    pairwise_criteria_wire(spec$criteria)
  for (key in c("pairs", "pair_presentations", "exemplars", "output_path")) {
    if (!is.null(spec[[key]])) wire[[key]] <- pairwise_path(spec[[key]], key, base_dir)
  }
  if (!is.null(spec$probability_sum_tolerance)) {
    wire$normalization <- list(probability_sum_tolerance = pairwise_value(
      spec$probability_sum_tolerance, "tolerance", "probability_sum_tolerance"))
  }
  for (key in c("prompt", "generation", "execution")) {
    section <- pairwise_section_wire(spec[[key]], key)
    if (length(section)) wire[[key]] <- section
  }
  if (!is.null(wire$prompt$file)) wire$prompt$file <- pairwise_path(wire$prompt$file, "prompt.file", base_dir)
  if (wire$schema_version == 3L && identical(wire$prompt$structured_output, "native") &&
      is.null(wire$prompt$native_mechanism)) {
    wire$prompt$native_mechanism <- switch(paste(wire$provider, wire$endpoint, sep = "/"),
      "openai/responses" = "openai.responses.text.format",
      "anthropic/messages" = "anthropic.messages.output_config.format")
  }
  pairwise_check_version(wire)
  wire
}

pairwise_check_version <- function(wire) {
  prompt <- wire$prompt
  execution <- wire$execution
  explicit <- identical(execution$cache_policy, "explicit")
  gemini_cache_options <- !is.null(prompt$gemini_cache_ttl_seconds) || !is.null(prompt$gemini_cache_max_creates)
  if (explicit || !is.null(prompt$cache_breakpoints) || !is.null(prompt$anthropic_cache_ttl) ||
      gemini_cache_options) {
    route <- switch(paste(wire$provider, wire$endpoint, sep = "/"),
      "openai/responses" = "openai.responses.text.format",
      "anthropic/messages" = "anthropic.messages.output_config.format",
      "gemini/models.generate_content" = c("gemini.generate_content.response_json_schema",
                                            "gemini.generate_content.response_schema"))
    if (!explicit || wire$schema_version != 3L ||
        is.null(prompt$cache_breakpoints) || is.null(route) ||
        !isTRUE(prompt$native_mechanism %in% route) || !identical(prompt$structured_output, "native") ||
        (gemini_cache_options && wire$provider != "gemini") ||
        (!is.null(prompt$anthropic_cache_ttl) && wire$provider != "anthropic")) {
      pairwise_config_error("cache_policy", "use supported V3 native output with explicit caching and semantic selectors")
    }
  }
  if (wire$schema_version == 3L) {
    if (!is.null(wire$pair_presentations) || !is.null(execution$request_grouping) ||
        !is.null(prompt$output_instructions) || !is.null(prompt$exemplar_ids_by_trait)) {
      pairwise_config_error("spec", "presentation sources, Decisions grouping and question controls require V4")
    }
    if (!identical(prompt$structured_output, "text") && is.null(prompt$native_mechanism)) {
      pairwise_config_error("prompt.native_mechanism", "auto and native output require an explicit mechanism")
    }
    if (isTRUE(wire$allow_ties) && is.null(prompt$file) && is.null(prompt$template)) {
      pairwise_config_error("allow_ties", "ties require a custom template")
    }
  } else {
    if (length(wire$generation) || identical(execution$mode, "batch_native") ||
        !is.null(execution$tier) || !is.null(wire$account_scope) || !is.null(execution$grouping) ||
        isTRUE(execution$explanations) || isTRUE(wire$allow_ties) ||
        any(c("preset", "structured_output", "native_mechanism", "output_order") %in% names(prompt))) {
      pairwise_config_error("spec", "V4 requires Decisions question and live or bulk-live controls")
    }
    if (identical(execution$request_grouping$mode, "auto") && is.null(wire$pair_presentations)) {
      pairwise_config_error("execution.request_grouping", "auto requires explicit presentation sources")
    }
  }
}

pairwise_encode_json <- function(x, encoded_keys = NULL) {
  if (!is.list(x)) {
    if (is.null(x)) return("null")
    token <- as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA))
    # The backend distinguishes requested integer and floating-point sampling.
    if (is.double(x) && grepl("^-?[0-9]+$", token)) token <- paste0(token, ".0")
    return(token)
  }
  values <- vapply(x, pairwise_encode_json, character(1L), USE.NAMES = FALSE)
  if (is.null(names(x))) return(paste0("[", paste(values, collapse = ","), "]"))
  keys <- encoded_keys %||% vapply(names(x), pairwise_encode_json, character(1L), USE.NAMES = FALSE)
  entries <- if (length(keys)) paste0(keys, ":", values) else character()
  paste0("{", paste(entries, collapse = ","), "}")
}
