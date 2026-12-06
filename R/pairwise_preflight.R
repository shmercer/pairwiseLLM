#' Validate and preview pairwise comparisons offline
#'
#' @param spec A [pairwise_spec()] configuration.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @param pair_uid Exact character occurrence ID as selected by the installed
#'   CLI. For explicit V4 presentation sources, use the backend's scheduled
#'   member occurrence UID.
#' @return `validate_pairwise()` returns validity, known counts, and
#'   content-free issue codes. `preview_pairwise()` returns the exact installed
#'   CLI preview in `data`, with the backend version, requested occurrence ID,
#'   a local configuration SHA-256, and a custom template SHA-256 when available.
#'   V3 data includes rendered text, output schema and the output commitment
#'   with presentation IDs and resolved output policy. V4 data includes
#'   complete shared input, ordered named questions and combined display text.
#' @details These operations call only the installed CLI's offline commands.
#'   They use the restricted launcher environment and temporary configuration
#'   and template files, which are removed on return. The preview result
#'   contains sample and potentially exemplar text. Keep it private as needed.
#'   The local configuration hash commits the R wire configuration, including
#'   source paths and custom template content identity. The backend issues
#'   its own source and run commitments during preparation.
#'   Preview allows up to 8 MiB of standard output for its JSON envelope.
#'   This includes JSON escaping and the V4 shared input in both shared input
#'   and combined display text. Preview standard error and each validation
#'   stream are limited to 1 MiB. Exceeding a limit raises a
#'   `pairwisellm_backend_output_limit` error without returning partial output.
#' @seealso [pairwise_template()]
#' @family installed backend
#' @export
validate_pairwise <- function(spec, executable = NULL) {
  run_pairwise_preflight(spec, executable, "validate")
}

#' @rdname validate_pairwise
#' @export
preview_pairwise <- function(spec, pair_uid, executable = NULL) {
  pair_uid <- pairwise_value(pair_uid, "id", "pair_uid")
  run_pairwise_preflight(spec, executable, c("templates", "preview"), pair_uid)
}

run_pairwise_preflight <- function(spec, executable, command, pair_uid = NULL) {
  wire <- pairwise_spec_wire(spec)
  if (!is.null(pair_uid) && wire$schema_version == 3L && identical(wire$provider, "gemini") &&
      identical(wire$execution$mode, "batch_native")) {
    stop(errorCondition(
      "Offline template preview is unavailable for Gemini Batch in the pinned JudgmentLLM wheel.",
      class = "pairwisellm_preview_unavailable"
    ))
  }
  backend <- pairwisellm_backend(executable)
  directory <- pairwise_tempdir()
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  config <- file.path(directory, "pairwise.json")
  template <- wire$prompt$template
  max_bytes <- wire$prompt$limits$max_source_bytes
  if (is.null(max_bytes)) max_bytes <- 262144L
  if (!is.null(wire$prompt$file)) {
    template <- read_pairwise_template_file(wire$prompt$file, isTRUE(wire$prompt$advanced), max_bytes)
  }
  template_sha <- NULL
  identity <- wire
  if (!is.null(template)) {
    bytes <- charToRaw(template$text)
    if (length(bytes) > max_bytes) pairwise_config_error("prompt.template", "source exceeds the byte limit")
    template_sha <- paste0(openssl::sha256(bytes))
    wire$prompt$template <- NULL
    wire$prompt$file <- pairwise_path(file.path(directory, "template.txt"), "prompt.file")
    if (is.null(identity$prompt$file)) {
      wire$prompt$advanced <- template$advanced
      identity$prompt$advanced <- template$advanced
    }
    write_pairwise_template(template, wire$prompt$file)
    identity$prompt$template <- NULL
  }
  write_pairwise_wire(wire, config)
  args <- c(command, paste0("--config=", config), "--json")
  process <- if (is.null(pair_uid)) {
    run_backend_process(backend$executable, args)
  } else {
    run_backend_process(backend$executable, c(args, paste0("--pair-uid=", pair_uid)),
                        max_stdout_bytes = 8L * 1024L * 1024L)
  }
  data <- parse_pairwise_preflight(process, paste(command, collapse = " "), wire, pair_uid)
  if (is.null(pair_uid)) return(data)
  list(backend_version = backend$version, schema_version = wire$schema_version,
       pair_uid = pair_uid, configuration_sha256 = paste0(openssl::sha256(charToRaw(
         pairwise_encode_json(list(configuration = identity, template_sha256 = template_sha))))),
       template_sha256 = template_sha, data = data)
}

write_pairwise_wire <- function(wire, path) {
  json <- pairwise_encode_json(wire)
  pairwise_write_file(path, function(con) writeBin(charToRaw(paste0(json, "\n")), con))
}

pairwise_backend_protocol_error <- function(command, status) {
  stop(errorCondition(
    sprintf("JudgmentLLM %s returned an incompatible offline response. Check the reviewed installation.", command),
    class = "pairwisellm_invalid_backend_control", command = command, exit_status = status
  ))
}

pairwise_backend_command_error <- function(command, status, category = NULL) {
  hint <- switch(command,
    validate = " Check the local sources, template and route settings.",
    `templates preview` = " Check the occurrence ID, template and route with validate_pairwise().",
    ""
  )
  stop(errorCondition(
    sprintf("JudgmentLLM %s failed during offline processing.%s", command, hint),
    class = "pairwisellm_backend_command_error", command = command, exit_status = status, category = category
  ))
}

parse_pairwise_preflight <- function(process, command, wire, pair_uid = NULL) {
  result <- parse_backend_control(process$stdout, command)
  fail <- function() pairwise_backend_protocol_error(command, process$status)
  if (!is.null(result$run_id) || !is.null(result$run_status) || length(result$artifacts)) fail()
  success <- identical(process$status, 0L)
  if (success) {
    if (!identical(result$status, "ok") || !is.null(result$error)) fail()
  } else {
    if (!identical(result$status, "error") || is.null(result$error)) fail()
    if (!(identical(command, "validate") && identical(process$status, 2L) &&
          identical(result$error$category, "validation"))) {
      pairwise_backend_command_error(command, process$status, result$error$category)
    }
  }
  data <- result$data
  if (identical(command, "validate")) return(pairwise_validation_result(data, success, fail))
  if (!valid_pairwise_preview(data, wire, pair_uid)) fail()
  data
}

pairwise_validation_result <- function(data, success, fail) {
  counts <- data[c("response_count", "pair_count", "source_count")]
  valid_count <- function(count) is.integer(count) && length(count) == 1L && count >= 0L
  valid_issue <- function(issue) {
    backend_json_object(issue) && setequal(names(issue), c("code", "field", "message", "severity")) &&
      pairwise_string(issue$code) && pairwise_string(issue$field) && pairwise_string(issue$message) &&
      (identical(issue$severity, "error") || identical(issue$severity, "warning"))
  }
  if (!identical(data$valid, success) || !identical(names(counts), c("response_count", "pair_count", "source_count")) ||
      !all(vapply(counts, function(x) valid_count(x) || is.null(x), logical(1L))) ||
      !is.list(data$issues) || !is.null(names(data$issues)) ||
      !all(vapply(data$issues, valid_issue, logical(1L))) || !valid_count(data$total_issues) ||
      data$total_issues < length(data$issues) ||
      !identical(data$truncated, data$total_issues > length(data$issues))) fail()
  # Only the pinned machine codes escape this boundary. Free-form messages and
  # field strings can depend on user input or on an incompatible installation.
  known <- c("invalid_inputs", "unsupported_capability", "unknown_capability", "incompatible_generation",
             "unsupported_cache_policy", "implicit_cache_uncontrollable",
             "context_fit_unverified", "unknown_context_limit")
  issues <- lapply(data$issues, function(issue) {
    list(code = if (issue$code %in% known) issue$code else "other",
         severity = issue$severity)
  })
  c(list(valid = success), counts, list(issues = issues, total_issues = data$total_issues,
                                       truncated = data$truncated))
}

valid_pairwise_preview <- function(data, wire, pair_uid) {
  json_array <- function(x) is.list(x) && is.null(names(x))
  id_array <- function(x) json_array(x) && all(vapply(x, pairwise_id, logical(1L)))
  if (!pairwise_string(data[["text"]]) || !id_array(data[["exemplar_ids"]])) return(FALSE)
  if (wire$schema_version == 4L) {
    if (!identical(data[["decisions_preview_version"]], 1L) ||
        !pairwise_string(data[["shared_input"]]) || !json_array(data[["questions"]]) ||
        !length(data$questions)) return(FALSE)
    valid_question <- function(question) {
      backend_json_object(question) &&
        setequal(names(question), c("key", "task_id", "trait_id", "instructions")) &&
        all(vapply(question[c("key", "task_id", "trait_id")], pairwise_id, logical(1L))) &&
        pairwise_string(question$instructions)
    }
    return(all(vapply(data$questions, valid_question, logical(1L))) &&
             !anyDuplicated(vapply(data$questions, `[[`, character(1L), "key")))
  }

  commitment <- data[["output_commitment"]]
  schema <- data[["output_schema"]]
  if (!identical(data[["renderer_version"]], 3L) || !backend_json_object(schema) ||
      !backend_json_object(commitment) || !identical(commitment[["renderer_version"]], 3L) ||
      !identical(commitment[["schema_version"]], 1L) || !pairwise_string(commitment[["schema_text"]]) ||
      !is.integer(commitment[["commitment_version"]]) ||
      length(commitment[["commitment_version"]]) != 1L ||
      !commitment$commitment_version %in% 3:7 ||
      !identical(commitment[["schema_sha256"]], paste0(openssl::sha256(charToRaw(commitment$schema_text)))) ||
      !identical(tryCatch(jsonlite::parse_json(commitment$schema_text), error = function(e) NULL), schema) ||
      !backend_json_object(commitment[["contract"]]) ||
      !backend_json_object(commitment[["selection"]]) ||
      !backend_json_object(commitment[["scope"]])) return(FALSE)
  contract <- commitment$contract
  pair <- contract[["pair"]]
  if (!backend_json_object(pair) || !identical(contract[["task_kind"]], "pairwise") ||
      !identical(contract[["contract_version"]], 2L) ||
      !identical(contract[["presentation_version"]], 2L) || !identical(pair[["schema_version"]], 1L) ||
      !identical(pair[["pair_uid"]], pair_uid) ||
      !all(vapply(pair[c("pair_id", "left_item_id", "right_item_id", "trait_id")],
                  pairwise_id, logical(1L))) ||
      !id_array(pair[["presented_order"]]) || length(pair$presented_order) != 2L) return(FALSE)
  original <- unname(pair[c("left_item_id", "right_item_id")])
  scope <- commitment$scope
  requested <- wire$prompt$structured_output
  if (is.null(requested)) requested <- "auto"
  selection <- commitment$selection
  text <- identical(selection[["kind"]], "text") && identical(selection[["mechanism"]], "text")
  native <- identical(selection[["kind"]], "native") && !is.null(wire$prompt$native_mechanism) &&
    identical(selection[["mechanism"]], wire$prompt$native_mechanism)
  !anyDuplicated(original) && identical(pair[["original_order"]], original) &&
    setequal(pair$presented_order, original) &&
    identical(scope[["provider"]], wire$provider) &&
    identical(scope[["endpoint"]], wire$endpoint) && identical(scope[["model"]], wire$model) &&
    identical(selection[["schema_version"]], 1L) && identical(selection[["selection_version"]], 1L) &&
    identical(selection[["policy"]], requested) &&
    identical(selection[["requested_mechanism"]], wire$prompt$native_mechanism) &&
    switch(requested, text = text, native = native, auto = text || native)
}
