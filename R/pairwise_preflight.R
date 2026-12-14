#' Validate and preview pairwise comparisons offline
#'
#' @param spec A [pairwise_spec()] configuration.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @param pair_uid Exact character occurrence ID as selected by the installed
#'   CLI. For explicit V4 presentation sources, use the backend's scheduled
#'   member occurrence UID.
#' @param prepared Logical. Set to `TRUE` to inspect the initial prepared
#'   request for supported V4 comparative Decisions and V3 Gemini Developer
#'   native Batch forced-choice routes.
#' @return `validate_pairwise()` returns validity, known counts, and
#'   content-free issue codes. `preview_pairwise()` returns the exact installed
#'   CLI preview in `data`, with the backend version, requested occurrence ID,
#'   a local configuration SHA-256, and a custom template SHA-256 when available.
#'   V3 data includes rendered text, output schema and the output commitment
#'   with presentation IDs and resolved output policy. V4 data includes
#'   complete shared input, ordered named questions and combined display text.
#'   With `prepared = TRUE`, `data$availability` is `"exact"`,
#'   `"minimal_capture"`, or `"withheld"`. An exact request includes the
#'   digest-verified `payload_text`, its decoded JSON `body`, and
#'   `choice_alias_map` keyed by the Decisions question name or the Gemini Batch
#'   field `winner_id`. Each map names the presented item IDs by their wire
#'   aliases. Gemini Batch also returns the digest-verified `prompt_text`,
#'   original and presented orders in `batch_choice`, and the keyed JSONL row
#'   commitment in `batch_member`. Minimal capture and withheld previews have
#'   empty request arrays. A withheld preview returns `NULL` for `pair_uid`.
#'   Unsupported routes raise
#'   `pairwisellm_backend_command_error` with category `"unsupported_capability"`.
#' @details These operations call only the installed CLI's offline commands.
#'   They use the restricted launcher environment and temporary configuration
#'   and template files, which are removed on return. The preview result
#'   contains sample and potentially exemplar text. Keep it private as needed.
#'   The local configuration hash commits the R wire configuration, including
#'   source paths and custom template content identity. The backend issues
#'   its own source and run commitments during preparation.
#'   Prepared preview uses the reviewed JudgmentLLM wheel for OpenAI Decisions,
#'   Gemini Decisions and TypeSafe Jev in supported live and bulk-live
#'   configurations. Its temporary preparation demonstrates the initial request
#'   body only. Saved run membership and live qualification require separate
#'   evidence.
#'   For Gemini Developer native Batch on `gemini-3.5-flash-lite` or
#'   `gemini-3.8-flash`, use the JudgmentLLM #240 build listed in
#'   `judgmentllm-compatibility.json` and the exact scheduled occurrence ID.
#'   The backend compiles the initial request in memory using its offline Batch
#'   preparer. Inspect the native winner schema at
#'   `body$generationConfig$responseJsonSchema`. Live Gemini comparative Batch
#'   remains gated.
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
preview_pairwise <- function(spec, pair_uid, executable = NULL, prepared = FALSE) {
  pair_uid <- pairwise_value(pair_uid, "id", "pair_uid")
  prepared <- pairwise_value(prepared, "logical", "prepared")
  run_pairwise_preflight(spec, executable, c("templates", "preview"), pair_uid, prepared)
}

run_pairwise_preflight <- function(spec, executable, command, pair_uid = NULL, prepared = FALSE) {
  wire <- pairwise_spec_wire(spec)
  if (!prepared && !is.null(pair_uid) && wire$schema_version == 3L && identical(wire$provider, "gemini") &&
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
  if (prepared) args <- c(args, "--prepared")
  process <- if (is.null(pair_uid)) {
    run_backend_process(backend$executable, args)
  } else {
    run_backend_process(backend$executable, c(args, paste0("--pair-uid=", pair_uid)),
                        max_stdout_bytes = 8L * 1024L * 1024L)
  }
  data <- parse_pairwise_preflight(process, paste(command, collapse = " "), wire, pair_uid, prepared)
  if (is.null(pair_uid)) return(data)
  if (prepared && identical(data[["availability"]], "withheld")) pair_uid <- NULL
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
  context <- switch(command, `batch collect` = "collection", `batch submit` = "submission",
                    `batch resume` = "resumption",
                    "offline processing")
  stop(errorCondition(
    sprintf("JudgmentLLM %s failed during %s.%s", command, context, hint),
    class = "pairwisellm_backend_command_error", command = command, exit_status = status, category = category
  ))
}

parse_pairwise_preflight <- function(process, command, wire, pair_uid = NULL, prepared = FALSE) {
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
  if (prepared) return(read_pairwise_prepared_preview(data, wire, pair_uid, fail))
  if (!valid_pairwise_preview(data, wire, pair_uid)) fail()
  data
}

read_pairwise_prepared_preview <- function(data, wire, pair_uid, fail) {
  identity <- c("preparation_run_id", "provider", "endpoint", "model", "mode",
                "task_kind", "wire_format")
  if (!setequal(names(data), c("prepared_request_preview_version", "availability", "requests", identity)) ||
      !identical(data[["prepared_request_preview_version"]], read_backend_pin()$schemas$prepared_request_preview) ||
      !pairwise_string(data[["availability"]]) ||
      !is.list(data[["requests"]]) || !is.null(names(data$requests))) fail()
  if (data$availability %in% c("minimal_capture", "withheld")) {
    if (length(data$requests) || !all(vapply(data[identity], is.null, logical(1L)))) fail()
    return(data)
  }
  if (wire$schema_version == 3L && identical(wire$provider, "gemini") &&
      identical(wire$endpoint, "models.generate_content") &&
      identical(wire$execution$mode, "batch_native")) {
    return(read_pairwise_gemini_prepared_preview(data, wire, pair_uid, identity, fail))
  }
  protocol <- switch(paste(wire$provider, wire$endpoint, sep = "/"),
    "openai/decisions" = "openai-decisions-production-v1",
    "typesafe/systemone" = "typesafe-systemone-production-v1",
    "gemini/decisions" = "gemini-decisions-production-v1"
  )
  mode <- wire$execution$mode %||% "live"
  if (!identical(data$availability, "exact") || wire$schema_version != 4L ||
      is.null(protocol) || !mode %in% c("live", "bulk_live") || identical(wire$capture, "minimal") ||
      !identical(data[identity], list(preparation_run_id = "preview", provider = wire$provider,
        endpoint = wire$endpoint, model = wire$model, mode = mode, task_kind = "pairwise",
        wire_format = protocol)) || length(data$requests) != 1L) fail()

  entry <- data$requests[[1L]]
  if (!backend_json_object(entry) || !identical(entry[["output_format"]], "native_questions") ||
      !("batch_member" %in% names(entry)) || !is.null(entry[["batch_member"]]) ||
      !pairwise_id(entry[["request_uid"]]) || !pairwise_id(entry[["attempt_id"]]) ||
      !pairwise_prepared_bytes_match(entry[["payload_text"]], entry[["payload"]])) fail()
  # Hash the decoded string's UTF-8 bytes before interpreting the body JSON.
  body <- tryCatch(jsonlite::parse_json(entry$payload_text), error = function(e) NULL)
  partition <- entry[["decisions"]]
  input_field <- if (wire$provider == "typesafe") "state" else "input"
  version <- match(wire$provider, c("openai", "typesafe", "gemini")) + 1L
  if (!backend_json_object(body) || !identical(body[["model"]], wire$model) ||
      !backend_json_object(partition) || !identical(partition[["commitment_version"]], version) ||
      !pairwise_prepared_bytes_match(body[[input_field]], partition[["shared_input"]])) fail()
  entry$body <- body
  entry$choice_alias_map <- pairwise_prepared_choices(
    entry[["tasks"]], partition, body[["questions"]], wire$provider, pair_uid, fail)
  data$requests[[1L]] <- entry
  data
}

read_pairwise_gemini_prepared_preview <- function(data, wire, pair_uid, identity, fail) {
  if (!identical(data$availability, "exact") || identical(wire$capture, "minimal") ||
      !identical(wire$prompt$structured_output, "native") ||
      !identical(wire$prompt$native_mechanism, "gemini.generate_content.response_json_schema") ||
      !identical(data[identity], list(preparation_run_id = "preview", provider = "gemini",
        endpoint = "models.generate_content", model = wire$model, mode = "batch_native",
        task_kind = "pairwise", wire_format = "gemini-developer-batch-preparation-v1")) ||
      length(data$requests) != 1L) fail()

  entry <- data$requests[[1L]]
  if (!backend_json_object(entry) || !identical(entry[["output_format"]], "native_json_schema") ||
      !("decisions" %in% names(entry)) || !is.null(entry[["decisions"]]) ||
      !pairwise_id(entry[["request_uid"]]) || !pairwise_id(entry[["attempt_id"]]) ||
      !pairwise_sha256(entry[["dependency_sha256"]]) || !pairwise_sha256(entry[["membership_sha256"]]) ||
      !pairwise_prepared_bytes_match(entry[["payload_text"]], entry[["payload"]]) ||
      !pairwise_prepared_bytes_match(entry[["prompt_text"]], entry[["prompt"]])) fail()

  tasks <- entry[["tasks"]]
  if (!is.list(tasks) || !is.null(names(tasks)) || length(tasks) != 1L) fail()
  task <- tasks[[1L]]
  if (!backend_json_object(task) || !identical(task[["schema_version"]], 1L) ||
      !identical(task[["pair_uid"]], pair_uid) || !pairwise_id(task[["task_id"]]) ||
      !pairwise_id(task[["pair_id"]]) || !pairwise_id(task[["trait_id"]])) fail()

  member <- entry[["batch_member"]]
  if (!backend_json_object(member) || !pairwise_id(member[["shard_id"]]) ||
      !pairwise_sha256(member[["member_key"]]) || !pairwise_sha256(member[["row_sha256"]]) ||
      !is.integer(member[["position"]]) || !pairwise_batch_count(member[["position"]]) ||
      !is.integer(member[["row_bytes"]]) || !pairwise_batch_count(member[["row_bytes"]]) ||
      member$row_bytes < 1L) fail()

  choice <- entry[["batch_choice"]]
  if (!backend_json_object(choice)) fail()
  original <- choice[["original_order"]]
  presented <- choice[["presented_order"]]
  aliases <- list("essay_01", "essay_02")
  if (!is.list(original) || !is.null(names(original)) || length(original) != 2L ||
      !all(vapply(original, pairwise_id, logical(1L))) || anyDuplicated(original) ||
      !(identical(presented, original) || identical(presented, rev(original))) ||
      !identical(choice[["choice_aliases"]], aliases)) fail()

  body <- tryCatch(jsonlite::parse_json(entry$payload_text), error = function(e) NULL)
  if (!backend_json_object(body)) fail()
  contents <- body[["contents"]]
  if (!is.list(contents) || !is.null(names(contents)) || length(contents) != 1L) fail()
  message <- contents[[1L]]
  if (!backend_json_object(message) || !setequal(names(message), c("role", "parts")) ||
      !identical(message[["role"]], "user") ||
      !identical(message[["parts"]], list(list(text = entry$prompt_text)))) fail()
  generation <- body[["generationConfig"]]
  if (!backend_json_object(generation) ||
      !identical(generation[["responseMimeType"]], "application/json")) fail()
  schema <- generation[["responseJsonSchema"]]
  if (!backend_json_object(schema) || !identical(schema[["type"]], "object") ||
      !identical(schema[["required"]], list("winner_id")) ||
      !identical(schema[["propertyOrdering"]], list("winner_id")) ||
      !identical(schema[["additionalProperties"]], FALSE)) fail()
  properties <- schema[["properties"]]
  if (!backend_json_object(properties) || !identical(names(properties), "winner_id")) fail()
  winner <- properties[["winner_id"]]
  if (!backend_json_object(winner) || !setequal(names(winner), c("type", "enum")) ||
      !identical(winner[["type"]], "string") || !identical(winner[["enum"]], aliases)) fail()

  entry$body <- body
  entry$choice_alias_map <- list(winner_id = stats::setNames(unlist(presented), unlist(aliases)))
  data$requests[[1L]] <- entry
  data
}

pairwise_prepared_bytes_match <- function(text, commitment) {
  if (!pairwise_string(text) || !backend_json_object(commitment)) return(FALSE)
  bytes <- charToRaw(enc2utf8(text))
  identical(length(bytes), commitment[["byte_length"]]) &&
    identical(paste0(openssl::sha256(bytes)), commitment[["sha256"]])
}

pairwise_prepared_choices <- function(tasks, partition, native, provider, pair_uid, fail) {
  questions <- partition[["questions"]]
  aliases <- partition[["choice_aliases"]]
  object_array <- function(x) {
    is.list(x) && is.null(names(x)) && all(vapply(x, backend_json_object, logical(1L)))
  }
  if (!identical(aliases, list("essay_01", "essay_02")) || !object_array(questions) ||
      !length(questions) || !object_array(tasks) || length(tasks) != length(questions)) fail()
  keys <- lapply(questions, `[[`, "key")
  if (!all(vapply(keys, pairwise_id, logical(1L))) || anyDuplicated(keys)) fail()
  keys <- unlist(keys, use.names = FALSE)
  openai <- identical(provider, "openai")
  if (openai) {
    if (!object_array(native) || !identical(lapply(native, `[[`, "name"), as.list(keys))) fail()
  } else {
    if (!backend_json_object(native) || !setequal(names(native), keys)) fail()
    native <- native[keys]
  }

  occurrences <- character(length(questions))
  maps <- vector("list", length(questions))
  for (i in seq_along(questions)) {
    question <- questions[[i]]
    task <- tasks[[i]]
    pair <- question[["pair"]]
    value <- native[[i]]
    if (!identical(question[["schema_version"]], 1L) || !identical(question[["kind"]], "choice") ||
        !identical(question[["ordinal"]], i - 1L) || !identical(question[["scale_mapping"]], list()) ||
        !identical(task[["schema_version"]], 1L) || !pairwise_id(task[["task_id"]]) ||
        !identical(question[["task_id"]], task$task_id) ||
        !identical(question[["trait_id"]], task[["trait_id"]]) ||
        !backend_json_object(pair) || !identical(pair[["schema_version"]], 1L) ||
        !all(vapply(pair[c("pair_uid", "pair_id", "trait_id", "left_item_id", "right_item_id")],
                    pairwise_id, logical(1L))) ||
        !pairwise_batch_same(task, pair, c("pair_uid", "pair_id", "trait_id")) ||
        !backend_json_object(value) || !identical(value[["type"]], "choice") ||
        !pairwise_prepared_bytes_match(value[["instructions"]], list(
          sha256 = question[["question_sha256"]], byte_length = question[["question_byte_length"]]))) fail()

    original <- unname(pair[c("left_item_id", "right_item_id")])
    presented <- pair[["presented_order"]]
    if (anyDuplicated(original) || !identical(pair[["original_order"]], original) ||
        !(identical(presented, original) || identical(presented, rev(original)))) fail()
    if (openai) {
      choices <- value[["choices"]]
      if (!object_array(choices) || !identical(lapply(choices, `[[`, "value"), aliases)) fail()
    } else {
      choices <- value[["criteria"]]
      if (!backend_json_object(choices) || !identical(as.list(names(choices)), aliases)) fail()
    }
    occurrences[i] <- pair$pair_uid
    maps[[i]] <- stats::setNames(unlist(presented), unlist(aliases))
  }
  if (!(pair_uid %in% occurrences) || anyDuplicated(occurrences)) fail()
  stats::setNames(maps, keys)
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
  # The study Batch projections are local qualification probes.
  route <- pairwise_native_batch_route(wire)
  probe <- identical(selection[["kind"]], "qualification_probe") &&
    identical(selection[["authority_kind"]], "qualification_probe") &&
    identical(selection[["native_support"]], "unknown") &&
    identical(selection[["local_validation_required"]], TRUE) &&
    identical(requested, "native") && identical(wire$execution$mode, "batch_native") &&
    !is.null(route) && identical(wire$prompt$native_mechanism, route$mechanism)
  native <- (identical(selection[["kind"]], "native") || probe) && !is.null(wire$prompt$native_mechanism) &&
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
