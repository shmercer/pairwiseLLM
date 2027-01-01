#' Validate, plan, and preview pairwise comparisons offline
#'
#' @param spec A [pairwise_spec()] configuration. With `prepared = TRUE`, the preview also accepts the saved managed Batch reference returned by preparation.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @param schedule Optional authored schedule for `plan_pairwise()`. Supply
#'   the data frame written by [write_pairwise_pairs()], or the schedule file
#'   returned by [write_pairwise_decisions_schedule()] for a presentation source.
#' @param pair_uid Exact character occurrence ID as selected by the installed
#'   CLI. For explicit V4 presentation sources, use the backend's scheduled
#'   member occurrence UID.
#' @param prepared Logical. Set to `TRUE` to inspect the initial prepared
#'   request for supported V4 comparative Decisions and V3 OpenAI Responses,
#'   Anthropic Messages and Gemini Developer native Batch forced-choice routes.
#' @param progress Show setup and offline processing progress. `NULL` follows
#'   interactive R.
#' @param timeout Optional positive subprocess deadline in seconds.
#' @return `validate_pairwise()` returns validity, known counts, and
#'   content-free issue codes. `plan_pairwise()` returns the selected route,
#'   requested grouping, inline criterion IDs and the backend's preparation
#'   counts. `logical_tasks` counts scheduled comparative judgments, while
#'   `requests` counts initial physical requests. `presentations` is the
#'   backend's presentation count when available. Supplying `schedule` adds
#'   `orientation` (forward and reversed counts) and `intentional_repeats`
#'   (repeated judgments across both orientations). Repetition is unavailable
#'   when the authored schedule lacks occurrence indices. Estimates of tokens and cost
#'   are `NULL` when the installed backend does not supply them. These estimates
#'   apply to physical requests and are separate from reported provider charges.
#'   `preview_pairwise()` returns the exact installed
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
#'   aliases. When Decisions supplies `prompt_text`, it is the retained display
#'   for the complete physical request. Its UTF-8 bytes are verified against the
#'   separate `prompt` commitment. Historical reports may omit this text or
#'   return `NULL`. Gemini Batch also returns the digest-verified `prompt_text`,
#'   original and presented orders in `batch_choice`, and the keyed JSONL row
#'   commitment in `batch_member`. Minimal capture and withheld previews have
#'   empty request arrays. A withheld preview returns `NULL` for `pair_uid`.
#'   Unsupported routes raise
#'   `pairwisellm_backend_command_error` with category `"unsupported_capability"`.
#'
#'   Supported plans and exact prepared previews report an advisory
#'   `storage_estimate` with additional retained and peak bytes and
#'   available space at the named location. A forecast shortage is
#'   informational and requires no storage settings.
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
#'   `body$generationConfig$responseJsonSchema`. On the current managed
#'   wheel, Responses and Messages also provide exact native schemas.
#'   A cache-enabled preview is local. Dispatch uses the installed backend's
#'   advertised capability for the selected provider and mode. Gemini Developer
#'   selected-member retry remains unsupported without separate provider evidence.
#'   Rendered preview allows up to 8 MiB of standard output. Prepared preview
#'   allows up to 16 MiB, including JSON escaping, metadata and framing for the
#'   separate retained display and provider payload. Preview standard error and each validation
#'   stream are limited to 1 MiB. Exceeding a limit raises a
#'   `pairwisellm_backend_output_limit` error without returning partial output.
#' @seealso [pairwise_template()]
#' @family installed backend
#' @export
validate_pairwise <- function(spec, executable = NULL, progress = NULL, timeout = NULL) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  run_pairwise_preflight(spec, executable, "validate", progress = progress, timeout = timeout)
}

#' @rdname validate_pairwise
#' @export
plan_pairwise <- function(spec, executable = NULL, schedule = NULL, progress = NULL, timeout = NULL) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  if (pairwise_has_decisions_design(spec) && !is.null(schedule)) {
    pairwise_config_error("schedule", "the typed specification already supplies the presentation design")
  }
  plan <- run_pairwise_preflight(spec, executable, "plan", progress = progress, timeout = timeout)
  if (!is.null(schedule)) {
    wire <- pairwise_spec_wire(spec)
    pairs <- pairwise_plan_schedule(wire, schedule, plan$logical_tasks)
    reversed <- vapply(pairs, function(pair) {
      !identical(pair$presented_order, pair$original_order)
    }, logical(1L))
    repetitions <- vapply(pairs, function(pair) pair$repetition_index %||% NA_integer_, integer(1L))
    plan$orientation <- c(forward = sum(!reversed), reversed = sum(reversed))
    plan$intentional_repeats <- if (anyNA(repetitions)) NA_integer_ else sum(repetitions > 0L)
  }
  plan
}

#' @rdname validate_pairwise
#' @details For a saved preparation, pass up to 16 occurrence IDs to obtain
#'   one preview per ID in input order. A selection that exceeds the combined
#'   request bounds is inspected one request at a time. When using a managed backend, saved Batch
#'   preview has no elapsed limit unless `timeout` is supplied. The limit covers
#'   discovery, original preparation verification and preview.
#' @export
preview_pairwise <- function(spec, pair_uid, executable = NULL, prepared = FALSE,
                             progress = NULL, timeout = NULL) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  multiple <- length(pair_uid) > 1L
  if (multiple && (!is.character(pair_uid) || length(pair_uid) > 16L)) {
    pairwise_config_error("pair_uid", "select at most 16 saved requests")
  }
  pair_uid <- if (multiple) vapply(pair_uid, function(uid) {
    pairwise_value(uid, "id", "pair_uid")
  }, "", USE.NAMES = FALSE) else pairwise_value(pair_uid, "id", "pair_uid")
  prepared <- pairwise_value(prepared, "logical", "prepared")
  if (multiple && (!prepared || inherits(spec, "pairwise_spec"))) {
    pairwise_config_error("pair_uid", "use a saved preparation to inspect several requests")
  }
  if (prepared && !inherits(spec, "pairwise_spec")) {
    deadline <- pairwise_execution_deadline(timeout, spec)
    report_progress <- pairwise_operation_progress(progress, "Batch preview")
    if (!is.null(report_progress)) report_progress("Checking the saved preparation")
    ref <- pairwise_verify_native_batch_reference(spec, executable, deadline)
    pin <- read_backend_pin()
    if (!pairwise_is_study_batch(ref, pin)) {
      pairwise_config_error("spec", "supply a sealed managed Batch reference from prepare_pairwise_batch()")
    }
    backend <- pairwise_study_batch_backend(executable, pin, ref = ref, execution_deadline = deadline)$backend
    selection <- NULL
    if (multiple && judgment_has_inspection_protocol(backend$managed) &&
        all(nchar(pair_uid, type = "chars") <= 256L)) {
      selection <- enc2utf8(jsonlite::toJSON(
        list(selectors = lapply(pair_uid, function(uid) list(pair_uid = uid))), auto_unbox = TRUE))
    }
    if (!is.null(report_progress)) report_progress("Verifying the selected requests")
    query <- function(selectors) {
      process <- run_backend_process(backend$executable,
        c("runs", "preview", pairwise_native_batch_args(ref),
          paste0("--expected-seal=", ref$source_manifest_sha256), selectors),
        timeout = if (is.null(backend$managed)) 30 else Inf,
        max_stdout_bytes = 16L * 1024L^2 + 4096L, execution_deadline = deadline,
        wait_callback = if (!is.null(report_progress)) function() report_progress())
      response <- parse_backend_control(process$stdout, "runs preview")
      if (!identical(process$status, 0L) || !identical(response$status, "ok")) {
        pairwise_backend_command_error("runs preview", process$status, response$error$category)
      }
      response
    }
    if (is.null(selection) || nchar(selection, type = "bytes") > 16384L) {
      scalar <- function(uid) {
        response <- query(paste0("--pair-uid=", uid))
        response$data <- pairwise_verify_batch_preview_report(response$data, ref, uid)
        response
      }
      if (multiple) return(lapply(pair_uid, scalar))
      return(scalar(pair_uid))
    }
    response <- query(paste0("--selectors-json=", selection))
    reports <- response$data$reports
    if (!identical(response$data$prepared_preview_selection_version, 1L) ||
        !pairwise_batch_array(reports) || length(reports) != length(pair_uid)) {
      pairwise_native_batch_error("the saved request previews")
    }
    return(Map(function(report, uid) {
      item <- response
      item$data <- pairwise_verify_batch_preview_report(report, ref, uid)
      item
    }, reports, pair_uid))
  }
  run_pairwise_preflight(spec, executable, c("templates", "preview"), pair_uid, prepared,
                         progress, timeout)
}

pairwise_verify_batch_preview_report <- function(report, ref, uid) {
  if (!identical(report$prepared_request_preview_version, 1L) ||
      !isTRUE(report$availability %in% c("exact", "minimal_capture", "withheld"))) {
    pairwise_native_batch_error("the saved request preview")
  }
  if (identical(report$availability, "exact")) {
    if (!identical(report$preparation_run_id, ref$run_id) || !identical(report$mode, "batch_native") ||
        length(report$requests) != 1L) pairwise_native_batch_error("the saved request preview")
    entry <- report$requests[[1L]]
    if (is.null(entry$batch_member) || !identical(entry$tasks[[1L]]$pair_uid, uid) ||
        !pairwise_prepared_bytes_match(entry$payload_text, entry$payload) ||
        !pairwise_prepared_bytes_match(entry$prompt_text, entry$prompt)) {
      pairwise_native_batch_error("the saved request bytes and occurrence")
    }
    entry$body <- jsonlite::parse_json(entry$payload_text)
    report$requests[[1L]] <- entry
  }
  report
}

run_pairwise_preflight <- function(spec, executable, command, pair_uid = NULL, prepared = FALSE,
                                   progress = NULL, timeout = NULL) {
  timeout <- timeout %||% 3600
  pairwise_live_timeout(timeout)
  report <- pairwise_operation_progress(progress, "Comparisons")
  heartbeat <- if (!is.null(report)) function() report()
  if (!is.null(report)) report("Checking local comparison inputs")
  directory <- pairwise_tempdir()
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  if (pairwise_has_decisions_design(spec)) {
    spec <- pairwise_decisions_data_spec(spec, directory, directory)$spec
  }
  wire <- pairwise_spec_wire(spec)
  if (!prepared && !is.null(pair_uid) && wire$schema_version == 3L && identical(wire$provider, "gemini") &&
      identical(wire$execution$mode, "batch_native")) {
    stop(errorCondition(
      "Offline template preview is unavailable for Gemini Batch in the pinned JudgmentLLM wheel.",
      class = "pairwisellm_preview_unavailable"
    ))
  }
  backend <- if (identical(wire$execution$cache_policy, "explicit")) {
    pairwise_study_batch_backend(executable, read_backend_pin())$backend
  } else pairwisellm_backend(executable)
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
  if (!is.null(report)) report(switch(command[[1L]], validate = "Validating inputs",
                                      plan = "Planning comparison requests", "Preparing the exact preview"))
  process <- if (is.null(pair_uid)) {
    run_backend_process(backend$executable, args, timeout = timeout, wait_callback = heartbeat)
  } else {
    stdout_limit <- if (prepared) 16L else 8L
    run_backend_process(backend$executable, c(args, paste0("--pair-uid=", pair_uid)),
                        max_stdout_bytes = stdout_limit * 1024L * 1024L,
                        timeout = timeout, wait_callback = heartbeat)
  }
  data <- parse_pairwise_preflight(process, paste(command, collapse = " "), wire, pair_uid, prepared)
  if (!is.null(wire$output_path)) pairwise_storage_advisory(data$storage_estimate)
  if (!is.null(report)) report("Offline operation complete")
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

pairwise_batch_collection_failure <- function(diagnostic) {
  if (!is.list(diagnostic) || !identical(diagnostic$schema_version, 1L) ||
      !pairwise_string(diagnostic$code)) return(NULL)
  switch(diagnostic$code,
    batch_source_binding = "The original Batch result-file binding could not be verified.",
    batch_source_framing = "The original Batch result stream failed framing or transport checks.",
    batch_row_rejected = "A result row failed evidence screening. Earlier verified results are retained.",
    batch_source_prefix = "The original Batch result prefix disagrees with the saved cursor.",
    batch_source_eof = "The original Batch result file could not be verified through its end.",
    batch_collection_storage = "The original Batch result could not be verified or committed locally.",
    NULL)
}

pairwise_backend_command_error <- function(command, status, category = NULL, diagnostic = NULL) {
  hint <- switch(command,
    validate = " Check the local sources, template and route settings.",
    plan = " Check the local sources, template and route with validate_pairwise().",
    `templates preview` = " Check the occurrence ID, template and route with validate_pairwise().",
    ""
  )
  context <- switch(command, `batch collect` = "collection", `batch submit` = "submission",
                    `batch resume` = "resumption",
                    "offline processing")
  collection_hint <- pairwise_batch_collection_failure(diagnostic)
  if (!is.null(collection_hint)) hint <- paste0(" ", collection_hint)
  stop(errorCondition(
    sprintf("JudgmentLLM %s failed during %s.%s", command, context, hint),
    class = "pairwisellm_backend_command_error", command = command, exit_status = status, category = category,
    collection_code = if (!is.null(collection_hint)) diagnostic$code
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
  if (identical(command, "plan")) return(pairwise_plan_result(data, wire, fail))
  if (prepared) return(read_pairwise_prepared_preview(data, wire, pair_uid, fail))
  if (!valid_pairwise_preview(data, wire, pair_uid)) fail()
  data
}

pairwise_plan_result <- function(data, wire, fail) {
  decisions <- wire$schema_version == 4L
  count_fields <- c("response_count", "pair_count", "source_count", "logical_tasks", "requests")
  token_fields <- c("estimated_input_tokens", "estimated_output_tokens")
  required <- c("task_kind", count_fields, token_fields, "estimated_cost", "pricing")
  count <- function(x) is.integer(x) && pairwise_batch_count(x)
  nullable_count <- function(x) is.null(x) || count(x)
  fields <- if (decisions) c("run_spec_version", "plan_version", "presentations") else character()
  if (!all(c(required, fields) %in% names(data)) ||
      !identical(data$task_kind, "pairwise") ||
      !all(vapply(data[count_fields], count, logical(1L))) || data$requests > data$logical_tasks ||
      !all(vapply(data[token_fields], nullable_count, logical(1L))) ||
      !(is.null(data$estimated_cost) ||
        (pairwise_number(data$estimated_cost) && data$estimated_cost >= 0)) ||
      !pairwise_id(data$pricing)) fail()
  if (decisions) {
    if (!identical(data$run_spec_version, 4L) || !count(data$plan_version) ||
        !data$plan_version %in% c(1L, 2L, 3L) || !nullable_count(data$presentations)) fail()
  } else if (any(c("run_spec_version", "plan_version") %in% names(data))) {
    fail()
  }

  criterion_ids <- if (is.list(wire$criteria)) vapply(wire$criteria, `[[`, "", "trait_id")
  c(wire[c("provider", "endpoint", "model")],
    list(mode = wire$execution$mode %||% "live",
         requested_grouping = wire$execution$request_grouping %||% wire$execution$grouping,
         criterion_ids = criterion_ids), data[count_fields],
    list(presentations = data[["presentations"]]),
    data[c(token_fields, "estimated_cost", "pricing", intersect(names(data), "storage_estimate"))])
}

pairwise_plan_schedule <- function(wire, schedule, count) {
  fail <- function() pairwise_config_error("schedule", "supply the authored schedule for this specification")
  if (!is.null(wire$pair_presentations)) {
    path <- pairwise_path(schedule, "schedule")
    bytes <- pairwise_decisions_file_bytes(path)
    saved <- pairwise_decisions_decode_manifest(bytes, limit = length(bytes))
    expected <- pairwise_decisions_bound_filename(bytes, tools::file_ext(wire$pair_presentations))
    source <- pairwise_native_batch_file_commitment(wire$pair_presentations, "presentation source")
    if (!identical(basename(wire$pair_presentations), expected) ||
        !identical(source$raw_sha256, saved$source[["sha256"]]) ||
        !isTRUE(source$byte_length == saved$source[["byte_length"]])) fail()
    pairs <- pairwise_grouped_decisions_schedule(pairwise_decode_decisions_schedule(bytes))$wires
  } else {
    pairs <- pairwise_batch_schedule(schedule)
    expected <- pairwise_batch_schedule_commitment(pairs)
    source <- pairwise_native_batch_file_commitment(wire$pairs, "pair source")
    if (!identical(source$raw_sha256, expected$sha256) ||
        !isTRUE(source$byte_length == expected$byte_length)) fail()
  }
  if (length(pairs) != count) fail()
  pairs
}

read_pairwise_prepared_preview <- function(data, wire, pair_uid, fail) {
  identity <- c("preparation_run_id", "provider", "endpoint", "model", "mode",
                "task_kind", "wire_format")
  optional <- intersect(names(data), "storage_estimate")
  if (!setequal(names(data), c("prepared_request_preview_version", "availability", "requests", identity, optional)) ||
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
  if (wire$schema_version == 3L && identical(wire$execution$mode, "batch_native") &&
      (identical(wire$provider, "openai") && identical(wire$endpoint, "responses") ||
       identical(wire$provider, "anthropic") && identical(wire$endpoint, "messages"))) {
    return(read_pairwise_responses_or_messages_preview(data, wire, pair_uid, identity, fail))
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
  if (!is.null(entry[["prompt_text"]]) &&
      !pairwise_prepared_bytes_match(entry[["prompt_text"]], entry[["prompt"]])) fail()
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


read_pairwise_responses_or_messages_preview <- function(data, wire, pair_uid, identity, fail) {
  openai <- identical(wire$provider, "openai")
  protocol <- if (openai) "openai-native-batch-v1" else "anthropic-native-batch-v1"
  mechanism <- if (openai) "openai.responses.text.format" else "anthropic.messages.output_config.format"
  expected <- list(preparation_run_id = "preview", provider = wire$provider, endpoint = wire$endpoint,
                   model = wire$model, mode = "batch_native", task_kind = "pairwise", wire_format = protocol)
  if (!identical(data$availability, "exact") || !identical(data[identity], expected) ||
      !identical(wire$prompt$structured_output, "native") ||
      !identical(wire$prompt$native_mechanism, mechanism) ||
      length(data$requests) != 1L || identical(wire$capture, "minimal")) fail()
  entry <- data$requests[[1L]]
  choice <- entry$batch_choice
  tasks <- entry$tasks
  original <- choice$original_order
  presented <- choice$presented_order
  aliases <- list("essay_01", "essay_02")
  if (!backend_json_object(entry) || !identical(entry$output_format, "native_json_schema") ||
      !("decisions" %in% names(entry)) || !is.null(entry$decisions) ||
      !pairwise_id(entry$request_uid) || !pairwise_id(entry$attempt_id) ||
      !pairwise_sha256(entry$dependency_sha256) || !pairwise_sha256(entry$membership_sha256) ||
      !pairwise_sha256(entry$left_response_sha256) || !pairwise_sha256(entry$right_response_sha256) ||
      !pairwise_prepared_bytes_match(entry$prompt_text, entry$prompt) ||
      !pairwise_prepared_bytes_match(entry$payload_text, entry$payload) ||
      !pairwise_batch_array(tasks) || length(tasks) != 1L ||
      !backend_json_object(tasks[[1L]]) || !identical(tasks[[1L]]$schema_version, 1L) ||
      !identical(tasks[[1L]]$pair_uid, pair_uid) || !pairwise_id(tasks[[1L]]$task_id) ||
      !pairwise_id(tasks[[1L]]$pair_id) || !pairwise_id(tasks[[1L]]$trait_id) ||
      !pairwise_batch_array(original) || length(original) != 2L || anyDuplicated(original) ||
      !all(vapply(original, pairwise_id, logical(1L))) ||
      !(identical(presented, original) || identical(presented, rev(original))) ||
      !identical(choice$choice_aliases, aliases) ||
      !pairwise_sha256(entry$batch_member$member_key) || !pairwise_sha256(entry$batch_member$row_sha256)) fail()
  explicit <- identical(wire$execution$cache_policy, "explicit")
  markers <- wire$prompt$cache_breakpoints
  if (explicit) {
    cache <- entry$cache
    expected_ttl <- if (openai) "30m" else wire$prompt$anthropic_cache_ttl %||% "5m"
    if (!identical(cache$version, 1L) || !identical(cache$policy, "explicit") ||
        !identical(cache$qualification, "offline_candidate") ||
        !identical(cache$effective_ttl, expected_ttl) ||
        !identical(cache$provider_reference_tokens, if (openai) 1024L else 512L) ||
        !pairwise_batch_array(cache$prefixes) || length(cache$prefixes) != length(markers)) fail()
    prompt <- charToRaw(enc2utf8(entry$prompt_text))
    previous <- 0L
    for (i in seq_along(markers)) {
      prefix <- cache$prefixes[[i]]
      length_bytes <- prefix$prefix$byte_length
      if (!pairwise_batch_json_same(prefix$marker, markers[[i]]) ||
          !pairwise_batch_count(length_bytes) || length_bytes <= previous || length_bytes >= length(prompt) ||
          !pairwise_sha256(prefix$prefix$sha256) ||
          !pairwise_batch_matches_sha(prompt[seq_len(length_bytes)], prefix$prefix$sha256) ||
          !pairwise_sha256(prefix$cohort_sha256) ||
          !pairwise_batch_count(prefix$matching_requests) || !(prefix$matching_requests %in% 1:64) ||
          (!is.null(prefix$estimated_tokens) && !pairwise_batch_count(prefix$estimated_tokens)) ||
          (!is.null(prefix$wire_block_estimated_tokens) && !pairwise_batch_count(prefix$wire_block_estimated_tokens))) fail()
      previous <- length_bytes
    }
  } else if (!is.null(entry$cache) || length(markers)) {
    fail()
  }
  body <- tryCatch(jsonlite::parse_json(entry$payload_text), error = function(e) NULL)
  format <- if (openai) body$text$format else body$output_config$format
  schema <- format$schema
  if (!backend_json_object(body) || !identical(body$model, wire$model) ||
      !backend_json_object(format) || !identical(format$type, "json_schema") ||
      (openai && !identical(format$strict, TRUE)) ||
      !backend_json_object(schema) || !identical(schema$type, "object") || !identical(schema$required, list("winner_id")) ||
      !identical(names(schema$properties), "winner_id") ||
      !identical(schema$properties$winner_id$type, "string") ||
      !identical(schema$properties$winner_id$enum, aliases) ||
      !identical(schema$additionalProperties, FALSE)) fail()
  member <- entry$batch_member
  if (!pairwise_id(member$shard_id) || !pairwise_batch_count(member$position) ||
      !pairwise_batch_count(member$row_bytes)) fail()
  row <- if (openai) {
    paste0('{"custom_id":"', member$member_key, '","method":"POST","url":"/v1/responses","body":',
           entry$payload_text, "}\n")
  } else {
    paste0('{"custom_id":"', member$member_key, '","params":', entry$payload_text, "}")
  }
  if (!pairwise_prepared_bytes_match(row,
      list(sha256 = member$row_sha256, byte_length = member$row_bytes))) fail()

  messages <- body[[if (openai) "input" else "messages"]]
  if (!pairwise_batch_array(messages) || length(messages) != 1L ||
      !identical(messages[[1L]][["role"]], "user")) fail()
  content <- messages[[1L]][["content"]]
  if (!openai && !explicit && pairwise_string(content)) {
    content <- list(list(type = "text", text = content))
  }
  marker <- if (openai) "prompt_cache_breakpoint" else "cache_control"
  block_type <- if (openai) "input_text" else "text"
  if (!pairwise_batch_array(content) || length(content) != length(markers) + 1L ||
      !all(vapply(content, function(block) {
        backend_json_object(block) && identical(block[["type"]], block_type) &&
          pairwise_string(block[["text"]])
      }, logical(1L))) ||
      !identical(enc2utf8(paste0(vapply(content, `[[`, "", "text"), collapse = "")),
                 enc2utf8(entry$prompt_text)) ||
      !is.null(content[[length(content)]][[marker]]) || !is.null(body[["cache_control"]]) ||
      openai && !identical(body[["prompt_cache_options"]], list(mode = "explicit"))) fail()
  if (explicit) {
    setting <- if (openai) list(mode = "explicit") else list(type = "ephemeral", ttl = expected_ttl)
    for (i in seq_along(markers)) {
      prefix <- paste0(vapply(content[seq_len(i)], `[[`, "", "text"), collapse = "")
      if (!identical(content[[i]][[marker]], setting) ||
          !pairwise_prepared_bytes_match(prefix, cache$prefixes[[i]]$prefix)) fail()
    }
  }
  entry$body <- body
  entry$choice_alias_map <- list(winner_id = stats::setNames(unlist(presented), unlist(aliases)))
  data$requests[[1L]] <- entry
  data
}
