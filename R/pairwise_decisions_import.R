#' Import a comparative Decisions result cut
#'
#' @param pairs The exact original scientific schedule, as supplied to
#'   [write_pairwise_pairs()] or [write_pairwise_decisions_schedule()].
#'   Keep its row and presentation order.
#' @param run_id Character JudgmentLLM run ID.
#' @param store Path to the local JudgmentLLM store.
#' @param source_manifest_sha256 SHA-256 of the executable manifest recorded
#'   when associating the original scientific schedule with the backend run.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @param schedule_file For grouped `pair_presentations` runs, the file saved by
#'   [write_pairwise_decisions_schedule()] before dispatch.
#' @param handoff_sha256 For Gemini, the digest saved from the trusted version-2
#'   comparative publication reply from the verified `gemini_comparative_decisions`
#'   build. Required for Gemini. Omit for ordinary OpenAI and Jev imports.
#' @return A list with `mapping_version`, `provenance`, `audit`, `scientific`
#'   and `model`. Audit holds physical attempts, linked question dispositions,
#'   and all canonical results. Scientific rows follow the R schedule. Model
#'   rows include exact presented IDs and the selected attempt and question for
#'   [build_bt_data()]. Filter to one criterion before fitting its model.
#' @details Uses the pinned console's local provenance and canonical result
#'   exports at the same result high-water mark. It verifies file commitments
#'   and joins the comparison, question and physical attempt by identity.
#'   Usage and cost remain in the physical audit. Grouped `pair_presentations`
#'   runs use the public version-5 provenance bundle. Its ordered occurrences,
#'   including members without results, must match the R schedule committed by
#'   the sealed presentation source filename. `audit$occurrences` retains
#'   the crosswalk from original R IDs to the backend's planned identities.
#'   TypeSafe Jev System One import supports independent V4 live runs with
#'   `pairs`, one Choice per request and model `jev-1.14.0`. It verifies the
#'   Jev executable manifest version 10 and provenance bundle version 3.
#'   For bound Jev using explicit presentations, publish and reopen with
#'   [publish_pairwise_decisions_result_cut()] and [import_pairwise_decisions_result_cut()].
#'   Gemini Developer `gemini-decision-1` import supports grouped V4 `live`
#'   and `bulk_live` runs with sealed `pair_presentations` and an already
#'   published comparative V2 cut. On a supported Linux filesystem with procfs,
#'   R verifies the sealed route, saved schedule and exact installed build.
#'   The backend reopens the saved digest without opening SQLite or writing
#'   artifacts. The digest must come from publication by verified #204.
#'   The receipt carries the cut identity. Record the publisher separately.
#'   Independent Gemini `pairs` require verified backend export support.
#'   For ordinary exports, `provenance$run_status` and
#'   `provenance$canonical_export$incomplete_source` describe the run at export
#'   time. For a reopened cut, `provenance$run_status` is `NULL`.
#'   `provenance$cut_complete` requires verified
#'   terminal evidence for every scheduled occurrence and reconciliation of all
#'   retained attempts. Terminal invalid results can count toward completeness.
#'   An errored result without an observation requires a matching definitive
#'   submission failure in the sealed physical attempt's selected usage.
#'   The legacy choice rule requires the supplied winner, two probabilities
#'   and independent confidence. A competing probability greater than the
#'   winner's by more than `1e-8` excludes the outcome. Equal probabilities with
#'   an explicit winner still yield a binary result. Missing confidence excludes
#'   the judgment. When the backend exports missing-confidence Choice evidence,
#'   the audit retains the supplied values and the omitted or null state.
#'   Ambiguous or unreconciled attempts block scientific selection.
#'   For a bound Gemini live run, use [publish_pairwise_decisions_result_cut()]
#'   and [import_pairwise_decisions_result_cut()] with the original schedule.
#' @seealso [import_pairwise_decisions_result_cut()], [write_pairwise_pairs()], [build_bt_data()]
#' @family installed backend
#' @export
import_pairwise_decisions_results <- function(pairs, run_id, store, source_manifest_sha256,
                                              executable = NULL, schedule_file = NULL,
                                              handoff_sha256 = NULL) {
  grouped <- !is.null(schedule_file)
  schedule <- if (grouped) pairwise_grouped_decisions_schedule(pairs) else pairwise_decisions_schedule(pairs)
  run_id <- pairwise_value(run_id, "id", "run_id")
  store <- pairwise_base_dir(store)
  seal <- source_manifest_sha256
  if (!pairwise_sha256(seal)) {
    pairwise_config_error("source_manifest_sha256", "supply the SHA-256 of the executable manifest")
  }
  pin <- read_backend_pin()
  schemas <- pin$schemas
  directory <- pairwise_decisions_run_directory(store, run_id)
  source_path <- paste0(directory, "/manifest.json")
  # The public manifest artifact uses the same hashed run layout as a saved cut.
  # Identify the route without asking an unverified console to open the store.
  require_backend_package("fs")
  if (!isTRUE(backend_file_type(source_path) == "file") ||
      !all(backend_file_type(c(dirname(directory), directory)) %in% "directory")) {
    pairwise_decisions_error("original run identity")
  }
  m <- pairwise_decisions_read_manifest(source_path, seal)
  if (!backend_json_object(m) || !backend_json_object(m[["generation"]])) {
    pairwise_decisions_error("sealed V4 route")
  }
  provider <- m$generation[["provider"]]
  if (!pairwise_string(provider) || !provider %in% c("openai", "typesafe", "gemini")) {
    pairwise_decisions_error("sealed V4 route")
  }
  pairwise_decisions_check_source_manifest(m, schemas, run_id, provider)
  gemini <- identical(provider, "gemini")
  if (gemini) {
    if (!grouped) {
      pairwise_config_error("pairs", "independent Gemini Decisions require verified backend revalidation of cached provenance")
    }
    if (!is.null(m[["bound_start_identity_sha256"]])) {
      pairwise_config_error("store", "use the external result cut workflow for a bound Gemini run")
    }
    if (!pairwise_sha256(handoff_sha256)) {
      pairwise_config_error("handoff_sha256", "supply the saved digest of an already published Gemini comparative V2 cut from verified JudgmentLLM #204")
    }
    if (!identical(Sys.info()[["sysname"]], "Linux") || !dir.exists("/proc/self/fd")) {
      pairwise_config_error("store", "saved Gemini Decisions cut import requires Linux with procfs")
    }
    pairwise_batch_outside_store(pairwise_base_dir(tempdir()), store, "tempdir")
    pairwise_decisions_read_manifest(source_path, seal, limit = 1024L * 1024L,
                                    read_bytes = pairwise_decisions_retained_bytes)
    schedule$saved_bytes <- pairwise_decisions_retained_bytes(
      pairwise_path(schedule_file, "schedule_file"), 16L * 1024L * 1024L)
    if (is.null(schedule$saved_bytes)) pairwise_decisions_error("schedule commitment")
  } else if (!is.null(handoff_sha256)) {
    pairwise_config_error("handoff_sha256", "use import_pairwise_decisions_result_cut() for a saved OpenAI cut")
  }
  source <- pairwise_decisions_schedule_source(m, schedule, store, schedule_file)

  if (gemini) {
    role <- "gemini_comparative_decisions"
    backend <- pairwise_check_backend_identity(executable, pin, role,
      "Gemini comparative Decisions import", "pairwisellm_decisions_backend")$backend
    source$mode <- m$execution$mode
    ref <- list(run_id = run_id, store = store, source_manifest_sha256 = seal)
    opened <- tryCatch(
      pairwise_open_decisions_result_cut(ref, handoff_sha256, backend, pin[[role]]$handoff_version,
                                         provider = "gemini"),
      pairwisellm_backend_command_error = function(e) {
        pairwise_decisions_error("published Gemini comparative V2 cut for the supplied digest and original store")
      }
    )
    cut <- opened$cut
    manifest_path <- opened$manifest_path
    export <- list(run_status = NULL, data = pairwise_decisions_handoff_export(opened$receipt))
  } else {
    role <- "backend"
    backend <- check_installed_backend(executable, pin)
    args <- c(paste0("--run=", run_id), paste0("--store=", store), "--json")
    report <- pairwise_batch_query(backend, c("results", "provenance"),
      c(args, if (grouped) "--include-occurrences"), run_id, pairwise_decisions_error)
    cut <- pairwise_decisions_bundle(report$data, schemas, store, run_id, seal, grouped, provider)
    if (!identical(cut$directory, directory)) pairwise_decisions_error("original run directory")
    manifest_path <- report$data$manifest_path
  }
  pairwise_decisions_check_cut_source(cut$manifest, m)
  if (grouped) {
    occurrences <- pairwise_decisions_companion(cut, "occurrences.jsonl")
    schedule <- pairwise_bind_decisions_occurrences(schedule, occurrences, source, schemas, run_id)
  }
  if (gemini) {
    canonical <- pairwise_decisions_handoff_canonical(opened)
  } else {
    high <- cut$manifest$result_high_water_mark
    export <- pairwise_batch_query(backend, c("results", "export"),
      c(args, "--format=jsonl", "--view=canonical",
        paste0("--high-water-mark=", format(high, scientific = FALSE, trim = TRUE))),
      run_id, pairwise_decisions_error)
    canonical <- pairwise_decisions_export(export, cut$directory, store, high)
  }
  mapped <- pairwise_decisions_admit_cut(cut, pairs, schedule, source, canonical, schemas, run_id, seal)
  provenance <- list(backend_version = backend$version, compatibility_pin = pin[[role]],
                     run_id = run_id, store = store, source_manifest_sha256 = seal,
                     run_status = export$run_status, cut_complete = mapped$cut_complete,
                     source = source, manifest_path = manifest_path, manifest = cut$manifest,
                     canonical_export = export$data)
  if (gemini) provenance$handoff_sha256 <- handoff_sha256
  list(mapping_version = if (grouped) 2L else 1L, provenance = provenance,
       audit = mapped$audit, scientific = mapped$scientific, model = mapped$model)
}

pairwise_decisions_admit_cut <- function(cut, pairs, schedule, source, canonical, schemas, run_id, seal) {
  physical <- pairwise_decisions_companion(cut, "physical.jsonl")
  questions <- pairwise_decisions_companion(cut, "questions.jsonl")
  pairwise_decisions_map(pairs, schedule, source, questions, physical, canonical,
                         schemas, run_id, seal, cut$provider)
}

pairwise_decisions_error <- function(part) {
  stop(errorCondition(
    sprintf("Could not verify the JudgmentLLM Decisions %s.", part),
    class = "pairwisellm_unverified_decisions_import"
  ))
}

pairwise_decisions_grouped_error <- function() {
  stop(errorCondition(
    paste("Grouped Decisions import requires a pre-dispatch record",
          "binding the complete expanded R schedule",
          "and its occurrence IDs to this original run."),
    class = "pairwisellm_unverified_decisions_import"
  ))
}

pairwise_decisions_schedule <- function(pairs) {
  if (is.data.frame(pairs) && "source_presentation_id" %in% names(pairs)) {
    pairwise_decisions_grouped_error()
  }
  check_pairwise_pairs_table(pairs)
  columns <- as.list(pairs)
  wires <- lapply(seq_len(nrow(pairs)), function(i) {
    pairwise_pair_wire(lapply(columns, `[[`, i))
  })
  keys <- vapply(wires, `[[`, "", "pair_uid")
  if (anyDuplicated(keys)) pairwise_config_error("pairs", "supply distinct Decisions occurrences")
  list(wires = wires, keys = keys)
}

pairwise_decisions_bundle <- function(data, schemas, store, run_id, seal, grouped = FALSE,
                                      provider = "openai") {
  fail <- function() pairwise_decisions_error("provenance cut")
  m <- data[["manifest"]]
  report_version <- if (grouped) schemas$decisions_grouped_report else if (identical(provider, "typesafe")) {
    schemas$decisions_jev_report
  } else schemas$decisions_report
  if (!identical(data[["provenance_report_version"]], report_version) ||
      !pairwise_string(data[["manifest_path"]])) fail()
  pairwise_decisions_check_bundle(m, schemas, run_id, seal, grouped, provider)
  if (!identical(data[["bundle_id"]], m$bundle_id)) fail()
  path <- pairwise_path(data$manifest_path, "manifest_path")
  prefix <- paste0(sub("/$", "", store), "/runs/")
  suffix <- paste0("/decisions-provenance/", m$bundle_id, ".json")
  if (!startsWith(path, prefix) || !endsWith(path, suffix)) fail()
  directory <- substr(path, 1L, nchar(path) - nchar(suffix))
  if (!pairwise_sha256(substring(directory, nchar(prefix) + 1L))) fail()
  if (!pairwise_batch_json_same(pairwise_decisions_read_manifest(path), m)) fail()
  list(manifest = m, directory = directory, provider = provider)
}

pairwise_decisions_physical_version <- function(schemas, provider) {
  switch(provider, mock = 1L, openai = schemas$decisions_physical, typesafe = schemas$decisions_jev_physical,
         gemini = schemas$decisions_gemini_physical)
}

pairwise_decisions_check_bundle <- function(m, schemas, run_id, seal, grouped, provider = "openai") {
  fail <- function() pairwise_decisions_error("provenance cut")
  cuts <- c("result_high_water_mark", "usage_high_water_mark", "event_high_water_mark")
  versions <- c("physical_row_version", "question_row_version", "normalized_result_schema")
  if (!grouped && identical(provider, "gemini")) fail()
  manifest_version <- if (grouped) schemas$decisions_grouped_manifest else if (identical(provider, "typesafe")) {
    schemas$decisions_jev_manifest
  } else schemas$decisions_manifest
  physical_version <- pairwise_decisions_physical_version(schemas, provider)
  if (!backend_json_object(m) || !identical(m[["schema_version"]], 1L) ||
      !identical(m[["provenance_manifest_version"]], manifest_version) ||
      !identical(unname(m[versions]), list(physical_version, schemas$decisions_question,
                                          schemas$normalized_result)) ||
      !identical(m[["run_id"]], run_id) || !identical(m[["source_manifest_sha256"]], seal) ||
      !all(vapply(cuts, function(k) pairwise_batch_count(m[[k]]), logical(1L))) ||
      !pairwise_sha256(m[["bundle_id"]]) || !pairwise_batch_array(m[["files"]])) fail()
  if (grouped) {
    names <- pairwise_decisions_field(m$files, function(x) x[["name"]])
    if (anyDuplicated(names) ||
        !setequal(names, c("questions.jsonl", "questions.csv", "physical.jsonl", "physical.csv",
                           "occurrences.jsonl"))) fail()
  }
}

pairwise_decisions_read_bytes <- function(path, limit) {
  pairwise_batch_read_bytes(path, limit, archive = FALSE)
}

pairwise_decisions_read_manifest <- function(path, seal = NULL, limit = 8L * 1024L * 1024L,
                                              size = NULL, read_bytes = pairwise_decisions_read_bytes) {
  pairwise_decisions_decode_manifest(read_bytes(path, limit), seal, limit, size)
}

pairwise_decisions_decode_manifest <- function(bytes, seal = NULL, limit, size = NULL) {
  if (!length(bytes) || length(bytes) > limit || (!is.null(size) && length(bytes) != size) ||
      any(bytes == as.raw(0L)) ||
      (!is.null(seal) && !pairwise_batch_matches_sha(bytes, seal))) {
    pairwise_decisions_error("manifest bytes")
  }
  line <- rawToChar(bytes)
  Encoding(line) <- "UTF-8"
  pairwise_decisions_jsonl_record(line)
}

pairwise_decisions_source_manifest <- function(path, schemas, run_id, seal, provider = "openai",
                                                limit = 8L * 1024L * 1024L,
                                                read_bytes = pairwise_decisions_read_bytes,
                                                bound_jev = FALSE, bound_luna = FALSE) {
  m <- pairwise_decisions_read_manifest(path, seal, limit, read_bytes = read_bytes)
  pairwise_decisions_check_source_manifest(m, schemas, run_id, provider, bound_jev, bound_luna)
  m
}

pairwise_decisions_check_source_manifest <- function(m, schemas, run_id, provider,
                                                      bound_jev = FALSE, bound_luna = FALSE) {
  version <- switch(provider, openai = schemas$decisions_executable,
                    typesafe = schemas$decisions_jev_executable, gemini = schemas$decisions_gemini_executable)
  endpoint <- if (identical(provider, "typesafe")) "systemone" else "decisions"
  service <- switch(provider, openai = "openai.decisions.v1", typesafe = "typesafe.systemone.v1",
                    gemini = "gemini.decisions.v1beta")
  modes <- if (identical(provider, "gemini") || bound_jev || bound_luna) c("live", "bulk_live") else "live"
  if (!backend_json_object(m) || !identical(m[["kind"]], "executable_run_manifest") ||
      !identical(m[["schema_version"]], version) ||
      !identical(m[["run_spec_version"]], 4L) || !identical(m[["task_kind"]], "pairwise") ||
      !identical(m[["run_id"]], run_id) || !identical(m[["allow_ties"]], FALSE) ||
      !backend_json_object(m[["generation"]]) || !backend_json_object(m[["execution"]]) ||
      !identical(m$generation[["provider"]], provider) ||
      !identical(m$generation[["endpoint"]], endpoint) ||
      !pairwise_id(m$generation[["model"]]) || !pairwise_string(m$execution[["mode"]]) ||
      !m$execution$mode %in% modes ||
      !identical(m[["service_identity"]], service) ||
      !pairwise_batch_array(m[["sources"]])) pairwise_decisions_error("V4 live route")
  grouping <- m$execution[["request_grouping"]]
  if (bound_luna && (identical(m$execution$mode, "bulk_live") ||
      identical(grouping[["mode"]], "single"))) {
    roles <- pairwise_decisions_field(m$sources, function(x) x[["role"]])
    if (!identical(provider, "openai") ||
        !identical(m[["transport_protocol"]], "openai-decisions-production-v1") ||
        !identical(m[["configuration_origin"]], "file") ||
        !identical(grouping[["mode"]], "single") ||
        !identical(grouping[["grouping_version"]], 1L) ||
        !identical(grouping[["max_questions_per_request"]], 1L) ||
        is.null(m[["pair_presentations"]]) || sum(roles == "pair_presentations") != 1L ||
        !pairwise_id(m[["preparation_identity"]]) ||
        !pairwise_sha256(m[["bound_start_identity_sha256"]]) ||
        !identical(m[["initial_transport_count"]], m[["logical_task_count"]])) {
      pairwise_decisions_error("sealed independent OpenAI Luna Choice")
    }
  }
  if (identical(provider, "gemini") &&
      (!identical(m$generation[["model"]], "gemini-decision-1") ||
       !identical(m[["transport_protocol"]], "gemini-decisions-production-v1") ||
       !identical(m$execution[["explanations"]], FALSE))) {
    pairwise_decisions_error("Gemini Developer Decisions route")
  }
  if (identical(provider, "typesafe")) {
    grouping <- m$execution[["request_grouping"]]
    roles <- pairwise_decisions_field(m$sources, function(x) x[["role"]])
    single <- backend_json_object(grouping) && identical(grouping[["mode"]], "single") &&
      identical(grouping[["max_questions_per_request"]], 1L)
    grouped_live <- bound_jev && identical(m$execution$mode, "live") &&
      backend_json_object(grouping) && identical(grouping[["mode"]], "auto") &&
      pairwise_batch_count(grouping[["max_questions_per_request"]]) &&
      grouping$max_questions_per_request > 0
    if (!identical(m$generation[["model"]], "jev-1.14.0") ||
        !identical(m[["transport_protocol"]], "typesafe-systemone-production-v1") ||
        !identical(!is.null(m[["pair_presentations"]]), bound_jev) ||
        !identical("pair_presentations" %in% roles, bound_jev) ||
        (bound_jev && (!pairwise_id(m[["preparation_identity"]]) ||
          !pairwise_sha256(m[["bound_start_identity_sha256"]]) ||
          !identical(m$execution[["explanations"]], FALSE) ||
          (single && !identical(m[["initial_transport_count"]], m[["logical_task_count"]])))) ||
        !(single || grouped_live) || !identical(grouping[["grouping_version"]], 1L)) {
      pairwise_decisions_error("TypeSafe Jev execution route")
    }
  }
}

pairwise_decisions_source <- function(cut, schedule, schemas, run_id, seal,
                                      store = NULL, schedule_file = NULL) {
  m <- pairwise_decisions_source_manifest(paste0(cut$directory, "/manifest.json"), schemas,
                                           run_id, seal, provider = cut$provider,
                                           bound_jev = identical(cut$provider, "typesafe") && !is.null(schedule_file))
  pairwise_decisions_cut_source(cut$manifest, m, schedule, store, schedule_file)
}

pairwise_decisions_cut_source <- function(manifest, m, schedule, store, schedule_file) {
  pairwise_decisions_check_cut_source(manifest, m)
  pairwise_decisions_schedule_source(m, schedule, store, schedule_file)
}

pairwise_decisions_check_cut_source <- function(manifest, m) {
  if (!backend_json_object(manifest[["totals"]]) ||
      !identical(manifest$totals[["logical_tasks"]], m$logical_task_count)) {
    pairwise_decisions_error("schedule commitment")
  }
}

pairwise_decisions_schedule_source <- function(m, schedule, store, schedule_file) {
  fail <- function() pairwise_decisions_error("schedule commitment")
  roles <- pairwise_decisions_field(m$sources, function(x) x[["role"]])
  grouped <- !is.null(schedule_file)
  if ("pair_presentations" %in% roles && !grouped) pairwise_decisions_grouped_error()
  role <- if (grouped) "pair_presentations" else "pair"
  sources <- m$sources[which(roles == role)]
  if (length(sources) != 1L || !identical(m[["logical_task_count"]], length(schedule$wires))) fail()
  source <- sources[[1L]]
  if (grouped) {
    if ("pair" %in% roles) fail()
    return(pairwise_decisions_grouped_source(m, source, schedule, store, schedule_file, fail))
  }
  bytes <- charToRaw(paste(vapply(schedule$wires, pairwise_jsonl_line, ""), collapse = ""))
  if (!identical(source[["schema_version"]], 1L) || !pairwise_sha256(source[["raw_sha256"]]) ||
      !identical(source[["format"]], "jsonl") ||
      !identical(source[["record_count"]], length(schedule$wires)) ||
      !isTRUE(source[["byte_length"]] == length(bytes)) ||
      !pairwise_batch_matches_sha(bytes, source$raw_sha256)) fail()
  list(requested_model = m$generation$model, role = role, raw_sha256 = source$raw_sha256)
}

pairwise_decisions_companion <- function(cut, name, execution_deadline = NULL) {
  fail <- function() pairwise_decisions_error("provenance companion")
  entries <- Filter(function(x) backend_json_object(x) && identical(x[["name"]], name),
                    cut$manifest$files)
  if (length(entries) != 1L || !identical(entries[[1L]][["schema_version"]], 1L)) fail()
  entry <- entries[[1L]]
  a <- entry[["artifact"]]
  if (!backend_json_object(a) || !identical(a[["schema_version"]], 1L) ||
      !identical(a[["media_type"]], "application/x-ndjson") || !pairwise_sha256(a[["sha256"]]) ||
      !identical(a[["relative_path"]], pairwise_decisions_object_path(a$sha256))) fail()
  path <- paste0(cut$directory, "/", a$relative_path)
  if (isTRUE(cut$managed_stream)) {
    check <- if (!is.null(execution_deadline)) function(...) pairwise_check_execution_deadline(execution_deadline)
    return(pairwise_live_lines(path, a, entry[["rows"]], fail, pairwise_decisions_jsonl_record, check))
  }
  lapply(pairwise_decisions_lines(path, a, entry[["rows"]], fail,
                                 read_bytes = cut$read_bytes %||% pairwise_decisions_read_bytes),
         pairwise_decisions_jsonl_record)
}

pairwise_decisions_object_path <- function(digest) {
  paste0("objects/", substr(digest, 1L, 2L), "/", digest)
}

pairwise_decisions_export <- function(report, directory, store, high) {
  fail <- function() pairwise_decisions_error("canonical result export")
  data <- report$data
  files <- data[["files"]]
  if (!identical(data[["format"]], "jsonl") || !identical(data[["view"]], "canonical") ||
      !identical(data[["result_high_water_mark"]], high) || !pairwise_sha256(data[["export_id"]]) ||
      !identical(pairwise_path(report$artifacts[["store"]], "store"), store) ||
      !identical(pairwise_path(report$artifacts[["run_directory"]], "run_directory"), directory) ||
      !pairwise_batch_array(files) || length(files) != 1L || !backend_json_object(files[[1L]])) fail()
  a <- files[[1L]]
  if (!pairwise_sha256(a[["sha256"]]) || !pairwise_string(a[["path"]]) ||
      !identical(a$path, report$artifacts[["export"]])) fail()
  path <- pairwise_path(a$path, "export")
  if (!identical(path, paste0(directory, "/", pairwise_decisions_object_path(a$sha256)))) fail()
  pairwise_decisions_canonical(path, a, data[["row_count"]])
}

pairwise_decisions_canonical <- function(path, artifact, row_count,
                                         read_bytes = pairwise_decisions_read_bytes) {
  lines <- pairwise_decisions_lines(path, artifact, row_count,
                                    function() pairwise_decisions_error("canonical result export"),
                                    read_bytes)
  rows <- lapply(lines, pairwise_decisions_jsonl_record)
  hashes <- vapply(seq_along(lines), function(i) pairwise_decisions_result_hash(lines[[i]], rows[[i]]), "")
  list(rows = rows, hashes = hashes)
}

pairwise_decisions_lines <- function(path, artifact, rows, fail,
                                     read_bytes = pairwise_decisions_read_bytes) {
  if (!pairwise_batch_count(rows)) fail()
  text <- pairwise_decisions_checked_text(path, artifact, fail, read_bytes)
  if (nzchar(text) && !endsWith(text, "\n")) fail()
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  if (length(lines) != rows) fail()
  lines
}

pairwise_decisions_checked_text <- function(path, artifact, fail,
                                            read_bytes = pairwise_decisions_read_bytes) {
  size <- artifact[["byte_length"]]
  if (!pairwise_batch_count(size) || size >= .Machine$integer.max) fail()
  bytes <- read_bytes(path, size)
  if (length(bytes) != size || !pairwise_batch_matches_sha(bytes, artifact$sha256) ||
      any(bytes == as.raw(0L))) fail()
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  text
}

pairwise_decisions_jsonl_record <- function(line) {
  value <- if (validUTF8(line)) tryCatch(jsonlite::parse_json(line), error = function(e) NULL)
  if (backend_json_object(value)) value else line
}

pairwise_decisions_result_hash <- function(line, row = pairwise_decisions_jsonl_record(line)) {
  # Pairwise normalized schema 1 has scalar fields and two string order arrays.
  # Sort the field tokens and remove JSON separators' spaces, retaining the
  # original numeric and string spellings for the public semantic digest.
  quoted <- r"{\"(?:[^\"\\]|\\.)*\"}"
  token <- paste0(quoted, '|[a-z]+|-?[0-9]+(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?|[][,:{}]')
  tokens <- regmatches(line, gregexpr(token, line, perl = TRUE, useBytes = TRUE))[[1L]]
  if (!backend_json_object(row) || !length(tokens)) return(NA_character_)
  starts <- which(tokens == ":") - 1L
  keys <- names(row)
  if (!identical(tokens[starts], paste0('"', keys, '"'))) return(NA_character_)
  ends <- c(starts[-1L] - 2L, length(tokens) - 1L)
  fields <- vapply(seq_along(starts), function(i) {
    paste0(tokens[seq.int(starts[i], ends[i])], collapse = "")
  }, "")
  canonical <- paste0('[1,"normalized-result",{', paste(fields[order(keys, method = "radix")],
                                                         collapse = ","), '}]')
  Encoding(canonical) <- "UTF-8"
  paste0(openssl::sha256(charToRaw(canonical)))
}

pairwise_decisions_field <- function(rows, get) {
  vapply(rows, function(row) {
    value <- if (backend_json_object(row)) get(row)
    if (pairwise_id(value)) value else NA_character_
  }, "")
}

pairwise_decisions_identity <- function(identity, run_id) {
  backend_json_object(identity) && identical(identity[["schema_version"]], 1L) &&
    identical(identity[["identity_version"]], 1L) && identical(identity[["run_id"]], run_id) &&
    all(vapply(c("request_uid", "attempt_id", "submission_id", "correlation_id"),
               function(k) pairwise_id(identity[[k]]), logical(1L)))
}

pairwise_decisions_physical_usage <- function(physical) {
  usage <- physical[["selected_usage"]]
  selection <- physical[["usage_selection"]]
  if (is.null(usage)) return("selected_usage" %in% names(physical))
  backend_json_object(usage) && identical(usage[["schema_version"]], 1L) &&
    isTRUE(selection %in% c("revision", "forwarding_fact")) &&
    pairwise_batch_same(usage, physical$identity, c("run_id", "request_uid", "attempt_id", "submission_id")) &&
    (!identical(selection, "revision") ||
       identical(usage[["observation_id"]], physical[["observation_id"]]))
}

pairwise_decisions_question <- function(q, physical, expected, source, run_id, occurrence = NULL) {
  question <- q[["question"]]
  if (!backend_json_object(question) || !backend_json_object(question[["pair"]])) return(FALSE)
  pair <- question$pair
  fields <- c("pair_id", "trait_id", "left_item_id", "right_item_id", "original_order", "presented_order",
              "source_pair_uid", "repetition_index", "is_reversal", "reversal_group")
  if (is.null(occurrence)) {
    if (!identical(q[["source_record_id"]], expected$pair_uid) ||
        !identical(pair[["pair_uid"]], expected$pair_uid) ||
        !is.null(q[["source_presentation_id"]])) return(FALSE)
  } else {
    expected <- occurrence$pair
    parent <- q[["parent_commitment_sha256"]]
    if (!"parent_commitment_sha256" %in% names(q) ||
        !pairwise_batch_same(q, occurrence, c("source_presentation_id", "presentation_id")) ||
        !identical(q[["source_record_id"]], occurrence$source_presentation_id) ||
        !identical(q$identity[["request_uid"]], occurrence$identity$request_uid) ||
        !identical(question[["task_id"]], occurrence$task_id) ||
        !identical(question[["key"]], occurrence$question_key) ||
        !identical(pair[["pair_uid"]], expected$pair_uid) ||
        (is.null(parent) && !identical(q[["identity"]], occurrence$identity)) ||
        (!is.null(parent) && (!pairwise_sha256(parent) ||
          identical(q$identity[["attempt_id"]], occurrence$identity$attempt_id)))) return(FALSE)
  }
  expected$repetition_index <- as.integer(expected[["repetition_index"]] %||% 0L)
  expected$is_reversal <- expected[["is_reversal"]] %||% FALSE

  pairwise_decisions_identity(q[["identity"]], run_id) &&
    pairwise_batch_same(q, physical, c("identity", "observation_id", "shared_input_sha256")) &&
    identical(q[["requested_model"]], source$requested_model) &&
    pairwise_sha256(q[["shared_input_sha256"]]) && pairwise_sha256(question[["question_sha256"]]) &&
    identical(question[["schema_version"]], 1L) && identical(question[["kind"]], "choice") &&
    pairwise_id(question[["key"]]) && pairwise_id(question[["task_id"]]) &&
    pairwise_batch_count(question[["ordinal"]]) &&
    identical(pair[["schema_version"]], 1L) && pairwise_id(pair[["pair_uid"]]) &&
    identical(question[["trait_id"]], pair[["trait_id"]]) && pairwise_batch_same(pair, expected, fields)
}

pairwise_decisions_result <- function(row, hash, q, seal, schema, provider, mode) {
  question <- q$question
  pair <- question$pair
  fields <- c("pair_uid", "pair_id", "trait_id", "left_item_id", "right_item_id", "original_order",
              "presented_order", "source_pair_uid", "repetition_index", "is_reversal", "reversal_group")
  backend_json_object(row) && identical(row[["schema_version"]], schema) &&
    identical(row[["task_kind"]], "pairwise") && identical(row[["mode"]], mode) &&
    identical(row[["provider"]], provider) &&
    identical(row[["endpoint"]], switch(provider, typesafe = "systemone", mock = "synthetic", "decisions")) &&
    identical(row[["manifest_sha256"]], seal) && identical(row[["model"]], q$requested_model) &&
    identical(row[["task_id"]], question$task_id) &&
    pairwise_batch_same(row, q$identity, c("run_id", "request_uid", "attempt_id")) &&
    pairwise_batch_same(row, pair, fields) && pairwise_string(q[["status"]]) &&
    identical(row[["status"]], q$status) &&
    q$status %in% c("complete", "invalid", "refused", "errored", "cancelled") &&
    pairwise_sha256(q[["normalized_result_sha256"]]) && identical(hash, q$normalized_result_sha256)
}

pairwise_decisions_answer <- function(answer, key, physical, failure, provider, question_count = 1L) {
  if (!backend_json_object(answer) || !identical(answer[["schema_version"]], 1L) ||
      !identical(answer[["key"]], key) || !identical(answer[["answer_type"]], "choice")) return(FALSE)
  ordinals <- answer[["answer_ordinals"]]
  validation <- physical[["validation"]]
  response <- physical[["complete_response_evidence"]]
  fields <- c("run_id", "request_uid", "attempt_id", "submission_id", "correlation_id")
  if (identical(provider, "mock")) {
    return(is.null(failure) && identical(question_count, 1L) && identical(ordinals, list(0L)) &&
      pairwise_id(physical[["observation_id"]]) && backend_json_object(response) &&
      identical(response[["acceptance_evidence_version"]], 1L) &&
      identical(response[["protocol"]], "judgmentllm-decisions-offline-v1") &&
      identical(response[["http_status"]], 200L) && pairwise_sha256(response[["response_sha256"]]) &&
      pairwise_batch_same(response, physical$identity, fields) &&
      identical(response[["payload_sha256"]], physical[["payload_sha256"]]))
  }
  protocol <- switch(provider, openai = "openai-decisions-production-v1",
                     typesafe = "typesafe-systemone-production-v1", gemini = "gemini-decisions-production-v1")
  acceptance_version <- switch(provider, openai = 2L, typesafe = 3L, gemini = 4L)
  if (!pairwise_batch_array(ordinals) || length(ordinals) != 1L ||
      !pairwise_batch_count(ordinals[[1L]]) || !pairwise_id(physical[["observation_id"]]) ||
      !backend_json_object(response) ||
      !identical(response[["protocol"]], protocol) ||
      !identical(response[["acceptance_evidence_version"]], acceptance_version) ||
      !pairwise_batch_same(response, physical$identity, fields) ||
      !identical(response[["payload_sha256"]], physical[["payload_sha256"]]) ||
      !backend_json_object(validation) || !backend_json_object(validation[["identity"]]) ||
      !pairwise_batch_same(validation$identity, physical$identity, setdiff(fields, "correlation_id")) ||
      !identical(validation[["correlation_id"]], physical$identity$correlation_id) ||
      !identical(validation$identity[["observation_id"]], physical$observation_id) ||
      !identical(validation[["commitment_sha256"]], physical[["commitment_sha256"]]) ||
      !identical(validation[["original_sha256"]], response[["response_sha256"]]) ||
      !identical(validation[["recognizable"]], TRUE) ||
      !pairwise_batch_array(validation[["members"]])) return(FALSE)
  if (provider %in% c("typesafe", "gemini") &&
      (!identical(response[["http_status"]], 200L) ||
       !pairwise_sha256(response[["response_sha256"]]))) return(FALSE)
  # Complete Jev responses can include unexpected keys before the committed answer.
  if (identical(provider, "typesafe") && (length(validation$members) != question_count ||
      (!is.null(answer[["choice_evidence"]]) &&
        (ordinals[[1L]] >= question_count ||
          (question_count > 1L && !identical(validation[["unexpected_members"]], 0L)))))) return(FALSE)
  members <- Filter(function(x) backend_json_object(x) && identical(x[["key"]], key), validation$members)
  length(members) == 1L && identical(members[[1L]][["schema_version"]], 1L) &&
    pairwise_batch_same(members[[1L]], answer, c("answer_ordinals", "answer_type")) &&
    identical(members[[1L]][["failure"]], failure)
}

pairwise_decisions_submission_failure <- function(row, physical) {
  usage <- physical[["selected_usage"]]
  identical(row[["error_kind"]], "transport_not_submitted") &&
    identical(physical[["state"]], "confirmed_not_submitted") &&
    identical(physical[["invocation_evidence"]], "known") &&
    identical(physical[["usage_selection"]], "revision") &&
    "observation_id" %in% names(physical) && is.null(physical[["observation_id"]]) &&
    backend_json_object(usage) && identical(usage[["schema_version"]], 1L) &&
    identical(usage[["observation_kind"]], "invocation") &&
    "observation_id" %in% names(usage) && is.null(usage[["observation_id"]]) &&
    pairwise_id(usage[["definitive_failure_id"]]) &&
    pairwise_batch_same(usage, physical$identity, c("run_id", "request_uid", "attempt_id", "submission_id"))
}

pairwise_decisions_outcome <- function(row, question, physical, schemas, provider,
                                        bound_gemini = FALSE, bound_jev = FALSE, question_count = 1L) {
  out <- list(disposition = row$status, winner_id = NA_character_, confidence = NA_real_,
              confidence_state = NA_character_, p_first = NA_real_, p_second = NA_real_,
              p_left = NA_real_, p_right = NA_real_)
  malformed <- out
  malformed$disposition <- "malformed"
  if (!identical(row[["tie"]], FALSE) || !identical(row[["allow_ties"]], FALSE) ||
      !is.null(row[["p_tie"]])) return(malformed)
  # The question join matches the observation IDs. Invalid results require a
  # response observation even when there is no Choice evidence to retain.
  observed <- pairwise_id(physical[["observation_id"]])
  if (identical(row$status, "invalid") && !observed) return(malformed)
  if (identical(row$status, "errored") &&
      (!observed || identical(row[["error_kind"]], "transport_not_submitted")) &&
      !pairwise_decisions_submission_failure(row, physical)) return(malformed)
  answer <- question[["answer"]]
  evidence <- if (backend_json_object(answer)) answer[["choice_evidence"]]
  complete <- identical(row$status, "complete")
  if (!complete && is.null(evidence)) return(out)
  if (!pairwise_decisions_answer(answer, question$question$key, physical, row[["error_kind"]],
                                  provider, question_count)) {
    return(malformed)
  }

  to_presented <- match(row$presented_order, row$original_order)
  winner <- row[["winner_id"]]
  probabilities <- list(row[["p_left"]], row[["p_right"]])[to_presented]
  confidence <- row[["confidence"]]
  state <- "reported"
  if (!is.null(evidence)) {
    values <- c("winner_id", "p_left", "p_right", "confidence")
    jev <- identical(provider, "typesafe")
    if ((identical(provider, "gemini") && !bound_gemini) ||
        !identical(row$status, "invalid") || !identical(row[["error_kind"]], "invalid_output") ||
        !all(vapply(values, function(k) is.null(row[[k]]), logical(1L))) ||
        !backend_json_object(evidence) ||
        ((jev || bound_gemini) &&
         (!all(values %in% names(row)) || !identical(evidence[["schema_version"]], 1L))) ||
        !identical(evidence[["choice_evidence_version"]], schemas$decisions_choice_evidence) ||
        !"confidence" %in% names(evidence) || !is.null(evidence[["confidence"]]) ||
        !pairwise_string(evidence[["confidence_state"]]) ||
        !evidence$confidence_state %in% c("omitted", "null")) return(malformed)
    winner <- evidence[["winner_id"]]
    probabilities <- evidence[["probabilities"]]
    state <- evidence$confidence_state
  } else if (!is.null(row[["error_kind"]])) return(malformed)

  position <- if (pairwise_id(winner)) match(winner, row$presented_order) else NA_integer_
  probability <- function(p) pairwise_number(p) && p >= 0 && p <= 1
  if (is.na(position) || !pairwise_batch_array(probabilities) || length(probabilities) != 2L ||
      !all(vapply(probabilities, probability, logical(1L)))) return(malformed)
  probs <- as.numeric(unlist(probabilities))
  label <- c("SAMPLE_1", "SAMPLE_2")
  error <- tryCatch({
    .decision_validate_values(label[position], stats::setNames(probs, label), confidence)
    "eligible"
  }, pairwiseLLM_decision_error = function(e) e$error_code)
  # The bound Jev contract preserves the observed selection even when the
  # alternative has higher probability. Keep the other R admission checks.
  if (bound_jev && identical(error, "choice_probability_mismatch")) error <- "eligible"
  # The native exporters verify Choice evidence at the committed probability
  # tolerance. Keep the evidence even when the legacy R sum check fails first.
  if (!complete && !identical(error, "invalid_confidence") &&
      !((identical(provider, "typesafe") || bound_gemini) &&
        identical(error, "invalid_probabilities"))) return(malformed)
  out$disposition <- error
  out$winner_id <- winner
  out$confidence_state <- if (complete && is.null(confidence)) NA_character_ else state
  if (pairwise_number(confidence)) out$confidence <- as.numeric(confidence)
  out$p_first <- probs[1L]
  out$p_second <- probs[2L]
  original <- probs[order(to_presented)]
  out$p_left <- original[1L]
  out$p_right <- original[2L]
  out
}

pairwise_decisions_lineage <- function(questions, commitments) {
  parents <- pairwise_decisions_field(questions, function(q) q[["parent_commitment_sha256"]])
  root <- which(is.na(parents))
  if (length(root) != 1L || anyNA(commitments) || anyDuplicated(commitments)) return(FALSE)
  # A verified retry traces through earlier attempts for the same scheduled
  # member to one initial commitment. Walk without relying on export order.
  if (length(parents) == 1L) return(TRUE)
  links <- match(parents, commitments)
  children <- split(seq_along(links), links)
  visited <- root
  next_nodes <- root
  while (length(next_nodes)) {
    next_nodes <- unlist(children[as.character(next_nodes)], use.names = FALSE)
    visited <- c(visited, next_nodes)
  }
  length(visited) == length(questions)
}

pairwise_decisions_map <- function(pairs, schedule, source, questions, physical, canonical,
                                   schemas, run_id, seal, provider = "openai") {
  raw <- canonical$rows
  occurrences <- schedule$occurrences
  grouped <- !is.null(occurrences)
  get_id <- function(row, name) {
    identity <- row[["identity"]]
    if (backend_json_object(identity)) identity[[name]]
  }
  get_question <- function(row, name) {
    q <- row[["question"]]
    if (backend_json_object(q)) q[[name]]
  }
  physical_attempt <- pairwise_decisions_field(physical, function(x) get_id(x, "attempt_id"))
  question_attempt <- pairwise_decisions_field(questions, function(x) get_id(x, "attempt_id"))
  task <- pairwise_decisions_field(questions, function(x) get_question(x, "task_id"))
  question_key <- pairwise_decisions_field(questions, function(x) get_question(x, "key"))
  backend_pair <- pairwise_decisions_field(questions, function(x) {
    pair <- get_question(x, "pair")
    if (backend_json_object(pair)) pair[["pair_uid"]]
  })
  result_attempt <- pairwise_decisions_field(raw, function(x) x[["attempt_id"]])
  result_task <- pairwise_decisions_field(raw, function(x) x[["task_id"]])
  version <- function(rows, field, expected) {
    all(vapply(rows, function(x) backend_json_object(x) && identical(x[["schema_version"]], 1L) &&
                 identical(x[[field]], expected), logical(1L)))
  }
  mode <- source[["mode"]] %||% "live"
  physical_version <- pairwise_decisions_physical_version(schemas, provider)
  if (!version(physical, "physical_provenance_version", physical_version) ||
      !version(questions, "question_provenance_version", schemas$decisions_question) ||
      anyNA(physical_attempt) || anyDuplicated(physical_attempt) ||
      anyDuplicated(pairwise_decisions_field(physical, function(x) get_id(x, "submission_id"))) ||
      !all(vapply(physical, function(p) pairwise_decisions_identity(p[["identity"]], run_id),
                  logical(1L)))) pairwise_decisions_error("physical or question schema and identity")

  physical_index <- match(question_attempt, physical_attempt)
  # Named vectors of row indices support many criteria per physical request
  # and multiple attempts per criterion. Keys never use the answer's position.
  result_key <- ifelse(is.na(result_attempt) | is.na(result_task), NA_character_,
                       paste(result_attempt, result_task, sep = "\n"))
  member_key <- ifelse(is.na(question_attempt) | is.na(task), NA_character_,
                       paste(question_attempt, task, sep = "\n"))
  by_result <- split(seq_along(raw), result_key)
  by_physical <- split(seq_along(questions), physical_index)
  if (any(lengths(by_physical) != 1L)) {
    if (identical(provider, "typesafe") &&
        !(isTRUE(source[["bound_jev"]]) && source$initial_transport_count < length(schedule$wires))) {
      pairwise_decisions_error("single-question TypeSafe Jev attempts")
    }
    if (identical(provider, "gemini") && isTRUE(source[["independent"]])) {
      pairwise_decisions_error("independent single-question Gemini attempts")
    }
  }
  commitment <- vapply(physical, function(p) {
    if (pairwise_sha256(p[["commitment_sha256"]])) p$commitment_sha256 else NA_character_
  }, "")
  pair_index <- match(backend_pair, schedule$keys)
  # A backend comparison or question may be retried, but it cannot belong
  # to multiple scientific occurrences.
  reused <- function(ids) {
    indices <- split(seq_along(ids), ids)
    names(Filter(function(i) length(unique(pair_index[i])) > 1L, indices))
  }
  ambiguous <- task %in% reused(task) | question_key %in% reused(question_key) |
    backend_pair %in% reused(backend_pair)
  disposition <- rep("identity_mismatch", length(questions))
  result_index <- rep(NA_integer_, length(questions))
  outcomes <- vector("list", length(questions))

  for (group in by_physical) {
    p <- physical[[physical_index[group[1L]]]]
    ordinals <- lapply(questions[group], function(q) get_question(q, "ordinal"))
    answer_ordinals <- unlist(lapply(questions[group], function(q) {
      a <- q[["answer"]]
      if (backend_json_object(a)) a[["answer_ordinals"]]
    }), use.names = FALSE)
    presentations <- pairwise_decisions_field(questions[group], function(q) q[["presentation_id"]])
    if (anyNA(task[group]) || anyNA(question_key[group]) || anyDuplicated(task[group]) ||
        anyDuplicated(question_key[group]) || !all(vapply(ordinals, pairwise_batch_count, logical(1L))) ||
        !setequal(as.numeric(unlist(ordinals)), seq_along(group) - 1L) ||
        anyDuplicated(answer_ordinals) || length(unique(presentations)) != 1L) next
    for (i in group) {
      q <- questions[[i]]
      j <- pair_index[i]
      if (is.na(j) || ambiguous[i] ||
          !pairwise_decisions_question(q, p, schedule$wires[[j]], source, run_id,
                                       if (grouped) occurrences[[j]])) next
      if (grouped && is.null(q[["parent_commitment_sha256"]]) &&
          !identical(q$question[["ordinal"]], schedule$ordinals[j])) next
      hits <- by_result[[member_key[i]]]
      if (length(hits) > 1L) {
        disposition[i] <- "duplicate_attempt"
      } else if (!length(hits)) {
        disposition[i] <- if (is.null(q[["status"]]) && is.null(q[["normalized_result_sha256"]]) &&
                               is.null(q[["answer"]])) "pending" else "missing_result"
      } else {
        result_index[i] <- hits
        if (!pairwise_decisions_result(raw[[hits]], canonical$hashes[hits], q, seal,
                                       schemas$normalized_result, provider, mode)) next
        outcome <- pairwise_decisions_outcome(raw[[hits]], q, p, schemas, provider,
                                               bound_gemini = isTRUE(source[["bound_gemini"]]),
                                               bound_jev = isTRUE(source[["bound_jev"]]),
                                               question_count = length(group))
        outcomes[[i]] <- outcome
        disposition[i] <- outcome$disposition
      }
    }
  }

  # A later retry can select one eligible result, provided the other attempts
  # reconcile and all of them belong to the exact same scheduled question.
  result_disposition <- rep("unknown_question", length(raw))
  result_disposition[is.na(result_key)] <- "malformed"
  linked <- which(!is.na(result_index))
  result_disposition[result_index[linked]] <- disposition[linked]
  duplicates <- lengths(by_result)
  result_disposition[result_key %in% names(duplicates)[duplicates > 1L]] <- "duplicate_attempt"
  orphan <- !seq_along(raw) %in% result_index[linked]
  orphan_backend_pair <- pairwise_decisions_field(raw[orphan], function(x) x[["pair_uid"]])
  orphan_pair <- c(pair_index[match(result_task[orphan], task)],
                   match(orphan_backend_pair, schedule$keys))
  groups <- split(seq_along(questions), pair_index)
  if (grouped) {
    roots <- vapply(questions, function(q) is.null(q[["parent_commitment_sha256"]]), logical(1L))
    if (any(disposition %in% c("identity_mismatch", "missing_result", "duplicate_attempt", "malformed")) ||
        any(orphan) || anyDuplicated(result_index[linked]) ||
        length(by_physical) != length(physical) || anyNA(commitment) || anyDuplicated(commitment) ||
        !identical(sort(pair_index[roots]), seq_along(occurrences)) ||
        !all(vapply(physical, pairwise_decisions_physical_usage, logical(1L)))) {
      pairwise_decisions_error("grouped question, physical attempt or canonical result evidence")
    }
    if (!all(vapply(groups, function(group) {
      pairwise_decisions_lineage(questions[group], commitment[physical_index[group]])
    }, logical(1L)))) pairwise_decisions_error("grouped retry lineage")
  }
  scientific <- tibble::as_tibble(pairs)
  scientific$original_order <- lapply(schedule$wires, function(x) unlist(x$original_order))
  n <- nrow(scientific)
  scientific$status <- rep("missing", n)
  occurrence_complete <- rep(FALSE, n)
  for (name in c("attempt_id", "winner_id", "request_uid", "submission_id", "observation_id",
                 "backend_pair_uid", "task_id", "question_key", "presentation_id")) {
    scientific[[name]] <- rep(NA_character_, n)
  }
  if (grouped) {
    scientific$backend_pair_uid <- schedule$keys
    scientific$task_id <- vapply(occurrences, `[[`, "", "task_id")
    scientific$question_key <- vapply(occurrences, `[[`, "", "question_key")
    scientific$presentation_id <- vapply(occurrences, `[[`, "", "presentation_id")
  }
  scientific$winner_pos <- rep(NA_integer_, n)
  for (name in c("confidence", "p_left", "p_right", "p_first", "p_second")) {
    scientific[[name]] <- rep(NA_real_, n)
  }
  for (index in names(groups)) {
    i <- as.integer(index)
    group <- groups[[index]]
    status <- disposition[group]
    eligible <- group[status == "eligible"]
    unique_identity <- function(values) length(unique(values)) == 1L
    lineage_ok <- unique_identity(task[group]) && unique_identity(question_key[group]) &&
      unique_identity(backend_pair[group]) &&
      pairwise_decisions_lineage(questions[group], commitment[physical_index[group]])
    unresolved <- any(status %in% c("identity_mismatch", "malformed", "pending", "missing_result"))
    occurrence_complete[i] <- lineage_ok && !unresolved && !any(status == "duplicate_attempt") &&
      (!grouped || length(eligible) <= 1L)
    if (any(status == "duplicate_attempt")) {
      scientific$status[i] <- "duplicate_attempt"
    } else if (length(eligible) > 1L || !lineage_ok) {
      scientific$status[i] <- "conflict"
    } else if (i %in% orphan_pair || unresolved) {
      scientific$status[i] <- "unresolved"
    } else if (length(eligible) == 1L) {
      q <- questions[[eligible]]
      scientific$status[i] <- "accepted"
      disposition[eligible] <- result_disposition[result_index[eligible]] <- "selected"
      trace <- c(q$identity, list(observation_id = q$observation_id, task_id = q$question$task_id,
                                 question_key = q$question$key, backend_pair_uid = q$question$pair$pair_uid,
                                 presentation_id = q[["presentation_id"]] %||% NA_character_))
      for (field in intersect(names(trace), names(scientific))) scientific[[field]][i] <- trace[[field]]
      values <- outcomes[[eligible]]
      for (field in intersect(names(values), names(scientific))) scientific[[field]][i] <- values[[field]]
      scientific$winner_pos[i] <- match(values$winner_id, scientific$presented_order[[i]])
    } else {
      scientific$status[i] <- if (unique_identity(status)) status[1L] else "unresolved"
    }
  }
  scientific$status[seq_len(n) %in% orphan_pair & scientific$status == "missing"] <- "unresolved"
  disposition[disposition == "eligible"] <- "unresolved_success"
  result_disposition[result_disposition == "eligible"] <- "unresolved_success"
  model <- scientific[scientific$status == "accepted",
                      c("pair_uid", "trait_id", "winner_pos", "attempt_id", "request_uid", "submission_id",
                        "observation_id", "backend_pair_uid", "task_id", "question_key", "presentation_id")]
  accepted <- which(scientific$status == "accepted")
  model$A_id <- vapply(scientific$presented_order[accepted], `[[`, "", 1L)
  model$B_id <- vapply(scientific$presented_order[accepted], `[[`, "", 2L)
  model$better_id <- scientific$winner_id[accepted]
  # Check coverage and reconciliation within this cut, independently of current run status.
  cut_complete <- all(occurrence_complete) && !anyNA(pair_index) &&
    length(by_physical) == length(physical) && !any(orphan) && !anyDuplicated(result_index[linked])
  audit <- list(physical = physical,
                questions = tibble::tibble(pair_uid = pairs$pair_uid[pair_index], attempt_id = question_attempt,
                                           task_id = task, question_key = question_key, disposition = disposition,
                                           result_index = result_index, evidence = outcomes, record = questions),
                results = tibble::tibble(attempt_id = result_attempt, task_id = result_task,
                                         disposition = result_disposition, record = raw))
  if (grouped) {
    audit$occurrences <- tibble::tibble(pair_uid = pairs$pair_uid, backend_pair_uid = schedule$keys,
                                       task_id = scientific$task_id, question_key = scientific$question_key,
                                       record = occurrences)
  }
  list(scientific = scientific, model = model, cut_complete = cut_complete, audit = audit)
}
