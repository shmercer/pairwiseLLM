#' Inspect and recover an original grouped comparative Decisions run
#'
#' @param run_id Exact JudgmentLLM run ID recorded for the original dispatch.
#' @param store Original local JudgmentLLM store.
#' @param source_manifest_sha256 SHA-256 recorded for the original executable
#'   manifest.
#' @param schedule_file Schedule saved before dispatch by
#'   [write_pairwise_decisions_schedule()].
#' @param path New file in which to save the versioned JSON reference.
#' @param reference Path to a saved reference file.
#' @param executable Installed console path for [pairwisellm_backend()].
#'   Bound Gemini references require the exact `gemini_comparative_decisions_live`
#'   build in the compatibility record. Bound Jev references require the
#'   exact build in their saved reference, either
#'   `jev_comparative_decisions_bound` or historical `jev_comparative_decisions_live`.
#' @return The writer invisibly returns the reference path. Status returns the
#'   reference, durable run state, sealed settings and the CLI's local status
#'   detail. Recovery returns that status, the original R `pairs`, the ordered
#'   backend `occurrences` and the V5 `provenance` cut manifest.
#' @details Keep the reference, schedule and original store together. The
#'   reference records their absolute locations and the seals for the
#'   executable manifest, configuration and schedule. Record the ID and
#'   executable seal from the original dispatch. Associating an interrupted
#'   launch also requires an independently recorded ID and seal.
#'   The writer supports grouped OpenAI live runs and produces a version-1
#'   reference for local inspection and export. Paid start requires a
#'   version-3 reference from
#'   [prepare_pairwise_decisions_run()] or its proven preparation recovery.
#'
#'   Status only queries local state and verifies the saved commitments.
#'   Recovery also asks JudgmentLLM to export the sealed occurrence crosswalk,
#'   including members without results, and verifies it against the entire
#'   saved schedule. The provenance export can publish immutable audit files
#'   in the original store. Status and the cut are separate reads and may
#'   reflect different points in an active run. Both operations work in a new
#'   R session without credentials, the original config or the dispatch inputs.
#'
#'   Recovery is limited to local inspection and export. It returns planned
#'   identities and provenance, including for interrupted and partial runs.
#'   Status and recovery also support bound, grouped RunSpec V4 Gemini
#'   Developer Decisions and bound Jev, including the supported independent
#'   `bulk_live` mode. Use the explicit
#'   [publish_pairwise_decisions_result_cut()] workflow for scientific import.
#' @seealso [prepare_pairwise_decisions_run()], [write_pairwise_decisions_schedule()],
#'   [import_pairwise_decisions_results()]
#' @family installed backend
#' @export
write_pairwise_decisions_run_ref <- function(run_id, store, source_manifest_sha256,
                                             schedule_file, path, executable = NULL) {
  if (!pairwise_id(run_id) || !pairwise_sha256(source_manifest_sha256)) {
    pairwise_decisions_run_error("the original run ID and executable manifest seal")
  }
  spec <- list(kind = "pairwise_grouped_decisions_run", schema_version = 1L,
               backend = read_backend_pin()$backend, run_id = run_id,
               store = pairwise_base_dir(store), source_manifest_sha256 = source_manifest_sha256,
               schedule_file = pairwise_path(schedule_file, "schedule_file"))
  target <- pairwise_decisions_run_target(spec, pairwisellm_backend(executable))
  spec$configuration_sha256 <- target$settings$configuration_sha256
  spec$schedule_sha256 <- target$source$schedule_sha256
  pairwise_write_decisions_record(path, spec)
}

#' @rdname write_pairwise_decisions_run_ref
#' @export
pairwise_decisions_status <- function(reference, executable = NULL, source_manifest_sha256 = NULL) {
  reference <- pairwise_project_reference_path(reference, "decisions", executable)
  if (pairwise_has_ordinary_decisions_reference(reference)) {
    intent <- pairwise_read_ordinary_decisions(reference)
    seal <- pairwise_saved_ordinary_decisions_seal(intent, source_manifest_sha256)
    backend <- pairwise_ordinary_decisions_backend(executable, intent)$backend
    return(pairwise_ordinary_decisions_status(intent, backend, seal)$status)
  }
  if (!is.null(source_manifest_sha256)) {
    pairwise_config_error("source_manifest_sha256", "use only with an archived ordinary Decisions reference")
  }
  ref <- pairwise_decisions_read_run_ref(reference)
  target <- pairwise_decisions_run_target(ref, pairwise_decisions_run_backend(ref, executable))
  pairwise_decisions_run_status(ref, target)
}

#' @rdname write_pairwise_decisions_run_ref
#' @details Stop an idle managed run with `stop_pairwise_decisions_run()`.
#'   Completed runs keep their status. Uncertain submissions remain in the
#'   original store. Explicit continuation can reconcile outstanding synthetic
#'   submissions on the original mock service after a stop.
#' @export
stop_pairwise_decisions_run <- function(reference, executable = NULL) {
  reference <- pairwise_project_reference_path(reference, "decisions", executable)
  if (pairwise_has_ordinary_decisions_reference(reference)) {
    intent <- pairwise_read_ordinary_decisions(reference)
    backend <- pairwise_ordinary_decisions_backend(executable, intent)$backend
    seal <- pairwise_saved_ordinary_decisions_seal(intent)
    target <- pairwise_ordinary_decisions_status(intent, backend, seal)
    ref <- target$status$reference
  } else {
    ref <- pairwise_decisions_read_run_ref(reference)
    backend <- pairwise_decisions_run_backend(ref, executable)
    pairwise_decisions_run_target(ref, backend)
  }
  if (is.null(backend$managed)) pairwise_config_error("reference", "use an original managed Decisions run")
  reply <- pairwise_decisions_run_query(backend, ref, c("runs", "cancel"))
  if (!reply$run_status %in% c("cancelled", "completed")) {
    pairwise_decisions_run_error("local scheduling stop")
  }
  pairwise_decisions_status(reference, executable)
}

#' @rdname write_pairwise_decisions_run_ref
#' @export
recover_pairwise_decisions_run <- function(reference, executable = NULL, source_manifest_sha256 = NULL) {
  reference <- pairwise_project_reference_path(reference, "decisions", executable)
  if (pairwise_has_ordinary_decisions_reference(reference)) {
    intent <- pairwise_read_ordinary_decisions(reference)
    pending <- identical(intent$schema_version, 2L) &&
      !pairwise_decisions_record_exists(pairwise_ordinary_decisions_seal_path(intent))
    if (pending) {
      if (!is.null(source_manifest_sha256)) pairwise_ordinary_decisions_unverified()
      backend <- pairwise_sealed_synthetic_backend(executable, intent)$backend
      target <- pairwise_save_ordinary_decisions_seal(intent, backend)
    } else {
      seal <- pairwise_saved_ordinary_decisions_seal(intent, source_manifest_sha256)
      backend <- pairwise_ordinary_decisions_backend(executable, intent)$backend
      target <- pairwise_ordinary_decisions_status(intent, backend, seal)
    }
    return(list(status = target$status, pairs = pairwise_ordinary_decisions_schedule(target)$pairs))
  }
  if (!is.null(source_manifest_sha256)) {
    pairwise_config_error("source_manifest_sha256", "use only with an archived ordinary Decisions reference")
  }
  ref <- pairwise_decisions_read_run_ref(reference)
  target <- pairwise_decisions_run_target(ref, pairwise_decisions_run_backend(ref, executable))
  pairwise_decisions_run_recovery(ref, target)
}

pairwise_decisions_run_recovery <- function(ref, target, execution_deadline = NULL) {
  c(list(status = pairwise_decisions_run_status(ref, target), pairs = target$pairs),
    pairwise_decisions_run_cut(ref, target, execution_deadline))
}

pairwise_decisions_run_cut <- function(ref, target, execution_deadline = NULL, wait_callback = NULL) {
  pairwise_check_execution_deadline(execution_deadline)
  schemas <- target$backend$schemas
  seal <- ref$source_manifest_sha256
  if (!is.null(target$backend$managed)) {
    # Managed exports require a private local parent. The original store's
    # parent already had to qualify, and this cut stays outside the catalog.
    destination <- tempfile(".pairwise-managed-cut-", tmpdir = dirname(ref$store))
    on.exit(unlink(destination, recursive = TRUE))
    opened <- pairwise_publish_managed_decisions(ref, target$backend, destination,
      wait_callback = wait_callback, execution_deadline = execution_deadline)
    cut <- opened$cut
    source <- target$source
  } else {
    report <- pairwise_decisions_run_query(target$backend, ref, c("results", "provenance"),
                                          "--include-occurrences", execution_deadline)
    cut <- pairwise_decisions_bundle(report$data, schemas, ref$store, ref$run_id, seal,
                                     grouped = TRUE, provider = target$settings$generation$provider)
    if (!identical(cut$directory, target$directory)) pairwise_decisions_run_error("the original run directory")
    source <- pairwise_decisions_source(cut, target$schedule, schemas, ref$run_id, seal,
                                       ref$store, ref$schedule_file)
  }
  occurrences <- pairwise_decisions_companion(cut, "occurrences.jsonl", execution_deadline)
  schedule <- pairwise_bind_decisions_occurrences(target$schedule, occurrences, source, schemas, ref$run_id)
  pairwise_check_execution_deadline(execution_deadline)
  list(occurrences = schedule$occurrences, provenance = cut$manifest)
}

pairwise_write_decisions_record <- function(path, record) {
  pairwise_write_file(path, function(con) writeBin(charToRaw(pairwise_jsonl_line(record)), con))
}

pairwise_decisions_run_error <- function(part) {
  stop(errorCondition(
    sprintf("Could not verify %s for the original grouped Decisions run.", part),
    class = "pairwisellm_unverified_decisions_run"
  ))
}

pairwise_decisions_read_run_ref <- function(reference, read_bytes = pairwise_decisions_read_bytes) {
  ref <- pairwise_decisions_read_manifest(reference, read_bytes = read_bytes)
  pairwise_decisions_validate_run_ref(ref)
}

pairwise_decisions_validate_run_ref <- function(ref) {
  fields <- c("kind", "schema_version", "backend", "run_id", "store", "source_manifest_sha256",
              "schedule_file", "configuration_sha256", "schedule_sha256")
  pin <- read_backend_pin()
  # Historical references use the same local Decisions status and audit wire.
  previous <- list(name = "judgmentllm", version = "0.1.0a3",
    commit = "967caa7602bd1c8bb1f4e5bc8c4489a5b8914f9a",
    uv_lock_sha256 = "01a11b5fb0bfbd0d738c41cb8947be2b87632645053ed3030311337b0f674469",
    wheel = "judgmentllm-0.1.0a3-py3-none-any.whl",
    wheel_sha256 = "497f194685ce34325e94f0d5361d25504a26152091e6cea6c796ef4626598abb")
  version <- if (backend_json_object(ref)) ref[["schema_version"]]
  gemini <- identical(version, 3L) && pairwise_decisions_gemini_pin_matches(ref, pin)
  jev <- identical(version, 4L) && pairwise_decisions_jev_pin_matches(ref, pin)
  managed <- identical(version, 5L) && pairwise_managed_decisions_reference(ref, pin)
  if (version %in% c(4L, 5L)) fields <- c(fields, "provider")
  if (version %in% c(3L, 4L, 5L)) fields <- c(fields, "preparation_identity")
  if (!backend_json_object(ref) || !setequal(names(ref), fields) ||
      !identical(ref$kind, "pairwise_grouped_decisions_run") ||
      !is.integer(version) || length(version) != 1L || !version %in% 1:5 ||
      (identical(version, 5L) && (!managed || !pairwise_id(ref$preparation_identity))) ||
      (identical(version, 4L) && (!jev || !pairwise_id(ref$preparation_identity))) ||
      (identical(version, 3L) &&
       (!(gemini || identical(ref$backend, pin$backend)) || !pairwise_id(ref$preparation_identity))) ||
      !(managed || jev || gemini || identical(ref$backend, pin$backend) ||
        identical(ref$backend, pin$previous_backends$grouped_decisions_preparation) ||
        identical(ref$backend, pin$previous_backends$batch_occurrence_crosswalk) ||
        identical(ref$backend, pin$previous_backends$gemini_preparation) ||
        identical(ref$backend, pin$previous_backends$openai_preparation) ||
        identical(ref$backend, pin$previous_backends$anthropic_preparation) ||
        identical(ref$backend, previous)) || !pairwise_id(ref$run_id) ||
      !all(vapply(ref[c("source_manifest_sha256", "configuration_sha256", "schedule_sha256")],
                  pairwise_sha256, logical(1L))) ||
      (!managed && !identical(ref$store, pairwise_base_dir(ref$store))) ||
      (managed && !identical(ref$store, pairwise_path(ref$store, "store"))) ||
      !identical(ref$schedule_file, pairwise_path(ref$schedule_file, "schedule_file"))) {
    pairwise_decisions_run_error("the saved reference")
  }
  ref
}

pairwise_decisions_jev_pin_matches <- function(ref, pin) {
  !is.null(pairwise_decisions_jev_role(ref, pin))
}

pairwise_decisions_jev_role <- function(ref, pin) {
  if (!identical(ref[["provider"]], "typesafe") || is.null(ref[["backend"]])) return(NULL)
  for (role in c("jev_comparative_decisions_bound", "jev_comparative_decisions_live")) {
    if (identical(ref$backend, pin[[role]])) return(role)
  }
  NULL
}

pairwise_decisions_gemini_pin_matches <- function(ref, pin) {
  identical(ref[["backend"]], pin$gemini_comparative_decisions_live) ||
    (!is.null(pin[["gemini_comparative_decisions_independent"]]) &&
       identical(ref[["backend"]], pin$gemini_comparative_decisions_independent))
}

pairwise_managed_decisions_role <- function(ref, pin) {
  if (!pairwise_string(ref[["provider"]]) || !ref$provider %in% c("openai", "gemini", "typesafe")) {
    return(NULL)
  }
  roles <- intersect(pairwise_managed_backend_roles, names(pin))
  matches <- roles[vapply(pin[roles], identical, logical(1L), y = ref$backend)]
  if (length(matches) == 1L) matches[[1L]]
}

pairwise_managed_decisions_reference <- function(ref, pin) {
  !is.null(pairwise_managed_decisions_role(ref, pin))
}

pairwise_decisions_run_provider <- function(ref) {
  if (pairwise_managed_decisions_reference(ref, read_backend_pin())) return(ref$provider)
  if (identical(ref[["provider"]], "typesafe")) return("typesafe")
  if (pairwise_decisions_gemini_pin_matches(ref, read_backend_pin())) "gemini" else "openai"
}

pairwise_decisions_run_backend <- function(ref, executable, execution_deadline = NULL) {
  provider <- pairwise_decisions_run_provider(ref)
  pin <- read_backend_pin()
  managed_role <- pairwise_managed_decisions_role(ref, pin)
  if (!is.null(managed_role)) {
    return(pairwise_check_backend_identity(executable, pin, managed_role,
      "managed comparative Decisions", "pairwisellm_decisions_backend",
      execution_deadline = execution_deadline)$backend)
  }
  if (identical(provider, "openai")) return(check_installed_backend(executable, pin, execution_deadline))
  if (identical(provider, "typesafe")) {
    role <- pairwise_decisions_jev_role(ref, pin)
    if (is.null(role)) pairwise_decisions_run_error("the bound Jev pin")
    return(pairwise_check_backend_identity(executable, pin, role,
      "bound Jev comparative Decisions", "pairwisellm_decisions_backend",
      execution_deadline = execution_deadline)$backend)
  }
  role <- if (identical(ref$backend, pin$gemini_comparative_decisions_independent)) {
    "gemini_comparative_decisions_independent"
  } else "gemini_comparative_decisions_live"
  pairwise_check_backend_identity(executable, pin, role,
    "bound Gemini comparative Decisions", "pairwisellm_decisions_backend",
    execution_deadline = execution_deadline)$backend
}

pairwise_decisions_run_query <- function(backend, ref, command, extra = character(),
                                         execution_deadline = NULL) {
  args <- c(paste0("--run=", ref$run_id), paste0("--store=", ref$store), extra, "--json")
  pairwise_batch_query(backend, command, args, ref$run_id, pairwise_decisions_run_error,
                       execution_deadline = execution_deadline)
}

pairwise_decisions_reply_store_matches <- function(report, store) {
  pairwise_decisions_original_path_matches(report$artifacts[["store"]], store)
}

pairwise_decisions_original_path_matches <- function(path, expected) {
  if (!pairwise_string(path)) return(FALSE)
  if (.Platform$OS.type == "windows") path <- chartr("\\", "/", path)
  identical(path, expected)
}

pairwise_decisions_run_target <- function(ref, backend,
                                          status = pairwise_decisions_run_query(backend, ref, c("runs", "status"),
                                            execution_deadline = execution_deadline), execution_deadline = NULL) {
  paths <- status$artifacts
  if (!all(vapply(paths[c("store", "run_directory", "manifest")], pairwise_string, logical(1L))) ||
      !identical(pairwise_path(paths$store, "store"), ref$store)) {
    pairwise_decisions_run_error("the original store")
  }
  directory <- pairwise_path(paths$run_directory, "run_directory")
  prefix <- paste0(sub("/$", "", ref$store), "/runs/")
  manifest <- paste0(directory, "/manifest.json")
  if (!startsWith(directory, prefix) || !pairwise_sha256(substring(directory, nchar(prefix) + 1L)) ||
      !identical(pairwise_path(paths$manifest, "manifest"), manifest)) {
    pairwise_decisions_run_error("the original run directory")
  }

  provider <- pairwise_decisions_run_provider(ref)
  m <- pairwise_decisions_source_manifest(manifest, backend$schemas, ref$run_id, ref$source_manifest_sha256,
    provider = provider, bound_jev = identical(provider, "typesafe"),
    bound_luna = !is.null(backend$managed) && identical(provider, "openai") &&
      identical(ref$backend$bound_luna_choice_version, 1L))
  if (identical(provider, "typesafe")) pairwise_decisions_jev_reference_scope(ref, m)
  if (identical(provider, "gemini") &&
      (!((identical(m$execution[["mode"]], "live") &&
          identical(m$execution$request_grouping[["mode"]], "auto")) ||
         ((!is.null(backend$managed) || identical(ref$backend, read_backend_pin()$gemini_comparative_decisions_independent)) &&
          m$execution[["mode"]] %in% c("live", "bulk_live") &&
          identical(m$execution$request_grouping[["mode"]], "single") &&
          identical(m$execution$request_grouping[["max_questions_per_request"]], 1L))) ||
       !pairwise_sha256(m[["bound_start_identity_sha256"]]))) {
    pairwise_decisions_run_error("the sealed ordinary live Gemini preparation")
  }
  data <- status$data
  decisions <- data[["decisions"]]
  if (!is.null(data[["preparation"]]) &&
      !identical(pairwise_decisions_preparation_seal(status, ref, backend), ref$source_manifest_sha256)) {
    pairwise_decisions_run_error("the original preparation seal")
  }
  if (!is.null(ref[["preparation_identity"]]) &&
      (is.null(data[["preparation"]]) ||
       !identical(m[["preparation_identity"]], ref$preparation_identity))) {
    pairwise_decisions_run_error("the sealed preparation identity")
  }
  if (is.null(status$run_status) || !identical(data[["task_kind"]], m$task_kind) ||
      !pairwise_batch_same(data, m$generation, c("provider", "endpoint", "model")) ||
      !identical(data[["capture"]], m$capture) || !backend_json_object(decisions) ||
      !identical(decisions[["detail_version"]], 1L) ||
      !identical(decisions[["logical_tasks"]], m$logical_task_count) ||
      !identical(decisions[["presentations"]], m[["presentation_count"]])) {
    pairwise_decisions_run_error("the Decisions status")
  }
  pairs <- pairwise_read_decisions_schedule(ref$schedule_file)
  schedule <- pairwise_grouped_decisions_schedule(pairs)
  source <- pairwise_decisions_schedule_source(m, schedule, ref$store, ref$schedule_file)
  pairwise_decisions_check_run_seals(ref, m, source)
  if (!is.null(backend$managed)) source <- pairwise_managed_decisions_source(source, m, provider)
  pairwise_check_execution_deadline(execution_deadline)
  list(backend = backend, directory = directory, status = status,
       settings = m[c("configuration_sha256", "generation", "execution", "capture", "allow_ties")],
       pairs = pairs, schedule = schedule, source = source, sources = m$sources)
}

pairwise_decisions_jev_reference_scope <- function(ref, m) {
  if (identical(pairwise_decisions_jev_role(ref, read_backend_pin()), "jev_comparative_decisions_live") &&
      (!identical(m$execution$mode, "live") || !identical(m$execution$request_grouping$mode, "single"))) {
    pairwise_decisions_run_error("the historical independent Jev live route")
  }
}

pairwise_decisions_check_run_seals <- function(ref, m, source) {
  if (!pairwise_sha256(m[["configuration_sha256"]]) ||
      (!is.null(ref$configuration_sha256) &&
       !identical(ref$configuration_sha256, m$configuration_sha256)) ||
      (!is.null(ref$schedule_sha256) && !identical(ref$schedule_sha256, source$schedule_sha256))) {
    pairwise_decisions_run_error("the saved settings and schedule seals")
  }
}

pairwise_decisions_run_status <- function(ref, target) {
  data <- target$status$data
  status <- list(reference = ref, run_status = target$status$run_status,
                 settings = target$settings, data = data)
  if (!is.null(data[["preparation"]])) {
    status$start_requested <- pairwise_decisions_start_requested(ref)
  }
  status
}

pairwise_read_decisions_schedule <- function(path) {
  fail <- function() pairwise_decisions_run_error("the saved scientific schedule")
  size <- file.size(pairwise_os_path(path))
  if (!pairwise_batch_count(size) || size == 0 || size >= .Machine$integer.max) fail()
  bytes <- pairwise_batch_read_bytes(path, size, archive = FALSE)
  if (length(bytes) != size) fail()
  pairwise_decode_decisions_schedule(bytes)
}

pairwise_decode_decisions_schedule <- function(bytes) {
  fail <- function() pairwise_decisions_run_error("the saved scientific schedule")
  if (!length(bytes) || any(bytes == as.raw(0L))) fail()
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  record <- pairwise_decisions_jsonl_record(text)
  if (!backend_json_object(record) || !identical(record[["kind"]], "pairwise_grouped_decisions_schedule") ||
      !identical(record[["schema_version"]], 1L) || !pairwise_batch_array(record[["occurrences"]]) ||
      !length(record$occurrences) ||
      !all(vapply(record$occurrences, backend_json_object, logical(1L)))) fail()

  rows <- record$occurrences
  ids <- c("pair_uid", "pair_id", "source_presentation_id", "source_pair_uid",
           "trait_id", "left_item_id", "right_item_id")
  column <- function(key, type) {
    vapply(rows, function(x) x[[key]] %||% fail(), type)
  }
  pairs <- lapply(stats::setNames(ids, ids), column, type = "")
  for (key in c("original_order", "presented_order")) {
    pairs[[key]] <- lapply(rows, function(x) unlist(x[[key]], use.names = FALSE))
  }
  pairs$repetition_index <- column("repetition_index", 0L)
  pairs$is_reversal <- column("is_reversal", FALSE)
  groups <- vapply(rows, function(x) x[["reversal_group"]] %||% NA_character_, "")
  if (any(!is.na(groups))) pairs$reversal_group <- groups
  tibble::as_tibble(pairs)
}
