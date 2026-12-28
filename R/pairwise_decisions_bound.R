#' Prepare and start a bound comparative Decisions run
#'
#' @param config A [pairwise_spec()] with data-frame responses, criteria and
#'   a [make_pairwise_decisions_design()], or the original RunSpec V4 file
#'   for live or supported
#'   managed bulk-live Decisions comparisons with explicit `pair_presentations`. Use auto grouping
#'   for grouped live. Use single grouping for independent OpenAI Luna,
#'   Gemini or Jev in live or managed bulk-live.
#' @param run_id Caller-selected unused run ID. A typed specification can
#'   use an automatically assigned ID.
#' @param store Writable project folder for the run. Omit with a typed
#'   specification to use the package's default location. A compatible
#'   JudgmentLLM installation keeps the original in private local storage.
#' @param schedule_file Original schedule from [write_pairwise_decisions_schedule()].
#'   The config must use the corresponding bound presentation file.
#'   Omit for a typed specification.
#' @param reference Path for the sealed run reference. With private project
#'   storage, the schedule and preparation record stay with the original.
#'   With a typed specification, omit to use the default project reference.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @param provider `"openai"` for the existing OpenAI route or `"gemini"` for
#'   Gemini Developer Decisions with model `gemini-decision-1`. Gemini requires
#'   the reviewed Gemini build in the compatibility record, installed with its
#'   `google` extra. Single-question live or managed bulk-live uses
#'   `gemini_comparative_decisions_independent`. Use `"typesafe"` for Linux,
#'   grouped live or independent live or managed bulk-live `jev-1.14.0`
#'   Choice. Install the exact `jev_comparative_decisions_bound` build with
#'   its `typesafe` extra. Grouped managed bulk-live fails before reservation.
#' @param timeout Optional elapsed deadline in seconds, including backend
#'   discovery, local verification, and any wait for the start lock.
#' @param recover Set to `TRUE` to recover the original managed bound
#'   execution after a start was recorded. This can send eligible,
#'   previously untouched requests from the original schedule and incur charges.
#' @param progress With a compatible JudgmentLLM installation, `TRUE` shows advisory
#'   local progress and `FALSE` suppresses it. The default `NULL` requests
#'   progress in interactive R. The earlier bound Jev build reports start and
#'   finish events on POSIX.
#' @return Successful preparation and recovery return verified status, pairs,
#'   occurrences and provenance, as in [recover_pairwise_decisions_run()].
#'   A pre-proof intent with no reference returns local status diagnostics
#'   with `original_preparation_verified = FALSE`.
#'   Start returns local status information with the CLI's `exit_status`,
#'   including exit 3 for partial or held work.
#'   A typed preparation also returns `saved_reference`, which can be
#'   passed directly to start, status, continuation and publication.
#' @details Preparation saves a public JudgmentLLM identity before a single
#'   prepare call. If the reply is lost, call
#'   `recover_pairwise_decisions_preparation()` in a fresh R session. It uses
#'   the saved identity to prove the original seal, then verifies the full
#'   ordered schedule before writing the reference. Jev references use version
#'   4 and bind the provider and backend explicitly. A missing or
#'   conflicting proof or a recorded start request blocks publication.
#'   Reference publication and start reservation share a per-run lock
#'   in the original store and require the optional package filelock (>= 1.0.2).
#'   These operations are local and make no provider calls.
#'   R checks the requested route against the original JSON or YAML configuration
#'   before requesting an identity or saving the intent. With a binding-capable
#'   console, the offline plan verifies the route and configuration digest again.
#'   Prepare checks that binding before reserving the run ID. If the initial check refuses the configuration,
#'   correct it and use the same unused ID with a new reference path if an intent
#'   was saved. A later source-integrity failure can leave an unsealed run in
#'   state `"created"`. That record retains its run ID.
#'
#'   `start_pairwise_decisions_run()` can incur provider charges. Keep the
#'   original preparation reference, config, input files and store.
#'   Start uses the route and backend tuple from the reference.
#'   Versions 1 and 2 support local status, audit and export. The installed
#'   CLI rechecks the original file and store commitments before dispatch.
#'   Only the start process receives the route's environment variables.
#'   OpenAI uses `OPENAI_API_KEY`. JudgmentLLM resolves `GOOGLE_API_KEY` and
#'   `GEMINI_API_KEY` for Gemini Developer in that order. Jev uses
#'   `TYPESAFE_API_KEY` only for the sealed start. The key must contain only
#'   printable ASCII without whitespace. A missing or invalid key fails before
#'   the one-shot start is recorded.
#'
#'   A prepared run can show `"submitted"` with zero provider invocations.
#'   Start requires clean local submission and invocation evidence. Before
#'   launching, R writes an exclusive start record in the original store.
#'   Keep that record with the store and use this interface as its sole start
#'   entry point. The record survives a process exit or lost reply.
#'   Inspect `start_requested` and the backend's
#'   `submission_certainty` and `decisions` metadata through
#'   [pairwise_decisions_status()]. [recover_pairwise_decisions_run()] reads the
#'   same schedule and available audit without executing comparisons.
#'   For Gemini and current bound Jev, `recover = TRUE` checks the original start record and reopens
#'   the original execution with its seal. The backend recovers retained receipts,
#'   preserves successful attempts and holds ambiguous sends unresolved.
#'   Use `capture = "full"` to retain replayable responses for recovery before
#'   normalization. With minimal capture, an interruption before normalization
#'   can leave an outcome unresolved even when physical usage is known.
#'   Account continuity across Gemini and Jev processes is unverified. Use
#'   [publish_pairwise_decisions_result_cut()] to explicitly save Gemini or
#'   Jev outcomes for scientific import. Jev publication uses the original run
#'   reference. Historical Jev references still use their original exact
#'   `jev_comparative_decisions_live` build and single-use start policy.
#'   Managed independent OpenAI Luna can also recover with the saved seal.
#'   A lost provider response without a retained receipt remains unresolved.
#'   Historical OpenAI start is single-use.
#'   [import_pairwise_decisions_results()] imports recorded outcomes.
#' @seealso [pairwisellm_backend()], [write_pairwise_decisions_schedule()],
#'   [write_pairwise_decisions_run_ref()]
#' @family bound grouped Decisions
#' @export
prepare_pairwise_decisions_run <- function(config, run_id = NULL, store = NULL,
                                          schedule_file = NULL, reference = NULL,
                                          executable = NULL, provider = NULL,
                                          progress = NULL, timeout = NULL) {
  deadline <- pairwise_execution_deadline(timeout, reference)
  if (pairwise_has_decisions_design(config)) {
    if (!is.null(schedule_file) || (!is.null(provider) && !identical(provider, config$provider))) {
      pairwise_config_error("config", "use the design and provider from the typed Decisions specification")
    }
    return(pairwise_prepare_decisions_data(config, run_id, store, reference, executable,
                                           progress, deadline))
  }
  require_backend_package("filelock", "1.0.2")
  provider <- pairwise_value(provider %||% "openai", c("choice", "openai", "gemini", "typesafe"), "provider")
  config <- pairwise_path(config, "config")
  checked <- pairwise_decisions_prepare_config(config, provider)
  if (!is.null(reference)) reference <- pairwise_path(reference, "reference")
  if (is.null(store) && !is.null(reference)) {
    saved <- pairwise_locate_project_reference(reference, executable, preparing = TRUE,
                                               deadline = deadline)
    store <- if (!is.null(saved)) saved$project else if (pairwise_decisions_record_exists(reference)) {
      pairwise_decisions_read_run_ref(reference)$store
    } else if (pairwise_decisions_record_exists(paste0(reference, ".prepare.json"))) {
      pairwise_decisions_read_preparation_intent(paste0(reference, ".prepare.json"))$store
    } else paste0(reference, ".store")
  }
  store <- pairwise_study_location(store, NULL, run_id, mode = "batch", create = FALSE)$store
  reference <- reference %||% paste0(store, ".decisions.json")
  project <- pairwise_project_location(store, executable, TRUE, reference, deadline)
  if (!is.null(project)) {
    return(pairwise_prepare_decisions_files(config, run_id, schedule_file, reference,
                                           project, provider, progress, deadline, executable, checked))
  }
  saved <- if (pairwise_decisions_record_exists(reference)) {
    pairwise_decisions_read_run_ref(reference)
  } else if (pairwise_decisions_record_exists(paste0(reference, ".prepare.json"))) {
    pairwise_decisions_read_preparation_intent(paste0(reference, ".prepare.json"))
  }
  if (is.null(saved) || !identical(saved$store, pairwise_base_dir(store)) ||
      (!is.null(run_id) && !identical(saved$run_id, run_id)) ||
      !identical(pairwise_decisions_file_sha(config), saved$config_sha256) ||
      !identical(pairwise_decisions_file_sha(schedule_file), saved$schedule_sha256)) {
    pairwise_config_error("reference", "use the saved reference for this original comparison")
  }
  recover_pairwise_decisions_preparation(reference, executable)
}

pairwise_prepare_decisions_files <- function(config, run_id, schedule_file, reference,
                                              project, provider, progress, deadline, executable, checked) {
  workspace <- project$location$workspace
  local_reference <- paste0(workspace, ".decisions.json")
  lock <- pairwise_preparation_lock(local_reference, deadline)
  on.exit(filelock::unlock(lock), add = TRUE)
  schedule_file <- pairwise_path(schedule_file, "schedule_file")
  run_id <- pairwise_value(run_id, "id", "run_id")
  wire <- checked$document
  for (name in c("input", "pairs", "pair_presentations")) {
    value <- wire[[name]]
    if (pairwise_string(value)) wire[[name]] <- pairwise_path(value, name, dirname(config))
    else if (is.list(value) && pairwise_string(value$path)) {
      wire[[name]]$path <- pairwise_path(value$path, name, dirname(config))
    }
  }
  if (pairwise_string(wire$prompt$file)) {
    wire$prompt$file <- pairwise_path(wire$prompt$file, "prompt", dirname(config))
  }
  original_source <- wire$pair_presentations
  if (is.list(original_source)) original_source <- original_source$path
  if (!pairwise_string(original_source)) {
    pairwise_config_error("pair_presentations", "supply the presentation source bound to the saved schedule")
  }
  proof <- paste0(local_reference, ".study.json")
  if (isTRUE(project$existing_only) &&
      (!file.exists(proof) || !file.exists(local_reference) || !dir.exists(workspace))) {
    pairwise_decisions_run_error("the saved original reference and preparation")
  }
  authored_presentation <- wire$pair_presentations
  wire$pair_presentations <- NULL
  staged <- pairwise_snapshot_project_sources(wire, workspace, retain = !file.exists(proof))
  source_bytes <- pairwise_decisions_file_bytes(original_source)
  schedule_bytes <- pairwise_decisions_file_bytes(schedule_file)
  schedule <- pairwise_grouped_decisions_schedule(pairwise_decode_decisions_schedule(schedule_bytes))
  format <- tolower(tools::file_ext(original_source))
  source_sha <- paste0(openssl::sha256(source_bytes))
  expected <- pairwise_decisions_schedule_bytes(schedule, project$location$project,
    source_sha, length(source_bytes), format)
  if (!format %in% c("jsonl", "csv") || !identical(schedule_bytes, expected) ||
      !identical(basename(original_source), pairwise_decisions_bound_filename(expected, format))) {
    pairwise_config_error("schedule_file", "supply the unchanged schedule and presentation source for this project folder")
  }
  if (!dir.exists(workspace) && !dir.create(workspace, mode = "0700")) {
    pairwise_config_error("store", "the private run location is unavailable")
  }
  private_schedule <- pairwise_decisions_schedule_bytes(schedule, workspace, source_sha, length(source_bytes), format)
  presentation <- file.path(dirname(workspace), pairwise_decisions_bound_filename(private_schedule, format))
  if (is.list(authored_presentation)) {
    authored_presentation$path <- presentation
    staged$pair_presentations <- authored_presentation
  } else staged$pair_presentations <- presentation
  schedule_sha <- paste0(openssl::sha256(private_schedule))
  fingerprint <- pairwise_study_fingerprint(staged, list(run_id, checked$sha256, schedule_sha))
  if (file.exists(proof)) pairwise_match_study(proof, fingerprint)
  if (!file.exists(presentation)) {
    if (isTRUE(project$existing_only)) pairwise_decisions_run_error("the saved presentation source")
    pairwise_write_file(presentation, function(connection) writeBin(source_bytes, connection))
  }
  if (!identical(pairwise_decisions_file_sha(presentation), source_sha)) {
    pairwise_config_error("pair_presentations", "the saved private presentation source conflicts with this preparation")
  }
  local_config <- paste0(local_reference, ".config.json")
  local_schedule <- paste0(local_reference, ".schedule")
  config_sha <- paste0(openssl::sha256(charToRaw(paste0(pairwise_encode_json(staged), "\n"))))
  if (!file.exists(proof)) {
    if (!file.exists(local_config)) write_pairwise_wire(staged, local_config)
    if (!file.exists(local_schedule)) {
      pairwise_write_file(local_schedule, function(connection) writeBin(private_schedule, connection))
    }
    if (!identical(pairwise_decisions_file_sha(local_config), config_sha) ||
        !identical(pairwise_decisions_file_sha(local_schedule), schedule_sha)) {
      pairwise_config_error("store", "the prepared files conflict with this preparation")
    }
    write_pairwise_wire(list(fingerprint = fingerprint), proof)
  }
  if (!identical(pairwise_decisions_file_sha(local_config), config_sha) ||
      !identical(pairwise_decisions_file_sha(local_schedule), schedule_sha)) {
    pairwise_config_error("schedule_file", "the saved original schedule could not be verified")
  }
  if (file.exists(local_reference) || file.exists(paste0(local_reference, ".prepare.json"))) {
    prepared <- recover_pairwise_decisions_preparation(local_reference, executable)
  } else {
    if (isTRUE(project$existing_only)) pairwise_decisions_run_error("the saved original reference")
    prepared <- pairwise_prepare_bound_decisions(local_config, run_id, workspace, local_schedule,
      local_reference, project$backend$executable, provider, progress, deadline)
  }
  pairwise_publish_project(project, workspace, run_id, deadline)
  prepared$saved_reference <- local_reference
  prepared$project_reference <- reference
  prepared
}

pairwise_prepare_bound_decisions <- function(config, run_id, store, schedule_file, reference,
                                             executable, provider, progress, deadline) {
  provider <- provider %||% "openai"
  report <- pairwise_operation_progress(progress, "Decisions")
  if (!is.null(report)) report("Checking original preparation inputs")
  require_backend_package("filelock", "1.0.2")
  provider <- pairwise_value(provider, c("choice", "openai", "gemini", "typesafe"), "provider")
  config <- pairwise_path(config, "config")
  config <- pairwise_path_utf8(normalizePath(pairwise_os_path(config), winslash = "/", mustWork = TRUE))
  checked_config <- pairwise_decisions_prepare_config(config, provider)
  config_sha256 <- checked_config$sha256
  pin <- read_backend_pin()
  selected <- pairwise_new_managed_backend(executable, pin, deadline)$executable
  managed_pin <- pin[[pairwise_managed_backend_role]]
  luna_choice <- identical(provider, "openai") && checked_config$single
  if (luna_choice && !identical(managed_pin$bound_luna_choice_version, 1L)) {
    pairwise_config_error("executable", "independent OpenAI Luna Choice requires a JudgmentLLM build that supports this mode")
  }
  reference <- pairwise_path(reference, "reference")
  intent <- list(kind = "pairwise_grouped_decisions_preparation", schema_version = 4L,
    backend = managed_pin, provider = provider,
    run_id = pairwise_value(run_id, "id", "run_id"),
    store = pairwise_base_dir(store), config = config,
    config_sha256 = config_sha256,
    schedule_file = pairwise_path(schedule_file, "schedule_file"))
  intent$schedule_sha256 <- pairwise_decisions_file_sha(intent$schedule_file)
  pairwise_grouped_decisions_schedule(pairwise_read_decisions_schedule(intent$schedule_file))
  backend <- pairwise_decisions_run_backend(intent, selected, deadline)
  intent_path <- paste0(reference, ".prepare.json")
  if (pairwise_decisions_record_exists(reference) || pairwise_decisions_record_exists(intent_path)) {
    pairwise_decisions_run_error("a new reference and preparation intent path")
  }
  pairwise_decisions_require_no_start(intent)
  pairwise_prepare_managed_decisions_store(backend, intent$store, deadline)
  binding_args <- pairwise_decisions_prepare_binding_args(backend, intent, provider, deadline)
  identity <- pairwise_decisions_run_query(backend, intent, c("runs", "prepare-identity"),
                                            execution_deadline = deadline)
  if (!pairwise_decisions_reply_store_matches(identity, intent$store) ||
      !identical(identity$data[["preparation_identity_version"]], backend$schemas$decisions_preparation_identity) ||
      !pairwise_id(identity$data[["preparation_identity"]])) {
    pairwise_decisions_run_error("the pre-prepare identity")
  }
  if (!identical(pairwise_decisions_file_sha(config), intent$config_sha256)) {
    pairwise_decisions_run_error("the unchanged configuration before saving the preparation intent")
  }
  intent$preparation_identity <- identity$data$preparation_identity
  pairwise_check_execution_deadline(deadline)
  pairwise_write_decisions_record(intent_path, intent)
  if (!is.null(report)) report("Preparing and sealing the original run")
  seal <- pairwise_decisions_seal_saved_intent(backend, intent, binding_args, TRUE, report, deadline)
  if ((!identical(provider, "openai") || luna_choice) &&
      !identical(seal, pairwise_decisions_original_preparation_seal(intent, backend, deadline))) {
    pairwise_decisions_run_error("the original preparation proof")
  }
  if (!is.null(report)) report("Verifying the original schedule and saved reference")
  prepared <- pairwise_decisions_complete_preparation(reference, intent, backend, seal, deadline)
  if (!is.null(report)) report("Preparation complete")
  prepared
}

pairwise_decisions_seal_saved_intent <- function(backend, intent, binding_args, managed,
                                                 report = NULL, deadline = NULL) {
  pairwise_decisions_require_no_start(intent)
  if (!identical(pairwise_decisions_file_sha(intent$config), intent$config_sha256) ||
      !identical(pairwise_decisions_file_sha(intent$schedule_file), intent$schedule_sha256)) {
    pairwise_decisions_run_error("the unchanged preparation inputs")
  }
  launch <- pairwise_decisions_launch(backend, intent, "prepare",
    c(paste0("--config=", intent$config),
      paste0("--preparation-identity=", intent$preparation_identity), binding_args),
    timeout = if (managed) Inf else deadline$timeout %||% 30,
    wait_callback = if (!is.null(report)) function() report(), execution_deadline = deadline)
  if (!identical(launch$exit_status, 0L) || !identical(launch$report$status, "ok") ||
      !is.null(launch$report$error)) {
    pairwise_storage_failure(launch$report, "runs prepare", launch$exit_status)
    pairwise_backend_command_error("runs prepare", launch$exit_status, launch$report$error$category)
  }
  pairwise_decisions_preparation_seal(launch$report, intent, backend)
}

pairwise_has_decisions_design <- function(spec) {
  inherits(spec, "pairwise_spec") && inherits(spec$pair_presentations, "pairwise_decisions_design")
}

pairwise_decisions_data_spec <- function(spec, directory = NULL, store = NULL) {
  design <- spec$pair_presentations
  responses <- spec$input
  pairwise_table(responses, "responses", c("item_id", "text"), unique_id = "item_id")
  if (!is.data.frame(spec$criteria) ||
      !identical(pairwise_value(spec$schema_version, "integer", "schema_version"), 4L) ||
      !is.null(spec$pairs) || !is.null(spec$output_path)) {
    pairwise_config_error("spec", "use V4 Decisions with in-memory criteria and the fixed presentation design")
  }
  provider <- spec$provider
  endpoints <- c(openai = "decisions", gemini = "decisions", typesafe = "systemone")
  if (!pairwise_string(provider) || !provider %in% names(endpoints) ||
      !identical(spec$endpoint, unname(endpoints[[provider]]))) {
    pairwise_config_error("spec", "use a supported provider-backed Decisions route")
  }
  if (is.null(directory)) {
    spec$input <- "responses.jsonl"
    spec$pair_presentations <- "presentations.jsonl"
    pairwise_spec_wire(spec)
    return(invisible(spec))
  }
  spec$input <- write_pairwise_responses(responses, file.path(directory, "responses.jsonl"))
  saved <- write_pairwise_decisions_schedule(design$pairs, store = store,
    path = file.path(directory, "schedule.json"), criteria = spec$criteria,
    repetitions = design$repetitions, include_reversals = design$include_reversals)
  spec$pair_presentations <- saved$pair_presentations
  list(spec = spec, schedule_file = saved$schedule_file)
}

pairwise_prepare_decisions_data <- function(spec, run_id, store, reference, executable,
                                            progress, deadline) {
  if (!is.null(reference)) {
    reference <- pairwise_path(reference, "reference")
    saved <- pairwise_locate_project_reference(reference, executable, preparing = TRUE,
                                               deadline = deadline)
    if (!is.null(saved)) {
      if (!is.null(store) && !identical(pairwise_saved_run_real_path(store),
                                        pairwise_saved_run_real_path(saved$project))) {
        pairwise_config_error("store", "the store and reference name different saved runs")
      }
      store <- saved$project
    }
  }
  if (is.null(store) && is.null(reference)) {
    home <- pairwise_decisions_data_directory()
    if (!dir.exists(home)) dir.create(home, recursive = TRUE, mode = "0700")
    store <- tempfile("comparison-", tmpdir = pairwise_base_dir(home))
  } else if (is.null(store) && !file.exists(reference) && !file.exists(paste0(reference, ".prepare.json"))) {
    store <- paste0(pairwise_path(reference, "reference"), ".store")
  }
  if (!is.null(store)) {
    store <- pairwise_path(store, "store")
    if (is.null(reference)) reference <- paste0(sub("/$", "", store), ".decisions.json")
  }
  if (is.null(store) && !is.null(reference)) {
    location <- pairwise_locate_project_reference(pairwise_path(reference, "reference"), executable,
                                                   deadline = deadline)
    store <- location$project
  }
  public_reference <- reference
  project <- NULL
  if (!is.null(store) && (!file.exists(reference) || dir.exists(file.path(store, ".judgmentllm-project-v1")))) {
    project <- pairwise_project_location(store, executable, TRUE, reference, deadline)
    if (!is.null(project)) {
      store <- project$location$workspace
      reference <- paste0(store, ".decisions.json")
      lock <- pairwise_preparation_lock(reference, deadline)
      on.exit(filelock::unlock(lock), add = TRUE)
    }
  }
  if (!is.null(project) && pairwise_string(spec$prompt$file)) {
    prompt <- list(prompt = spec$prompt)
    prompt$prompt$file <- pairwise_path(prompt$prompt$file, "prompt")
    spec$prompt <- pairwise_snapshot_project_sources(prompt, store,
      retain = !file.exists(paste0(reference, ".study.json")))$prompt
  }
  fingerprint <- pairwise_study_fingerprint(spec, options = run_id)
  if (!is.null(reference)) {
    reference <- pairwise_path(reference, "reference")
    if (pairwise_decisions_record_exists(reference) ||
        pairwise_decisions_record_exists(paste0(reference, ".prepare.json"))) {
      pairwise_match_study(paste0(reference, ".study.json"), fingerprint)
      intent <- if (pairwise_decisions_record_exists(reference)) pairwise_decisions_read_run_ref(reference)
      else pairwise_decisions_read_preparation_intent(paste0(reference, ".prepare.json"))
      if (!is.null(store) && !identical(pairwise_base_dir(store), intent$store)) {
        pairwise_config_error("store", "use the saved original directory")
      }
      prepared <- recover_pairwise_decisions_preparation(reference, executable)
      prepared$pairs$backend_pair_uid <- vapply(prepared$occurrences, function(row) row$pair$pair_uid, "")
      prepared$saved_reference <- reference
      if (!is.null(project)) prepared$project_reference <- public_reference
      prepared$reused <- TRUE
      pairwise_publish_project(project, store, intent$run_id, deadline)
      return(prepared)
    }
  }
  if (is.null(project) || isTRUE(project$existing_only)) {
    pairwise_config_error("reference", "use the saved reference for this original comparison")
  }
  executable <- project$backend$executable
  pairwise_check_execution_deadline(deadline)
  if (is.null(reference)) {
    home <- pairwise_decisions_data_directory()
    if (!dir.exists(home)) dir.create(home, recursive = TRUE, mode = "0700")
    directory <- tempfile("comparison-", tmpdir = pairwise_base_dir(home))
    if (!dir.create(directory, mode = "0700")) pairwise_config_error("reference", "choose a new run directory")
    reference <- file.path(directory, "run.json")
  } else {
    reference <- pairwise_path(reference, "reference")
    parent <- pairwise_base_dir(dirname(reference))
    directory <- tempfile("comparison-", tmpdir = parent)
    if (!dir.create(directory, mode = "0700")) pairwise_config_error("reference", "choose a new run directory")
  }
  if (!is.null(deadline)) deadline$reference <- reference
  if (is.null(store)) {
    store <- file.path(directory, "store")
    if (!dir.create(store, mode = "0700")) pairwise_config_error("store", "choose a new local directory")
  } else if (!dir.exists(store) && !dir.create(store, mode = "0700")) {
    pairwise_config_error("store", "choose a private local directory with an existing parent")
  }
  write_pairwise_wire(list(fingerprint = fingerprint), paste0(reference, ".study.json"))
  run_id <- run_id %||% basename(directory)
  if (pairwise_progress_enabled(progress)) message("Decisions | Preparing responses and fixed presentation design.")
  material <- pairwise_decisions_data_spec(spec, directory, pairwise_base_dir(store))
  config <- write_pairwise_spec(material$spec, file.path(directory, "config.json"))
  prepared <- tryCatch(
    pairwise_prepare_bound_decisions(config, run_id, store, material$schedule_file,
      reference, executable, spec$provider, progress, deadline),
    pairwisellm_decisions_prepare_response_lost = function(e) {
      e$reference <- reference
      stop(e)
    })
  prepared$pairs$backend_pair_uid <- vapply(prepared$occurrences, function(row) row$pair$pair_uid, "")
  pairwise_check_execution_deadline(deadline)
  prepared$saved_reference <- reference
  if (!is.null(project)) prepared$project_reference <- public_reference
  pairwise_publish_project(project, pairwise_base_dir(store), run_id, deadline)
  if (pairwise_progress_enabled(progress)) {
    message("Saved run: ", prepared$project_reference %||% reference, " (", nrow(prepared$pairs), " planned comparisons)")
  }
  prepared
}

pairwise_decisions_data_directory <- function() {
  file.path(tools::R_user_dir("pairwiseLLM", "data"), "decisions")
}

pairwise_decisions_prepare_config <- function(config, provider) {
  bytes <- pairwise_decisions_file_bytes(config)
  endpoint <- if (identical(provider, "typesafe")) "systemone" else "decisions"
  format <- tolower(tools::file_ext(config))
  document <- tryCatch({
    text <- rawToChar(bytes)
    Encoding(text) <- "UTF-8"
    if (format == "json") {
      jsonlite::parse_json(text)
    } else if (format %in% c("yaml", "yml")) {
      suppressWarnings(yaml::yaml.load(text, eval.expr = FALSE))
    }
  }, error = function(e) NULL)
  if (!is.list(document) || !backend_json_object(document) ||
      !identical(document[["schema_version"]], 4L) ||
      !identical(document[["task_kind"]], "pairwise") ||
      !identical(document[["provider"]], provider) ||
      !identical(document[["endpoint"]], endpoint)) {
    pairwise_config_error("config", paste0("expected the ", provider, "/", endpoint, " comparative route"))
  }
  execution <- document[["execution"]]
  grouping <- if (backend_json_object(execution)) execution[["request_grouping"]]
  single <- backend_json_object(grouping) && identical(grouping[["mode"]], "single")
  if (identical(execution[["mode"]], "bulk_live") && !single) {
    label <- switch(provider, openai = "Luna", gemini = "Gemini", typesafe = "Jev")
    pairwise_config_error("config",
      sprintf("grouped %s requires live mode. Use single grouping for managed bulk-live", label))
  }
  list(sha256 = paste0(openssl::sha256(bytes)), single = single, document = document)
}

pairwise_decisions_prepare_binding_args <- function(backend, intent, provider, execution_deadline = NULL) {
  args <- c("plan", paste0("--config=", intent$config), "--preparation-binding", "--json")
  process <- run_backend_process(backend$executable, args, execution_deadline = execution_deadline)
  reply <- parse_backend_control(process$stdout, "plan")
  if (!is.null(reply$run_id) || !is.null(reply$run_status) || length(reply$artifacts)) {
    pairwise_backend_protocol_error("plan", process$status)
  }
  if (!identical(process$status, 0L)) {
    if (!identical(reply$status, "error") || is.null(reply$error)) {
      pairwise_backend_protocol_error("plan", process$status)
    }
    # The historical OpenAI console lacks the binding option. Its bound
    # prepare independently enforces OpenAI Decisions before reserving a run.
    if (identical(provider, "openai") && identical(process$status, 2L) &&
        identical(reply$error$category, "usage") && !length(reply$data)) {
      return(character())
    }
    pairwise_backend_command_error("plan", process$status, reply$error$category)
  }
  binding <- reply$data[["preparation_binding"]]
  fields <- c("binding_version", "provider", "endpoint", "config_sha256")
  if (!identical(reply$status, "ok") || !is.null(reply$error) ||
      !backend_json_object(binding) || !setequal(names(binding), fields) ||
      !identical(binding$binding_version, intent$backend$preparation_binding_version %||% 1L) ||
      !pairwise_id(binding$provider) || !pairwise_id(binding$endpoint) ||
      !pairwise_sha256(binding$config_sha256)) {
    pairwise_backend_protocol_error("plan", process$status)
  }
  endpoint <- if (identical(provider, "typesafe")) "systemone" else "decisions"
  if (!identical(binding$provider, provider) || !identical(binding$endpoint, endpoint) ||
      !identical(reply$data[["task_kind"]], "pairwise")) {
    pairwise_config_error("config", paste0("expected the ", provider, "/", endpoint, " comparative route"))
  }
  if (!identical(binding$config_sha256, intent$config_sha256)) {
    pairwise_decisions_run_error("the unchanged configuration in the preparation plan")
  }
  c(paste0("--expect-provider=", binding$provider),
    paste0("--expect-endpoint=", binding$endpoint),
    paste0("--expect-config-sha256=", binding$config_sha256))
}

#' @rdname prepare_pairwise_decisions_run
#' @export
recover_pairwise_decisions_preparation <- function(reference, executable = NULL) {
  require_backend_package("fs")
  reference <- pairwise_project_reference_path(reference, "decisions", executable)
  intent_path <- paste0(reference, ".prepare.json")
  if (pairwise_decisions_record_exists(reference)) {
    ref <- pairwise_decisions_read_run_ref(reference)
    if (pairwise_decisions_record_exists(intent_path)) {
      intent <- pairwise_decisions_read_preparation_intent(intent_path)
      fields <- c("backend", "provider", "run_id", "store", "schedule_file", "schedule_sha256", "preparation_identity")
      if (!pairwise_batch_same(ref, intent, fields)) {
        pairwise_decisions_run_error("the reference matching the saved preparation intent")
      }
    }
    target <- pairwise_decisions_run_target(ref, pairwise_decisions_run_backend(ref, executable))
    if (is.null(target$status$data[["preparation"]])) {
      pairwise_decisions_run_error("the sealed bound preparation")
    }
    return(pairwise_decisions_run_recovery(ref, target))
  }
  intent <- pairwise_decisions_read_preparation_intent(intent_path)
  historical <- identical(intent$schema_version, 1L)
  if (!historical) require_backend_package("filelock", "1.0.2")
  backend <- pairwise_decisions_run_backend(intent, executable)
  if (historical) {
    status <- pairwise_decisions_run_query(backend, intent, c("runs", "status"))
    data <- status$data
    data$preparation <- NULL
    return(list(run_id = intent$run_id, store = intent$store, run_status = status$run_status,
                original_preparation_verified = FALSE, data = data))
  }
  pairwise_decisions_require_no_start(intent)
  seal <- tryCatch(pairwise_decisions_original_preparation_seal(intent, backend),
    pairwisellm_backend_command_error = function(e) {
      if (!identical(intent$schema_version, 4L) || !identical(e$category, "not_found") ||
          !identical(intent$backend, read_backend_pin()[[pairwise_managed_backend_role]])) stop(e)
      binding <- pairwise_decisions_prepare_binding_args(backend, intent, intent$provider)
      pairwise_decisions_seal_saved_intent(backend, intent, binding, managed = TRUE)
      pairwise_decisions_original_preparation_seal(intent, backend)
    })
  pairwise_decisions_complete_preparation(reference, intent, backend, seal)
}

pairwise_decisions_original_preparation_seal <- function(intent, backend, execution_deadline = NULL) {
  proof <- pairwise_decisions_run_query(backend, intent, c("runs", "preparation-proof"),
    paste0("--preparation-identity=", intent$preparation_identity), execution_deadline)
  if (!pairwise_decisions_reply_store_matches(proof, intent$store) ||
      !identical(proof$data[["preparation_proof_version"]], backend$schemas$decisions_preparation_proof) ||
      !identical(proof$data[["preparation_identity"]], intent$preparation_identity) ||
      !pairwise_sha256(proof$data[["source_manifest_sha256"]])) {
    pairwise_decisions_run_error("the original preparation proof")
  }
  proof$data$source_manifest_sha256
}

pairwise_decisions_read_preparation_intent <- function(path) {
  intent <- pairwise_decisions_read_manifest(path)
  fields <- c("kind", "schema_version", "backend", "run_id", "store", "config",
              "config_sha256", "schedule_file", "schedule_sha256")
  pin <- read_backend_pin()
  legacy <- backend_json_object(intent) && identical(intent[["schema_version"]], 1L)
  jev <- backend_json_object(intent) && identical(intent[["schema_version"]], 3L)
  managed <- backend_json_object(intent) && identical(intent[["schema_version"]], 4L)
  if (jev || managed) fields <- c(fields, "provider")
  if (!legacy) fields <- c(fields, "preparation_identity")
  if (!backend_json_object(intent) || !setequal(names(intent), fields) ||
      !identical(intent$kind, "pairwise_grouped_decisions_preparation") ||
      (legacy && !identical(intent$backend, pin$previous_backends$grouped_decisions_preparation)) ||
      (jev && !pairwise_decisions_jev_pin_matches(intent, pin)) ||
      (managed && !pairwise_managed_decisions_reference(intent, pin)) ||
      (!legacy && !jev && !managed && (!identical(intent$schema_version, 2L) ||
                         !(identical(intent$backend, pin$backend) ||
                           pairwise_decisions_gemini_pin_matches(intent, pin)))) ||
      (!legacy && !pairwise_id(intent$preparation_identity)) ||
      !pairwise_id(intent$run_id) || !pairwise_sha256(intent$config_sha256) ||
      !pairwise_sha256(intent$schedule_sha256) ||
      !identical(intent$store, pairwise_base_dir(intent$store)) ||
      !identical(intent$config, pairwise_path(intent$config, "config")) ||
      !identical(intent$schedule_file, pairwise_path(intent$schedule_file, "schedule_file"))) {
    pairwise_decisions_run_error("the saved preparation intent")
  }
  intent
}

#' @rdname prepare_pairwise_decisions_run
#' @export
start_pairwise_decisions_run <- function(reference, executable = NULL, timeout = NULL, recover = FALSE,
                                         progress = NULL) {
  pairwise_start_bound_decisions(reference, executable, recover, progress,
                                  pairwise_execution_deadline(timeout, reference))
}

pairwise_start_bound_decisions <- function(reference, executable, recover, progress, deadline) {
  reference <- pairwise_project_reference_path(reference, "decisions", executable)
  pairwise_check_execution_deadline(deadline)
  recover <- pairwise_value(recover, "logical", "recover")
  ref <- pairwise_decisions_read_run_ref(reference)
  provider <- pairwise_decisions_run_provider(ref)
  managed <- pairwise_managed_decisions_reference(ref, read_backend_pin())
  timeout <- if (managed) Inf else deadline$timeout %||% 300
  gemini <- identical(provider, "gemini")
  jev <- identical(provider, "typesafe")
  jev_bound <- jev && identical(pairwise_decisions_jev_role(ref, read_backend_pin()),
                                "jev_comparative_decisions_bound")
  if (!is.null(progress)) progress <- pairwise_value(progress, "logical", "progress")
  if (isTRUE(progress) && !(jev_bound || managed)) {
    pairwise_config_error("progress", "lifecycle progress requires the current bound Jev build")
  }
  stream <- (managed || (jev_bound && .Platform$OS.type == "unix")) &&
    (isTRUE(progress) || (is.null(progress) && interactive()))
  status_progress <- if (stream) pairwise_operation_progress(progress, "Decisions")
  if (!is.null(status_progress)) status_progress("Checking the saved Decisions run")
  if (identical(provider, "openai") && !managed && !identical(ref$backend, read_backend_pin()$backend)) {
    pairwise_decisions_start_blocked("Paid start requires the current exact JudgmentLLM backend tuple.")
  }
  if (!identical(ref$schema_version, if (managed) 5L else if (jev) 4L else 3L)) {
    pairwise_decisions_start_blocked("Paid start requires a current version-3 preparation reference.")
  }
  require_backend_package("filelock", "1.0.2")
  if (recover && !(gemini || jev_bound || managed)) {
    pairwise_config_error("recover", "sealed execution recovery requires a supported Gemini or Jev Decisions reference")
  }
  backend <- pairwise_decisions_run_backend(ref, executable, deadline)
  locked <- gemini || jev_bound || managed
  if (locked) {
    lock <- pairwise_decisions_acquire_start_lock(ref, deadline)
    on.exit(filelock::unlock(lock), add = TRUE)
  }
  pairwise_check_execution_deadline(deadline)
  target <- pairwise_decisions_run_target(ref, backend, execution_deadline = deadline)
  status <- target$status
  if (managed && identical(provider, "openai") && isTRUE(target$source$independent) &&
      !identical(ref$source_manifest_sha256,
        pairwise_decisions_original_preparation_seal(ref, backend, deadline))) {
    pairwise_decisions_run_error("the original preparation proof")
  }
  if (recover) {
    start_path <- pairwise_decisions_start_path(ref)
    if (!pairwise_decisions_record_exists(start_path) ||
        !identical(pairwise_decisions_read_run_ref(start_path), ref)) {
      service <- if (jev) "Jev" else if (gemini) "Gemini" else "OpenAI"
      pairwise_decisions_start_blocked(sprintf("Recovery requires the original %s start record.", service))
    }
  } else {
    pairwise_decisions_require_no_start(ref)
    if (is.null(status$data[["preparation"]]) || !pairwise_decisions_unstarted(target)) {
      pairwise_decisions_start_blocked("The original preparation has no verified clean start state.")
    }
  }
  if (!is.null(status_progress)) status_progress("Verifying the original Decisions evidence")
  pairwise_decisions_run_cut(ref, target, deadline,
                            wait_callback = if (!is.null(status_progress)) function() status_progress())

  key <- NULL
  if (jev || identical(provider, "openai")) {
    variable <- llm_api_key_variables[[provider]]
    key <- Sys.getenv(variable)
    service <- if (jev) "a TypeSafe Jev" else "an OpenAI Decisions"
    if (!nzchar(trimws(key))) {
      stop(errorCondition(sprintf("Set %s to authorize %s start.", variable, service),
                          class = "pairwisellm_decisions_missing_key"))
    }
    if (jev && !pairwise_typesafe_start_key_valid(key)) {
      stop(errorCondition("TYPESAFE_API_KEY must contain only printable ASCII without whitespace.",
                          class = "pairwisellm_decisions_invalid_key"))
    }
  }
  pairwise_check_execution_deadline(deadline)
  # The same store/run always uses one claim, even with a copied reference.
  if (!recover) {
    start_path <- pairwise_decisions_start_path(ref)
    tryCatch({
      if (locked) pairwise_write_decisions_record(start_path, ref)
      else pairwise_decisions_write_unstarted(ref, start_path, deadline)
    }, pairwisellm_file_write_failed = function(e) {
      pairwise_decisions_start_blocked("Could not reserve the single start for this run.")
    })
  }
  seal_arg <- paste0("--preparation-seal=", ref$source_manifest_sha256)
  callback <- if (managed && stream) pairwise_ordinary_decisions_progress(ref$run_id)
  if (!is.null(callback)) seal_arg <- c(seal_arg, "--decisions-progress")
  launch_run <- function(...) {
    if (is.null(callback) && is.null(deadline)) return(pairwise_decisions_launch(...))
    if (!is.null(status_progress)) status_progress("Waiting for original provider requests and retained results")
    pairwise_check_execution_deadline(deadline)
    pairwise_decisions_launch(..., wait_callback = if (!is.null(status_progress)) function() status_progress(),
                               execution_deadline = deadline)
  }
  launch <- if (gemini) {
    gemini_env <- Sys.getenv(c("GOOGLE_API_KEY", "GEMINI_API_KEY"), unset = NA_character_)
    launch_run(backend, ref, "start", seal_arg, timeout,
                               gemini_env = gemini_env[!is.na(gemini_env)], stderr_callback = callback)
  } else if (jev) {
    launch_run(backend, ref, "start", seal_arg, timeout, typesafe_key = key,
      stderr_callback = if (managed) callback else if (stream) pairwise_decisions_progress_reader(ref$run_id))
  } else {
    launch_run(backend, ref, "start", seal_arg, timeout, key, stderr_callback = callback)
  }
  report <- launch$report
  if (!is.null(status_progress)) status_progress("Verifying the original Decisions receipt")
  ok <- identical(launch$exit_status, 0L) && identical(report$status, "ok") && is.null(report$error)
  partial <- identical(launch$exit_status, 3L) && identical(report$status, "partial") &&
    identical(report$error$category, "partial_completion")
  if (!(ok || partial)) {
    pairwise_decisions_start_blocked("JudgmentLLM did not report a completed start command.",
                                    launch$exit_status, report$error$category)
  }
  if (!identical(pairwise_decisions_preparation_seal(report, ref, backend), ref$source_manifest_sha256)) {
    pairwise_decisions_run_error("the original seal in the start response")
  }
  if (stream && partial) {
    message("Decisions returned partial results. Inspect the saved run with pairwise_decisions_status().")
  }
  target$status <- report
  pairwise_check_execution_deadline(deadline)
  c(pairwise_decisions_run_status(ref, target), list(exit_status = launch$exit_status))
}

pairwise_decisions_progress_reader <- function(run_id) {
  labels <- c(started = "Decisions processing started.", finished = "Decisions processing finished.")
  backend_stderr_line_reader(function(bytes) {
    if (any(bytes < as.raw(32L) | bytes > as.raw(126L))) return()
    event <- tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
    if (backend_json_object(event) && identical(event[["schema_version"]], 1L) &&
        identical(event[["event"]], "progress") && identical(event[["run_id"]], run_id) &&
        backend_json_string(event[["category"]]) && event$category %in% names(labels)) {
      message(labels[[event[["category"]]]])
    }
  }, max_bytes = 4095L)
}

pairwise_decisions_start_path <- function(ref) {
  id <- paste0(openssl::sha256(charToRaw(enc2utf8(ref$run_id))))
  paste0(sub("/$", "", ref$store), "/pairwise-decisions-start-", id, ".json")
}

pairwise_decisions_lock_start <- function(path, timeout = 10000L) {
  # filelock normalizes and UTF-8 encodes its path. On POSIX, use a UTF-8
  # character locale for that conversion when path bytes require it.
  if (.Platform$OS.type == "unix" && !l10n_info()[["UTF-8"]] &&
      any(charToRaw(enc2utf8(path)) > as.raw(127L))) {
    locale <- Sys.getlocale("LC_CTYPE")
    on.exit(Sys.setlocale("LC_CTYPE", locale))
    for (candidate in c("C.UTF-8", "en_US.UTF-8")) {
      suppressWarnings(Sys.setlocale("LC_CTYPE", candidate))
      if (l10n_info()[["UTF-8"]]) break
    }
  }
  filelock::lock(path, exclusive = TRUE, timeout = timeout)
}

pairwise_decisions_acquire_start_lock <- function(ref, execution_deadline = NULL) {
  lock_path <- paste0(pairwise_decisions_start_path(ref), ".lock")
  remaining <- pairwise_check_execution_deadline(execution_deadline)
  wait_ms <- as.integer(ceiling(min(10, remaining %||% Inf) * 1000))
  lock <- tryCatch(pairwise_decisions_lock_start(lock_path, wait_ms), error = function(e) NULL)
  if (is.null(lock)) {
    pairwise_check_execution_deadline(execution_deadline)
    pairwise_decisions_start_blocked("Could not acquire the publication and start lock for this run.")
  }
  lock
}

pairwise_decisions_write_unstarted <- function(ref, path, execution_deadline = NULL) {
  lock <- pairwise_decisions_acquire_start_lock(ref, execution_deadline)
  # Keep the lock file in place so every process locks the same object.
  on.exit(filelock::unlock(lock))
  pairwise_check_execution_deadline(execution_deadline)
  pairwise_decisions_require_no_start(ref)
  pairwise_write_decisions_record(path, ref)
}

pairwise_decisions_record_exists <- function(path) {
  !is.na(backend_file_type(pairwise_os_path(path)))
}

pairwise_decisions_start_requested <- function(ref) {
  pairwise_decisions_record_exists(pairwise_decisions_start_path(ref))
}

pairwise_decisions_require_no_start <- function(ref) {
  if (pairwise_decisions_start_requested(ref)) {
    pairwise_decisions_start_blocked("A start was already requested for this run.")
  }
}

pairwise_decisions_start_blocked <- function(reason, exit_status = NULL, category = NULL) {
  stop(errorCondition(
    paste(reason, "Use pairwise_decisions_status() and recover_pairwise_decisions_run() for the saved run."),
    class = "pairwisellm_decisions_start_blocked", exit_status = exit_status, category = category
  ))
}

pairwise_decisions_unstarted <- function(target) {
  data <- target$status$data
  certainty <- data[["submission_certainty"]]
  decisions <- data[["decisions"]]
  zero <- function(record, fields) {
    backend_json_object(record) && all(vapply(fields, function(field) {
      identical(record[[field]], 0L)
    }, logical(1L)))
  }
  identical(target$status$run_status, "submitted") && identical(data[["executor_active"]], FALSE) &&
    identical(data[["recovery_required"]], FALSE) &&
    zero(data, c("results", "retry_operations", "unresolved_submissions")) &&
    zero(certainty, c("not_started", "not_submitted", "unknown", "accepted")) &&
    zero(decisions, c("known_invocations", "invocation_unknown", "observed_responses")) &&
    identical(data[["attempts"]], target$source$initial_transport_count) &&
    identical(data[["requests"]], target$source$initial_transport_count) &&
    identical(decisions[["physical_requests"]], target$source$initial_transport_count)
}

pairwise_decisions_file_sha <- function(path) {
  paste0(openssl::sha256(pairwise_decisions_file_bytes(path)))
}

pairwise_decisions_file_bytes <- function(path) {
  size <- file.size(pairwise_os_path(path))
  if (!pairwise_batch_count(size) || size < 1 || size >= .Machine$integer.max) {
    pairwise_decisions_run_error("the original configuration or schedule file")
  }
  bytes <- pairwise_batch_read_bytes(path, size, archive = FALSE)
  if (length(bytes) != size) pairwise_decisions_run_error("the original configuration or schedule bytes")
  bytes
}

pairwise_decisions_launch <- function(backend, ref, operation, extra, timeout = 30, key = NULL,
                                      gemini_env = character(), typesafe_key = NULL, stderr_callback = NULL,
                                      wait_callback = NULL, execution_deadline = NULL) {
  command <- c("runs", operation)
  args <- c(command, paste0("--run=", ref$run_id), paste0("--store=", ref$store), extra, "--json")
  lost <- function(e) {
    if (inherits(e, "pairwisellm_execution_deadline")) stop(e)
    if (identical(operation, "start")) {
      pairwise_decisions_start_blocked("The paid start response is unavailable.")
    }
    stop(errorCondition(
      paste("The local preparation response is unavailable.",
            "Use recover_pairwise_decisions_preparation() with the saved intent."),
      class = "pairwisellm_decisions_prepare_response_lost"
    ))
  }
  run <- function(...) {
    pairwise_run_backend_operation(if (operation == "start") ref, ...,
                                   wait_callback = wait_callback, execution_deadline = execution_deadline)
  }
  tryCatch({
    if (length(gemini_env)) {
      result <- run(backend$executable, args, timeout = timeout, gemini_env = gemini_env,
                    stderr_callback = stderr_callback)
    } else if (!is.null(typesafe_key)) {
      result <- run(backend$executable, args, timeout = timeout, typesafe_key = typesafe_key,
                    stderr_callback = stderr_callback)
    } else {
      result <- run(backend$executable, args, timeout = timeout, openai_key = key,
                    stderr_callback = stderr_callback)
    }
    list(exit_status = result$status, report = parse_backend_control(result$stdout, paste(command, collapse = " ")))
  }, pairwisellm_backend_process_error = lost, pairwisellm_invalid_backend_control = lost)
}

pairwise_decisions_preparation_seal <- function(report, ref, backend) {
  preparation <- report$data[["preparation"]]
  if (!identical(report$run_id, ref$run_id) ||
      !pairwise_decisions_reply_store_matches(report, ref$store) ||
      !backend_json_object(preparation) ||
      !identical(preparation[["preparation_version"]], backend$schemas$decisions_preparation) ||
      !pairwise_sha256(preparation[["source_manifest_sha256"]])) {
    pairwise_decisions_run_error("the sealed bound preparation")
  }
  preparation$source_manifest_sha256
}

pairwise_decisions_complete_preparation <- function(reference, intent, backend, seal,
                                                     execution_deadline = NULL) {
  pairwise_decisions_require_no_start(intent)
  status <- pairwise_decisions_run_query(backend, intent, c("runs", "status"),
                                          execution_deadline = execution_deadline)
  if (!identical(seal, pairwise_decisions_preparation_seal(status, intent, backend))) {
    pairwise_decisions_run_error("the original preparation seal")
  }
  jev <- identical(intent[["provider"]], "typesafe")
  managed <- !is.null(backend$managed)
  ref <- list(kind = "pairwise_grouped_decisions_run", schema_version = if (managed) 5L else if (jev) 4L else 3L,
    backend = intent$backend, run_id = intent$run_id, store = intent$store,
    source_manifest_sha256 = seal, schedule_file = intent$schedule_file,
    preparation_identity = intent$preparation_identity)
  if (managed || jev) ref$provider <- intent$provider
  target <- pairwise_decisions_run_target(ref, backend, status, execution_deadline)
  pairwise_decisions_verify_unstarted_preparation(intent, target)
  ref$configuration_sha256 <- target$settings$configuration_sha256
  ref$schedule_sha256 <- target$source$schedule_sha256
  recovery <- pairwise_decisions_run_recovery(ref, target, execution_deadline)
  pairwise_decisions_write_unstarted(ref, reference, execution_deadline)
  pairwise_check_execution_deadline(execution_deadline)
  recovery
}

pairwise_decisions_verify_unstarted_preparation <- function(intent, target) {
  if (!pairwise_decisions_unstarted(target)) {
    pairwise_decisions_start_blocked("The original preparation has no verified clean start state.")
  }
  config <- Filter(function(x) identical(x[["role"]], "configuration"), target$sources)
  if (length(config) != 1L || !identical(config[[1L]][["raw_sha256"]], intent$config_sha256) ||
      !pairwise_decisions_original_path_matches(config[[1L]][["original_location"]], intent$config) ||
      !identical(target$source$schedule_sha256, intent$schedule_sha256) ||
      !(target$settings$execution$request_grouping[["mode"]] %in%
        if (pairwise_decisions_run_provider(intent) %in% c("typesafe", "gemini") ||
            identical(intent$backend$bound_luna_choice_version, 1L))
          c("auto", "single") else "auto")) {
    pairwise_decisions_run_error("the original preparation configuration and schedule")
  }
}
