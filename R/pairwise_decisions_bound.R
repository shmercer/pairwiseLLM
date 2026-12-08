#' Prepare and start a bound grouped OpenAI Decisions run
#'
#' @param config Path to the original RunSpec V4 file for OpenAI Decisions
#'   live comparisons with explicit `pair_presentations` and auto grouping.
#' @param run_id Caller-selected unused run ID.
#' @param store Existing local JudgmentLLM store.
#' @param schedule_file Original schedule from [write_pairwise_decisions_schedule()].
#'   The config must use the corresponding bound presentation file.
#' @param reference Path for the new sealed run reference. Keep it with the
#'   schedule. Preparation first saves an intent at this path with
#'   `.prepare.json` appended.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @param timeout Maximum seconds to wait for the paid start command.
#' @return Successful preparation and recovery with an existing reference
#'   return verified status, pairs, occurrences and provenance, as in
#'   [recover_pairwise_decisions_run()]. Recovery with only an intent returns
#'   local status diagnostics with `original_preparation_verified = FALSE`.
#'   Start returns local status information with the CLI's `exit_status`,
#'   including exit 3 for partial or held work.
#' @details Preparation and recovery are local. A successful preparation
#'   reply supplies the original seal for the version-2 run reference.
#'   If the reply is lost, `recover_pairwise_decisions_preparation()` queries
#'   the saved run ID and store. The public status can describe a different
#'   preparation at that location. The intent supports diagnostics only.
#'
#'   `start_pairwise_decisions_run()` can incur provider charges. Keep the
#'   version-2 reference from the successful preparation and the original
#'   config, input files and store. Start requires the current exact backend
#'   tuple in the reference. The installed CLI rechecks the original file and
#'   store commitments before dispatch. Only the start process receives
#'   `OPENAI_API_KEY` from the R process environment.
#'
#'   A prepared run can show `"submitted"` with zero provider invocations.
#'   Start requires clean local submission and invocation evidence. Before
#'   launching, R writes an exclusive start record in the original store.
#'   Keep that record with the store and use this interface as its sole start
#'   entry point. A start request consumes the record even if the process dies
#'   or its reply is lost. Inspect `start_requested` and the backend's
#'   `submission_certainty` and `decisions` metadata through
#'   [pairwise_decisions_status()]. Recover the same schedule and available
#'   audit with [recover_pairwise_decisions_run()] and import recorded outcomes
#'   explicitly with [import_pairwise_decisions_results()].
#' @seealso [pairwisellm_backend()], [write_pairwise_decisions_schedule()],
#'   [write_pairwise_decisions_run_ref()]
#' @family bound grouped Decisions
#' @export
prepare_pairwise_decisions_run <- function(config, run_id, store, schedule_file, reference,
                                          executable = NULL) {
  config <- pairwise_path(config, "config")
  config <- pairwise_path_utf8(normalizePath(pairwise_os_path(config), winslash = "/", mustWork = TRUE))
  reference <- pairwise_path(reference, "reference")
  intent <- list(kind = "pairwise_grouped_decisions_preparation", schema_version = 1L,
    backend = read_backend_pin()$backend, run_id = pairwise_value(run_id, "id", "run_id"),
    store = pairwise_base_dir(store), config = config,
    config_sha256 = pairwise_decisions_file_sha(config),
    schedule_file = pairwise_path(schedule_file, "schedule_file"))
  intent$schedule_sha256 <- pairwise_decisions_file_sha(intent$schedule_file)
  pairwise_grouped_decisions_schedule(pairwise_read_decisions_schedule(intent$schedule_file))
  if (file.exists(pairwise_os_path(reference))) pairwise_decisions_run_error("a new reference path")

  backend <- pairwisellm_backend(executable)
  existing <- tryCatch(
    pairwise_decisions_run_query(backend, intent, c("runs", "status")),
    pairwisellm_backend_command_error = function(e) {
      if (identical(e$category, "not_found")) return(NULL)
      stop(e)
    }
  )
  if (!is.null(existing)) pairwise_decisions_run_error("an unused run ID")
  pairwise_write_decisions_record(paste0(reference, ".prepare.json"), intent)
  launch <- pairwise_decisions_launch(backend, intent, "prepare", paste0("--config=", config))
  if (!identical(launch$exit_status, 0L) || !identical(launch$report$status, "ok") ||
      !is.null(launch$report$error)) {
    pairwise_backend_command_error("runs prepare", launch$exit_status, launch$report$error$category)
  }
  seal <- pairwise_decisions_preparation_seal(launch$report, intent, backend)
  pairwise_decisions_complete_preparation(reference, intent, backend, seal)
}

#' @rdname prepare_pairwise_decisions_run
#' @export
recover_pairwise_decisions_preparation <- function(reference, executable = NULL) {
  reference <- pairwise_path(reference, "reference")
  if (file.exists(pairwise_os_path(reference))) {
    recovered <- recover_pairwise_decisions_run(reference, executable)
    if (is.null(recovered$status$data[["preparation"]])) {
      pairwise_decisions_run_error("the sealed bound preparation")
    }
    return(recovered)
  }
  intent <- pairwise_decisions_read_manifest(paste0(reference, ".prepare.json"))
  fields <- c("kind", "schema_version", "backend", "run_id", "store", "config",
              "config_sha256", "schedule_file", "schedule_sha256")
  if (!backend_json_object(intent) || !setequal(names(intent), fields) ||
      !identical(intent$kind, "pairwise_grouped_decisions_preparation") ||
      !identical(intent$schema_version, 1L) || !identical(intent$backend, read_backend_pin()$backend) ||
      !pairwise_id(intent$run_id) || !pairwise_sha256(intent$config_sha256) ||
      !pairwise_sha256(intent$schedule_sha256) ||
      !identical(intent$store, pairwise_base_dir(intent$store)) ||
      !identical(intent$config, pairwise_path(intent$config, "config")) ||
      !identical(intent$schedule_file, pairwise_path(intent$schedule_file, "schedule_file"))) {
    pairwise_decisions_run_error("the saved preparation intent")
  }
  backend <- pairwisellm_backend(executable)
  status <- pairwise_decisions_run_query(backend, intent, c("runs", "status"))
  data <- status$data
  # Status identifies the run currently at this location. The intent has no
  # proof tying its seal to the original preparation invocation.
  data$preparation <- NULL
  list(run_id = intent$run_id, store = intent$store, run_status = status$run_status,
       original_preparation_verified = FALSE, data = data)
}

#' @rdname prepare_pairwise_decisions_run
#' @export
start_pairwise_decisions_run <- function(reference, executable = NULL, timeout = 300) {
  if (!pairwise_number(timeout) || timeout <= 0) {
    pairwise_config_error("timeout", "supply a positive number of seconds")
  }
  ref <- pairwise_decisions_read_run_ref(reference)
  if (!identical(ref$backend, read_backend_pin()$backend)) {
    pairwise_decisions_start_blocked("Paid start requires the current exact JudgmentLLM backend tuple.")
  }
  if (!identical(ref$schema_version, 2L)) {
    pairwise_decisions_start_blocked("Paid start requires the reference from the original successful preparation reply.")
  }
  backend <- pairwisellm_backend(executable)
  target <- pairwise_decisions_run_target(ref, backend)
  status <- target$status
  claim <- pairwise_decisions_start_path(ref)
  if (file.exists(pairwise_os_path(claim))) {
    pairwise_decisions_start_blocked("A start was already requested for this run.")
  }
  if (is.null(status$data[["preparation"]]) || !pairwise_decisions_unstarted(target)) {
    pairwise_decisions_start_blocked("The original preparation has no verified clean start state.")
  }
  pairwise_decisions_run_cut(ref, target)

  key <- Sys.getenv("OPENAI_API_KEY")
  if (!nzchar(trimws(key))) {
    stop(errorCondition("Set OPENAI_API_KEY to authorize an OpenAI Decisions start.",
                        class = "pairwisellm_decisions_missing_key"))
  }
  # The same store/run always uses one claim, even with a copied reference.
  tryCatch(pairwise_write_decisions_record(claim, ref),
    pairwisellm_file_write_failed = function(e) {
      pairwise_decisions_start_blocked("Could not reserve the single start for this run.")
    })
  launch <- pairwise_decisions_launch(backend, ref, "start",
    paste0("--preparation-seal=", ref$source_manifest_sha256), timeout, key)
  report <- launch$report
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
  target$status <- report
  c(pairwise_decisions_run_status(ref, target), list(exit_status = launch$exit_status))
}

pairwise_decisions_start_path <- function(ref) {
  id <- paste0(openssl::sha256(charToRaw(enc2utf8(ref$run_id))))
  paste0(sub("/$", "", ref$store), "/pairwise-decisions-start-", id, ".json")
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
  size <- file.size(pairwise_os_path(path))
  if (!pairwise_batch_count(size) || size < 1 || size >= .Machine$integer.max) {
    pairwise_decisions_run_error("the original configuration or schedule file")
  }
  bytes <- pairwise_batch_read_bytes(path, size, archive = FALSE)
  if (length(bytes) != size) pairwise_decisions_run_error("the original configuration or schedule bytes")
  paste0(openssl::sha256(bytes))
}

pairwise_decisions_launch <- function(backend, ref, operation, extra, timeout = 30, key = NULL) {
  command <- c("runs", operation)
  args <- c(command, paste0("--run=", ref$run_id), paste0("--store=", ref$store), extra, "--json")
  lost <- function(e) {
    if (identical(operation, "start")) {
      pairwise_decisions_start_blocked("The paid start response is unavailable.")
    }
    stop(errorCondition(
      paste("The local preparation response is unavailable.",
            "Use recover_pairwise_decisions_preparation() for local diagnostics."),
      class = "pairwisellm_decisions_prepare_response_lost"
    ))
  }
  tryCatch({
    result <- run_backend_process(backend$executable, args, timeout = timeout, openai_key = key)
    list(exit_status = result$status, report = parse_backend_control(result$stdout, paste(command, collapse = " ")))
  }, pairwisellm_backend_process_error = lost, pairwisellm_invalid_backend_control = lost)
}

pairwise_decisions_preparation_seal <- function(report, ref, backend) {
  preparation <- report$data[["preparation"]]
  if (!identical(report$run_id, ref$run_id) ||
      !identical(report$artifacts[["store"]], ref$store) ||
      !backend_json_object(preparation) ||
      !identical(preparation[["preparation_version"]], backend$schemas$decisions_preparation) ||
      !pairwise_sha256(preparation[["source_manifest_sha256"]])) {
    pairwise_decisions_run_error("the sealed bound preparation")
  }
  preparation$source_manifest_sha256
}

pairwise_decisions_complete_preparation <- function(reference, intent, backend, seal) {
  status <- pairwise_decisions_run_query(backend, intent, c("runs", "status"))
  if (!identical(seal, pairwise_decisions_preparation_seal(status, intent, backend))) {
    pairwise_decisions_run_error("the original preparation seal")
  }
  ref <- list(kind = "pairwise_grouped_decisions_run", schema_version = 2L,
    backend = intent$backend, run_id = intent$run_id, store = intent$store,
    source_manifest_sha256 = seal, schedule_file = intent$schedule_file)
  target <- pairwise_decisions_run_target(ref, backend, status)
  config <- Filter(function(x) identical(x[["role"]], "configuration"), target$sources)
  if (length(config) != 1L || !identical(config[[1L]][["raw_sha256"]], intent$config_sha256) ||
      !identical(config[[1L]][["original_location"]], intent$config) ||
      !identical(target$source$schedule_sha256, intent$schedule_sha256) ||
      !identical(target$settings$execution$request_grouping[["mode"]], "auto")) {
    pairwise_decisions_run_error("the original preparation configuration and schedule")
  }
  ref$configuration_sha256 <- target$settings$configuration_sha256
  ref$schedule_sha256 <- target$source$schedule_sha256
  cut <- pairwise_decisions_run_cut(ref, target)
  pairwise_write_decisions_record(reference, ref)
  c(list(status = pairwise_decisions_run_status(ref, target), pairs = target$pairs), cut)
}
