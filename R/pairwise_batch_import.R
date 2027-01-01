#' Import a sealed JudgmentLLM comparative Batch result cut
#'
#' @param pairs The scientific schedule as supplied to [write_pairwise_pairs()].
#'   Keep the original row order, occurrence IDs, presentation and lineage.
#' @param run_id Character JudgmentLLM run ID. Omit with `reference`.
#' @param store Path to the local JudgmentLLM store. Omit with `reference`.
#' @param source_manifest_sha256 SHA-256 of the original sealed preparation
#'   manifest, recorded when associating this schedule with the run. Omit with
#'   `reference`.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @param research_dir Optional new directory for an offline research export.
#'   Its parent must exist. See [replay_pairwise_batch_results()].
#' @param include_audit Include the full public audit records (the default).
#'   Set to `FALSE` to omit the audit view and retain only audit fields needed
#'   for scientific admission during import. An export still saves every
#'   committed companion byte.
#' @param backend_pin Use `"openai_comparative_ordinary"` with the reviewed
#'   ordinary Batch wheel to import an earlier reference for the capped
#'   OpenAI Responses Luna or Terra study route.
#'   Use the original preparation's `"openai_comparative_original_waves"` or
#'   `"openai_comparative_wave_wait"`, `"openai_comparative_wave_retry"`, or
#'   `"openai_comparative_partitioned_retry"`, `"openai_comparative_portable_retry"` or
#'   `"openai_comparative_retry_wait"` or `"openai_comparative_expanded_waves"`
#'   pin to publish a partial or final named OpenAI audit and its crosswalk.
#'   Use `"anthropic_comparative_wave_wait"` or
#'   `"anthropic_comparative_retry_wait"` or `"anthropic_comparative_retry_wait_274"`
#'   to publish a named cut
#'   for a run prepared with JudgmentLLM #266, #273 or #274, respectively.
#'   Use `"anthropic_comparative_partitioned_retry"` or
#'   `"anthropic_comparative_portable_retry"` to publish a named cut
#'   for an Anthropic run prepared with JudgmentLLM #264 or #265, respectively.
#'   Use `"anthropic_comparative_expiration_retry"` to publish named cuts
#'   for a saved Anthropic run on the retry pin and
#'   `"anthropic_comparative_original_waves"` for runs on #258 or
#'   `"anthropic_comparative_expanded_waves"` for runs on #259 or
#'   `"anthropic_comparative_large_input_waves"` for original cuts on #276. Use
#'   `"anthropic_comparative_ordinary"` for the bounded Haiku and Sonnet
#'   route. Coordinate imports use the saved preparation to select the
#'   ordinary route by default, including the configured Gemini V16 and V19
#'   routes, and verify the installed console for that route.
#'   Other coordinate imports use the main backend by default. Omit
#'   `backend_pin` with `reference`. The reference form uses the reviewed result reader.
#'   With JudgmentLLM #276, pass the saved original preparation reference to
#'   publish the current original cut. For a research export, also supply a
#'   verified named cut. R checks the local audit manifest before the pinned
#'   offline verifier authenticates the audit and existing crosswalk.
#'   For a run on `"anthropic_comparative_large_input_retry"`, this same
#'   reference form publishes the current original or cumulative cut.
#'   Save the original cut before dispatching the retry. JudgmentLLM #279
#'   can verify already published named cuts for that role. Reopen each cut
#'   with the reader recorded when you verified it.
#' @param reference The saved preparation reference from [prepare_pairwise_batch()].
#' @param result_cut The separate saved result-cut reference returned by
#'   `verify_pairwise_batch_result_cut()` or a study Batch control.
#'   Supply both references by name with
#'   the original R schedule to reopen an exact cut. For an Anthropic run on
#'   an original-wave pin or an OpenAI run on `openai_comparative_expanded_waves`,
#'   omit `result_cut` to publish and import the current partial or final audit
#'   with the original reference and schedule.
#' @param progress Logical or `NULL`. Show local verification and R assembly
#'   progress by default in interactive R. Use `FALSE` for quiet reading or
#'   `TRUE` to show progress in a script.
#' @param publish_current Set `TRUE` with an original managed Batch
#'   `reference`, omitting `result_cut`, to publish and import the available
#'   local evidence. Use this after a terminal collection error when the original
#'   has no selected cut. Publication does not contact the provider.
#' @param bundle_id The ID from an already published native Batch audit
#'   manifest. An earlier and a later cut of the same run have separate IDs.
#' @param include_retries For named verification of a run prepared with
#'   `"anthropic_comparative_large_input_retry"`, set `TRUE` for a cumulative
#'   cut. The default verifies an original-only cut for this role. The saved
#'   reference records the scope and keeps it bound to the bundle ID and digest.
#' @param crosswalk_store An optional, separate existing directory containing
#'   the crosswalk previously exported for the chosen cut. When omitted, the
#'   reader uses the original run directory, except for study Gemini Batch,
#'   where it reconstructs the crosswalk in private temporary storage.
#' @return A versioned list with `provenance`, the verified `crosswalk` for the
#'   cut, `audit` records (results, members, jobs and controls), a `scientific`
#'   data frame in schedule order, and `model` rows suitable for [build_bt_data()].
#'   Model rows carry their occurrence, criterion and selected attempt IDs.
#'   Filter by criterion before fitting a single-criterion model.
#'   When exporting, `research_export` gives the directory and the
#'   `manifest_sha256` to retain separately for replay.
#'   `verify_pairwise_batch_result_cut()` returns a versioned reference with the
#'   bundle ID, exact audit manifest digest and reviewed installed reader identity.
#' @details Study imports can reopen original, partial or cumulative cuts using
#'   their saved references offline. With a compatible managed backend,
#'   omitting `result_cut` reopens a single verified saved cut or asks you to
#'   select one. Set `publish_current = TRUE` to publish the current local
#'   evidence, which can include a verified failed job and no judgments. The
#'   returned `result_cut` identifies the new immutable selection. Historical
#'   study readers retain their existing current-cut behavior. For retry
#'   diagnostics, use [inspect_pairwise_batch()] separately.
#'
#'   With `reference` and `result_cut`, import reopens that exact audit
#'   and its existing crosswalk using the reviewed result reader. Both verification
#'   and import read the execution store without changing it. A missing crosswalk
#'   requires a separate export through JudgmentLLM to an explicit destination.
#'   Any requested `research_dir` must also be outside the execution store.
#'   `provenance$scientific_complete` is true only when each scheduled occurrence
#'   has an admitted result. `provenance$run_status` is `NULL` for a saved cut.
#'   A saved partial cut keeps its original evidence after the run advances.
#'   Inspect `scientific$status` before treating the evidence as a complete analysis.
#'   For an ordinary Anthropic cut, use the reviewed Anthropic console.
#'   On Pop!_OS, the `anthropic_comparative_haiku_reader` wheel can verify and
#'   import a saved V3 audit for Haiku runs prepared with the #219 lifecycle
#'   wheel. Pass the original schedule and both saved references to import.
#'   On Pop!_OS, the `anthropic_comparative_partitioned_result_reader` #271
#'   wheel can read named V3 Sonnet cuts from partitioned #264 runs. With the
#'   original preparation reference and published bundle ID, call
#'   `verify_pairwise_batch_result_cut()` using #271 and save the returned
#'   reader-bound reference for import. References verified with #264 still
#'   use #264. Use the original execution console for retry.
#'
#'   The coordinate form publishes an immutable Batch provenance export and
#'   verifies the file-backed crosswalk for that audit cut. The recorded seal authenticates the preparation
#'   manifest, whose pair-source digest verifies the complete R schedule even when
#'   the cut has zero results. The verified digest is returned in `provenance`.
#'   A missing or incompatible seal, schedule or artifact stops import.
#'   For native comparative forced-choice cuts, pass the run ID, store
#'   and seal from the reference returned by [prepare_pairwise_batch()] and
#'   retained with the R schedule. Import also verifies the store's crosswalk
#'   commitment.
#'   Unknown or inconsistent result rows remain in the audit. Each occurrence
#'   needs all its committed results reconciled before a complete result can be
#'   selected. Pending attempts may have zero committed results. Recorded member
#'   conflicts, duplicate rows for an attempt and multiple successful attempts
#'   leave the affected occurrence unresolved. A verified tie stays outside the
#'   binary model input. Reimporting unchanged cuts yields the same scientific
#'   evidence.
#'   The import preserves the explicit winner, independent confidence and both
#'   probability orientations when supplied. Native Anthropic winner-only rows
#'   have missing probabilities and confidence. Provider usage and cost belong
#'   to the physical member receipt.
#' @seealso [write_pairwise_pairs()], [build_bt_data()]
#' @family installed backend
#' @export
import_pairwise_batch_results <- function(pairs = NULL, run_id, store, source_manifest_sha256,
                                          executable = NULL, research_dir = NULL, include_audit = TRUE,
                                          backend_pin = c("default", "openai_comparative_ordinary",
                                                          "anthropic_comparative_ordinary",
                                                          "anthropic_comparative_expiration_retry",
                                                          "anthropic_comparative_original_waves",
                                                          "anthropic_comparative_expanded_waves",
                                                          "anthropic_comparative_large_input_waves",
                                                          "anthropic_comparative_large_input_retry",
                                                          "anthropic_comparative_partitioned_retry",
                                                          "anthropic_comparative_portable_retry",
                                                          "anthropic_comparative_wave_wait",
                                                          "anthropic_comparative_retry_wait",
                                                          "anthropic_comparative_retry_wait_274",
                                                          "openai_comparative_original_waves",
                                                          "openai_comparative_wave_wait",
                                                          "openai_comparative_wave_retry",
                                                          "openai_comparative_partitioned_retry",
                                                          "openai_comparative_portable_retry",
                                                          "openai_comparative_retry_wait",
                                                          "openai_comparative_expanded_waves"),
                                          reference = NULL, result_cut = NULL, progress = NULL,
                                          publish_current = FALSE) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  publish_current <- pairwise_value(publish_current, "logical", "publish_current")
  if (!is.null(progress)) progress <- pairwise_value(progress, "logical", "progress")
  report_progress <- pairwise_batch_read_progress(progress)
  with_reference <- !is.null(reference)
  saved <- with_reference && !is.null(result_cut)
  requested_cut_id <- if (saved && pairwise_string(result_cut)) result_cut
  opened <- NULL
  pin <- read_backend_pin()
  study <- FALSE
  if (with_reference) {
    if (!missing(run_id) || !missing(store) || !missing(source_manifest_sha256) || !missing(backend_pin)) {
      pairwise_config_error("reference", "omit run_id, store, source_manifest_sha256 and backend_pin")
    }
    # Compare against the verified original later, including when the caller
    # supplied a saved directory or reference filename rather than an R list.
    reference <- pairwise_verify_native_batch_reference(reference, executable)
    ref <- reference
    study <- pairwise_is_study_batch(ref, pin)
    if (is.null(pairs) && study) pairs <- pairwise_saved_batch_pairs(ref)
    wave_role <- pairwise_anthropic_reference_wave_role(ref, pin)
    if (identical(pairwise_openai_batch_role(ref, pin), "openai_comparative_expanded_waves")) {
      wave_role <- "openai_comparative_expanded_waves"
    }
    if (!saved && !is.null(wave_role)) {
      backend_pin <- wave_role
    } else if ((saved || !study) && is.null(requested_cut_id)) {
      pairwise_check_saved_batch_result_cut(result_cut, ref)
    }
    run_id <- ref$run_id
    store <- ref$store
    source_manifest_sha256 <- ref$source_manifest_sha256
    pairwise_batch_outside_store(pairwise_base_dir(tempdir()), store, "tempdir")
    if (!is.null(research_dir)) {
      destination <- pairwise_path(research_dir, "research_dir")
      parent <- pairwise_base_dir(dirname(destination))
      pairwise_batch_outside_store(parent, store, "research_dir")
      research_dir <- file.path(parent, basename(destination))
    }
  } else {
    if (!is.null(result_cut)) pairwise_config_error("result_cut", "supply the saved preparation reference")
    backend_pin <- match.arg(backend_pin)
  }
  if (publish_current && (!study || saved)) {
    pairwise_config_error("publish_current", "supply the original managed Batch reference and omit result_cut")
  }
  if (!is.null(report_progress)) report_progress("Checking the saved comparison schedule")
  schedule <- pairwise_batch_schedule(pairs)
  include_audit <- pairwise_value(include_audit, "logical", "include_audit")
  if (with_reference) {
    # Both imports use the same validated authored pair records and JSON bytes.
    commitment <- pairwise_live_schedule_commitment(schedule)
    if (!identical(commitment$sha256, ref$schedule_sha256)) pairwise_batch_schedule_error("batch_native")
  }
  if (study && !saved) {
    backend <- pairwise_study_batch_backend(executable, pin, ref = ref)$backend
    if (!publish_current &&
        pairwise_managed_saved_cut_payload(backend$managed$package_payload_sha256)) {
      directory <- pairwise_batch_run_directory(ref$store, ref$run_id)
      ids <- sub("[.]json$", "", list.files(file.path(directory, "batch", "audits"),
                                             pattern = "^[0-9a-f]{64}[.]json$"))
      verified <- Filter(Negate(is.null), lapply(ids, function(id) {
        tryCatch(pairwise_open_batch_result_cut(ref, id, executable, NULL,
          allow_partitioned_reader = TRUE), error = function(e) NULL)
      }))
      if (length(verified) > 1L) {
        verified_ids <- vapply(verified, function(item) item$reference$bundle_id, "")
        pairwise_config_error("result_cut", paste("choose a saved cut:", paste(verified_ids, collapse = ", ")))
      }
      opened <- if (length(verified)) verified[[1L]]
      else pairwise_config_error("result_cut", "collect the original Batch before selecting a verified result cut")
    } else {
      if (!is.null(report_progress)) report_progress("Publishing the saved local evidence")
      opened <- pairwise_publish_study_cut(ref, backend,
        wait_callback = if (!is.null(report_progress)) function() report_progress(),
        open_cut = TRUE)
    }
    saved <- TRUE
  }
  if (saved) {
    if (!is.null(report_progress)) report_progress("Verifying the saved result cut and crosswalk")
    if (is.null(opened)) {
      selected <- if (is.null(requested_cut_id)) result_cut
      opened <- pairwise_open_batch_result_cut(ref, requested_cut_id %||% selected$bundle_id,
        executable, selected$crosswalk_store, saved = selected, allow_partitioned_reader = TRUE)
    }
    bundle <- opened$bundle
    backend <- opened$backend
    waves <- pairwise_openai_waves_reference(ref, pin)
    ordinary <- waves || identical(ref$backend, pin$openai_comparative_ordinary)
    anthropic <- pairwise_is_ordinary_anthropic_batch(ref, pin)
    reader_pin <- opened$pin
    run_status <- NULL
    manifest_path <- bundle$manifest_path
  } else {
    if (!is.null(report_progress)) report_progress("Verifying the original Batch evidence")
    run_id <- pairwise_value(run_id, "id", "run_id")
    store <- pairwise_base_dir(store)
    if (!pairwise_sha256(source_manifest_sha256)) {
      pairwise_config_error("source_manifest_sha256", "supply the SHA-256 of the sealed preparation")
    }
    if (!with_reference) ref <- NULL
    anthropic_roles <- c("anthropic_comparative_ordinary", "anthropic_comparative_expiration_retry",
                         names(pairwise_anthropic_wave_requests))
    if (!with_reference && backend_pin %in% c("default", anthropic_roles, pairwise_openai_wave_roles) &&
        file.exists(file.path(pairwise_os_path(store), "pairwise-batch.json"))) {
      ref <- tryCatch(pairwise_read_native_batch_ref(store),
                      pairwisellm_unverified_native_batch = function(e) NULL)
    }
    wave_role <- pairwise_anthropic_reference_wave_role(ref, pin)
    if (backend_pin == "default" ||
        (identical(backend_pin, "anthropic_comparative_expiration_retry") &&
         isTRUE(wave_role %in% pairwise_anthropic_wave_retry_roles))) {
      if (identical(ref$backend, pin$openai_comparative_ordinary)) {
        backend_pin <- "openai_comparative_ordinary"
      } else if (pairwise_is_ordinary_gemini_batch(ref, pin)) {
        backend_pin <- "gemini_comparative_batch_ordinary"
      } else if (!is.null(wave_role)) {
        backend_pin <- wave_role
      } else if (pairwise_is_anthropic_retry_batch(ref, pin)) {
        backend_pin <- "anthropic_comparative_expiration_retry"
      } else if (pairwise_is_ordinary_anthropic_batch(ref, pin)) {
        backend_pin <- "anthropic_comparative_ordinary"
      }
    }
    source <- pairwise_batch_preverify_source(store, run_id, source_manifest_sha256, pin, ref)
    if (source$large_input) {
      if (!with_reference || !identical(backend_pin, wave_role)) {
        pairwise_config_error("reference", "use the saved JudgmentLLM #276 original-wave reference")
      }
      if (!is.null(research_dir)) {
        scope <- if (source$large_retry) "original or cumulative" else "original"
        pairwise_config_error("result_cut", paste(
          "supply a verified named JudgmentLLM #276", scope, "cut for research export"
        ))
      }
      pairwise_batch_verify_schedule(source$manifest, schedule, commitment = commitment)
    }
    original_role <- pairwise_openai_batch_role(ref, pin)
    if (identical(backend_pin, "default") && original_role %in% pairwise_openai_wave_roles) {
      backend_pin <- original_role
    }
    waves <- backend_pin %in% pairwise_openai_wave_roles
    if (waves && (!identical(backend_pin, original_role) ||
        !identical(ref$run_id, run_id) || !identical(ref$source_manifest_sha256, source_manifest_sha256))) {
      pairwise_native_batch_error("the original OpenAI import reference")
    }
    ordinary <- waves || identical(backend_pin, "openai_comparative_ordinary")
    anthropic <- backend_pin %in% anthropic_roles
    anthropic_retry <- identical(backend_pin, "anthropic_comparative_expiration_retry")
    anthropic_waves <- backend_pin %in% names(pairwise_anthropic_wave_requests)
    if ((anthropic_retry || anthropic_waves) && (!identical(ref$backend, pin[[backend_pin]]) ||
        !identical(ref$run_id, run_id) || !identical(ref$source_manifest_sha256, source_manifest_sha256))) {
      pairwise_native_batch_error("the original Anthropic Batch reference")
    }
    gemini <- identical(backend_pin, "gemini_comparative_batch_ordinary")
    checked <- if (anthropic) {
      pairwise_check_anthropic_batch_backend(executable, pin, ref)
    } else if (gemini) pairwise_check_gemini_batch_backend(executable, pin, ref)
    backend <- switch(backend_pin,
      openai_comparative_expanded_waves = ,
      openai_comparative_retry_wait = ,
      openai_comparative_portable_retry = ,
      openai_comparative_partitioned_retry = ,
      openai_comparative_wave_retry = ,
      openai_comparative_wave_wait = ,
      openai_comparative_original_waves = ,
      openai_comparative_ordinary = pairwise_check_ordinary_batch_backend(executable, pin, backend_pin),
      anthropic_comparative_retry_wait_274 = ,
      anthropic_comparative_retry_wait = ,
      anthropic_comparative_wave_wait = ,
      anthropic_comparative_portable_retry = ,
      anthropic_comparative_partitioned_retry = ,
      anthropic_comparative_wave_retry = ,
      anthropic_comparative_expanded_waves = ,
      anthropic_comparative_large_input_waves = ,
      anthropic_comparative_large_input_retry = ,
      anthropic_comparative_original_waves = ,
      anthropic_comparative_expiration_retry = ,
      anthropic_comparative_ordinary = checked$backend,
      gemini_comparative_batch_ordinary = checked$backend,
      pairwisellm_backend(executable))
    args <- c(paste0("--run=", run_id), paste0("--store=", store), "--json")
    if (source$large_input) {
      # Verify the current public original-job status and crosswalk before
      # publishing a cut. Recheck its scope below before admitting results.
      target <- pairwise_native_batch_target(ref, backend)
      cumulative <- source$large_retry && target$status$data$batch$jobs > source$manifest$batch_shard_count
    }
    report <- pairwise_batch_query(backend, c("results", "provenance"), args, run_id)
    bundle <- pairwise_batch_bundle(report, backend$schemas, store, source_manifest_sha256)
    if (source$large_input) {
      if (!identical(bundle$manifest$schema_version, 3L)) {
        pairwise_batch_import_error("V3 Anthropic original cut")
      }
      pairwise_verify_anthropic_cut_scope(bundle$manifest, source$manifest, cumulative)
    }
    reader_pin <- if (anthropic || gemini) checked$pin else if (ordinary) pin[[backend_pin]] else pin$backend
    run_status <- report$run_status
    manifest_path <- report$data$manifest_path
  }

  source <- pairwise_batch_source_manifest(bundle$run_directory, run_id, source_manifest_sha256)
  native <- identical(source$manifest[["native_comparative"]], TRUE)
  if ((ordinary || anthropic) && !native) pairwise_native_batch_error("the ordinary native Batch manifest")
  if (saved && !native) pairwise_native_batch_error("the native Batch manifest")
  if (saved) {
    schedule_sha <- pairwise_batch_verify_schedule(source$manifest, schedule, commitment = commitment)
    crosswalk <- opened$crosswalk_rows %||% pairwise_batch_crosswalk_rows(opened$crosswalk,
      opened$crosswalk_directory, opened$crosswalk_path, backend$schemas,
      function() pairwise_batch_import_error("verified cut crosswalk"))
  } else {
    schedule_sha <- pairwise_batch_verify_schedule(source$manifest, schedule)
    crosswalk <- pairwise_batch_file_crosswalk(backend, args, run_id, bundle$run_directory,
                                               source_manifest_sha256, bundle$manifest)
  }
  if (!is.null(report_progress)) report_progress("Matching verified comparisons to the original schedule")
  links <- pairwise_batch_links(crosswalk, schedule, backend$schemas$batch_crosswalk,
                               source_manifest_sha256)
  if (native) {
    ref <- pairwise_read_native_batch_ref(store)
    if ((saved && !identical(ref, reference)) ||
        !identical(ref$run_id, run_id) || !identical(ref$source_manifest_sha256, source_manifest_sha256) ||
        !identical(ref$schedule_sha256, schedule_sha)) pairwise_native_batch_error("the import reference")
    pairwise_verify_native_batch_manifest(source$manifest, ref$kind, waves = waves,
      gemini_stream = pairwise_is_streamed_gemini_batch(ref, pin), study = study)
    pairwise_verify_native_batch_crosswalk(crosswalk, source$manifest, ref)
    if (ordinary) {
      pairwise_require_ordinary_batch(ref)
      pairwise_verify_ordinary_batch_route(source$manifest, waves = waves)
    }
    if (anthropic) {
      if (!pairwise_is_anthropic_batch(ref)) pairwise_native_batch_error("the Anthropic Batch import reference")
      wave_role <- pairwise_anthropic_reference_wave_role(ref, pin)
      pairwise_verify_anthropic_batch_scope(source$manifest, wave_role)
      if (identical(wave_role, pairwise_anthropic_large_input_role) &&
          !all(vapply(links, function(link) identical(link[["attempt_number"]], 1L), logical(1L)))) {
        pairwise_batch_import_error("original Anthropic attempts")
      }
    }
  }
  research_path <- NULL
  if (!is.null(research_dir)) {
    research_dir <- pairwise_path(research_dir, "research_dir")
    research_path <- pairwise_os_path(research_dir)
    if (!dir.create(research_path, mode = "0700", showWarnings = FALSE)) {
      pairwise_batch_research_error("destination; use a new directory in an existing parent")
    }
    published <- FALSE
    on.exit(if (!published) unlink(research_path, recursive = TRUE), add = TRUE)
  }
  read_audit <- function(name) {
    project <- if (include_audit) identity else function(row) pairwise_batch_project_audit(row, name)
    pairwise_batch_jsonl(bundle, paste0(name, ".jsonl"), research_path, project,
                         progress = report_progress)
  }
  members <- read_audit("members")
  jobs <- read_audit("jobs")
  cut <- bundle$manifest$cut
  links <- pairwise_batch_cut_links(links, members, jobs, run_id, cut$result_high_water_mark)
  controls <- read_audit("controls")
  member_keys <- vapply(links, `[[`, "", "member_key")
  conflicted <- pairwise_batch_conflict_members(controls, member_keys, cut$fact_high_water_mark)

  raw <- read_audit("results")
  if (!is.null(report_progress)) report_progress("Assembling verified R comparisons")
  out <- pairwise_batch_map(pairs, schedule, links, members, raw, run_id, source_manifest_sha256,
                            backend$schemas$normalized_result, conflicted)
  provenance <- list(
    backend_version = backend$version,
    compatibility_pin = reader_pin,
    store = store, run_id = run_id, run_status = run_status,
    schedule_sha256 = schedule_sha,
    crosswalk_version = crosswalk$crosswalk_version,
    presentation_version = crosswalk$presentation_version,
    manifest_path = manifest_path, manifest = bundle$manifest
  )
  if (saved) {
    provenance$preparation_backend <- ref$backend
    provenance$result_cut <- opened$reference[c("schema_version", "bundle_id", "audit_manifest_sha256", "reader")]
    provenance$scientific_complete <- nrow(out$scientific) > 0L && all(out$scientific$status == "accepted")
  }
  imported <- list(mapping_version = 1L, provenance = provenance, crosswalk = links,
                   audit = list(results = out$result_audit, members = members, jobs = jobs,
                                controls = controls), scientific = out$scientific, model = out$model)
  if (study) imported$result_cut <- opened$reference
  if (!is.null(research_path)) {
    imported$research_export <- pairwise_batch_publish_research(imported, research_dir, crosswalk)
    published <- TRUE
  }
  if (!include_audit) imported$audit <- NULL
  if (!is.null(report_progress)) report_progress("Verified comparative Batch results are ready")
  imported
}

pairwise_batch_query <- function(backend, command, args, run_id,
                                 import_error = pairwise_batch_import_error, timeout = 30,
                                 envelope_command = NULL, on_error = NULL,
                                 wait_callback = NULL, execution_deadline = NULL) {
  process <- run_backend_process(backend$executable, c(command, args), timeout = timeout,
                                 max_stdout_bytes = 8L * 1024L * 1024L,
                                 wait_callback = wait_callback, execution_deadline = execution_deadline)
  command <- paste(command, collapse = " ")
  report <- parse_backend_control(process$stdout, envelope_command %||% command)
  if (!identical(process$status, 0L) || !identical(report$status, "ok") || !is.null(report$error)) {
    if (!is.null(on_error)) on_error(report, process$status)
    pairwise_storage_failure(report, command, process$status, run_id = run_id)
    pairwise_backend_command_error(command, process$status, report$error$category)
  }
  if (!identical(report$run_id, run_id)) import_error("run identity")
  report
}

pairwise_batch_import_error <- function(part) {
  stop(errorCondition(
    sprintf("Could not verify the JudgmentLLM Batch %s.", part),
    class = "pairwisellm_unverified_batch_import"
  ))
}

pairwise_sha256 <- function(x) {
  pairwise_string(x) && grepl("\\A[0-9a-f]{64}\\z", x, perl = TRUE, useBytes = TRUE)
}

pairwise_batch_count <- function(x) pairwise_number(x) && x >= 0 && x == floor(x)

pairwise_batch_same <- function(x, y, fields) {
  all(vapply(fields, function(field) identical(x[[field]], y[[field]]), logical(1L)))
}

pairwise_batch_array <- function(x) is.list(x) && is.null(names(x))

pairwise_batch_bundle <- function(report, schemas, store, seal) {
  path <- report$data[["manifest_path"]]
  if (is.null(report$run_status) || !identical(path, report$artifacts[["export"]])) {
    pairwise_batch_import_error("audit cut and preparation seal")
  }
  pairwise_batch_checked_bundle(report$data[["manifest"]], path, report$artifacts[["store"]],
                                report$run_id, schemas, store, seal)
}

pairwise_batch_checked_bundle <- function(manifest, path, reported_store, run_id, schemas, store, seal) {
  if (!backend_json_object(manifest)) pairwise_batch_import_error("audit manifest")
  cut <- manifest[["cut"]]
  counters <- c("event_high_water_mark", "result_high_water_mark", "fact_high_water_mark",
                "operation_count", "member_receipt_count")
  if (!backend_json_object(cut) ||
      !identical(manifest[["kind"]], "native_batch_audit") ||
      !identical(manifest[["run_id"]], run_id) ||
      !any(vapply(schemas$batch_audit, identical, logical(1L), manifest[["schema_version"]])) ||
      !identical(manifest[["normalized_result_schema"]], schemas$normalized_result) ||
      !identical(cut[["schema_version"]], 1L) || !identical(cut[["source_manifest_sha256"]], seal) ||
      !all(vapply(counters, function(k) pairwise_batch_count(cut[[k]]), logical(1L))) ||
      !pairwise_sha256(manifest[["bundle_id"]]) || !pairwise_string(path) ||
      !pairwise_string(reported_store) ||
      !identical(store, pairwise_path(reported_store, "store")) ||
      !pairwise_batch_array(manifest[["files"]])) {
    pairwise_batch_import_error("audit cut and preparation seal")
  }

  # The documented bundle lives at batch/audits/<bundle_id>.json inside
  # the run directory. Each companion is an immutable run-relative object.
  path <- pairwise_path(path, "manifest_path")
  store <- sub("/$", "", store)
  relative <- substring(path, nchar(store, type = "chars") + 1L)
  suffix <- paste0("/batch/audits/", manifest$bundle_id, ".json")
  if (!startsWith(path, paste0(store, "/")) || !endsWith(relative, suffix) ||
      !grepl("^/runs/[0-9a-f]{64}/batch/audits/[0-9a-f]{64}[.]json$", relative, useBytes = TRUE)) {
    pairwise_batch_import_error("audit location")
  }
  list(manifest = manifest, manifest_path = path,
       run_directory = substr(path, 1L, nchar(path) - nchar(suffix)))
}

pairwise_batch_jsonl <- function(bundle, name, copy_dir = NULL, project = identity, progress = NULL) {
  archive <- !is.null(bundle$research_dir)
  research <- archive || !is.null(copy_dir)
  fail <- function() {
    if (archive) pairwise_batch_research_error(name)
    pairwise_batch_import_error("audit artifact")
  }
  files <- Filter(function(x) backend_json_object(x) && identical(x[["name"]], name),
                  bundle$manifest$files)
  if (length(files) != 1L || !identical(files[[1L]][["schema_version"]], 1L)) fail()
  entry <- files[[1L]]
  artifact <- entry[["artifact"]]
  byte_limit <- if (research) 2^53 else .Machine$integer.max
  if (!backend_json_object(artifact) || !identical(artifact[["schema_version"]], 1L) ||
      !pairwise_sha256(artifact[["sha256"]]) || !pairwise_batch_count(artifact[["byte_length"]]) ||
      artifact$byte_length >= byte_limit || !pairwise_batch_count(entry[["rows"]]) ||
      entry$rows > min(artifact$byte_length, .Machine$integer.max) ||
      !identical(artifact[["media_type"]], "application/x-ndjson")) fail()
  digest <- artifact$sha256
  relative <- paste0("objects/", substr(digest, 1L, 2L), "/", digest)
  if (!identical(artifact[["relative_path"]], relative)) fail()
  if (identical(bundle$research_version, 1L) &&
      artifact$byte_length > pairwise_batch_research_limit) pairwise_batch_research_error(name)
  line_limit <- if (research && artifact$byte_length > pairwise_batch_research_limit) {
    pairwise_batch_large_line_limit
  } else {
    artifact$byte_length
  }
  path <- if (archive) file.path(bundle$research_dir, name) else
    paste0(bundle$run_directory, "/", relative)
  # The export directory is owned by this import. Its final manifest is the
  # commit marker, so the companion can double as the authenticated scratch copy.
  snapshot <- if (is.null(copy_dir)) file(open = "w+b") else
    file(pairwise_os_path(file.path(copy_dir, name)), "w+b")
  on.exit(close(snapshot))
  on_rows <- if (!is.null(progress)) {
    progress(sprintf("Reading and verifying %s (%.2f MiB)", name, artifact$byte_length / 1024^2))
    function(done, total) progress(paste("Parsing", name), done, total)
  }
  records <- pairwise_batch_read_audit_file(path, artifact, entry$rows, snapshot, fail, project,
                                           archive = archive, line_limit = line_limit, on_rows = on_rows)
  if (!is.null(copy_dir) &&
      !isTRUE(Sys.chmod(pairwise_os_path(file.path(copy_dir, name)), "0600", use_umask = FALSE))) fail()
  records
}

pairwise_batch_schedule <- function(pairs) {
  check_pairwise_pairs_table(pairs)
  columns <- as.list(pairs)
  lapply(seq_len(nrow(pairs)), function(i) pairwise_pair_wire(lapply(columns, `[[`, i)))
}

pairwise_batch_schedule_bytes <- function(schedule) {
  charToRaw(paste(vapply(schedule, pairwise_jsonl_line, ""), collapse = ""))
}

pairwise_batch_schedule_commitment <- function(schedule, serialize_row = pairwise_jsonl_line) {
  con <- file(open = "w+b")
  on.exit(close(con))
  for (row in schedule) writeBin(charToRaw(serialize_row(row)), con)
  size <- seek(con, rw = "write")
  seek(con, 0, rw = "read")
  list(byte_length = size, sha256 = paste0(openssl::sha256(con)))
}

pairwise_batch_schedule_error <- function(mode) {
  if (mode != "batch_native") pairwise_live_import_error("preparation schedule commitment")
  pairwise_batch_import_error("preparation schedule commitment")
}

pairwise_batch_run_directory <- function(store, run_id) {
  run_key <- paste0(openssl::sha256(charToRaw(enc2utf8(run_id))))
  paste0(sub("/$", "", store), "/runs/", run_key)
}

pairwise_batch_source_manifest <- function(run_directory, run_id, seal = NULL, mode = "batch_native",
                                           seal_mismatch = NULL, backend_metadata = FALSE) {
  live <- mode != "batch_native"
  fail <- function() pairwise_batch_schedule_error(mode)
  path <- paste0(run_directory, "/manifest.json")
  limit <- pairwise_batch_manifest_limit
  if (backend_metadata) {
    # JudgmentLLM's Batch preparation metadata limit is independent of R snapshots.
    limit <- 4L * 1024L * 1024L
    if (!isTRUE(backend_file_type(path) == "file") ||
        !identical(pairwise_saved_run_real_path(path), path)) fail()
    size <- file.size(windows_retained_path(path))
    if (!isTRUE(size <= limit)) fail()
  }
  bytes <- pairwise_batch_read_bytes(path, limit, archive = FALSE)
  if (!length(bytes) || length(bytes) > limit || any(bytes == as.raw(0L)) ||
      (backend_metadata && !isTRUE(length(bytes) == size))) fail()
  digest <- paste0(openssl::sha256(bytes))
  if (!is.null(seal) && !identical(digest, seal)) {
    if (!is.null(seal_mismatch)) seal_mismatch()
    fail()
  }
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  if (!validUTF8(text)) fail()
  manifest <- tryCatch(jsonlite::parse_json(text), error = function(e) NULL)
  if (!backend_json_object(manifest) ||
      !identical(manifest[["kind"]], "executable_run_manifest") ||
      !identical(manifest[["run_id"]], run_id) ||
      !identical(manifest[["task_kind"]], "pairwise") ||
      !is.integer(manifest[["schema_version"]]) || length(manifest$schema_version) != 1L ||
      !manifest$schema_version %in% (if (live) 3:7 else c(12:16, 19:20)) ||
      !pairwise_batch_array(manifest[["sources"]])) fail()
  if (live && (!identical(manifest[["run_spec_version"]], 3L) ||
      !backend_json_object(manifest[["execution"]]) ||
      !identical(manifest$execution[["mode"]], mode) ||
      !identical(manifest$execution[["grouping"]], "independent") ||
      !pairwise_sha256(manifest[["initial_transport_sha256"]]))) fail()
  list(manifest = manifest, sha256 = digest)
}

pairwise_batch_verify_schedule <- function(manifest, schedule, mode = "batch_native",
                                            commitment = pairwise_batch_schedule_commitment(schedule)) {
  fail <- function() pairwise_batch_schedule_error(mode)
  if (mode != "batch_native" &&
      !identical(manifest[["initial_transport_count"]], length(schedule))) fail()
  # Compare exact R writer bytes to the public source hash in the sealed file.
  # This includes every lineage field and works after removing the source JSONL.
  sources <- Filter(function(x) backend_json_object(x) && identical(x[["role"]], "pair"),
                    manifest$sources)
  if (length(sources) != 1L || !identical(sources[[1L]][["schema_version"]], 1L) ||
      !identical(sources[[1L]][["format"]], "jsonl") ||
      !identical(sources[[1L]][["record_count"]], length(schedule)) ||
      !isTRUE(sources[[1L]][["byte_length"]] == commitment$byte_length) ||
      !identical(sources[[1L]][["raw_sha256"]], commitment$sha256)) fail()
  commitment$sha256
}

pairwise_batch_conflict_members <- function(controls, member_keys, high_water_mark) {
  fail <- function() pairwise_batch_import_error("audit controls")
  valid <- function(row) {
    backend_json_object(row) && identical(row[["schema_version"]], 1L) &&
      pairwise_batch_count(row[["fact_seq"]]) && row$fact_seq > 0 &&
      row$fact_seq <= high_water_mark && pairwise_id(row[["entity_id"]]) &&
      pairwise_sha256(row[["receipt_sha256"]]) && backend_json_object(row[["record"]]) &&
      pairwise_string(row[["kind"]]) &&
      row$kind %in% c("operation", "stop", "cancel_all", "status", "cursor", "conflict", "withheld")
  }
  if (!all(vapply(controls, valid, logical(1L))) ||
      anyDuplicated(vapply(controls, `[[`, 0, "fact_seq"))) fail()

  conflicts <- Filter(function(row) identical(row$kind, "conflict"), controls)
  keys <- vapply(conflicts, function(row) {
    code <- row$record[["code"]]
    if (!identical(row$record[["schema_version"]], 1L) ||
        !pairwise_string(code) || !code %in% c("conflicting_member", "conflicting_terminal")) fail()
    if (code == "conflicting_terminal") return(NA_character_)
    if (!row$entity_id %in% member_keys) fail()
    row$entity_id
  }, "")
  member_keys %in% keys
}

pairwise_batch_links <- function(data, schedule, schema, seal,
                                 fail = function() pairwise_batch_import_error("prepared occurrence crosswalk")) {
  if (!identical(data[["crosswalk_version"]], schema) ||
      !identical(data[["source_manifest_sha256"]], seal) ||
      !is.integer(data[["presentation_version"]]) || !data$presentation_version %in% 1:2 ||
      !pairwise_batch_array(data[["rows"]])) fail()
  links <- data$rows
  identity <- c("pair_uid", "pair_id", "trait_id", "original_order", "presented_order")
  ids <- c("pair_uid", "task_id", "request_uid", "attempt_id", "shard_id")
  valid <- function(row) {
    backend_json_object(row) && all(vapply(ids, function(k) pairwise_id(row[[k]]), logical(1L))) &&
      pairwise_sha256(row[["member_key"]]) && is.integer(row[["attempt_number"]]) &&
      length(row$attempt_number) == 1L && row$attempt_number >= 1L
  }
  if (!all(vapply(links, valid, logical(1L)))) fail()
  uid <- vapply(links, `[[`, "", "pair_uid")
  attempt <- vapply(links, `[[`, 0L, "attempt_number")
  initial <- links[attempt == 1L]
  initial_uid <- uid[attempt == 1L]
  if (is.null(schedule)) schedule <- initial
  schedule_uid <- vapply(schedule, `[[`, "", "pair_uid")
  if (anyDuplicated(vapply(links, `[[`, "", "attempt_id")) ||
      anyDuplicated(vapply(links, `[[`, "", "member_key")) ||
      anyDuplicated(data.frame(uid, attempt)) ||
      anyDuplicated(vapply(initial, `[[`, "", "task_id")) ||
      anyDuplicated(vapply(initial, `[[`, "", "request_uid")) ||
      length(initial) != length(schedule) || !setequal(initial_uid, schedule_uid)) fail()

  scheduled <- match(uid, schedule_uid)
  parent <- match(uid, initial_uid)
  if (anyNA(scheduled) || anyNA(parent)) fail()
  for (i in seq_along(links)) {
    if (!pairwise_batch_same(links[[i]], schedule[[scheduled[i]]], identity) ||
        !pairwise_batch_same(links[[i]], initial[[parent[i]]], c("task_id", "request_uid"))) fail()
  }
  links
}

pairwise_batch_cut_links <- function(links, members, jobs, run_id, result_high_water_mark) {
  fail <- function() pairwise_batch_import_error("audit membership")
  preparation <- function(row) {
    if (!backend_json_object(row) || !backend_json_object(row[["preparation"]]) ||
        !identical(row$preparation[["run_id"]], run_id) ||
        !pairwise_id(row$preparation[["shard_id"]])) fail()
    row$preparation
  }
  job_ids <- vapply(lapply(jobs, preparation), `[[`, "", "shard_id")
  prepared <- lapply(members, preparation)
  fields <- c("attempt_id", "request_uid", "member_key", "shard_id")
  attempt_ids <- vapply(prepared, function(row) {
    if (!pairwise_id(row[["attempt_id"]])) fail()
    row$attempt_id
  }, "")
  selected <- match(attempt_ids, vapply(links, `[[`, "", "attempt_id"))
  if (anyNA(selected) || anyDuplicated(attempt_ids) || anyDuplicated(job_ids) ||
      !all(which(vapply(links, `[[`, 0L, "attempt_number") == 1L) %in% selected) ||
      !setequal(vapply(prepared, `[[`, "", "shard_id"), job_ids)) fail()
  links <- links[selected]
  for (i in seq_along(links)) {
    result_ids <- members[[i]][["result_ids"]]
    if (!pairwise_batch_same(links[[i]], prepared[[i]], fields) ||
        !pairwise_batch_array(result_ids) ||
        !all(vapply(result_ids, function(id) pairwise_batch_count(id) &&
                    id > 0 && id <= result_high_water_mark, logical(1L)))) fail()
  }
  links
}

pairwise_batch_result_status <- function(row, link, pair, run_id, seal, schema,
                                         mode = "batch_native") {
  if (!identical(row[["schema_version"]], schema) ||
      !identical(row[["task_kind"]], "pairwise")) return("unsupported_result")
  fields <- c("pair_uid", "pair_id", "trait_id", "task_id", "request_uid",
              "original_order", "presented_order")
  lineage <- c("source_pair_uid", "repetition_index", "is_reversal", "reversal_group")
  if (is.null(pair$repetition_index)) pair$repetition_index <- 0L
  if (is.null(pair$is_reversal)) pair$is_reversal <- FALSE
  if (!identical(row[["run_id"]], run_id) || !identical(row[["manifest_sha256"]], seal) ||
      !identical(row[["mode"]], mode) || !pairwise_batch_same(row, link, fields) ||
      !pairwise_batch_same(row, pair, c("left_item_id", "right_item_id", lineage))) {
    return("identity_mismatch")
  }

  status <- row[["status"]]
  winner <- row[["winner_id"]]
  tie <- row[["tie"]]
  allow_ties <- row[["allow_ties"]]
  probability <- function(x) pairwise_number(x) && x >= 0 && x <= 1
  nullable_probability <- function(x) is.null(x) || probability(x)
  if (!pairwise_string(status) ||
      !status %in% c("complete", "invalid", "refused", "errored", "cancelled") ||
      !(identical(tie, TRUE) || identical(tie, FALSE)) ||
      !(identical(allow_ties, TRUE) || identical(allow_ties, FALSE)) ||
      !nullable_probability(row[["confidence"]])) return("malformed")
  if ((!is.null(winner) && (!pairwise_id(winner) || !winner %in% link$original_order)) ||
      (tie && (!allow_ties || !is.null(winner))) ||
      (identical(status, "complete") && !tie && is.null(winner))) return("malformed")

  probabilities <- lapply(c("p_left", "p_right", "p_tie"), function(key) row[[key]])
  if (!allow_ties && !is.null(probabilities[[3L]])) return("malformed")
  if (!allow_ties) probabilities <- probabilities[1:2]
  tolerance <- row[["probability_sum_tolerance"]]
  if (!all(vapply(probabilities, is.null, logical(1L))) &&
      (!all(vapply(probabilities, probability, logical(1L))) ||
       !pairwise_number(tolerance) || tolerance < 0 || tolerance >= 1 ||
       abs(sum(unlist(probabilities)) - 1) > tolerance)) return("malformed")

  status
}

pairwise_batch_map <- function(pairs, schedule, links, members, raw, run_id, seal, schema, conflicted,
                               mode = "batch_native", unresolved = rep(FALSE, length(links))) {
  result_attempt_id <- vapply(raw, function(row) {
    if (backend_json_object(row) && pairwise_id(row[["attempt_id"]])) row$attempt_id else NA_character_
  }, "")
  link_index <- match(result_attempt_id, vapply(links, `[[`, "", "attempt_id"))
  status <- rep("unknown_attempt", length(raw))
  link_pair <- match(vapply(links, `[[`, "", "pair_uid"), enc2utf8(pairs$pair_uid))
  result_ids <- lapply(members, function(member) unlist(member$result_ids))
  result_count <- lengths(result_ids)
  for (i in seq_along(raw)) {
    row <- raw[[i]]
    j <- link_index[i]
    if (!backend_json_object(row) || is.na(result_attempt_id[i])) {
      status[i] <- "malformed"
    } else if (!is.na(j) && result_count[j] == 0L) {
      status[i] <- "identity_mismatch"
    } else if (!is.na(j)) {
      status[i] <- pairwise_batch_result_status(row, links[[j]], schedule[[link_pair[j]]],
                                                run_id, seal, schema, mode)
    }
  }

  # Normalized rows omit result_seq. Reconcile counts by verified attempt
  # identity and reject shared declarations, independent of either file's order.
  known <- !status %in% c("unknown_attempt", "identity_mismatch", "unsupported_result") &
    !is.na(link_index)
  verified <- status %in% c("complete", "invalid", "refused", "errored", "cancelled")
  verified_count <- tabulate(link_index[verified], nbins = length(links))
  observed_count <- tabulate(link_index, nbins = length(links))
  declared <- unlist(result_ids)
  shared_ids <- declared[duplicated(declared)]
  unreconciled <- unresolved | result_count != verified_count | result_count != observed_count |
    vapply(result_ids, function(ids) any(ids %in% shared_ids), logical(1L))
  duplicated_attempt <- tabulate(link_index[known], nbins = length(links)) > 1L | result_count > 1L
  status[known & duplicated_attempt[link_index] %in% TRUE] <- "duplicate_attempt"

  pair_levels <- seq_len(nrow(pairs))
  by_pair <- split(seq_along(raw), factor(link_pair[link_index], levels = pair_levels))
  member_groups <- split(seq_along(links), factor(link_pair, levels = pair_levels))
  scientific <- tibble::as_tibble(pairs)
  scientific$original_order <- lapply(schedule, function(x) unlist(x$original_order))
  scientific$presented_order <- lapply(schedule, function(x) unlist(x$presented_order))
  n <- nrow(scientific)
  scientific_status <- rep("missing", n)
  selected <- rep(NA_integer_, n)
  for (i in seq_len(n)) {
    group <- by_pair[[i]]
    attempts <- member_groups[[i]]
    complete <- group[status[group] == "complete"]
    duplicate <- any(duplicated_attempt[attempts])
    conflict <- length(complete) > 1L || any(conflicted[attempts])
    if (duplicate || conflict || any(unreconciled[attempts])) {
      scientific_status[i] <- if (duplicate) "duplicate_attempt" else if (conflict) "conflict" else "unresolved"
      status[complete] <- "unresolved_success"
    } else if (length(complete) == 1L) {
      selected[i] <- complete
      scientific_status[i] <- if (raw[[complete]]$tie) "tie" else "accepted"
      status[complete] <- "selected"
    } else if (any(result_count[attempts] > 0L) || length(group)) {
      outcomes <- unique(status[group])
      scientific_status[i] <- if (length(outcomes) == 1L &&
          outcomes %in% c("invalid", "refused", "errored", "cancelled")) outcomes else "unresolved"
    }
  }

  # Construct columns once; scalar replacement in a tibble copies the column
  # for each comparison on large cut reopens.
  positions <- which(!is.na(selected))
  selected_rows <- raw[selected[positions]]
  selected_field <- function(key, missing) {
    values <- rep(missing, n)
    values[positions] <- vapply(selected_rows, function(row) row[[key]] %||% missing, missing)
    values
  }
  scientific$status <- scientific_status
  scientific$attempt_id <- selected_field("attempt_id", NA_character_)
  scientific$winner_id <- selected_field("winner_id", NA_character_)
  scientific$winner_pos <- rep(NA_integer_, n)
  placed <- which(!is.na(scientific$winner_id))
  scientific$winner_pos[placed] <- 1L + as.integer(scientific$winner_id[placed] ==
    vapply(scientific$presented_order[placed], `[[`, "", 2L))
  for (name in c("confidence", "p_left", "p_right", "p_tie")) {
    scientific[[name]] <- selected_field(name, NA_real_)
  }
  reversed <- !vapply(schedule, function(pair) identical(pair$original_order, pair$presented_order),
                      logical(1L))
  scientific$p_first <- scientific$p_left
  scientific$p_second <- scientific$p_right
  scientific$p_first[reversed] <- scientific$p_right[reversed]
  scientific$p_second[reversed] <- scientific$p_left[reversed]

  keep <- which(scientific$status == "accepted")
  admitted <- links[link_index[selected[keep]]]
  model <- tibble::tibble(
    pair_uid = scientific$pair_uid[keep], trait_id = scientific$trait_id[keep],
    A_id = vapply(scientific$presented_order[keep], `[[`, "", 1L),
    B_id = vapply(scientific$presented_order[keep], `[[`, "", 2L),
    better_id = scientific$winner_id[keep], winner_pos = scientific$winner_pos[keep],
    attempt_id = scientific$attempt_id[keep],
    task_id = vapply(admitted, `[[`, "", "task_id"),
    request_uid = vapply(admitted, `[[`, "", "request_uid")
  )
  if (mode == "batch_native") {
    model$member_key <- vapply(admitted, `[[`, "", "member_key")
  }
  result_audit <- tibble::tibble(attempt_id = result_attempt_id, disposition = status, record = raw)
  list(scientific = scientific, model = model, result_audit = result_audit)
}
