#' Prepare and inspect a native comparative Batch locally
#'
#' @param spec A [pairwise_spec()] for RunSpec V3 with mode `"batch_native"`.
#'   On a compatible current managed backend, choose a model supported by the
#'   provider and use the requested native output mechanism. The backend
#'   validates the model, settings and feature support. Supply a criteria data
#'   frame or document, explicit `"native"` output, independent forced choices
#'   and an output cap. Cache defaults to `"off"`. On a supported explicit
#'   cache route, set `cache_policy = "explicit"` and add the semantic selectors
#'   using [pairwise_prompt()]. For Gemini named caches you can also choose
#'   a lifetime and a limit on saved-run creation attempts.
#'   For earlier reviewed builds, use `"gpt-6-luna"` or `"gpt-6.1-terra"` on OpenAI Responses with
#'   mechanism `"openai.responses.text.format"`, or `"claude-haiku-5-5"` or
#'   `"claude-sonnet-5-5"` on Anthropic Messages with mechanism
#'   `"anthropic.messages.output_config.format"`, or `"gemini-3.5-flash-lite"`
#'   or `"gemini-3.8-flash"` on Gemini Developer `"models.generate_content"`
#'   with mechanism `"gemini.generate_content.response_json_schema"`. Supply a
#'   criteria data frame or document, explicit `"native"` output,
#'   cache `"off"` and independent forced choices. With the shared study wheel
#'   use the `"pairwise_forced_choice"` preset or your own template and set an
#'   explicit output cap. Use a 2,048-token cap for
#'   offline preparation and the ordinary OpenAI route. The ordinary Anthropic
#'   pin accepts 1 to 2,048 output tokens and optional adaptive reasoning with
#'   effort `"low"`, `"medium"`, `"high"`, `"xhigh"` or `"max"`. Leave
#'   temperature, top-p and service tier unset. For Anthropic and Gemini, leave
#'   account scope unset, keep output ordered together, and omit
#'   `strict_capabilities` or set it to `FALSE`. Use default concurrency for Gemini.
#'   With the reviewed Gemini study build, set `effort` in
#'   [pairwise_generation()] to request explicit thinking. Flash-Lite supports
#'   `"minimal"`, `"low"`, `"medium"` and `"high"`. Flash supports `"low"`,
#'   `"medium"` and `"high"`. Omission leaves thinking unset. Explicit
#'   `"minimal"` on Flash-Lite or `"medium"` on Flash sends its reported default.
#' @param pairs The original scientific schedule in the same order and form
#'   passed to [write_pairwise_pairs()] for the spec's pair source.
#' @param run_id Exact character ID for the original JudgmentLLM run.
#' @param store Writable project folder in an existing parent. A compatible backend keeps the original run in private local storage.
#' @param reference The `reference` returned by the original
#'   `prepare_pairwise_batch()`. Save it with the R schedule outside the store.
#' @param executable Installed console path for [pairwisellm_backend()].
#' @param max_job_requests,max_job_input_bytes Optional positive whole-number
#'   targets per physical job. The study backend applies the sealed provider,
#'   byte and queue limits and reports effective limits in `data`.
#' @param queue_input_tokens,queue_utilization_percent Optional OpenAI model
#'   queue limit and the share (1 to 100 percent) to use for planning.
#' @param automatic_retry Opt in to verified automatic retries on the saved
#'   ordinary managed native Batch run. Defaults to `FALSE`.
#' @param batch_capacity Optional list with `basis` (`"total"` or
#'   `"available"`) and positive whole-number `amount`. Messages uses
#'   physical requests. Responses and Gemini use estimated input tokens.
#'   Use the total limit or the available allowance for this saved run.
#'   Omit the list to rely on provider acceptance. Requires managed native
#'   Batch on a supported backend. Use one queue allowance.
#' @param progress Show Batch preparation and verification progress.
#'   The default `NULL` shows progress in interactive sessions. Use `TRUE`
#'   to request progress in scripts or `FALSE` for quiet operation.
#' @param original_job_offset Optional study Batch job ordinal for the next
#'   status page. Use the cursor from the previous response's capacity summary.
#' @param backend_pin Omit to use the current verified backend for new managed
#'   Batch runs. Saved runs keep their original backend.
#'   For earlier routes, use `"openai_comparative_ordinary"` to prepare a
#'   single-shard Linux OpenAI Responses run for `"gpt-6-luna"` or
#'   `"gpt-6.1-terra"`. Use `"anthropic_comparative_ordinary"` for one
#'   Anthropic Messages shard with 1 to 27 comparisons. JudgmentLLM limits the
#'   original Anthropic create request to 100,000 bytes. When omitted for
#'   Anthropic, the installed fingerprint selects a reviewed ordinary console.
#'   Use `"gemini_comparative_batch_ordinary"` for a configured Gemini
#'   Developer job of 1 to 16 comparisons on Linux. The earlier #244 build
#'   can still prepare with thinking omitted. Submission requires the
#'   reviewed study build with the preparation proof. Use `"default"`
#'   explicitly for the earlier offline preparation path. Use
#'   `"gemini_comparative_batch_stream"` to opt in to the configured V19 File
#'   workflow on the reviewed JudgmentLLM #256 wheel. It admits an 8 MiB
#'   result File with 512 KiB per JSONL frame. The limits remain 16 members
#'   and 16 MiB of input for one job.
#'   Use `"openai_comparative_original_waves"` for ordinary OpenAI Responses
#'   with full capture, the same 2,048-token cap, a criteria data frame or
#'   document, and the `"pairwise_forced_choice"` preset or a template file.
#'   JudgmentLLM seals one or more original jobs from the scheduled requests.
#'   Use `"openai_comparative_wave_wait"` for the same preparation with
#'   optional advancement during a bounded wait in [collect_pairwise_batch()].
#'   Use `"openai_comparative_expanded_waves"` with JudgmentLLM #274 for the
#'   bounded OpenAI Responses envelope on Linux. JudgmentLLM partitions the
#'   original requests into jobs of up to 512 requests or 32 MiB each.
#'   Use `"anthropic_comparative_retry_wait_274"` to use the same wheel for
#'   the Anthropic Messages timed retry workflow on Linux.
#'   Use `"openai_comparative_retry_wait"` with JudgmentLLM #272 on Linux
#'   to wait for an already registered multi-job OpenAI Responses retry.
#'   Use `"openai_comparative_portable_retry"` with JudgmentLLM #265 for
#'   partitioned retries with large explicit selections.
#'   Use `"openai_comparative_partitioned_retry"` for JudgmentLLM #263,
#'   which can partition an eligible retry selection into several jobs.
#'   Use `"openai_comparative_wave_retry"` with the reviewed JudgmentLLM #251
#'   wheel for the same workflow with [retry_pairwise_batch()]. Use
#'   `"anthropic_comparative_expiration_retry"` with JudgmentLLM #262 for
#'   explicit retry across settled Anthropic Messages original jobs. It uses
#'   the expanded original-wave envelope and the single-job proof for pilot
#'   runs. The #255 wheel remains supported for single-job expiration retry.
#'   On Pop!_OS, use `"anthropic_comparative_retry_wait"` with JudgmentLLM
#'   #273 to continue a registered multi-job retry with
#'   [retry_pairwise_batch()] and `wait_seconds`.
#'   Use `"anthropic_comparative_wave_wait"` with JudgmentLLM #266 for
#'   verified original-wave advancement after submission in
#'   [collect_pairwise_batch()]. It also supports portable partitioned retries.
#'   Use `"anthropic_comparative_portable_retry"` with JudgmentLLM #265 for
#'   partitioned retries with large explicit selections.
#'   Use `"anthropic_comparative_partitioned_retry"` with JudgmentLLM #264
#'   and full capture to allow a single eligible selection to span several
#'   follow-up jobs. Each job requires an explicit [retry_pairwise_batch()] call.
#'   Use `"anthropic_comparative_large_input_waves"` with JudgmentLLM #276 for
#'   full-capture Anthropic Messages original jobs of up to 512 requests or
#'   32 MiB of encoded create input. This role supports original receipts and
#'   original result cuts. To opt into explicit untimed expiration retry
#'   and cumulative cuts on this envelope, prepare with
#'   `"anthropic_comparative_large_input_retry"` and the same reviewed wheel.
#'   For full-capture original waves on earlier builds,
#'   use `"anthropic_comparative_expanded_waves"` with JudgmentLLM #259 or
#'   `"anthropic_comparative_original_waves"` with #258. When the pin is
#'   omitted, preparation recognizes these consoles by installed identity.
#'   #259 partitions at 512 comparisons or 4 MiB of encoded input per job.
#'   #258 partitions at 27 comparisons or 100,000 encoded bytes per job.
#'   Both allow up to 32 original jobs and one outstanding job per run.
#'   The byte limit can reduce the number of comparisons per job and per run.
#'   Expanded #259 partitions use wave receipts even when there is only one job.
#'   Per-job collection verifies records up to 64 KiB and a result source up
#'   to 32 MiB for expanded seals or 1,769,472 bytes for pilot seals.
#' @return A list with the versioned `reference`, the backend's `run_status`
#'   and local Batch status `data`, and the verified occurrence `crosswalk`.
#'   The reference includes the store, run ID, executable manifest seal and
#'   the SHA-256 commitments for the original schedule and crosswalk.
#'
#'   Managed preparation and local status can report advisory storage in
#'   `data$storage_estimate`. A forecast shortage during preparation is
#'   informational. If a write fails, free space at the reported location
#'   and continue with the original saved Batch reference.
#'   On supported Gemini Developer runs, `data$gemini_cache_usage` may report
#'   a separate named-cache resource ledger. An unresolved creation may have
#'   incurred a charge. Keep the original saved run for recovery.
#' @details For the shared study wheel, see the editable
#'   `system.file("examples", "study-handoff", "native-batch.R", package = "pairwiseLLM")`
#'   script. Use [make_pairwise_batch_schedule()] for a fixed study with
#'   repetitions and reversed presentations. Use the normally configured
#'   provider key for ordinary submission and eligible continuation.
#'   Choose a writable project folder. An unsupported managed location raises
#'   `pairwisellm_managed_storage_unsupported` with the backend's storage advice.
#'
#'   For an editable Anthropic comparative example, open
#'   `system.file("examples", "anthropic-comparative", "README.md", package = "pairwiseLLM")`.
#'   Its R script covers preparation, collection, recovery and reporting.
#'
#'   Preparation invokes the installed CLI's offline Batch prepare
#'   once and publishes `pairwise-batch.json` in the new store after verifying
#'   its seal and all scheduled members through the public file-backed crosswalk.
#'   The preparation binds the exact criteria and template files supplied in
#'   the spec. Keep both files unchanged at their original paths for ordinary
#'   submission and collection. Local status, Anthropic receipt recovery, and
#'   named-cut import can use sealed evidence without those source files.
#'   OpenAI Responses and ordinary Anthropic Messages retain the original
#'   RunSpec in the private store for JudgmentLLM to verify.
#'   If interrupted, retain the store and inspect the supplied run ID with the
#'   installed CLI's plain local Batch status.
#'
#'   The historical configured Gemini role prepares a V16 execution intent
#'   offline and saves the original config for later controls. The earlier
#'   streamed role uses V19. Keep the source files in place. Gemini seals
#'   prepared for offline inspection retain that scope.
#'   See [submit_pairwise_batch()] and [collect_pairwise_batch()] for the
#'   ordinary Luna, Terra, Haiku and Sonnet study routes and receipt-backed collection.
#'   For partitioned OpenAI Responses and Anthropic Messages,
#'   `data$original_jobs` lists the sealed jobs in order. A durable create receipt can appear there before local
#'   projection increments `data$batch$accepted_jobs`. On the managed study
#'   backend, advance eligible originals with a bounded
#'   [collect_pairwise_batch()] call and `advance_waves = TRUE`. Compatible
#'   historical waves also support advancement with [resume_pairwise_batch()].
#'   Ordinary preparation and subsequent status on its saved reference
#'   verify the selected console's installed build fingerprint.
#'
#'   In a fresh R session, status uses the run ID and seal from the original R
#'   reference. The store receipt, sealed preparation and
#'   `data$source_manifest_sha256` from the local status response must match
#'   that reference. Status verifies the initial mapping against the reference
#'   and can also return linked committed retry attempts. The backend can report `"submitted"`
#'   for a local seal. Use `data$batch$accepted_jobs` to distinguish remote
#'   acceptance. At preparation this count is zero.
#'
#'   Pass the retained reference's run ID, store and manifest seal with the
#'   original R schedule to [import_pairwise_batch_results()]. Preparation and
#'   status use offline public CLI commands and provide evidence of local
#'   preparation only.
#' @seealso [write_pairwise_pairs()], [import_pairwise_batch_results()]
#' @family installed backend
#' @export
prepare_pairwise_batch <- function(spec, pairs, run_id = NULL, store = NULL, executable = NULL,
                                   backend_pin = c("default", "openai_comparative_ordinary",
                                                   "anthropic_comparative_ordinary", "gemini_comparative_batch_ordinary",
                                                   "openai_comparative_original_waves", "openai_comparative_wave_wait",
                                                   "openai_comparative_wave_retry", "openai_comparative_partitioned_retry",
                                                   "openai_comparative_portable_retry", "openai_comparative_retry_wait",
                                                   "openai_comparative_expanded_waves",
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
                                                   "gemini_comparative_batch_stream", "comparative_study_batch"),
                                   max_job_requests = NULL, max_job_input_bytes = NULL,
                                   queue_input_tokens = NULL, queue_utilization_percent = NULL,
                                   progress = NULL, batch_capacity = NULL, automatic_retry = FALSE) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  automatic_retry <- pairwise_value(automatic_retry, "logical", "automatic_retry")
  if (!is.null(progress)) progress <- pairwise_value(progress, "logical", "progress")
  progress_report <- pairwise_operation_progress(progress, "Batch")
  if (!is.null(progress_report)) progress_report("Checking the local preparation")
  automatic <- missing(backend_pin)
  role <- match.arg(backend_pin)
  waves <- role %in% pairwise_openai_wave_roles
  openai <- identical(role, "openai_comparative_ordinary") || waves
  gemini_stream <- identical(role, pairwise_gemini_stream_role)
  gemini <- gemini_stream || identical(role, "gemini_comparative_batch_ordinary")
  wire <- pairwise_spec_wire(spec)
  named <- !is.null(store)
  location <- pairwise_study_location(store, NULL, run_id, mode = "batch")
  run_id <- location$run_id
  store <- location$store
  project <- pairwise_project_location(store, executable, TRUE,
    allow_new = automatic || identical(role, pairwise_study_batch_role),
    require_managed = identical(role, pairwise_study_batch_role), batch = TRUE)
  fresh_project <- !is.null(project$selection)
  authored_wire <- wire
  admitted <- project$location$admitted_run_id
  if (!is.null(admitted)) {
    if (!is.null(location$explicit_id) && !identical(location$explicit_id, admitted)) {
      pairwise_config_error("run_id", "use the identifier recorded in the original Batch reservation")
    }
    run_id <- admitted
  }
  if (!is.null(project) && !fresh_project) store <- project$location$workspace
  if (!fresh_project && (named || !is.null(project))) {
    lock <- pairwise_preparation_lock(store)
    on.exit(filelock::unlock(lock), add = TRUE)
  }
  if (!is.null(project) && !fresh_project) wire <- pairwise_snapshot_project_sources(wire, store,
    retain = !file.exists(file.path(store, "pairwise-batch-study.json")))
  schedule <- pairwise_batch_schedule(pairs)
  options <- list(schedule, role, max_job_requests, max_job_input_bytes,
                  queue_input_tokens, queue_utilization_percent, batch_capacity, automatic_retry)
  fingerprint <- pairwise_study_fingerprint(wire, options)
  proof <- file.path(store, "pairwise-batch-study.json")
  reused_storage <- !is.null(project) && !fresh_project && !isTRUE(project$existing_only) &&
    pairwise_recover_unstarted_batch(store, project$backend)
  if (!fresh_project && dir.exists(store) && !reused_storage) {
    pairwise_match_study(proof, fingerprint)
    ref <- if (!is.null(project) && !isTRUE(project$existing_only) &&
               !file.exists(file.path(store, "pairwise-batch.json"))) {
      pairwise_recover_study_batch(store, executable, restart_preparation = TRUE)
    } else pairwise_verify_native_batch_reference(store, executable)
    if (!is.null(location$explicit_id) && !identical(ref$run_id, location$explicit_id)) {
      pairwise_config_error("run_id", "use the saved original run identifier")
    }
    pairwise_publish_project(project, store, ref$run_id)
    return(pairwise_batch_status(ref, executable = executable))
  }
  pin <- read_backend_pin()
  study <- identical(role, pairwise_study_batch_role)
  if (automatic || study) {
    study_backend <- pairwise_study_batch_backend(executable, pin, probe = !study, preparing = TRUE)
    study <- !is.null(study_backend)
  }
  features <- if (study) pairwise_ordinary_backend_features(study_backend$backend)
  ordinary <- "ordinary-native-batch" %in% features
  if (automatic_retry) {
    if (!study || is.null(study_backend$backend$managed) ||
        !pairwise_managed_retry_capable(study_backend$backend)) {
      pairwise_config_error("automatic_retry", "use a retry-capable ordinary managed native Batch backend")
    }
    wire$execution$automatic_retry <- TRUE
  }

  job_options <- list(max_job_requests = max_job_requests, max_job_input_bytes = max_job_input_bytes,
    queue_input_tokens = queue_input_tokens, queue_utilization_percent = queue_utilization_percent)
  job_options <- Filter(Negate(is.null), job_options)
  if (length(job_options) && !study) {
    pairwise_config_error("max_job_requests", "job overrides require the study Batch backend")
  }
  study_args <- if (study) pairwise_study_batch_options(job_options, wire$provider)
  checked <- if (!study && automatic && identical(wire$provider, "anthropic")) {
    pairwise_check_anthropic_batch_backend(executable, pin, allow_legacy_preparation = TRUE)
  }
  anthropic_retry <- identical(role, "anthropic_comparative_expiration_retry")
  if (anthropic_retry) {
    roles <- setdiff(pairwise_anthropic_retry_roles, pairwise_anthropic_large_retry_role)
    checked <- pairwise_check_anthropic_batch_backend(executable, pin, role = roles)
  }
  anthropic_wave_role <- if (role %in% names(pairwise_anthropic_wave_requests)) role else
    pairwise_anthropic_wave_role(checked$pin, pin)
  anthropic_waves <- !is.null(anthropic_wave_role)
  anthropic <- anthropic_waves || anthropic_retry ||
    identical(role, "anthropic_comparative_ordinary") || !is.null(checked$pin)
  explicit <- identical(wire$execution$cache_policy, "explicit")
  ordinary_cache <- ordinary && pairwise_ordinary_cache_feature(wire$provider, "batch") %in% features
  if (!is.null(batch_capacity)) {
    if (!study || is.null(study_backend$backend$managed) ||
        (explicit && !ordinary_cache) ||
        !is.null(queue_input_tokens) || !is.null(queue_utilization_percent)) {
      pairwise_config_error("batch_capacity", "use a supported managed native Batch route and omit the separate queue options")
    }
    if (!is.list(batch_capacity) || length(batch_capacity) != 2L ||
        !setequal(names(batch_capacity), c("basis", "amount")) ||
        !pairwise_string(batch_capacity$basis) ||
        !batch_capacity$basis %in% c("total", "available") ||
        !pairwise_batch_count(batch_capacity$amount) ||
        batch_capacity$amount < 1 || batch_capacity$amount > 2^53 - 1) {
      pairwise_config_error("batch_capacity", "supply basis 'total' or 'available' and a positive whole-number amount")
    }
    wire$execution$batch_capacity <- batch_capacity
  }
  if (explicit && !ordinary_cache && (!study ||
      !identical(study_backend$pin, pin[[pairwise_managed_backend_role]]))) {
    pairwise_config_error("spec", "explicit caching requires the verified managed Batch backend for offline preparation")
  }
  if (explicit && ordinary && !ordinary_cache) {
    pairwise_config_error("spec", "the installed backend does not support explicit caching on this native Batch route")
  }
  route <- pairwise_native_batch_check_spec(wire, anthropic || (study && wire$provider == "anthropic"),
    gemini || (study && wire$provider == "gemini"), study = study, ordinary = ordinary)
  if (waves && (!identical(wire$capture %||% "full", "full") ||
                (is.null(wire$prompt$file) &&
                 !identical(wire$prompt$preset, "pairwise_forced_choice")))) {
    pairwise_config_error("spec", "use full capture and a forced-choice preset or template file")
  }
  full <- identical(wire$capture %||% "full", "full")
  if (study && !full && is.null(study_backend$backend$managed)) {
    pairwise_config_error("spec", "use full capture for study Batch")
  }
  if (anthropic_waves && !identical(anthropic_wave_role, pairwise_anthropic_wave_retry_role) && !full) {
    pairwise_config_error("spec", "use full capture for Anthropic Messages original waves")
  }
  run_id <- pairwise_value(run_id, "id", "run_id")
  bytes <- pairwise_batch_schedule_bytes(schedule)
  if (!length(schedule) || !identical(pairwise_batch_read_bytes(wire$pairs, length(bytes), archive = FALSE),
                                      bytes)) {
    pairwise_config_error("pairs", "supply the exact schedule written to the spec's pair source")
  }

  backend <- if (study) study_backend$backend else if (gemini) {
    if (!identical(wire$provider, "gemini") || length(schedule) > 16L ||
        !identical(Sys.info()[["sysname"]], "Linux")) {
      pairwise_config_error("spec", "use Linux Gemini Developer Batch with 1 to 16 comparisons")
    }
    roles <- if (gemini_stream) pairwise_gemini_stream_role else
      pairwise_gemini_batch_roles(legacy = is.null(wire$generation[["reasoning"]]))
    checked <- pairwise_check_gemini_batch_identity(executable, pin, roles)
    checked$backend
  } else if (openai) {
    pairwise_require_ordinary_batch(list(kind = route$kind))
    if (!wire$model %in% pairwise_ordinary_batch_models) {
      pairwise_config_error("spec",
        "use gpt-6-luna or gpt-6.1-terra on OpenAI Responses for ordinary comparative Batch")
    }
    pairwise_check_ordinary_batch_backend(executable, pin, role)
  } else if (anthropic) {
    limit <- if (anthropic_waves && full) {
      pairwise_anthropic_max_jobs * pairwise_anthropic_wave_requests[[anthropic_wave_role]]
    } else 27L
    if (!identical(wire$provider, "anthropic") || !length(schedule) || length(schedule) > limit) {
      pairwise_config_error("spec", sprintf("use Anthropic Messages with 1 to %d scheduled comparisons", limit))
    }
    checked <- checked %||% pairwise_check_anthropic_batch_backend(executable, pin, role = anthropic_wave_role)
    checked$backend
  } else if (!is.null(checked)) {
    checked$backend
  } else {
    pairwisellm_backend(executable)
  }
  if (fresh_project) {
    project <- pairwise_reserve_validated_batch(project, wire, run_id, study_args, bytes)
    store <- project$location$workspace
    lock <- pairwise_preparation_lock(store)
    on.exit(filelock::unlock(lock), add = TRUE)
    if (file.exists(store)) pairwise_config_error("store", "the original is already being prepared; reopen the same project")
    execution <- wire$execution
    wire <- pairwise_snapshot_project_sources(authored_wire, store)
    fingerprint <- pairwise_study_fingerprint(wire, options)
    wire$execution <- execution
    if (!identical(pairwise_batch_read_bytes(wire$pairs, length(bytes), archive = FALSE), bytes)) {
      pairwise_config_error("pairs", "the authored schedule changed; inspect the saved reservation")
    }
  }
  materials <- pairwise_native_batch_source_commitments(wire, waves = waves || study)
  store <- pairwise_path(store, "store")
  if (!reused_storage) {
    if (is.null(project)) {
      if (!is.null(backend$managed)) pairwise_managed_upgrade()
      pairwise_claim_ordinary_stage(store, backend)
    } else if (isTRUE(project$existing_only) ||
               !dir.create(pairwise_os_path(store), mode = "0700", showWarnings = FALSE)) {
      pairwise_config_error("store", "reopen the original or supply a new directory in an existing parent")
    }
  }
  store <- pairwise_base_dir(store)
  if (!is.null(backend$managed) && !reused_storage) pairwise_initialize_managed_store(backend, store)
  retained <- file.path(store, "pairwise-batch-pairs.jsonl")
  if (!file.copy(wire$pairs, retained)) pairwise_native_batch_error("the saved authored schedule")
  if (wire$provider == "openai" || anthropic || gemini || study) {
    config <- file.path(store, "pairwise-batch-config.json")
  } else {
    config_dir <- pairwise_tempdir()
    on.exit(unlink(config_dir, recursive = TRUE), add = TRUE)
    config <- file.path(config_dir, "batch.json")
  }
  write_pairwise_wire(wire, config)
  receipt <- list(fingerprint = fingerprint)
  if (study && !is.null(backend$managed)) {
    receipt <- c(receipt, list(run_id = run_id, store = store, kind = route$kind,
      backend_payload_sha256 = backend$managed$package_payload_sha256,
      configuration_sha256 = judgment_hash(config),
      prepare_options = unname(as.list(study_args))))
  }
  write_pairwise_wire(receipt, file.path(store, "pairwise-batch-study.json"))
  if (waves || study) materials$configuration <- pairwise_native_batch_file_commitment(config, "configuration")
  args <- c(paste0("--run=", run_id), paste0("--store=", store), "--json")
  prepare_args <- c(args, paste0("--config=", config))
  if (!study && wire$provider == "gemini") {
    prepare_args <- c(prepare_args, "--enable-remote",
                      if (gemini_stream) "--gemini-stream-result-file")
  }
  if (anthropic_waves && interactive()) message("Anthropic Batch: preparing the original job partition.")
  prepared <- if (study) {
    if (!is.null(progress_report)) progress_report("Preparing the original jobs locally")
    pairwise_study_batch_prepare(backend, c(prepare_args, study_args), run_id, progress,
                                 length(schedule), progress_report)
  } else pairwise_batch_query(backend, c("batch", "prepare"), prepare_args,
                              run_id, pairwise_native_batch_error)
  directory <- pairwise_native_batch_directory(prepared, store)
  source <- pairwise_batch_source_manifest(directory, run_id)
  manifest <- source$manifest
  pairwise_verify_native_batch_manifest(manifest, route$kind, materials, waves = waves,
    gemini_stream = gemini_stream, study = study)
  if (openai && !study) pairwise_verify_ordinary_batch_route(manifest, waves = waves)
  if (anthropic && !study) pairwise_verify_anthropic_batch_scope(manifest, anthropic_wave_role)
  if (gemini && !study) pairwise_verify_gemini_batch_scope(manifest)
  pairwise_verify_native_batch_status(prepared, manifest)
  if (!identical(prepared$data[["source_manifest_sha256"]], source$sha256) ||
      !identical(manifest$execution$cache_policy, wire$execution$cache_policy) ||
      !identical(manifest$generation$model, wire$model) ||
      (gemini && !pairwise_batch_json_same(manifest$generation$settings, wire$generation)) ||
      !identical(prepared$data$batch$jobs, manifest$batch_shard_count) ||
      !identical(prepared$data$batch$accepted_jobs, 0L) ||
      !identical(prepared$data$batch$missing_members, length(schedule)) ||
      !identical(prepared$data$batch$unresolved_operations, 0L)) {
    pairwise_native_batch_error("the initial local preparation")
  }
  schedule_sha <- pairwise_batch_verify_schedule(manifest, schedule)
  if (!is.null(progress_report)) progress_report("Verifying the original schedule and crosswalk")
  crosswalk <- pairwise_batch_file_crosswalk(backend, args, run_id, directory, source$sha256,
    error = pairwise_native_batch_error,
    timeout = if (!is.null(backend$managed)) Inf else if (study) {
      pairwise_study_local_timeout(manifest$batch_member_count)
    } else 30,
    on_progress = progress_report)
  links <- pairwise_batch_links(crosswalk, schedule, backend$schemas$batch_crosswalk, source$sha256)
  if (length(links) != length(schedule)) pairwise_native_batch_error("the initial crosswalk")
  if (study) pairwise_verify_study_jobs(prepared, manifest, links)
  else pairwise_verify_original_jobs(prepared, manifest, links)
  ref <- list(kind = route$kind, schema_version = 1L,
              backend = if (study) study_backend$pin else if (anthropic || gemini) checked$pin else if (openai) pin[[role]] else pin$backend,
              run_id = run_id, store = store,
              source_manifest_sha256 = source$sha256, schedule_sha256 = schedule_sha,
              crosswalk_sha256 = pairwise_native_batch_initial_sha(crosswalk, manifest, schedule_sha))
  if (anthropic_waves && !is.null(manifest[["ordinary_partition"]])) {
    ref$original_shards <- lapply(prepared$data$original_jobs, `[[`, "shard_id")
  }
  pairwise_write_file(file.path(store, "pairwise-batch.json"), function(con) {
    writeBin(charToRaw(pairwise_jsonl_line(ref)), con)
  })
  pairwise_publish_project(project, store, run_id)
  if (anthropic_waves && interactive()) pairwise_anthropic_wave_progress(prepared$data)
  pairwise_storage_advisory(prepared$data$storage_estimate)
  if (!is.null(progress_report)) progress_report("Verified Batch preparation saved")
  list(reference = ref, run_status = prepared$run_status, data = prepared$data,
       crosswalk = links)
}

#' @rdname prepare_pairwise_batch
#' @export
pairwise_batch_status <- function(reference, executable = NULL, original_job_offset = NULL) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  ref <- pairwise_verify_native_batch_reference(reference, executable)
  pin <- read_backend_pin()
  if (pairwise_is_study_batch(ref, pin)) {
    status <- pairwise_study_batch_target(ref, pairwise_study_batch_backend(executable, pin, ref = ref)$backend,
      original_job_offset)$status
    if (interactive()) pairwise_report_unresolved_gemini_cache(status$data$gemini_cache_usage)
    if (interactive() && !is.null(status$data$original_progress)) {
      jobs <- status$data$original_progress
      message(sprintf("Batch originals: %d prepared, %d accepted, %d unsubmitted, %d uncertain.",
                      jobs$prepared, jobs$accepted, jobs$unsubmitted, jobs$uncertain))
      message(sprintf("%d observed processing, %d observed terminal, %d accepted awaiting provider status.",
                      jobs$observed_processing, jobs$observed_terminal, jobs$accepted_without_status))
      message(sprintf("%d physical attempts lack a local result.", status$data$batch$missing_members))
      if (isTRUE(status$data$batch$accepted_collection_pending)) {
        message("Accepted jobs still have results to collect locally.")
      }
      if (jobs$previously_capacity_deferred > 0L) {
        message(sprintf("%d originals remain unsubmitted after a recorded local capacity deferral.",
                        jobs$previously_capacity_deferred))
      }
      capacity <- status$data$processing_capacity
      if (!is.null(capacity)) message(sprintf(
        "Configured %s allowance: %s %s. Known local reservations: %s. Known local remaining: %s.",
        capacity$basis, capacity$amount, gsub("_", " ", capacity$unit),
        capacity$known_reserved %||% "unavailable", capacity$known_remaining %||% "unavailable"))
      if (isTRUE(status$data$batch$local_stop) && isTRUE(status$data$executor_active)) {
        message("The active executor is settling work admitted before local stop.")
      }
      cancel <- status$data$batch$managed_cancellation
      if (!is.null(cancel)) {
        message(sprintf("Provider cancel acknowledged for %d job(s). %d request(s) remain unresolved.",
                        cancel$acknowledged, cancel$unresolved))
      }
      if (length(status$data$provider_pressure)) {
        message("A rate-limit response was recorded for an unresolved provider operation. Acceptance remains uncertain.")
      }
      if (jobs$uncertain > 0L) {
        message("Keep this saved run and collect accepted jobs. Reconcile the uncertain operation before submitting replacement work.")
      } else if (isTRUE(status$data$batch$local_stop)) {
        message("Local scheduling stopped. Collect the original jobs to recover available results.")
      } else if (jobs$unsubmitted > 0L) {
        message("Use collect_pairwise_batch() with wait_seconds and advance_waves = TRUE on this saved run to advance when capacity is available.")
      }
      return(invisible(status))
    }
    return(status)
  }
  if (!is.null(original_job_offset)) pairwise_config_error("original_job_offset", "use a study Batch reference")
  openai_role <- pairwise_openai_batch_role(ref, pin)
  timed_backend <- FALSE
  backend <- if (identical(ref$backend, pin[[openai_role]])) {
    pairwise_check_ordinary_batch_backend(executable, pin, openai_role)
  } else if (pairwise_is_ordinary_gemini_batch(ref, pin)) {
    pairwise_check_gemini_batch_backend(executable, pin, ref)$backend
  } else if (pairwise_is_ordinary_anthropic_batch(ref, pin)) {
    roles <- pairwise_anthropic_batch_roles(pin, ref, "anthropic_comparative_ordinary",
      allow_large_retry_wait = TRUE)
    checked <- pairwise_check_anthropic_batch_backend(executable, pin, ref, role = roles)
    timed_backend <- identical(checked$pin, pin[[pairwise_anthropic_large_retry_wait_role]])
    checked$backend
  } else {
    pairwisellm_backend(executable)
  }
  target <- pairwise_native_batch_target(ref, backend)
  if (timed_backend) pairwise_require_registered_large_retry(target, "reference")
  target$status
}

#' @rdname prepare_pairwise_batch
#' @details Call `stop_pairwise_batch()` in a second R session to irreversibly
#'   stop local scheduling. The stop needs no provider credential and sends no
#'   provider request. Work admitted before the stop can still settle.
#'   Ctrl+C or a timeout interrupts the current call without itself recording
#'   a durable stop. Inspect the original saved reference to see what committed.
#'
#'   `cancel_pairwise_batch()` uses the original credential to explicitly request
#'   provider cancellation of verified accepted jobs on managed OpenAI Responses
#'   and Anthropic Messages native Batch. Saving a valid cancellation snapshot
#'   durably stops local scheduling. A busy executor or unsupported route
#'   refuses the request without queuing it. For a busy run, stop locally and
#'   wait for the executor to drain before requesting cancellation. Gemini
#'   Developer Batch supports local stop and original collection. Its remote
#'   cancellation is unavailable.
#'
#'   `data$cancel_pass` reports this invocation's checked set of targets.
#'
#'   - `selected` counts the jobs in the snapshot, up to 128.
#'     `additional_eligible` is true if another eligible job was detected beyond
#'     the snapshot. A false value still allows selected targets to be unfinished.
#'   - `unattempted` counts selected jobs for which no cancellation was sent
#'     before the budget ended, including jobs whose status was already checked.
#'     `read_failed` counts jobs whose provider status could not be verified.
#'     `refused_before_forward` counts jobs with a checked refusal before any
#'     cancellation send. `budget_exhausted` reports that the invocation reached
#'     its execution budget during the pass.
#'   - `skipped_terminal` and `skipped_cancel_pending` count jobs already observed
#'     as terminal or already being cancelled, respectively.
#'   - `acknowledged` counts jobs whose cancellation request the provider acknowledged.
#'     Check the job's later status to establish its terminal outcome.
#'     `unknown` counts requests with unverified outcomes after possible sends.
#'     These unresolved intents are never resent.
#'
#'   A fresh explicit cancellation can address jobs left untouched, status
#'   reads that failed, or newly verified eligible jobs. Collection can recover
#'   late successful results from the original accepted jobs.
#'   See [collect_pairwise_batch()] to publish and reopen a named cut.
#' @export
stop_pairwise_batch <- function(reference, executable = NULL) {
  pairwise_batch_execution_control(reference, executable, "stop")
}

#' @rdname prepare_pairwise_batch
#' @param timeout Optional elapsed cancellation deadline in seconds.
#' @export
cancel_pairwise_batch <- function(reference, executable = NULL, timeout = NULL, progress = NULL) {
  pairwise_batch_execution_control(reference, executable, "cancel", timeout, progress)
}

pairwise_verify_native_batch_reference <- function(reference, executable = NULL, deadline = NULL) {
  if (pairwise_string(reference)) {
    path <- pairwise_path(reference, "reference")
    if (basename(path) == "pairwise-batch.json") path <- dirname(path)
    project <- tryCatch(pairwise_project_location(path, executable, deadline = deadline),
                        pairwisellm_project_storage_error = identity)
    if (inherits(project, "pairwisellm_project_storage_error")) {
      if (identical(project$code, "project_authority_unavailable")) {
        direct <- pairwise_read_independent_batch_ref(path)
        if (!is.null(direct)) return(direct)
      }
      stop(project)
    }
    if (!is.null(project)) path <- project$location$workspace
    if (!dir.exists(pairwise_os_path(path))) {
      stop(errorCondition(
        paste("Could not open the original preparation reference at this location.",
              "Reopen the Batch preparation in its original local directory."),
        class = "pairwisellm_unverified_native_batch"
      ))
    }
    store <- pairwise_base_dir(path)
    if (!file.exists(file.path(store, "pairwise-batch.json")) &&
        file.exists(file.path(store, "pairwise-batch-study.json"))) {
      return(pairwise_recover_study_batch(store, executable, deadline))
    }
    return(pairwise_read_native_batch_ref(store))
  }
  ref <- reference
  if (!is.list(ref) || !backend_json_object(ref) || !pairwise_string(ref[["store"]])) {
    pairwise_native_batch_error("the original preparation reference")
  }
  if (!identical(ref, pairwise_verify_native_batch_reference(ref$store, executable, deadline))) {
    pairwise_native_batch_error("the store receipt against the original preparation reference")
  }
  ref
}

pairwise_read_independent_batch_ref <- function(path) {
  if (!dir.exists(pairwise_os_path(path))) return(NULL)
  store <- tryCatch(pairwise_base_dir(path), pairwisellm_invalid_spec = function(e) NULL)
  if (is.null(store)) return(NULL)
  markers <- list.files(pairwise_os_path(store), pattern = "^[.]judgmentllm-project-",
                        all.files = TRUE)
  catalogs <- file.path(store, c("authority.sqlite3", "registry.sqlite3"))
  if (length(markers) || !any(vapply(catalogs, function(file) {
    isTRUE(backend_file_type(file) == "file")
  }, logical(1L)))) return(NULL)

  ref <- tryCatch(pairwise_read_native_batch_ref(store),
                  pairwisellm_unverified_native_batch = function(e) NULL)
  if (is.null(ref)) return(NULL)

  # A receipt produced with project storage can still depend on that registry.
  pins <- read_backend_pin()
  project_roles <- startsWith(names(pins), "managed_project_storage_")
  managed_project <- any(vapply(pins[project_roles], function(pin) {
    identical(pin$package_payload_sha256, ref$backend$package_payload_sha256)
  }, logical(1L)))
  if (!managed_project) ref
}

pairwise_native_batch_args <- function(ref) {
  c(paste0("--run=", ref$run_id), paste0("--store=", ref$store), "--json")
}

pairwise_native_batch_target <- function(ref, backend) {
  args <- pairwise_native_batch_args(ref)
  status <- pairwise_batch_query(backend, c("batch", "status"), args, ref$run_id,
                                 pairwise_native_batch_error)
  if (!identical(status$data[["source_manifest_sha256"]], ref$source_manifest_sha256)) {
    pairwise_native_batch_error("the preparation seal in the status response")
  }
  directory <- pairwise_native_batch_directory(status, ref$store)
  source <- pairwise_batch_source_manifest(directory, ref$run_id, ref$source_manifest_sha256)
  pin <- read_backend_pin()
  waves <- pairwise_openai_waves_reference(ref, pin)
  pairwise_verify_native_batch_manifest(source$manifest, ref$kind, waves = waves,
    gemini_stream = pairwise_is_streamed_gemini_batch(ref, pin))
  if (waves) pairwise_verify_ordinary_batch_route(source$manifest, waves = TRUE)
  anthropic_wave_role <- pairwise_anthropic_reference_wave_role(ref, pin)
  if (!is.null(anthropic_wave_role)) {
    pairwise_verify_anthropic_batch_scope(source$manifest, anthropic_wave_role)
  }
  pairwise_verify_native_batch_status(status, source$manifest)
  crosswalk <- pairwise_batch_file_crosswalk(backend, args, ref$run_id, directory,
                                             ref$source_manifest_sha256,
                                             error = pairwise_native_batch_error)
  links <- pairwise_batch_links(crosswalk, NULL, backend$schemas$batch_crosswalk,
    ref$source_manifest_sha256, function() pairwise_native_batch_error("the sealed schedule and crosswalk"))
  if (status$data$batch$jobs > length(unique(vapply(links, `[[`, "", "shard_id")))) {
    pairwise_native_batch_error("the local Batch status")
  }
  pairwise_verify_native_batch_crosswalk(crosswalk, source$manifest, ref)
  pairwise_verify_original_jobs(status, source$manifest, links,
    anthropic_wave_role = anthropic_wave_role)
  if (!is.null(anthropic_wave_role)) {
    shards <- if (!is.null(source$manifest[["ordinary_partition"]])) {
      lapply(status$data$original_jobs, `[[`, "shard_id")
    }
    if (!identical(ref[["original_shards"]], shards)) pairwise_native_batch_error("the saved Anthropic job order")
  }
  list(args = args, directory = directory, manifest = source$manifest,
       status = list(reference = ref, run_status = status$run_status,
                     data = status$data, crosswalk = links))
}

pairwise_native_batch_routes <- list(
  openai = list(endpoint = "responses", models = c("gpt-6-luna", "gpt-6.1-terra"),
    mechanism = "openai.responses.text.format", protocol = "openai-native-batch-v1",
    manifest_version = 13L, kind = "pairwise_openai_responses_batch"),
  anthropic = list(endpoint = "messages", models = c("claude-haiku-5-5", "claude-sonnet-5-5"),
    mechanism = "anthropic.messages.output_config.format", protocol = "anthropic-native-batch-v1",
    manifest_version = 14L, kind = "pairwise_anthropic_messages_batch"),
  gemini = list(endpoint = "models.generate_content", models = c("gemini-3.5-flash-lite", "gemini-3.8-flash"),
    mechanism = "gemini.generate_content.response_json_schema", protocol = "gemini-developer-batch-execution-v1",
    manifest_version = 16L, kind = "pairwise_gemini_developer_batch")
)

pairwise_native_batch_route <- function(scope, ordinary = FALSE) {
  if (!pairwise_string(scope[["provider"]]) || !pairwise_string(scope[["model"]])) return(NULL)
  route <- pairwise_native_batch_routes[[scope[["provider"]]]]
  if (!is.null(route) && identical(scope[["endpoint"]], route$endpoint) &&
      (ordinary || scope[["model"]] %in% route$models)) route
}

pairwise_native_batch_check_spec <- function(wire, ordinary_anthropic = FALSE, ordinary_gemini = FALSE,
                                             study = FALSE, ordinary = FALSE) {
  route <- pairwise_native_batch_route(wire, ordinary)
  if (wire$schema_version != 3L || is.null(route) ||
      !identical(wire$execution$mode, "batch_native") ||
      !identical(wire$prompt$structured_output, "native") ||
      !identical(wire$prompt$native_mechanism, route$mechanism)) {
    pairwise_config_error("spec", "use a V3 native Batch route for a supported comparative model")
  }
  if (ordinary) {
    if (isTRUE(wire$allow_ties)) {
      pairwise_config_error("allow_ties", "set to FALSE for forced-choice native Batch")
    }
    if (isTRUE(wire$execution$explanations) ||
        !identical(wire$execution$grouping %||% "independent", "independent")) {
      pairwise_config_error("spec", "use independent forced choices")
    }
    return(route)
  }
  if (wire$provider %in% c("anthropic", "gemini") && !is.null(wire$account_scope)) {
    pairwise_config_error("account_scope", "leave account scope unset for Anthropic Messages and Gemini Developer Batch")
  }
  if (wire$provider %in% c("anthropic", "gemini") && isTRUE(wire$strict_capabilities)) {
    pairwise_config_error("strict_capabilities",
      "omit it or set it to FALSE for offline Anthropic Messages and Gemini Developer Batch")
  }
  if (wire$provider == "gemini" && (wire$execution$concurrency %||% 4L) != 4L) {
    pairwise_config_error("execution.concurrency", "use default concurrency for offline Gemini Developer Batch")
  }
  settings_ok <- if (ordinary_anthropic) {
    identical(wire$provider, "anthropic") &&
      identical(wire$prompt$output_order %||% "together", "together") &&
      pairwise_anthropic_batch_settings(wire$generation)
  } else if (ordinary_gemini) {
    identical(wire$provider, "gemini") &&
      identical(wire$prompt$output_order %||% "together", "together") &&
      pairwise_gemini_batch_settings(wire$generation, study = study)
  } else if (study) pairwise_study_output_cap(wire$generation)
  else identical(wire$generation, list(max_output_tokens = 2048L))
  cache_ok <- identical(wire$execution$cache_policy %||% "off", "off") ||
    study && wire$provider %in% c("openai", "anthropic") &&
      identical(wire$execution$cache_policy, "explicit") && length(wire$prompt$cache_breakpoints) > 0L
  if (isTRUE(wire$allow_ties) || isTRUE(wire$execution$explanations) ||
      !identical(wire$execution$grouping %||% "independent", "independent") ||
      !cache_ok || !is.null(wire$execution$tier) ||
      !is.null(wire$exemplars) || isTRUE(wire$prompt$advanced) ||
      !settings_ok) {
    pairwise_config_error("spec", if (ordinary_anthropic) {
      paste("use independent forced choices with cache off, together output,",
            "1 to 2,048 output tokens and supported adaptive reasoning")
    } else if (ordinary_gemini) {
      paste("use independent forced choices with cache off, together output,",
            "a 2,048 token cap and optional thinking effort")
    } else "use independent forced choices with cache off and a 2,048 token cap")
  }
  route
}

pairwise_native_batch_source_commitments <- function(wire, waves = FALSE) {
  paths <- list(criteria = wire$criteria, template = wire$prompt$file)
  if (waves) paths <- Filter(pairwise_string, paths)
  Map(pairwise_native_batch_file_commitment, paths, names(paths))
}

pairwise_native_batch_file_commitment <- function(path, role) {
  source <- tryCatch({
    if (pairwise_string(path)) {
      path <- pairwise_os_path(path)
      if (isTRUE(utils::file_test("-f", path))) {
        location <- pairwise_path_utf8(normalizePath(path, winslash = "/", mustWork = TRUE))
        con <- file(pairwise_os_path(location), "rb")
        on.exit(close(con))
        sha <- paste0(openssl::sha256(con))
        list(original_location = location, raw_sha256 = sha, byte_length = seek(con))
      }
    }
  }, warning = function(w) NULL, error = function(e) NULL)
  if (is.null(source)) pairwise_config_error(role, paste("supply a readable", role, "file"))
  source
}

pairwise_native_batch_error <- function(part) {
  stop(errorCondition(
    sprintf("Could not verify %s for the original native comparative Batch preparation.", part),
    class = "pairwisellm_unverified_native_batch"
  ))
}

pairwise_native_batch_directory <- function(report, store) {
  paths <- report$artifacts
  directory <- paths[["run_directory"]]
  prefix <- paste0(sub("/$", "", store), "/runs/")
  if (!all(vapply(paths[c("store", "run_directory", "manifest")], pairwise_string, logical(1L))) ||
      !identical(pairwise_path(paths$store, "store"), store)) pairwise_native_batch_error("the original store")
  directory <- pairwise_path(directory, "run_directory")
  if (!startsWith(directory, prefix) || !pairwise_sha256(substring(directory, nchar(prefix) + 1L)) ||
      !identical(pairwise_path(paths$manifest, "manifest"), paste0(directory, "/manifest.json"))) {
    pairwise_native_batch_error("the original run directory")
  }
  directory
}

pairwise_read_native_batch_ref <- function(store) {
  require_backend_package("fs")
  bytes <- pairwise_batch_read_bytes(file.path(store, "pairwise-batch.json"), 8192L)
  ref <- if (length(bytes) && length(bytes) <= 8192L && !any(bytes == as.raw(0L))) {
    tryCatch(jsonlite::parse_json(rawToChar(bytes)), error = function(e) NULL)
  }
  seals <- c("source_manifest_sha256", "schedule_sha256", "crosswalk_sha256")
  pin <- read_backend_pin()
  kinds <- vapply(pairwise_native_batch_routes, `[[`, "", "kind")
  shards <- if (is.list(ref)) ref[["original_shards"]]
  wave_role <- if (backend_json_object(ref)) pairwise_anthropic_reference_wave_role(ref, pin)
  min_wave_jobs <- if (!is.null(wave_role) && wave_role %in% pairwise_anthropic_expanded_roles) 1L else 2L
  fields <- c("kind", "schema_version", "backend", "run_id", "store", seals)
  if (!is.null(shards)) fields <- c(fields, "original_shards")
  if (!backend_json_object(ref) ||
      !setequal(names(ref), fields) ||
      (!is.null(shards) && (is.null(wave_role) || !pairwise_batch_array(shards) ||
        length(shards) < min_wave_jobs || length(shards) > pairwise_anthropic_max_jobs ||
        !all(vapply(shards, pairwise_id, logical(1L))) || anyDuplicated(shards))) ||
      !pairwise_string(ref$kind) || !ref$kind %in% kinds || !identical(ref$schema_version, 1L) ||
      !(identical(ref$backend, pin$backend) ||
        identical(ref$backend, pin$previous_backends$grouped_decisions_preparation) ||
        identical(ref$backend, pin$previous_backends$batch_occurrence_crosswalk) ||
        identical(ref$backend, pin$previous_backends$gemini_preparation) ||
        (ref$kind %in% kinds[c("openai", "anthropic")] &&
         identical(ref$backend, pin$previous_backends$anthropic_preparation)) ||
        pairwise_is_study_batch(ref, pin) ||
        pairwise_is_ordinary_anthropic_batch(ref, pin) ||
        pairwise_is_ordinary_gemini_batch(ref, pin) ||
        (identical(ref$kind, kinds[["openai"]]) &&
         (identical(ref$backend, pin$previous_backends$openai_preparation) ||
          identical(ref$backend, pin$openai_comparative_ordinary) ||
          pairwise_openai_waves_reference(ref, pin)))) ||
      !pairwise_id(ref$run_id) ||
      !identical(ref$store, store) || !all(vapply(ref[seals], pairwise_sha256, logical(1L)))) {
    pairwise_native_batch_error("the saved reference")
  }
  ref
}

pairwise_verify_native_batch_manifest <- function(manifest, kind, materials = NULL, waves = FALSE,
                                                   gemini_stream = FALSE, study = FALSE) {
  pairwise_verify_native_batch_sources(manifest, materials, waves || study)
  generation <- manifest[["generation"]]
  execution <- manifest[["execution"]]
  context <- manifest[["batch_context"]]
  route <- if (backend_json_object(generation)) pairwise_native_batch_route(generation, ordinary = study)
  settings <- if (!is.null(route)) generation[["settings"]]
  settings_ok <- if (study) is.null(settings) || backend_json_object(settings)
  else if (identical(kind, pairwise_native_batch_routes$anthropic$kind)) {
    pairwise_anthropic_batch_settings(settings)
  } else if (identical(kind, pairwise_native_batch_routes$gemini$kind)) {
    pairwise_gemini_batch_settings(settings, study = study)
  } else identical(settings, list(max_output_tokens = 2048L))
  manifest_version <- if (gemini_stream) 19L else if (study &&
    identical(kind, pairwise_native_batch_routes$gemini$kind)) 20L else route$manifest_version
  cache_ok <- identical(execution[["cache_policy"]], "off") ||
    study && generation[["provider"]] %in% c("openai", "anthropic", "gemini") &&
      identical(execution[["cache_policy"]], "explicit") &&
      identical(manifest[["cache_policy_version"]], 3L)
  if (is.null(route) || !identical(kind, route$kind) ||
      !identical(manifest[["schema_version"]], manifest_version) ||
      (gemini_stream && (!identical(kind, pairwise_native_batch_routes$gemini$kind) ||
                         !identical(manifest[["max_result_file_bytes"]], 8388608L))) ||
      !identical(manifest[["run_spec_version"]], 3L) ||
      !identical(manifest[["native_comparative"]], TRUE) || !identical(manifest[["allow_ties"]], FALSE) ||
      !pairwise_batch_count(manifest[["batch_shard_count"]]) ||
      !pairwise_batch_count(manifest[["batch_member_count"]]) ||
      !backend_json_object(execution) || !backend_json_object(context) ||
      !settings_ok ||
      !identical(execution[["mode"]], "batch_native") || !identical(execution[["grouping"]], "independent") ||
      !identical(execution[["explanations"]], FALSE) || !cache_ok ||
      (!study && !is.null(execution[["tier"]])) || !identical(context[["protocol"]], route$protocol) ||
      !pairwise_batch_same(context, generation, c("endpoint", "model"))) {
    pairwise_native_batch_error("the sealed native route and settings")
  }
}

pairwise_verify_native_batch_sources <- function(manifest, materials, waves = FALSE) {
  fail <- function() pairwise_native_batch_error(if (waves) "the sealed configuration and assessment sources"
                                                   else "the sealed criteria and template sources")
  sources <- manifest[["sources"]]
  roles <- vapply(sources, function(x) {
    if (!is.list(x) || !backend_json_object(x) || !pairwise_id(x[["role"]]) ||
        !pairwise_id(x[["source_id"]])) fail()
    x$role
  }, "")
  if (anyDuplicated(vapply(sources, `[[`, "", "source_id"))) fail()
  checked <- c("criteria", "template")
  if (waves) {
    checked <- c("configuration", intersect(checked, roles))
    if (!is.null(materials) && !setequal(names(materials), checked)) fail()
  }
  for (role in checked) {
    index <- which(roles == role)
    if (length(index) != 1L) fail()
    source <- sources[[index]]
    formats <- switch(role, configuration = "json", criteria = c("json", "yaml", "yml"),
                      template = "text")
    if (!identical(source[["schema_version"]], 1L) ||
        !identical(source[["ordinal"]], index - 1L) ||
        !pairwise_string(source[["original_location"]]) || !nzchar(source$original_location) ||
        !pairwise_string(source[["format"]]) || !source$format %in% formats ||
        !pairwise_sha256(source[["raw_sha256"]]) || !pairwise_batch_count(source[["byte_length"]]) ||
        (role != "template" && !pairwise_sha256(source[["canonical_sha256"]]))) fail()

    snapshot <- source[["snapshot"]]
    if (identical(manifest[["capture"]], "full")) {
      sha <- source$raw_sha256
      if (!is.list(snapshot) || !backend_json_object(snapshot) ||
          !identical(snapshot[["schema_version"]], 1L) ||
          !identical(snapshot[["sha256"]], sha) ||
          !identical(snapshot[["byte_length"]], source$byte_length) ||
          !identical(snapshot[["relative_path"]], paste0("objects/", substr(sha, 1L, 2L), "/", sha))) fail()
    } else if (!identical(manifest[["capture"]], "minimal") || !is.null(snapshot)) fail()

    # The original file is inspected only before preparation. Reopen relies
    # on the saved manifest seal and the backend's existing verified evidence.
    if (!is.null(materials)) {
      location <- source$original_location
      if (.Platform$OS.type == "windows") location <- chartr("\\", "/", location)
      expected <- materials[[role]]
      if (!identical(location, expected$original_location) ||
          !identical(source$raw_sha256, expected$raw_sha256) ||
          !isTRUE(source$byte_length == expected$byte_length)) fail()
    }
  }
}

pairwise_verify_native_batch_status <- function(report, manifest) {
  status <- report$data[["batch"]]
  cache <- report$data$gemini_cache_usage
  counts <- c("jobs", "accepted_jobs", "missing_members", "unresolved_operations", "conflicts")
  if (is.null(report$run_status) || !backend_json_object(status) ||
      !identical(status[["schema_version"]], 1L) ||
      !all(counts %in% names(status)) ||
      !all(vapply(status[counts], pairwise_batch_count, logical(1L))) ||
      status$jobs < manifest[["batch_shard_count"]] ||
      status$accepted_jobs > status$jobs || status$missing_members > manifest[["batch_member_count"]]) {
    pairwise_native_batch_error("the local Batch status")
  }
  cancel <- status$managed_cancellation
  cancel_counts <- c("requested", "acknowledged", "unresolved", "observed_terminal_jobs")
  if ((!is.null(status$stopped_before_forward) && !pairwise_batch_count(status$stopped_before_forward)) ||
      (!is.null(cancel) &&
       (!backend_json_object(cancel) || !identical(cancel$schema_version, 1L) ||
        !all(vapply(cancel[cancel_counts], pairwise_batch_count, logical(1L))) ||
        cancel$requested != cancel$acknowledged + cancel$unresolved))) {
    pairwise_native_batch_error("the checked Batch cancellation status")
  }
  if (!is.null(cache) && !pairwise_valid_gemini_cache_usage(cache, manifest$generation$provider)) {
    pairwise_native_batch_error("Gemini cache resource usage")
  }
}

pairwise_native_batch_initial_sha <- function(data, manifest, schedule_sha, execution_deadline = NULL) {
  initial <- Filter(function(row) identical(row$attempt_number, 1L), data$rows)
  sources <- Filter(function(x) backend_json_object(x) && identical(x[["role"]], "pair"),
                    manifest$sources)
  n <- length(initial)
  if (!n || length(sources) != 1L || !identical(sources[[1L]][["raw_sha256"]], schedule_sha) ||
      !identical(sources[[1L]][["record_count"]], n) ||
      !identical(manifest[["batch_member_count"]], n) ||
      !identical(manifest[["batch_shard_count"]], length(unique(vapply(initial, `[[`, "", "shard_id")))) ||
      !identical(data[["presentation_version"]], 2L)) {
    pairwise_native_batch_error("the sealed schedule and crosswalk")
  }

  # Retain the V1 reference digest of the sorted R JSON array. Encode in
  # pages so a large crosswalk never needs a single JSON string in R.
  sorted <- order(vapply(initial, `[[`, "", "pair_uid"), method = "radix")
  fields <- pairwise_batch_crosswalk_fields
  keys <- vapply(fields, pairwise_encode_json, "", USE.NAMES = FALSE)
  encode_row <- function(row) {
    pairwise_encode_json(row, encoded_keys = if (identical(names(row), fields)) keys)
  }
  con <- file(open = "w+b")
  on.exit(close(con))
  writeBin(charToRaw("["), con)
  for (start in seq.int(1L, n, by = 256L)) {
    pairwise_check_execution_deadline(execution_deadline)
    page <- initial[sorted[seq.int(start, min(start + 255L, n))]]
    encoded <- vapply(page, encode_row, "", USE.NAMES = FALSE)
    writeBin(charToRaw(paste0(if (start > 1L) ",", paste(encoded, collapse = ","))), con)
  }
  writeBin(charToRaw("]"), con)
  seek(con, 0, rw = "read")
  paste0(openssl::sha256(con))
}

pairwise_verify_native_batch_crosswalk <- function(data, manifest, ref, execution_deadline = NULL) {
  if (!identical(pairwise_native_batch_initial_sha(data, manifest, ref$schedule_sha256, execution_deadline),
                 ref$crosswalk_sha256)) {
    pairwise_native_batch_error("the sealed schedule and crosswalk")
  }
}

# Configured execution is deliberately separate from earlier offline references.
pairwise_gemini_stream_role <- "gemini_comparative_batch_stream"

pairwise_is_streamed_gemini_batch <- function(ref, pin) {
  identical(ref$kind, pairwise_native_batch_routes$gemini$kind) &&
    identical(ref$backend, pin[[pairwise_gemini_stream_role]])
}

pairwise_gemini_batch_roles <- function(legacy = FALSE) {
  c("gemini_comparative_batch_study_controls", if (legacy) "gemini_comparative_batch_ordinary")
}

pairwise_is_ordinary_gemini_batch <- function(ref, pin) {
  identical(ref$kind, pairwise_native_batch_routes$gemini$kind) &&
    any(vapply(pin[c(pairwise_gemini_stream_role, pairwise_gemini_batch_roles(legacy = TRUE))],
               identical, logical(1L), ref$backend))
}

pairwise_gemini_batch_reference_roles <- function(ref, pin, submitting = FALSE) {
  if (pairwise_is_streamed_gemini_batch(ref, pin)) return(pairwise_gemini_stream_role)
  legacy <- !submitting && identical(ref$backend, pin$gemini_comparative_batch_ordinary)
  c(pairwise_gemini_batch_roles(legacy = legacy), pairwise_gemini_stream_role)
}

pairwise_check_gemini_batch_backend <- function(executable, pin, ref, submitting = FALSE) {
  pairwise_check_gemini_batch_identity(executable, pin,
    pairwise_gemini_batch_reference_roles(ref, pin, submitting))
}

pairwise_check_gemini_batch_identity <- function(executable, pin, roles) {
  checked <- pairwise_check_batch_backend_identity(executable, pin, roles, "Gemini comparative Batch")
  if (identical(checked$pin, pin[[pairwise_gemini_stream_role]])) {
    verification <- checked$identity[["named_batch_audit_verification"]]
    if (!backend_json_object(verification) ||
        !identical(verification$schema_version, checked$pin$named_batch_audit_verification_version) ||
        !pairwise_batch_array(verification$audit_schema_versions) ||
        !4L %in% unlist(verification$audit_schema_versions)) {
      pairwise_native_batch_error("the installed Gemini Batch named V4 audit capability")
    }
  }
  checked
}

pairwise_gemini_batch_settings <- function(settings, study = FALSE) {
  if (!backend_json_object(settings) ||
      !(if (study) pairwise_study_output_cap(settings) else
        identical(settings[["max_output_tokens"]], 2048L)) ||
      !all(names(settings) %in% c("max_output_tokens", "reasoning"))) return(FALSE)
  if (!"reasoning" %in% names(settings)) return(TRUE)
  reasoning <- settings[["reasoning"]]
  backend_json_object(reasoning) && identical(names(reasoning), "effort") &&
    pairwise_id(reasoning[["effort"]])
}

pairwise_verify_gemini_batch_preparation <- function(backend, ref, config) {
  command <- c("batch", "verify-gemini-preparation")
  args <- c(pairwise_native_batch_args(ref), paste0("--config=", config),
            paste0("--manifest-sha256=", ref$source_manifest_sha256))
  report <- pairwise_batch_query(backend, command, args, ref$run_id, pairwise_native_batch_error)
  expected <- list(preparation_proof_version = 1L, store = ref$store, config = config,
                   source_manifest_sha256 = ref$source_manifest_sha256)
  if (!is.null(report$run_status) || length(report$artifacts) ||
      !pairwise_batch_json_same(report$data, expected)) {
    pairwise_native_batch_error("the original Gemini Batch preparation proof")
  }
}

pairwise_verify_gemini_batch_scope <- function(manifest) {
  if (!identical(manifest$batch_shard_count, 1L) || manifest$batch_member_count < 1L ||
      manifest$batch_member_count > 16L) {
    pairwise_config_error("reference", "use one Gemini Developer job with 1 to 16 comparisons")
  }
}

pairwise_gemini_batch_env <- function(required = TRUE) {
  for (name in c("GOOGLE_API_KEY", "GEMINI_API_KEY")) {
    value <- pairwise_batch_key(name)
    if (!is.null(value)) return(stats::setNames(value, name))
  }
  if (!required) return(character())
  stop(errorCondition("Configure GOOGLE_API_KEY or GEMINI_API_KEY before submission or collection.",
                      class = "pairwisellm_batch_missing_key"))
}
