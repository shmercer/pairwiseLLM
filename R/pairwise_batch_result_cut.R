#' @rdname import_pairwise_batch_results
#' @export
verify_pairwise_batch_result_cut <- function(reference, bundle_id, executable = NULL,
                                             crosswalk_store = NULL, include_retries = FALSE) {
  backend_operation_owner <- judgment_begin_backend_operation()
  on.exit(judgment_end_backend_operation(backend_operation_owner), add = TRUE)
  include_retries <- pairwise_value(include_retries, "logical", "include_retries")
  ref <- pairwise_verify_native_batch_reference(reference, executable)
  pairwise_open_batch_result_cut(ref, bundle_id, executable, crosswalk_store,
    allow_partitioned_reader = TRUE, include_retries = include_retries)$reference
}

pairwise_check_saved_batch_result_cut <- function(cut, ref) {
  fields <- c("kind", "schema_version", "run_id", "store", "source_manifest_sha256",
              "bundle_id", "audit_manifest_sha256", "reader", "crosswalk_store")
  if ("scope" %in% names(cut)) {
    if (!isTRUE(cut[["scope"]] %in% c("original", "cumulative"))) {
      pairwise_batch_import_error("saved result cut scope")
    }
    fields <- c(fields, "scope")
  }
  if (!is.list(cut) || !backend_json_object(cut) || !setequal(names(cut), fields) ||
      !identical(cut$kind, "pairwise_batch_result_cut") || !identical(cut$schema_version, 1L) ||
      !pairwise_batch_same(cut, ref, c("run_id", "store", "source_manifest_sha256")) ||
      !pairwise_sha256(cut$bundle_id) || !pairwise_sha256(cut$audit_manifest_sha256) ||
      !(is.null(cut$crosswalk_store) || pairwise_string(cut$crosswalk_store))) {
    pairwise_batch_import_error("saved result cut against the original preparation reference")
  }
}

pairwise_open_batch_result_cut <- function(ref, bundle_id, executable, crosswalk_store,
                                           saved = NULL, allow_partitioned_reader = FALSE,
                                           include_retries = FALSE, large_retry_wait = FALSE,
                                           emitted_audit_sha256 = NULL) {
  fail <- function() pairwise_batch_import_error("verified result cut")
  if (!pairwise_sha256(bundle_id)) {
    pairwise_config_error("bundle_id", "supply the ID of an already published Batch audit")
  }
  pairwise_batch_outside_store(pairwise_base_dir(tempdir()), ref$store, "tempdir")
  if (!is.null(crosswalk_store)) crosswalk_store <- pairwise_base_dir(crosswalk_store)

  pin <- read_backend_pin()
  if (pairwise_is_study_batch(ref, pin)) {
    opened <- pairwise_open_study_cut(ref, executable, bundle_id, saved,
      digest = emitted_audit_sha256, crosswalk_store = crosswalk_store)
    if (include_retries && opened$reference$scope != "cumulative") fail()
    return(opened)
  }
  source <- pairwise_batch_preverify_source(ref$store, ref$run_id, ref$source_manifest_sha256, pin, ref)
  large_input <- source$large_input
  large_retry <- source$large_retry
  if (!is.null(saved)) {
    if (!identical(large_retry, !is.null(saved[["scope"]]))) fail()
    include_retries <- identical(saved[["scope"]], "cumulative")
  }
  if (include_retries && !large_retry) {
    pairwise_config_error("include_retries", "use a run prepared with the large-input Anthropic retry pin")
  }
  audit_sha <- saved[["audit_manifest_sha256"]]
  if (large_input) {
    path <- paste0(source$run_directory, "/batch/audits/", bundle_id, ".json")
    limit <- pairwise_batch_manifest_limit
    bytes <- pairwise_batch_read_bytes(path, limit, archive = FALSE)
    if (!length(bytes) || length(bytes) > limit || any(bytes == as.raw(0L))) fail()
    digest <- paste0(openssl::sha256(bytes))
    if (!is.null(audit_sha) && !identical(audit_sha, digest)) fail()
    text <- rawToChar(bytes)
    Encoding(text) <- "UTF-8"
    if (!validUTF8(text)) fail()
    audit <- tryCatch(jsonlite::parse_json(text), error = function(e) NULL)
    if (!backend_json_object(audit) || !identical(audit[["schema_version"]], 3L) ||
        !identical(audit[["bundle_id"]], bundle_id)) fail()
    pairwise_batch_checked_bundle(audit, path, ref$store, ref$run_id, pin$schemas, ref$store,
                                  ref$source_manifest_sha256)
    pairwise_verify_anthropic_cut_scope(audit, source$manifest, include_retries)
    # Local audit metadata can reject a scope mismatch. Only the pinned,
    # read-only result-cut command can authenticate the registered cut.
    audit_sha <- digest
  }
  reader <- "anthropic_comparative_haiku_reader"
  partitioned_reader <- "anthropic_comparative_partitioned_result_reader"
  partitioned_role <- "anthropic_comparative_partitioned_retry"
  roles <- "comparative_batch_result_reader"
  if (pairwise_is_ordinary_gemini_batch(ref, pin)) {
    roles <- pairwise_gemini_batch_reference_roles(ref, pin)
  } else if (pairwise_is_anthropic_batch(ref)) {
    legacy <- c("anthropic_comparative_ordinary", if (!pairwise_is_ordinary_anthropic_batch(ref, pin)) roles)
    roles <- pairwise_anthropic_batch_roles(pin, ref, legacy,
      allow_large_retry_wait = allow_partitioned_reader)
    if (large_retry_wait) roles <- pairwise_anthropic_large_retry_wait_role
    if (identical(ref$backend, pin$anthropic_comparative_lifecycle)) roles <- c(roles, reader)
    # Retry dispatch also opens cuts here and must keep its execution identity.
    if (allow_partitioned_reader && identical(roles, partitioned_role)) {
      roles <- c(roles, partitioned_reader)
    }
  }
  if (pairwise_openai_waves_reference(ref, pin)) {
    roles <- c(pairwise_openai_batch_role(ref, pin),
               if (allow_partitioned_reader) pairwise_openai_original_replay_role(ref, pin))
  }
  checked <- if (pairwise_is_ordinary_gemini_batch(ref, pin)) {
    pairwise_check_gemini_batch_identity(executable, pin, roles)
  } else pairwise_check_batch_backend_identity(executable, pin, roles,
    if (large_retry_wait) "larger Anthropic comparative Batch retry wait pin (#279)" else
      "comparative Batch result cuts")
  # A timed continuation can reuse the cut saved by the #276 registration.
  # Authenticate its exact digest with #279 while retaining the saved reader
  # identity for this operation. Other saved-cut reads still require its reader.
  saved_reader <- checked$identity
  if (large_retry_wait && is.list(saved$reader) &&
      identical(saved$reader[["package_payload_sha256"]],
                ref$backend$package_payload_sha256)) {
    saved_reader$package_payload_sha256 <- ref$backend$package_payload_sha256
  }
  expected <- checked$pin
  replay_reader <- identical(expected, pin[[pairwise_openai_replay_pin]])
  backend <- checked$backend
  verification <- checked$identity[["named_batch_audit_verification"]]
  if (!is.list(verification) || !backend_json_object(verification) ||
      !identical(verification$schema_version, expected$named_batch_audit_verification_version) ||
      !pairwise_batch_array(verification$audit_schema_versions) ||
      (!is.null(saved) && !pairwise_batch_json_same(saved$reader, saved_reader))) fail()

  args <- c(paste0("--run=", ref$run_id), paste0("--store=", ref$store),
            paste0("--bundle-id=", bundle_id),
            paste0("--reader-sha256=", expected$package_payload_sha256), "--json")
  if (!is.null(audit_sha)) args <- c(args, paste0("--audit-manifest-sha256=", audit_sha))
  if (!is.null(crosswalk_store)) args <- c(args, paste0("--crosswalk-store=", crosswalk_store))
  report <- pairwise_batch_query(backend, c("batch", "result-cut"), args, ref$run_id)
  data <- report$data
  manifest <- data[["audit_manifest"]]
  crosswalk <- data[["crosswalk"]]
  if (!is.null(report$run_status) || !identical(data[["result_cut_version"]], expected$result_cut_version) ||
      !pairwise_batch_json_same(data[["reader"]], checked$identity) ||
      !is.list(manifest) || !identical(manifest[["bundle_id"]], bundle_id) ||
      !any(vapply(verification$audit_schema_versions, identical, logical(1L), manifest[["schema_version"]])) ||
      (pairwise_is_streamed_gemini_batch(ref, pin) && !identical(manifest$schema_version, 4L)) ||
      !is.list(crosswalk) || !backend_json_object(crosswalk) ||
      !identical(crosswalk[["schema_version"]], 1L) || !identical(crosswalk[["run_id"]], ref$run_id) ||
      !pairwise_batch_json_same(crosswalk[["artifacts"]], list(crosswalk = report$artifacts[["crosswalk"]]))) fail()

  schemas <- backend$schemas
  bundle <- pairwise_batch_checked_bundle(manifest, report$artifacts[["audit_manifest"]],
    report$artifacts[["store"]], ref$run_id, schemas, ref$store, ref$source_manifest_sha256)
  haiku_reader_selected <- identical(expected, pin[[reader]])
  partitioned_reader_selected <- identical(expected, pin[[partitioned_reader]])
  if (replay_reader) {
    if (!identical(manifest$schema_version, 2L)) fail()
    pairwise_verify_original_cut(manifest, source$manifest, "OpenAI")
  }
  if (haiku_reader_selected || partitioned_reader_selected || large_input) {
    if (!identical(manifest$schema_version, 3L)) fail()
    source <- pairwise_batch_source_manifest(bundle$run_directory, ref$run_id, ref$source_manifest_sha256)
    pairwise_verify_native_batch_manifest(source$manifest, ref$kind)
  }
  if (large_input) {
    if (!pairwise_batch_json_same(audit, manifest) ||
        !identical(crosswalk[["audit"]][["manifest_sha256"]], audit_sha)) fail()
    pairwise_verify_anthropic_batch_scope(source$manifest, pairwise_anthropic_reference_wave_role(ref, pin))
    pairwise_verify_anthropic_cut_scope(manifest, source$manifest, include_retries)
  }
  if (haiku_reader_selected) {
    pairwise_verify_anthropic_batch_scope(source$manifest)
    if (!identical(source$manifest$generation$model, "claude-haiku-5-5")) {
      pairwise_config_error("reference", "use the original Haiku Messages comparative Batch reference")
    }
  }
  if (partitioned_reader_selected) {
    pairwise_verify_anthropic_batch_scope(source$manifest, partitioned_role)
    if (is.null(source$manifest$ordinary_partition) ||
        !identical(source$manifest$generation$model, "claude-sonnet-5-5")) {
      pairwise_config_error("reference", "use the original partitioned Sonnet Messages comparative Batch reference")
    }
  }
  crosswalk[c("schema_version", "run_id", "artifacts")] <- NULL
  pairwise_check_batch_crosswalk_descriptor(crosswalk, ref$source_manifest_sha256, fail,
                                            schemas$batch_crosswalk_file, schemas$batch_crosswalk_row)
  pairwise_verify_batch_crosswalk_audit(crosswalk, bundle$run_directory, manifest, fail)
  reader_ref <- list(kind = "pairwise_batch_result_cut", schema_version = 1L,
                     run_id = ref$run_id, store = ref$store,
                     source_manifest_sha256 = ref$source_manifest_sha256, bundle_id = bundle_id,
                     audit_manifest_sha256 = crosswalk$audit$manifest_sha256, reader = checked$identity,
                     crosswalk_store = crosswalk_store)
  if (large_retry) reader_ref$scope <- if (include_retries) "cumulative" else "original"
  if (!is.null(saved)) {
    reader_ref$reader <- saved_reader
    if (!pairwise_batch_json_same(saved, reader_ref)) fail()
  }

  crosswalk_directory <- crosswalk_store %||% bundle$run_directory
  crosswalk_path <- report$artifacts[["crosswalk"]]
  if (!pairwise_string(crosswalk_path) ||
      !identical(pairwise_path(crosswalk_path, "crosswalk"),
                 paste0(crosswalk_directory, "/", crosswalk$file$relative_path))) fail()
  list(reference = reader_ref, bundle = bundle, backend = backend, pin = expected,
       crosswalk = crosswalk, crosswalk_directory = crosswalk_directory, crosswalk_path = crosswalk_path)
}

# The verified audit includes every prepared job and member visible at its cut.
pairwise_verify_original_cut <- function(audit, manifest, provider) {
  files <- c("jobs.jsonl", "members.jsonl")
  counts <- c(manifest$batch_shard_count, manifest$batch_member_count)
  for (i in seq_along(files)) {
    entries <- Filter(function(x) identical(x[["name"]], files[[i]]), audit$files)
    if (length(entries) != 1L || !isTRUE(entries[[1L]][["rows"]] == counts[[i]])) {
      pairwise_batch_import_error(paste("original", provider, "jobs and members"))
    }
  }
}

pairwise_batch_outside_store <- function(path, store, field, separate = FALSE) {
  if (.Platform$OS.type == "windows") {
    path <- tolower(path)
    store <- tolower(store)
  }
  path <- paste0(sub("/$", "", path), "/")
  store <- paste0(sub("/$", "", store), "/")
  if (startsWith(path, store) || (separate && startsWith(store, path))) {
    pairwise_config_error(field, "use a directory outside the original execution store")
  }
}

pairwise_publish_study_cut <- function(ref, backend, wait_callback = NULL,
                                       execution_deadline = NULL, open_cut = FALSE) {
  args <- pairwise_native_batch_args(ref)
  directory <- pairwise_batch_run_directory(ref$store, ref$run_id)
  source <- pairwise_batch_source_manifest(directory, ref$run_id, ref$source_manifest_sha256)
  pairwise_verify_native_batch_manifest(source$manifest, ref$kind, study = TRUE)
  timeout <- if (is.null(backend$managed)) pairwise_study_local_timeout(source$manifest$batch_member_count) else Inf
  report <- pairwise_batch_query(backend, c("results", "provenance"), args, ref$run_id,
    timeout = timeout, wait_callback = wait_callback, execution_deadline = execution_deadline)
  bundle <- pairwise_batch_bundle(report, backend$schemas, ref$store, ref$source_manifest_sha256)
  opened <- pairwise_open_study_cut(ref, backend$executable, bundle$manifest$bundle_id,
    prepare_crosswalk = TRUE, wait_callback = wait_callback, execution_deadline = execution_deadline,
    published_bundle = bundle)
  if (open_cut) opened else opened$reference
}

pairwise_open_study_cut <- function(ref, executable, bundle_id, saved = NULL, digest = NULL,
                                     crosswalk_store = NULL, prepare_crosswalk = FALSE,
                                     wait_callback = NULL, execution_deadline = NULL,
                                     published_bundle = NULL) {
  fail <- function() pairwise_batch_import_error("named study Batch cut")
  if (!pairwise_sha256(bundle_id)) fail()
  checked <- pairwise_study_batch_backend(executable, read_backend_pin(), ref = ref,
                                          execution_deadline = execution_deadline)
  backend <- checked$backend
  args <- pairwise_native_batch_args(ref)
  named <- c(args, paste0("--bundle-id=", bundle_id))
  directory <- pairwise_batch_run_directory(ref$store, ref$run_id)
  source <- pairwise_batch_source_manifest(directory, ref$run_id, ref$source_manifest_sha256)
  manifest <- source$manifest
  pairwise_verify_native_batch_manifest(manifest, ref$kind, study = TRUE)
  timeout <- if (is.null(backend$managed)) pairwise_study_local_timeout(manifest$batch_member_count) else Inf
  provider <- manifest$generation$provider
  expected_schema <- switch(provider, openai = 2L, anthropic = 3L, gemini = 5L)
  digest <- saved[["audit_manifest_sha256"]] %||% digest
  if (!is.null(digest)) {
    path <- paste0(directory, "/batch/audits/", bundle_id, ".json")
    bytes <- pairwise_batch_read_bytes(path, pairwise_batch_manifest_limit)
    if (!length(bytes) || length(bytes) > pairwise_batch_manifest_limit ||
        !pairwise_batch_matches_sha(bytes, digest)) fail()
  }
  crosswalk_rows <- NULL
  if (!is.null(crosswalk_store)) crosswalk_store <- pairwise_base_dir(crosswalk_store)
  destination <- if (!is.null(crosswalk_store)) paste0("--destination=", crosswalk_store)
  if (provider == "gemini") {
    # V5 is verified by public named provenance and file-backed crosswalk.
    # This wheel's dedicated result-cut control advertises V1 through V4.
    bundle <- published_bundle
    if (is.null(bundle)) {
      report <- pairwise_batch_query(backend, c("results", "provenance"), named, ref$run_id,
        timeout = timeout, wait_callback = wait_callback, execution_deadline = execution_deadline)
      bundle <- pairwise_batch_bundle(report, backend$schemas, ref$store, ref$source_manifest_sha256)
    }
    if (!is.null(crosswalk_store)) {
      pairwise_batch_outside_store(crosswalk_store, ref$store, "crosswalk_store", separate = TRUE)
    }
    export_directory <- crosswalk_store
    if (is.null(crosswalk_store) || !prepare_crosswalk) {
      pairwise_batch_outside_store(pairwise_base_dir(tempdir()), ref$store, "tempdir")
      scratch <- pairwise_tempdir()
      on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
      export_directory <- pairwise_base_dir(scratch)
    }
    crosswalk_directory <- crosswalk_store %||% export_directory
    report <- pairwise_batch_query(backend, c("batch", "crosswalk"),
      c(named, "--file", paste0("--destination=", export_directory)), ref$run_id,
      timeout = timeout, wait_callback = wait_callback, execution_deadline = execution_deadline)
    crosswalk <- report$data
  } else {
    if (prepare_crosswalk) {
      pairwise_batch_query(backend, c("batch", "crosswalk"),
        c(named, "--file", destination), ref$run_id, timeout = timeout, wait_callback = wait_callback,
        execution_deadline = execution_deadline)
    }
    verification <- checked$identity[["named_batch_audit_verification"]]
    if (!identical(verification$schema_version, checked$pin$named_batch_audit_verification_version) ||
        !expected_schema %in% unlist(verification$audit_schema_versions)) fail()
    report <- pairwise_batch_query(backend, c("batch", "result-cut"), c(named,
      paste0("--reader-sha256=", checked$pin$package_payload_sha256),
      if (!is.null(digest)) paste0("--audit-manifest-sha256=", digest),
      if (!is.null(crosswalk_store)) paste0("--crosswalk-store=", crosswalk_store)), ref$run_id,
      timeout = timeout, wait_callback = wait_callback, execution_deadline = execution_deadline)
    data <- report$data
    crosswalk <- data[["crosswalk"]]
    if (!is.null(report$run_status) || !identical(data$result_cut_version, checked$pin$result_cut_version) ||
        !pairwise_batch_json_same(data$reader, checked$identity) ||
        !identical(crosswalk[["schema_version"]], 1L) || !identical(crosswalk[["run_id"]], ref$run_id) ||
        !pairwise_batch_json_same(crosswalk[["artifacts"]], list(crosswalk = report$artifacts[["crosswalk"]]))) fail()
    bundle <- pairwise_batch_checked_bundle(data$audit_manifest, report$artifacts[["audit_manifest"]],
      report$artifacts[["store"]], ref$run_id, backend$schemas, ref$store, ref$source_manifest_sha256)
    crosswalk[c("schema_version", "run_id", "artifacts")] <- NULL
    crosswalk_directory <- crosswalk_store %||% bundle$run_directory
  }
  audit <- bundle$manifest
  if (!identical(audit$schema_version, expected_schema) || !identical(audit$bundle_id, bundle_id) ||
      !identical(bundle$run_directory, directory)) fail()
  pairwise_check_batch_crosswalk_descriptor(crosswalk, ref$source_manifest_sha256, fail,
    backend$schemas$batch_crosswalk_file, backend$schemas$batch_crosswalk_row)
  pairwise_verify_batch_crosswalk_audit(crosswalk, directory, audit, fail)
  if (!is.null(digest) && !identical(digest, crosswalk$audit$manifest_sha256)) fail()

  scope <- if (identical(crosswalk$row_count, manifest$batch_member_count)) "original" else "cumulative"
  pairwise_verify_batch_cut_scope(audit, manifest, scope == "cumulative", provider)
  cut <- list(kind = "pairwise_batch_result_cut", schema_version = 1L,
    run_id = ref$run_id, store = ref$store, source_manifest_sha256 = ref$source_manifest_sha256,
    bundle_id = bundle_id, audit_manifest_sha256 = crosswalk$audit$manifest_sha256,
    reader = checked$identity, crosswalk_store = crosswalk_store, scope = scope)
  if (!is.null(saved) && !pairwise_batch_json_same(saved, cut)) fail()
  path <- report$artifacts[["crosswalk"]]
  if (provider == "gemini") {
    relative <- crosswalk$file$relative_path
    if (!pairwise_string(path) || !identical(pairwise_path(path, "crosswalk"),
                                            paste0(export_directory, "/", relative))) fail()
    # For an explicitly named crosswalk store, verify the retained object there
    # against the descriptor derived from the original run in private scratch.
    path <- paste0(crosswalk_directory, "/", relative)
    crosswalk_rows <- pairwise_batch_crosswalk_rows(crosswalk, crosswalk_directory, path,
      backend$schemas, fail, execution_deadline, wait_callback)
  } else if (!pairwise_string(path) || !identical(pairwise_path(path, "crosswalk"),
      paste0(crosswalk_directory, "/", crosswalk$file$relative_path))) fail()
  pairwise_check_execution_deadline(execution_deadline)
  list(reference = cut, bundle = bundle, backend = backend, pin = checked$pin, crosswalk = crosswalk,
    crosswalk_directory = crosswalk_directory, crosswalk_path = path, crosswalk_rows = crosswalk_rows)
}
