#' Import a saved grouped Decisions result cut
#'
#' @param reference Path to a saved result reference, or to the original
#'   grouped OpenAI or supported bound Jev or Gemini Decisions run reference from [prepare_pairwise_decisions_run()]
#'   or [write_pairwise_decisions_run_ref()]. Use a saved result reference from
#'   [publish_pairwise_decisions_result_cut()] to reopen an external cut.
#' @param handoff_sha256 Digest saved from `data.handoff_sha256` in the
#'   original JudgmentLLM `results publish-decisions` reply. Required with
#'   a run reference. With a result reference, omit it or supply the same digest.
#' @param executable Path to the verified installed JudgmentLLM console.
#'   Use `gemini_comparative_decisions_independent` for an independent Gemini
#'   cut, `gemini_comparative_decisions_live` for an earlier bound Gemini external cut, the `comparative_decisions_external_cut` wheel for earlier
#'   external cuts, or `comparative_decisions_result_reader` for an in-store
#'   OpenAI cut. A bound Jev cut uses the exact
#'   `jev_comparative_decisions_bound` or historical `jev_comparative_decisions_live`
#'   installation recorded in the run reference.
#'   With `NULL`, use the usual [pairwisellm_backend()] discovery options.
#' @param reference_out Optional new file in an existing directory outside the
#'   original execution store. Save the verified result reference there after
#'   importing the selected cut.
#' @return The `mapping_version`, `provenance`, `audit`, `scientific`, and
#'   `model` components described by [import_pairwise_decisions_results()].
#'   Provenance records the handoff digest and the frozen canonical export
#'   descriptor. `provenance$run_status` is `NULL` for a saved cut.
#'   `provenance$cut_complete` means all scheduled occurrences have reconciled
#'   terminal evidence. Outcomes excluded from scientific admission can still
#'   count toward completeness.
#' @details On a supported Linux filesystem, the backend verifies the original
#'   store and reopens the published cut without opening the registry database
#'   or writing artifacts. A result reference records the verified handoff
#'   digest, bundle ID and original run reference together. It selects the
#'   same cut after the run advances. Keep the saved reference, original
#'   store and schedule, and the external cut directory when applicable.
#'   A zero or partial cut retains all scheduled
#'   occurrences and only the outcomes and usage recorded at that cut.
#'   The reference, schedule and retained artifacts must be regular files at
#'   paths without symlinks. Managed portable result and companion JSONL
#'   files are streamed to private temporary storage for verification. The
#'   installed backend's supported artifact size and the reader's per-record
#'   limit apply. Historical nonportable cuts retain their whole-file bounds.
#'   The saved schedule is limited to 16 MiB.
#'   Saving requires a new path without symlinks, empty components, `.` or `..`.
#'   Use a stable directory on the same Linux mount as the store, with support
#'   for unnamed temporary files and hard links. The saved result reference is
#'   limited to 16 KiB. An original bare run reference may be up to 8 MiB.
#'   Both operations require an already published cut.
#'   Import applies the same scientific admission as
#'   [import_pairwise_decisions_results()] and preserves separately supplied
#'   confidence. Bound Jev preserves the observed choice even when the other
#'   option has higher probability. Use [build_bt_data()] on the admitted model rows.
#' @param destination Separate directory holding a managed Decisions export.
#' @param progress Show verification progress. `NULL` follows interactive R.
#' @seealso [import_pairwise_decisions_results()], [pairwise_decisions_status()]
#' @family saved comparative Decisions cuts
#' @export
import_pairwise_decisions_result_cut <- function(reference, handoff_sha256 = NULL, executable = NULL,
                                                 reference_out = NULL, destination = NULL,
                                                 progress = NULL) {
  reference <- pairwise_project_reference_path(reference, "decisions", executable, historical_cut = TRUE)
  progress_report <- pairwise_operation_progress(progress, "Decisions")
  if (!is.null(progress_report)) progress_report("Opening the saved Decisions reference")
  if (pairwise_has_ordinary_decisions_reference(reference)) {
    return(pairwise_read_ordinary_decisions_cut(reference, handoff_sha256, executable, destination))
  }
  decoded <- pairwise_decisions_read_manifest(pairwise_path(reference, "reference"))
  saved_managed <- identical(decoded[["kind"]], "pairwise_managed_decisions_result_cut")
  managed_ref <- if (saved_managed) decoded$run else decoded
  if (pairwise_managed_decisions_reference(managed_ref, read_backend_pin())) {
    ref <- pairwise_decisions_validate_run_ref(managed_ref)
    if (!saved_managed && is.null(destination) && is.null(handoff_sha256) &&
        pairwise_managed_saved_cut_payload(ref$backend$package_payload_sha256)) {
      reference_path <- pairwise_path(reference, "reference")
      selected <- paste0(reference_path, ".result.json")
      destination <- paste0(reference_path, ".result-cut")
      if (pairwise_decisions_record_exists(selected)) {
        saved <- pairwise_decisions_read_manifest(selected, limit = 16384L)
        if (!identical(saved$kind, "pairwise_managed_decisions_result_cut") ||
            !identical(saved$run, ref) || !identical(saved$destination, destination)) {
          pairwise_decisions_error("the original run and destination of the saved result reference")
        }
        backend <- pairwise_decisions_run_backend(ref, executable)
        reply <- pairwise_managed_decisions_publication(ref, backend, destination, recover_bound = TRUE)
        if (!identical(reply$data$handoff_sha256, saved$handoff_sha256)) {
          pairwise_decisions_error("the bound cut of the saved result reference")
        }
        return(import_pairwise_decisions_result_cut(selected, executable = executable,
                                                    progress = progress))
      }
      return(recover_pairwise_decisions_result_cut(destination = destination,
        reference_out = selected, handoff_sha256 = handoff_sha256,
        executable = executable, reference = reference))
    }
    if (saved_managed) {
      if (!identical(decoded$schema_version, 1L) || !pairwise_sha256(decoded$bundle_id) ||
          (!is.null(handoff_sha256) && !identical(handoff_sha256, decoded$handoff_sha256)) ||
          (!is.null(destination) && !identical(destination, decoded$destination))) {
        pairwise_decisions_error("saved managed result reference")
      }
      handoff_sha256 <- decoded$handoff_sha256
      destination <- decoded$destination
    }
    if (is.null(destination)) pairwise_config_error("destination", "supply the separate managed export directory")
    backend <- pairwise_decisions_run_backend(ref, executable)
    pin <- ref$backend
    provider <- pairwise_decisions_run_provider(ref)
    if (!is.null(progress_report)) progress_report("Verifying the published result cut")
    opened <- pairwise_open_decisions_result_cut(ref, handoff_sha256, backend,
      pin$decisions_snapshot_version, provider, destination)
    if (saved_managed && !identical(opened$receipt$bundle_id, decoded$bundle_id)) {
      pairwise_decisions_error("saved managed result bundle")
    }
    bytes <- pairwise_decisions_read_bytes(ref$schedule_file, 16L * 1024L * 1024L)
    if (!pairwise_batch_matches_sha(bytes, ref$schedule_sha256)) pairwise_decisions_error("schedule commitment")
    pairs <- pairwise_decode_decisions_schedule(bytes)
    schedule <- pairwise_grouped_decisions_schedule(pairs)
    schedule$saved_bytes <- bytes
    m <- pairwise_decisions_source_manifest(paste0(opened$cut$directory, "/",
      pairwise_decisions_object_path(ref$source_manifest_sha256)), backend$schemas,
      ref$run_id, ref$source_manifest_sha256, provider, bound_jev = identical(provider, "typesafe"),
      bound_luna = identical(provider, "openai") && identical(pin$bound_luna_choice_version, 1L))
    if (!identical(m$preparation_identity, ref$preparation_identity)) {
      pairwise_decisions_error("original managed preparation identity")
    }
    source <- pairwise_decisions_cut_source(opened$cut$manifest, m, schedule, ref$store, ref$schedule_file)
    pairwise_decisions_check_run_seals(ref, m, source)
    source <- pairwise_managed_decisions_source(source, m, provider)
    mapped <- pairwise_map_decisions_result_cut(opened, pairs, schedule, source, backend$schemas, ref)
    if (!is.null(reference_out)) pairwise_managed_cut_reference(reference_out, ref, opened)
    result <- pairwise_decisions_result_cut_value(mapped, opened, ref, source, backend, pin)
    result$provenance$destination <- opened$cut$directory
    if (!is.null(progress_report)) progress_report("Saved results verified")
    return(result)
  }
  pairwise_decisions_cut_linux("reference")
  if (!is.null(handoff_sha256) && !pairwise_sha256(handoff_sha256)) {
    pairwise_config_error("handoff_sha256", "supply the saved SHA-256 of a published Decisions handoff")
  }
  limit <- 8L * 1024L * 1024L
  bytes <- pairwise_decisions_retained_bytes(pairwise_path(reference, "reference"), limit)
  saved <- pairwise_decisions_decode_manifest(bytes, limit = limit)
  result_reference <- backend_json_object(saved) &&
    identical(saved[["kind"]], "pairwise_grouped_decisions_result_cut")
  if (result_reference && length(bytes) > 16384L) pairwise_decisions_error("saved result reference size")
  if (result_reference && identical(saved$schema_version, 2L) && "destination" %in% names(saved)) {
    return(pairwise_import_external_decisions_ref(saved, handoff_sha256, executable, reference_out))
  }
  if (result_reference) {
    fields <- c("kind", "schema_version", "run", "handoff_sha256", "bundle_id")
    if (!setequal(names(saved), fields) || !identical(saved$schema_version, 1L) ||
        !pairwise_sha256(saved$handoff_sha256) || !pairwise_sha256(saved$bundle_id) ||
        (!is.null(handoff_sha256) && !identical(handoff_sha256, saved$handoff_sha256))) {
      pairwise_decisions_error("saved result reference")
    }
    handoff_sha256 <- saved$handoff_sha256
    ref <- pairwise_decisions_validate_run_ref(saved$run)
  } else {
    ref <- pairwise_decisions_validate_run_ref(saved)
    if (is.null(handoff_sha256)) {
      pairwise_config_error("handoff_sha256", "supply the published handoff digest or use a saved result reference")
    }
  }
  provider <- pairwise_decisions_run_provider(ref)
  if (identical(provider, "gemini") &&
      !identical(ref$backend, read_backend_pin()$gemini_comparative_decisions_independent)) {
    pairwise_config_error("reference", "use the saved external result reference for a bound Gemini run")
  }
  pairwise_batch_outside_store(pairwise_base_dir(tempdir()), ref$store, "tempdir")
  pin <- read_backend_pin()
  jev <- identical(provider, "typesafe")
  role <- if (jev) pairwise_decisions_jev_role(ref, pin) else if (identical(provider, "gemini")) {
    "gemini_comparative_decisions_independent"
  } else "comparative_decisions_result_reader"
  reader <- pairwise_check_backend_identity(executable, pin, role, "comparative Decisions result cuts",
                                              "pairwisellm_decisions_backend")$backend
  opened <- pairwise_open_decisions_result_cut(ref, handoff_sha256, reader, pin[[role]]$handoff_version,
                                               provider = provider)
  schemas <- reader$schemas
  cut <- opened$cut
  receipt <- opened$receipt
  if (result_reference && !identical(receipt$bundle_id, saved$bundle_id)) {
    pairwise_decisions_error("bundle ID in the saved result reference")
  }
  run_id <- ref$run_id
  seal <- ref$source_manifest_sha256
  saved_schedule <- pairwise_decisions_retained_bytes(ref$schedule_file, 16L * 1024L * 1024L)
  if (!pairwise_batch_matches_sha(saved_schedule, ref$schedule_sha256)) {
    pairwise_decisions_error("schedule commitment")
  }
  pairs <- pairwise_decode_decisions_schedule(saved_schedule)
  schedule <- pairwise_grouped_decisions_schedule(pairs)
  schedule$saved_bytes <- saved_schedule
  m <- pairwise_decisions_source_manifest(paste0(cut$directory, "/manifest.json"),
                                           schemas, run_id, seal, provider = provider,
                                           limit = 1024L * 1024L,
                                           read_bytes = pairwise_decisions_retained_bytes, bound_jev = jev)
  if (jev) pairwise_decisions_jev_reference_scope(ref, m)
  if (!is.null(ref[["preparation_identity"]]) &&
      !identical(ref$preparation_identity, m[["preparation_identity"]])) {
    pairwise_decisions_run_error("the sealed preparation identity")
  }
  if (identical(provider, "gemini") &&
      (!pairwise_sha256(m[["bound_start_identity_sha256"]]) ||
       !m$execution$mode %in% c("live", "bulk_live") ||
       !identical(m$execution$request_grouping$mode, "single") ||
       !identical(m$execution$request_grouping$max_questions_per_request, 1L))) {
    pairwise_decisions_error("sealed independent Gemini preparation")
  }
  source <- pairwise_decisions_cut_source(cut$manifest, m, schedule, ref$store, ref$schedule_file)
  pairwise_decisions_check_run_seals(ref, m, source)
  if (jev) {
    source$bound_jev <- TRUE
    if (identical(m$execution$mode, "bulk_live")) source$mode <- m$execution$mode
  }
  if (identical(provider, "gemini")) {
    source$bound_gemini <- TRUE
    source$mode <- m$execution$mode
    source$independent <- identical(m$execution$request_grouping$mode, "single")
  }
  mapped <- pairwise_map_decisions_result_cut(opened, pairs, schedule, source, schemas, ref)
  if (!is.null(reference_out)) {
    pairwise_write_decisions_result_ref(reference_out, ref$store,
      list(kind = "pairwise_grouped_decisions_result_cut", schema_version = 1L, run = ref,
           handoff_sha256 = handoff_sha256, bundle_id = receipt$bundle_id))
  }
  pairwise_decisions_result_cut_value(mapped, opened, ref, source, reader, pin[[role]])
}

pairwise_decisions_cut_linux <- function(field) {
  if (!identical(Sys.info()[["sysname"]], "Linux") || !dir.exists("/proc/self/fd")) {
    pairwise_config_error(field, "saved Decisions cuts require Linux with procfs")
  }
}

pairwise_map_decisions_result_cut <- function(opened, pairs, schedule, source, schemas, ref) {
  cut <- opened$cut
  occurrences <- pairwise_decisions_companion(cut, "occurrences.jsonl")
  schedule <- pairwise_bind_decisions_occurrences(schedule, occurrences, source, schemas, ref$run_id)
  canonical <- pairwise_decisions_handoff_canonical(opened)
  pairwise_decisions_admit_cut(cut, pairs, schedule, source, canonical,
                              schemas, ref$run_id, ref$source_manifest_sha256)
}

pairwise_decisions_result_cut_value <- function(mapped, opened, ref, source, reader, pin) {
  list(mapping_version = 2L,
       provenance = list(backend_version = reader$version, compatibility_pin = pin,
                         run_id = ref$run_id, store = ref$store,
                         source_manifest_sha256 = ref$source_manifest_sha256,
                         handoff_sha256 = opened$handoff_sha256, run_status = NULL,
                         cut_complete = mapped$cut_complete, source = source,
                         manifest_path = opened$manifest_path, manifest = opened$cut$manifest,
                         canonical_export = pairwise_decisions_handoff_export(opened$receipt)),
       audit = mapped$audit, scientific = mapped$scientific, model = mapped$model)
}

pairwise_check_decisions_output <- function(path, store, field, record = NULL, cut = NULL) {
  helper <- backend_exec_helper()
  args <- if (is.null(record)) c("--check-reference", store, path) else {
    c("--write-reference", store, path, pairwise_jsonl_line(record))
  }
  result <- if (!is.null(helper)) tryCatch(
    run_backend_process(helper, c(args, cut), max_output_bytes = 4096L),
    pairwisellm_backend_process_error = function(e) NULL
  )
  if (!identical(result$status, 0L)) {
    stop(errorCondition(
      paste(sprintf("Could not use '%s' for a Decisions result cut.", field),
            "Use a new path outside the original execution store on the same supported Linux mount,",
            "without symlinks, empty components, dot components, or mount aliases into protected paths."),
      class = "pairwisellm_file_write_failed"
    ))
  }
  invisible(path)
}

pairwise_write_decisions_result_ref <- function(path, store, record, cut = NULL) {
  pairwise_check_decisions_output(pairwise_path(path, "reference_out"), store, "reference_out", record, cut)
}

pairwise_decisions_run_directory <- function(store, run_id) {
  run_key <- paste0(openssl::sha256(charToRaw(enc2utf8(run_id))))
  paste0(sub("/$", "", store), "/runs/", run_key)
}

pairwise_open_decisions_result_cut <- function(ref, digest, reader, version, provider = "openai",
                                               destination = NULL, execution_deadline = NULL) {
  if (!pairwise_sha256(digest)) pairwise_decisions_error("saved result handoff")
  portable <- !is.null(destination) && !is.null(reader$managed)
  if (portable) destination <- pairwise_base_dir(destination)
  args <- c(paste0("--handoff-sha256=", digest), if (!is.null(destination)) paste0("--destination=", destination))
  report <- if (portable) {
    pairwise_batch_query(reader, c("results", "open-decisions"),
      c(paste0("--run=", ref$run_id), args, "--json"), ref$run_id, pairwise_decisions_run_error,
      execution_deadline = execution_deadline)
  } else pairwise_decisions_run_query(reader, ref, c("results", "open-decisions"), args,
                                      execution_deadline)
  read_bytes <- if (portable) pairwise_decisions_read_bytes else pairwise_decisions_retained_bytes
  directory <- destination %||% pairwise_decisions_run_directory(ref$store, ref$run_id)
  receipt_path <- pairwise_decisions_handoff_reply(report, directory, digest, version)
  fail <- function() pairwise_decisions_error("saved result handoff")
  if (!is.null(destination)) {
    bytes <- read_bytes(paste0(directory, "/handoff.json"), 16384L)
    if (!pairwise_batch_matches_sha(bytes, digest)) fail()
  }

  receipt <- pairwise_decisions_read_manifest(receipt_path, digest, limit = 16384L,
                                               read_bytes = read_bytes)
  cuts <- c("result_high_water_mark", "usage_high_water_mark", "event_high_water_mark")
  metadata_limit <- 1024L * 1024L
  # Managed portable artifacts are snapshotted and verified as streams. Keep
  # the earlier whole-file readers and their original bounds for archived cuts.
  rows_limit <- if (portable) 2^53 - 1 else 16L * metadata_limit
  if (!backend_json_object(receipt) || !identical(receipt[["handoff_version"]], version) ||
      !pairwise_batch_same(receipt, ref, c("run_id", "source_manifest_sha256")) ||
      !pairwise_sha256(receipt[["bundle_id"]]) ||
      !all(vapply(receipt[c(cuts, "result_rows")], pairwise_batch_count, logical(1L))) ||
      (receipt$result_high_water_mark == 0) != (receipt$result_rows == 0)) fail()
  descriptor <- receipt[["provenance_manifest"]]
  pairwise_decisions_check_handoff_file(descriptor, "application/json", metadata_limit, fail)
  pairwise_decisions_check_handoff_file(receipt[["results"]], "application/x-ndjson", rows_limit, fail)
  path <- if (portable) paste0(directory, "/", pairwise_decisions_object_path(descriptor$sha256)) else
    paste0(directory, "/decisions-provenance/", receipt$bundle_id, ".json")
  manifest <- pairwise_decisions_read_manifest(path, descriptor$sha256, metadata_limit,
                                               size = descriptor$byte_length,
                                               read_bytes = read_bytes)
  pairwise_decisions_check_bundle(manifest, reader$schemas, ref$run_id,
                                  ref$source_manifest_sha256, grouped = TRUE, provider = provider)
  if (!pairwise_batch_same(manifest, receipt, c("bundle_id", cuts))) fail()
  for (entry in manifest$files) {
    media <- if (endsWith(entry$name, ".jsonl")) "application/x-ndjson" else "text/csv"
    pairwise_decisions_check_handoff_file(entry[["artifact"]], media, rows_limit, fail)
  }
  pairwise_check_execution_deadline(execution_deadline)
  list(cut = list(manifest = manifest, directory = directory, provider = provider,
                  read_bytes = read_bytes, managed_stream = portable),
       receipt = receipt, manifest_path = path, handoff_sha256 = digest)
}

pairwise_decisions_handoff_reply <- function(report, directory, digest, version) {
  if (!pairwise_sha256(digest)) pairwise_decisions_error("saved result handoff")
  path <- paste0(directory, "/", pairwise_decisions_object_path(digest))
  if (!is.null(report$run_status) || !identical(names(report$artifacts), "handoff") ||
      !identical(pairwise_path(report$artifacts$handoff, "handoff"), path) ||
      !identical(report$data[["handoff_version"]], version) ||
      !identical(report$data[["handoff_sha256"]], digest)) pairwise_decisions_error("saved result handoff")
  path
}

pairwise_decisions_handoff_export <- function(receipt) {
  list(format = "jsonl", view = "canonical", result_high_water_mark = receipt$result_high_water_mark,
       row_count = receipt$result_rows, files = list(receipt$results))
}

pairwise_decisions_handoff_canonical <- function(opened) {
  receipt <- opened$receipt
  path <- paste0(opened$cut$directory, "/", receipt$results$relative_path)
  if (isTRUE(opened$cut$managed_stream)) {
    fail <- function() pairwise_decisions_error("canonical managed result export")
    entries <- pairwise_live_lines(path, receipt$results, receipt$result_rows, fail, function(line) {
      row <- pairwise_decisions_jsonl_record(line)
      list(row = row, hash = pairwise_decisions_result_hash(line, row))
    })
    return(list(rows = lapply(entries, `[[`, "row"), hashes = vapply(entries, `[[`, "", "hash")))
  }
  pairwise_decisions_canonical(path, receipt$results, receipt$result_rows, opened$cut$read_bytes)
}

pairwise_decisions_retained_bytes <- function(path, limit) {
  pairwise_read_retained_bytes(c("--read-retained", path, as.character(as.integer(limit))), limit)
}

pairwise_read_retained_bytes <- function(args, limit) {
  require_backend_package("fs")
  helper <- backend_exec_helper()
  if (is.null(helper)) {
    backend_process_error("The Linux retained-file reader is unavailable. Reinstall pairwiseLLM.",
                          "pairwisellm_backend_launch_failed")
  }
  result <- tryCatch(
    run_backend_process(helper, args, max_stdout_bytes = max(1L, limit), max_output_bytes = 4096L),
    pairwisellm_backend_process_error = function(e) NULL
  )
  if (identical(result$status, 0L)) charToRaw(result$stdout)
}

pairwise_decisions_check_handoff_file <- function(file, media, limit, fail) {
  if (!backend_json_object(file) || !identical(file[["schema_version"]], 1L) ||
      !identical(file[["media_type"]], media) || !pairwise_sha256(file[["sha256"]]) ||
      !identical(file[["relative_path"]], pairwise_decisions_object_path(file$sha256)) ||
      !pairwise_batch_count(file[["byte_length"]]) || file$byte_length > limit) fail()
}
