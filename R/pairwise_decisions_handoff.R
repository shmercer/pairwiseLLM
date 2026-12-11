#' Import a saved grouped Decisions result cut
#'
#' @param reference Path to a saved result reference, or to the original
#'   grouped OpenAI Decisions run reference from [prepare_pairwise_decisions_run()]
#'   or [write_pairwise_decisions_run_ref()].
#' @param handoff_sha256 Digest saved from `data.handoff_sha256` in the
#'   original JudgmentLLM `results publish-decisions` reply. Required with
#'   a run reference. With a result reference, omit it or supply the same digest.
#' @param executable Path to the installed JudgmentLLM console from the
#'   `comparative_decisions_result_reader` wheel in the compatibility record.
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
#'   store and schedule. A zero or partial cut retains all scheduled
#'   occurrences and only the outcomes and usage recorded at that cut.
#'   The reference, schedule and retained artifacts must be regular files at
#'   paths without symlinks. The saved schedule is limited to 16 MiB.
#'   Saving requires a new path without symlinks, empty components, `.` or `..`.
#'   Use a stable directory on the same Linux mount as the store, with support
#'   for unnamed temporary files and hard links. The saved result reference is
#'   limited to 16 KiB. Both operations require an already published cut.
#'   First publication to a separate destination requires backend support.
#'   Import applies the same scientific admission as
#'   [import_pairwise_decisions_results()] and preserves separately supplied
#'   confidence. Use [build_bt_data()] on the admitted model rows.
#' @seealso [import_pairwise_decisions_results()], [pairwise_decisions_status()]
#' @export
import_pairwise_decisions_result_cut <- function(reference, handoff_sha256 = NULL, executable = NULL,
                                                 reference_out = NULL) {
  if (!identical(Sys.info()[["sysname"]], "Linux") || !dir.exists("/proc/self/fd")) {
    pairwise_config_error("reference", "saved Decisions cut import requires Linux with procfs")
  }
  if (!is.null(handoff_sha256) && !pairwise_sha256(handoff_sha256)) {
    pairwise_config_error("handoff_sha256", "supply the saved SHA-256 of a published Decisions handoff")
  }
  saved <- pairwise_decisions_read_manifest(pairwise_path(reference, "reference"),
                                             read_bytes = pairwise_decisions_retained_bytes)
  result_reference <- backend_json_object(saved) &&
    identical(saved[["kind"]], "pairwise_grouped_decisions_result_cut")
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
  pairwise_batch_outside_store(pairwise_base_dir(tempdir()), ref$store, "tempdir")
  pin <- read_backend_pin()
  role <- "comparative_decisions_result_reader"
  reader <- pairwise_check_backend_identity(executable, pin, role, "comparative Decisions result cuts",
                                              "pairwisellm_decisions_backend")$backend
  opened <- pairwise_open_decisions_result_cut(ref, handoff_sha256, reader, pin[[role]]$handoff_version)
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
                                           schemas, run_id, seal, limit = 1024L * 1024L,
                                           read_bytes = pairwise_decisions_retained_bytes)
  if (!is.null(ref[["preparation_identity"]]) &&
      !identical(ref$preparation_identity, m[["preparation_identity"]])) {
    pairwise_decisions_run_error("the sealed preparation identity")
  }
  source <- pairwise_decisions_cut_source(cut$manifest, m, schedule, ref$store, ref$schedule_file)
  pairwise_decisions_check_run_seals(ref, m, source)
  occurrences <- pairwise_decisions_companion(cut, "occurrences.jsonl")
  schedule <- pairwise_bind_decisions_occurrences(schedule, occurrences, source, schemas, run_id)
  canonical <- pairwise_decisions_handoff_canonical(opened)
  mapped <- pairwise_decisions_admit_cut(cut, pairs, schedule, source, canonical, schemas, run_id, seal)
  if (!is.null(reference_out)) {
    pairwise_write_decisions_result_ref(reference_out, ref$store,
      list(kind = "pairwise_grouped_decisions_result_cut", schema_version = 1L, run = ref,
           handoff_sha256 = handoff_sha256, bundle_id = receipt$bundle_id))
  }
  list(mapping_version = 2L,
       provenance = list(backend_version = reader$version, compatibility_pin = pin[[role]],
                         run_id = run_id, store = ref$store, source_manifest_sha256 = seal,
                         handoff_sha256 = handoff_sha256, run_status = NULL,
                         cut_complete = mapped$cut_complete, source = source,
                         manifest_path = opened$manifest_path, manifest = cut$manifest,
                         canonical_export = pairwise_decisions_handoff_export(receipt)),
       audit = mapped$audit, scientific = mapped$scientific, model = mapped$model)
}

pairwise_write_decisions_result_ref <- function(path, store, record) {
  path <- pairwise_path(path, "reference_out")
  helper <- backend_exec_helper()
  result <- if (!is.null(helper)) tryCatch(
    run_backend_process(helper, c("--write-reference", store, path, pairwise_jsonl_line(record)),
                        max_output_bytes = 4096L),
    pairwisellm_backend_process_error = function(e) NULL
  )
  if (!identical(result$status, 0L)) {
    stop(errorCondition(
      paste("Could not save the Decisions result reference.",
            "Use a new path outside the original execution store on the same supported Linux mount,",
            "without symlinks, empty components, or dot components."),
      class = "pairwisellm_file_write_failed"
    ))
  }
  invisible(path)
}

pairwise_open_decisions_result_cut <- function(ref, digest, reader, version) {
  report <- pairwise_decisions_run_query(reader, ref, c("results", "open-decisions"),
                                        paste0("--handoff-sha256=", digest))
  pairwise_read_decisions_handoff(ref, digest, reader, version, report)
}

pairwise_decisions_run_directory <- function(store, run_id) {
  run_key <- paste0(openssl::sha256(charToRaw(enc2utf8(run_id))))
  paste0(sub("/$", "", store), "/runs/", run_key)
}

pairwise_publish_gemini_decisions <- function(backend, pin, args, run_id, store, seal, directory, m) {
  if (!identical(Sys.info()[["sysname"]], "Linux") || !dir.exists("/proc/self/fd")) {
    pairwise_config_error("store", "verified grouped Gemini Decisions publication requires Linux with procfs")
  }
  pairwise_batch_outside_store(pairwise_base_dir(tempdir()), store, "tempdir")
  status <- pairwise_batch_query(backend, c("runs", "status"), args, run_id, pairwise_decisions_error)
  path <- paste0(directory, "/manifest.json")
  if (is.null(status$run_status) ||
      !identical(status$artifacts[["store"]], store) ||
      !identical(status$artifacts[["run_directory"]], directory) ||
      !identical(status$artifacts[["manifest"]], path) ||
      !identical(status$data[["task_kind"]], m$task_kind) ||
      !pairwise_batch_same(status$data, m$generation, c("provider", "endpoint", "model"))) {
    pairwise_decisions_error("original sealed Gemini run")
  }
  pairwise_decisions_read_manifest(path, seal, limit = 1024L * 1024L,
                                  read_bytes = pairwise_decisions_retained_bytes)
  # V2 publication freshly verifies any cached companions, including the
  # Gemini rejection-to-result links. Ordinary provenance can reuse a cache.
  report <- pairwise_batch_query(backend, c("results", "publish-decisions"), args, run_id,
                                 pairwise_decisions_error)
  ref <- list(run_id = run_id, store = store, source_manifest_sha256 = seal)
  pairwise_read_decisions_handoff(ref, report$data[["handoff_sha256"]], backend,
                                  pin$handoff_version, report, provider = "gemini")
}

pairwise_read_decisions_handoff <- function(ref, digest, reader, version, report, provider = "openai") {
  fail <- function() pairwise_decisions_error("saved result handoff")
  if (!pairwise_sha256(digest)) fail()
  directory <- pairwise_decisions_run_directory(ref$store, ref$run_id)
  receipt_path <- paste0(directory, "/", pairwise_decisions_object_path(digest))
  if (!is.null(report$run_status) || !identical(names(report$artifacts), "handoff") ||
      !identical(report$artifacts$handoff, receipt_path) ||
      !identical(report$data[["handoff_version"]], version) ||
      !identical(report$data[["handoff_sha256"]], digest)) fail()

  receipt <- pairwise_decisions_read_manifest(receipt_path, digest, limit = 16384L,
                                               read_bytes = pairwise_decisions_retained_bytes)
  cuts <- c("result_high_water_mark", "usage_high_water_mark", "event_high_water_mark")
  metadata_limit <- 1024L * 1024L
  rows_limit <- 16L * metadata_limit
  if (!backend_json_object(receipt) || !identical(receipt[["handoff_version"]], version) ||
      !pairwise_batch_same(receipt, ref, c("run_id", "source_manifest_sha256")) ||
      !pairwise_sha256(receipt[["bundle_id"]]) ||
      !all(vapply(receipt[c(cuts, "result_rows")], pairwise_batch_count, logical(1L))) ||
      (receipt$result_high_water_mark == 0) != (receipt$result_rows == 0)) fail()
  descriptor <- receipt[["provenance_manifest"]]
  pairwise_decisions_check_handoff_file(descriptor, "application/json", metadata_limit, fail)
  pairwise_decisions_check_handoff_file(receipt[["results"]], "application/x-ndjson", rows_limit, fail)
  path <- paste0(directory, "/decisions-provenance/", receipt$bundle_id, ".json")
  manifest <- pairwise_decisions_read_manifest(path, descriptor$sha256, metadata_limit,
                                               size = descriptor$byte_length,
                                               read_bytes = pairwise_decisions_retained_bytes)
  pairwise_decisions_check_bundle(manifest, reader$schemas, ref$run_id,
                                  ref$source_manifest_sha256, grouped = TRUE, provider = provider)
  if (!pairwise_batch_same(manifest, receipt, c("bundle_id", cuts))) fail()
  for (entry in manifest$files) {
    media <- if (endsWith(entry$name, ".jsonl")) "application/x-ndjson" else "text/csv"
    pairwise_decisions_check_handoff_file(entry[["artifact"]], media, rows_limit, fail)
  }
  list(cut = list(manifest = manifest, directory = directory, provider = provider,
                  read_bytes = pairwise_decisions_retained_bytes),
       receipt = receipt, manifest_path = path, handoff_sha256 = digest)
}

pairwise_decisions_handoff_export <- function(receipt) {
  list(format = "jsonl", view = "canonical", result_high_water_mark = receipt$result_high_water_mark,
       row_count = receipt$result_rows, files = list(receipt$results))
}

pairwise_decisions_handoff_canonical <- function(opened) {
  receipt <- opened$receipt
  pairwise_decisions_canonical(paste0(opened$cut$directory, "/", receipt$results$relative_path),
                              receipt$results, receipt$result_rows, pairwise_decisions_retained_bytes)
}

pairwise_decisions_retained_bytes <- function(path, limit) {
  require_backend_package("fs")
  helper <- backend_exec_helper()
  if (is.null(helper)) {
    backend_process_error("The Linux retained-file reader is unavailable. Reinstall pairwiseLLM.",
                          "pairwisellm_backend_launch_failed")
  }
  result <- tryCatch(
    run_backend_process(helper, c("--read-retained", path, as.character(as.integer(limit))),
                        max_stdout_bytes = max(1L, limit), max_output_bytes = 4096L),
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
