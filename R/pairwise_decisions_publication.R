#' Publish a grouped comparative Decisions research cut
#'
#' @param reference For bound Jev or independent Gemini, the original run reference from
#'   [prepare_pairwise_decisions_run()]. Omit the run coordinates, destination
#'   and `source_quiescent` to publish a settled cut in the original store.
#'   `reference_out` is optional in this form. For Jev, use the exact
#'   installation recorded in the run reference for publication and reopen.
#' @param run_id Exact JudgmentLLM run ID recorded at dispatch.
#' @param store Original local JudgmentLLM execution store.
#' @param source_manifest_sha256 SHA-256 of the original sealed executable manifest.
#' @param schedule_file Original file from [write_pairwise_decisions_schedule()].
#' @param destination New cut directory for publication, or the exact directory
#'   reserved for the original publication attempt when recovering.
#' @param reference_out New file in an existing directory outside both the
#'   execution store and the cut directory.
#' @param source_quiescent Set to `TRUE` to confirm the original store is cleanly
#'   closed and will stay quiescent throughout publication.
#' @param executable Installed console from the verified wheel in the
#'   compatibility record. Use `gemini_comparative_decisions_live` for a bound
#'   Gemini live run and `comparative_decisions_external_cut` for earlier runs.
#'   With `NULL`, use the usual [pairwisellm_backend()] discovery options.
#' @param handoff_sha256 Optional exact digest from the original publication
#'   reply. When omitted for recovery, hash the bounded `handoff.json` in the
#'   trusted directory reserved exclusively for the original attempt. The cut
#'   and its parent must still be caller-owned and free of group or other write
#'   access. Their ancestors must still meet the publication trust requirements.
#' @param cut_id Optional exact managed cut ID reported by JudgmentLLM when
#'   publication did not complete. Use it with the original run reference
#'   and a separate export directory to regenerate the sealed selection.
#' @param progress Show publication progress. `NULL` follows interactive R.
#' @return The verified cut, as in [import_pairwise_decisions_result_cut()],
#'   with `provenance$handoff_sha256` and, for a separate cut,
#'   `provenance$destination`. A saved result reference pins the receipt, bundle
#'   and original run and schedule seals for a fresh R session.
#' @details Managed publication uses the original run reference and a separate
#'   output directory. Supply the independently recorded
#'   `source_manifest_sha256` if using an earlier ordinary synthetic reference.
#'   Save the returned digest with the original reference and export.
#'   For a managed provider-backed run, pass only its saved `reference` to
#'   save an export and result reference next to the run. Repeating the same
#'   call reopens the existing cut. Use a new explicit destination for a
#'   later cut. The returned `result_reference` selects the verified cut.
#'
#'   Historical bound Jev publication verifies the original stored run and writes
#'   the settled cut in that store. The backend refuses unsettled execution.
#'   Reopen a saved result reference with [import_pairwise_decisions_result_cut()].
#'
#'   Historical separate-directory publication uses the original, checkpointed registry for one
#'   immutable read transaction. The registry and its directory must already be
#'   non-writable by the publishing process and free of WAL, SHM and rollback
#'   journals. Stop writers and cleanly close the store before publication.
#'   Keep its contents, paths and mount topology stable, including across
#'   accounts and filesystem aliases. Reads can advance access timestamps.
#'
#'   Use stable paths without symlinks or dot components on the same local Linux
#'   mount with procfs. The cut's parent must already exist, be owned by the
#'   caller and have no group or other write access. JudgmentLLM checks trusted
#'   ancestors, overlap and atomic no-replace publication. The filesystem must
#'   support directory sync and atomic no-replace rename for the cut, and
#'   unnamed temporary files and hard links for the reference. The reference
#'   cannot be written into a backing directory also mounted inside the store
#'   or cut.
#'
#'   Supports verified independent bound Gemini Developer live or managed bulk-live,
#'   and auto-grouped V4 OpenAI live and Gemini Developer live
#'   or managed bulk-live comparative Decisions. The cut and its reference
#'   preserve zero, partial and complete selections and use the existing
#'   scientific admission rules. Keep the original store, schedule, external cut
#'   and saved reference. Reopen uses verified files and requires neither
#'   SQLite access nor provider execution.
#'
#'   If the reply or reference save is interrupted after publication, recover
#'   the exact surviving cut with `recover_pairwise_decisions_result_cut()`.
#'   For a managed export, pass the original run `reference` and its reserved
#'   `destination`. This verifies the named receipt and files without scoring
#'   or selecting a new cut. For a bound run, `reference_out` can save the
#'   verified result reference. For an ordinary synthetic run, keep its
#'   original reference, recovered digest and destination together.
#'   When publication reports a sealed `cut_id` before a receipt is available,
#'   pass that ID to regenerate exactly that selection. If neither a receipt
#'   nor a sealed cut ID is available, keep the original store and destination
#'   for reconciliation. Historical external recovery uses the original run
#'   coordinates and reserved destination.
#' @seealso [import_pairwise_decisions_result_cut()], [write_pairwise_decisions_schedule()]
#' @family saved comparative Decisions cuts
#' @export
publish_pairwise_decisions_result_cut <- function(run_id, store, source_manifest_sha256, schedule_file,
                                                  destination, reference_out, source_quiescent = FALSE,
                                                  executable = NULL, reference = NULL, cut_id = NULL,
                                                  progress = NULL) {
  report <- pairwise_operation_progress(progress, "Decisions")
  if (!is.null(cut_id) && !pairwise_sha256(cut_id)) {
    pairwise_config_error("cut_id", "supply an exact SHA-256 managed cut ID")
  }
  if (!is.null(reference)) {
    reference <- pairwise_project_reference_path(reference, "decisions", executable)
    ordinary <- pairwise_has_ordinary_decisions_reference(reference)
    saved <- if (!ordinary) pairwise_decisions_read_run_ref(reference)
    if (!ordinary && pairwise_managed_decisions_reference(saved, read_backend_pin())) {
      if (!missing(run_id) || !missing(store) || !missing(source_manifest_sha256) ||
          !missing(schedule_file) || !missing(source_quiescent)) {
        pairwise_config_error("reference", "supply the original managed reference and a separate export directory")
      }
      automatic <- missing(destination)
      if (automatic) {
        reference_path <- pairwise_path(reference, "reference")
        destination <- paste0(reference_path, ".result-cut")
        if (missing(reference_out)) reference_out <- paste0(reference_path, ".result.json")
        if (is.null(cut_id) && pairwise_decisions_record_exists(reference_out)) {
          existing <- pairwise_decisions_read_manifest(reference_out, limit = 16384L)
          if (!identical(existing$run, saved) || !identical(existing$destination, destination)) {
            pairwise_decisions_run_error("the original run and destination of the saved result reference")
          }
          result <- if (pairwise_managed_decisions_default_cut(saved$backend$package_payload_sha256) &&
                        identical(reference_out, paste0(reference_path, ".result.json"))) {
            import_pairwise_decisions_result_cut(reference, executable = executable, progress = progress)
          } else {
            import_pairwise_decisions_result_cut(reference_out, executable = executable, progress = progress)
          }
          result$result_reference <- reference_out
          return(result)
        }
        if (is.null(cut_id) && pairwise_decisions_record_exists(file.path(destination, "handoff.json"))) {
          result <- recover_pairwise_decisions_result_cut(destination = destination,
            reference_out = reference_out, executable = executable, reference = reference)
          result$result_reference <- reference_out
          return(result)
        }
      }
      if (!is.null(report)) report("Verifying the original run for publication")
      backend <- pairwise_decisions_run_backend(saved, executable)
      target <- pairwise_decisions_run_target(saved, backend)
      if (!is.null(report)) report("Publishing and verifying the saved result cut")
      opened <- pairwise_publish_managed_decisions(saved, backend, destination, cut_id, reference,
        wait_callback = if (!is.null(report)) function() report())
      mapped <- pairwise_map_decisions_result_cut(opened, target$pairs, target$schedule,
                                                 target$source, backend$schemas, saved)
      pin <- saved$backend
      result <- pairwise_decisions_result_cut_value(mapped, opened, saved, target$source, backend, pin)
      result$provenance$destination <- opened$cut$directory
      if (!missing(reference_out)) {
        pairwise_managed_cut_reference(reference_out, saved, opened)
        if (automatic) result$result_reference <- reference_out
      }
      if (!is.null(report)) report("Result cut published and verified")
      return(result)
    }
    if (!missing(run_id) || !missing(store) || (!ordinary && !missing(source_manifest_sha256)) ||
        !missing(schedule_file) || (!ordinary && !missing(destination)) || !missing(source_quiescent)) {
      pairwise_config_error("reference", "use only the original bound run reference for in-store publication")
    }
    if (ordinary) {
      if (!missing(reference_out)) {
        pairwise_config_error("reference_out", "save the handoff digest with the original ordinary Decisions reference")
      }
      intent <- pairwise_read_ordinary_decisions(reference)
      seal <- pairwise_saved_ordinary_decisions_seal(intent,
        if (!missing(source_manifest_sha256)) source_manifest_sha256)
      checked <- pairwise_ordinary_decisions_backend(executable, intent)
      target <- pairwise_ordinary_decisions_status(intent, checked$backend, seal)
      pairwise_ordinary_decisions_pair_source(target)
      if (!is.null(checked$backend$managed)) {
        if (missing(destination)) pairwise_config_error("destination", "use a separate managed export directory")
        destination <- pairwise_external_decisions_destination(destination, intent$store)
        reply <- pairwise_managed_decisions_publication(target$status$reference, checked$backend,
                                                        destination, cut_id, reference)
      } else if (!missing(destination)) {
        pairwise_config_error("destination", "only managed synthetic Decisions uses a separate export directory")
      } else {
        if (!is.null(cut_id)) pairwise_config_error("cut_id", "use the original managed Decisions run reference")
        reply <- pairwise_decisions_run_query(checked$backend, target$status$reference,
          c("results", "publish-decisions"), "--snapshot")
      }
      digest <- reply$data$handoff_sha256
      if (!identical(reply$data$handoff_version, checked$pin$decisions_snapshot_version) ||
          !pairwise_sha256(digest)) pairwise_decisions_error("ordinary Decisions snapshot")
      imported <- import_pairwise_decisions_result_cut(reference, digest, executable,
        destination = if (!missing(destination)) destination)
      if (!identical(imported$provenance$source_manifest_sha256, seal) ||
          !pairwise_batch_json_same(imported$provenance$coverage, reply$data$coverage)) {
        pairwise_decisions_error("ordinary Decisions snapshot coverage")
      }
      return(imported)
    }
    if (!is.null(cut_id)) pairwise_config_error("cut_id", "use the original managed Decisions run reference")
    ref <- saved
    provider <- pairwise_decisions_run_provider(ref)
    if (!(identical(provider, "typesafe") ||
          (identical(provider, "gemini") &&
           identical(ref$backend, read_backend_pin()$gemini_comparative_decisions_independent)))) {
      pairwise_config_error("reference", "supply an original supported bound run reference")
    }
    pairwise_decisions_cut_linux("reference")
    backend <- pairwise_decisions_run_backend(ref, executable)
    target <- pairwise_decisions_run_target(ref, backend)
    start_path <- pairwise_decisions_start_path(ref)
    if (!pairwise_decisions_record_exists(start_path) ||
        !identical(pairwise_decisions_read_run_ref(start_path), ref)) {
      pairwise_decisions_run_error("the original start record")
    }
    if (!missing(reference_out)) {
      pairwise_check_decisions_output(pairwise_path(reference_out, "reference_out"),
                                      ref$store, "reference_out")
    }
    reply <- pairwise_decisions_run_query(backend, ref, c("results", "publish-decisions"))
    digest <- reply$data[["handoff_sha256"]]
    pairwise_decisions_handoff_reply(reply, target$directory, digest, ref$backend$handoff_version)
    return(import_pairwise_decisions_result_cut(reference, digest, executable,
                                                if (!missing(reference_out)) reference_out))
  }
  if (!is.null(cut_id)) pairwise_config_error("cut_id", "use the original managed Decisions run reference")
  if (!identical(source_quiescent, TRUE)) {
    pairwise_config_error("source_quiescent", "confirm the original store is cleanly closed and quiescent")
  }
  target <- pairwise_external_decisions_target(run_id, store, source_manifest_sha256, schedule_file)
  destination <- pairwise_external_decisions_destination(destination, target$ref$store)
  reference_out <- pairwise_path(reference_out, "reference_out")
  pairwise_batch_outside_store(reference_out, destination, "reference_out")
  pairwise_check_decisions_output(reference_out, target$ref$store, "reference_out")
  pairwise_check_decisions_output(destination, target$ref$store, "destination")
  reader <- pairwise_external_decisions_reader(executable, target)
  reply <- pairwise_decisions_run_query(reader$backend, target$ref, c("results", "publish-decisions"),
    c(paste0("--destination=", destination), "--source-quiescent"))
  digest <- reply$data[["handoff_sha256"]]
  pairwise_decisions_handoff_reply(reply, destination, digest, reader$pin$handoff_version)
  pairwise_external_decisions_import(target, destination, digest, reader, reference_out)
}

#' @rdname publish_pairwise_decisions_result_cut
#' @export
recover_pairwise_decisions_result_cut <- function(run_id, store, source_manifest_sha256, schedule_file,
                                                  destination, reference_out, handoff_sha256 = NULL,
                                                  executable = NULL, reference = NULL) {
  if (!is.null(reference)) {
    reference <- pairwise_project_reference_path(reference, "decisions", executable)
    if (!missing(run_id) || !missing(store) || !missing(source_manifest_sha256) ||
        !missing(schedule_file) || missing(destination)) {
      pairwise_config_error("reference", "supply the original managed reference and reserved export directory")
    }
    ordinary <- pairwise_has_ordinary_decisions_reference(reference)
    if (ordinary) {
      ref <- pairwise_read_ordinary_decisions(reference, portable = TRUE)
      checked <- pairwise_ordinary_decisions_backend(executable, ref)
      if (is.null(checked$backend$managed) || !missing(reference_out)) {
        pairwise_config_error("reference", "use the original managed synthetic reference and keep its recovered digest separately")
      }
    } else {
      ref <- pairwise_decisions_read_run_ref(reference)
      if (!pairwise_managed_decisions_reference(ref, read_backend_pin())) {
        pairwise_config_error("reference", "use the original managed Decisions run reference")
      }
    }
    destination <- pairwise_external_decisions_destination(destination, ref$store)
    payload <- if (ordinary) ref$backend_payload_sha256 else ref$backend$package_payload_sha256
    if (is.null(handoff_sha256) && pairwise_managed_decisions_default_cut(payload)) {
      backend <- if (ordinary) checked$backend else pairwise_decisions_run_backend(ref, executable)
      reply <- pairwise_managed_decisions_publication(ref, backend, destination, recover_bound = TRUE)
      handoff_sha256 <- reply$data$handoff_sha256
    }
    if (is.null(handoff_sha256)) {
      path <- file.path(destination, "handoff.json")
      bytes <- if (identical(pairwise_saved_run_real_path(path), path)) {
        pairwise_batch_read_bytes(path, 16384L)
      }
      if (!length(bytes) || length(bytes) > 16384L) {
        pairwise_decisions_error("published receipt in the reserved managed export directory")
      }
      handoff_sha256 <- paste0(openssl::sha256(bytes))
    }
    return(import_pairwise_decisions_result_cut(reference, handoff_sha256, executable,
      reference_out = if (!missing(reference_out)) reference_out, destination = destination))
  }
  target <- pairwise_external_decisions_target(run_id, store, source_manifest_sha256, schedule_file)
  destination <- pairwise_external_decisions_destination(destination, target$ref$store)
  reference_out <- pairwise_path(reference_out, "reference_out")
  if (is.null(handoff_sha256)) {
    bytes <- pairwise_read_retained_bytes(c("--read-recovery-receipt", destination), 16384L)
    if (!length(bytes)) {
      pairwise_decisions_error("publication recovery receipt in the trusted cut directory")
    }
    handoff_sha256 <- paste0(openssl::sha256(bytes))
  }
  pairwise_external_decisions_import(target, destination, handoff_sha256,
    pairwise_external_decisions_reader(executable, target), reference_out)
}

pairwise_external_decisions_target <- function(run_id, store, seal, schedule_file) {
  pairwise_decisions_cut_linux("store")
  if (!pairwise_id(run_id) || !pairwise_sha256(seal)) {
    pairwise_config_error("run_id", "supply the original run ID and SHA-256 of its sealed executable manifest")
  }
  store <- pairwise_path(store, "store")
  if (!identical(store, pairwise_base_dir(store))) {
    pairwise_config_error("store", "use the original store path without symlinks or dot components")
  }
  pairwise_batch_outside_store(pairwise_base_dir(tempdir()), store, "tempdir")
  schedule_file <- pairwise_path(schedule_file, "schedule_file")
  path <- paste0(pairwise_decisions_run_directory(store, run_id), "/manifest.json")
  m <- pairwise_decisions_read_manifest(path, seal, limit = 1024L * 1024L,
                                       read_bytes = pairwise_decisions_retained_bytes)
  provider <- if (backend_json_object(m) && backend_json_object(m[["generation"]])) {
    m$generation[["provider"]]
  }
  if (!pairwise_string(provider) || !provider %in% c("openai", "gemini")) {
    pairwise_decisions_error("sealed grouped OpenAI or Gemini route")
  }
  pairwise_decisions_check_source_manifest(m, read_backend_pin()$schemas, run_id, provider)
  grouping <- m$execution[["request_grouping"]]
  if (!backend_json_object(grouping) || !identical(grouping[["mode"]], "auto")) {
    pairwise_decisions_error("sealed automatic grouping")
  }
  saved_schedule <- pairwise_decisions_retained_bytes(schedule_file, 16L * 1024L * 1024L)
  if (!length(saved_schedule)) pairwise_decisions_error("schedule commitment")
  pairs <- pairwise_decode_decisions_schedule(saved_schedule)
  schedule <- pairwise_grouped_decisions_schedule(pairs)
  schedule$saved_bytes <- saved_schedule
  source <- pairwise_decisions_schedule_source(m, schedule, store, schedule_file)
  source$mode <- m$execution$mode
  if (identical(provider, "gemini") && !is.null(m[["bound_start_identity_sha256"]])) {
    source$bound_gemini <- TRUE
  }
  ref <- list(run_id = run_id, store = store, source_manifest_sha256 = seal, schedule_file = schedule_file,
              configuration_sha256 = m[["configuration_sha256"]], schedule_sha256 = source$schedule_sha256)
  pairwise_decisions_check_run_seals(ref, m, source)
  list(ref = ref, provider = provider, manifest = m, pairs = pairs, schedule = schedule, source = source)
}

pairwise_external_decisions_destination <- function(destination, store) {
  destination <- pairwise_path(destination, "destination")
  if (grepl("//|/([.]|[.][.])(/|$)|/$", destination)) {
    pairwise_config_error("destination", "use a path without empty or dot components")
  }
  pairwise_batch_outside_store(destination, store, "destination")
  if (startsWith(store, paste0(destination, "/"))) {
    pairwise_config_error("destination", "use a directory separate from the original execution store")
  }
  destination
}

pairwise_external_decisions_reader <- function(executable, target = NULL) {
  pin <- read_backend_pin()
  role <- if (isTRUE(target$source[["bound_gemini"]])) {
    "gemini_comparative_decisions_live"
  } else {
    "comparative_decisions_external_cut"
  }
  reader <- pairwise_check_backend_identity(executable, pin, role, "external comparative Decisions cuts",
                                             "pairwisellm_decisions_backend")$backend
  list(backend = reader, pin = pin[[role]])
}

pairwise_import_external_decisions_ref <- function(saved, digest, executable, reference_out) {
  fail <- function() pairwise_decisions_error("saved external result reference")
  fields <- c("kind", "schema_version", "run", "handoff_sha256", "bundle_id", "destination")
  ref <- saved$run
  run_fields <- c("run_id", "store", "source_manifest_sha256", "schedule_file",
                  "configuration_sha256", "schedule_sha256")
  if (!setequal(names(saved), fields) || !backend_json_object(ref) ||
      !setequal(names(ref), run_fields) || !pairwise_sha256(saved$handoff_sha256) ||
      !pairwise_sha256(saved$bundle_id) || !pairwise_sha256(ref$configuration_sha256) ||
      !pairwise_sha256(ref$schedule_sha256) ||
      (!is.null(digest) && !identical(digest, saved$handoff_sha256))) fail()
  target <- pairwise_external_decisions_target(ref$run_id, ref$store, ref$source_manifest_sha256,
                                                ref$schedule_file)
  destination <- pairwise_external_decisions_destination(saved$destination, target$ref$store)
  if (!identical(destination, saved$destination) ||
      !pairwise_batch_same(ref, target$ref, run_fields)) fail()
  pairwise_external_decisions_import(target, destination, saved$handoff_sha256,
    pairwise_external_decisions_reader(executable, target), reference_out, saved$bundle_id)
}

pairwise_external_decisions_import <- function(target, destination, digest, reader, reference_out,
                                                bundle_id = NULL) {
  ref <- target$ref
  if (!is.null(reference_out)) {
    reference_out <- pairwise_path(reference_out, "reference_out")
    pairwise_check_decisions_output(reference_out, ref$store, "reference_out", cut = destination)
  }
  opened <- pairwise_open_decisions_result_cut(ref, digest, reader$backend, reader$pin$handoff_version,
                                               target$provider, destination)
  if (!is.null(bundle_id) && !identical(bundle_id, opened$receipt$bundle_id)) {
    pairwise_decisions_error("bundle ID in the saved result reference")
  }
  pairwise_decisions_check_cut_source(opened$cut$manifest, target$manifest)
  mapped <- pairwise_map_decisions_result_cut(opened, target$pairs, target$schedule, target$source,
                                              reader$backend$schemas, ref)
  if (!is.null(reference_out)) {
    pairwise_write_decisions_result_ref(reference_out, ref$store,
      list(kind = "pairwise_grouped_decisions_result_cut", schema_version = 2L, run = ref,
           handoff_sha256 = digest, bundle_id = opened$receipt$bundle_id, destination = destination),
      cut = destination)
  }
  value <- pairwise_decisions_result_cut_value(mapped, opened, ref, target$source, reader$backend, reader$pin)
  value$provenance$destination <- destination
  value
}
