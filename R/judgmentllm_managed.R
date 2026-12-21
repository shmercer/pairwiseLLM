pairwise_managed_backend_role <- "managed_study_backend"

pairwise_verify_managed_backend <- function(backend, pin = read_backend_pin()[[pairwise_managed_backend_role]]) {
  process <- run_backend_process(backend$executable, c("installed-identity", "--managed", "--json"),
                                 timeout = 30, max_output_bytes = 4096L)
  report <- if (identical(process$status, 0L)) {
    tryCatch(parse_backend_control(process$stdout, "installed-identity"),
             pairwisellm_invalid_backend_control = function(e) NULL)
  }
  identity <- report$data
  platform <- switch(unname(Sys.info()[["sysname"]]), Linux = "linux", Darwin = "darwin",
                     Windows = "win32", "unsupported")
  runtime <- pin$runtimes[[platform]]
  if (!identical(report$status, "ok") || !is.null(report$error) || !is.null(report$run_id) ||
      !is.null(report$run_status) || length(report$artifacts) || is.null(runtime) ||
      !identical(identity$managed_installation_version, pin$managed_installation_version) ||
      !identical(identity$package_version, pin$version) ||
      !identical(identity$package_payload_sha256, pin$package_payload_sha256) ||
      !identical(identity$runtime_platform, platform) ||
      !identical(identity$managed_runtime_profile_id, runtime$profile_id) ||
      !identical(identity$runtime_archive_sha256, runtime$archive_sha256)) {
    stop(errorCondition(
      "Select the reviewed JudgmentLLM wheel installed with its qualified managed runtime.",
      class = "pairwisellm_managed_backend_unavailable"))
  }
  identity
}

pairwise_initialize_managed_store <- function(backend, store) {
  process <- run_backend_process(backend$executable, c("runs", "init", paste0("--store=", store), "--json"),
                                 timeout = 30, max_output_bytes = 4096L)
  report <- parse_backend_control(process$stdout, "runs")
  if (!identical(process$status, 0L) || !identical(report$status, "ok") || !is.null(report$error) ||
      !is.null(report$run_id) || !is.null(report$run_status) ||
      !identical(report$data$storage_report_version, 1L)) {
    pairwise_backend_command_error("runs init", process$status, report$error$category)
  }
}

pairwise_managed_decisions_source <- function(source, manifest, provider) {
  source$mode <- manifest$execution$mode
  source$bound_jev <- identical(provider, "typesafe")
  source$bound_gemini <- identical(provider, "gemini")
  source$independent <- identical(manifest$execution$request_grouping$mode, "single")
  source
}


pairwise_publish_managed_decisions <- function(ref, backend, destination) {
  destination <- pairwise_external_decisions_destination(destination, ref$store)
  reply <- pairwise_decisions_run_query(backend, ref, c("results", "publish-decisions"),
    c("--snapshot", paste0("--destination=", destination)))
  digest <- reply$data$handoff_sha256
  version <- read_backend_pin()[[pairwise_managed_backend_role]]$decisions_snapshot_version
  pairwise_open_decisions_result_cut(ref, digest, backend, version,
    provider = pairwise_decisions_run_provider(ref), destination = destination)
}


pairwise_managed_cut_reference <- function(path, ref, opened) {
  path <- pairwise_path(path, "reference_out")
  pairwise_batch_outside_store(path, ref$store, "reference_out")
  pairwise_batch_outside_store(path, opened$cut$directory, "reference_out")
  record <- list(kind = "pairwise_managed_decisions_result_cut", schema_version = 1L,
    run = ref, destination = opened$cut$directory, handoff_sha256 = opened$handoff_sha256,
    bundle_id = opened$receipt$bundle_id)
  pairwise_write_decisions_record(path, record)
}
