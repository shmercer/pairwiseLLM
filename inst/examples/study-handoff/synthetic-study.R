# Copy this script into an RStudio project. Edit the fictional materials,
# source it, and call run_synthetic_study() to plan, preview, and run offline.
# Save the printed handoff digest to reopen the same results in a new session.

prepare_synthetic_study <- function(folder = "synthetic-writing-study") {
  setup <- pairwiseLLM::check_setup(quiet = FALSE)
  if (!identical(setup$build$status, "verified")) {
    stop("Use the reviewed JudgmentLLM installation described in the study setup guide.")
  }
  if (!dir.create(folder, mode = "0700")) {
    stop("Choose a new folder in your project.")
  }
  file <- function(name) file.path(folder, name)

  # Edit these fictional samples and the assessment materials.
  writing <- data.frame(
    item_id = c("001", "007"),
    text = c("Keep the footbridge open. It is the only dry route to school after rain.",
             "The town should keep the crossing open because many families use it.")
  )
  criteria <- data.frame(
    trait_id = c("support", "clarity"),
    name = c("Evidence", "Clarity"),
    description = c("Choose the response with a more specific reason.",
                    "Choose the response that states its recommendation more clearly.")
  )
  responses <- pairwiseLLM::write_pairwise_responses(writing, file("writing.jsonl"))
  # Each of two repetitions presents both orientations, in a fixed order.
  schedule <- pairwiseLLM::make_pairwise_batch_schedule(data.frame(ID1 = "001", ID2 = "007"),
    criteria, repetitions = 2L, include_reversals = TRUE)
  pair_file <- pairwiseLLM::write_pairwise_pairs(schedule, file("pairs.jsonl"))

  # Keep this explicit synthetic selector for the offline example. A provider
  # study needs its own authorized provider, endpoint, model, execution mode,
  # grouping, controls and setup. Save that study in a new project folder.
  spec <- pairwiseLLM::pairwise_spec("mock", "synthetic", "offline-decisions", responses, criteria,
    pairs = pair_file, schema_version = 4L,
    execution = pairwiseLLM::pairwise_execution(mode = "live",
      request_grouping = list(mode = "single")))
  plan <- pairwiseLLM::plan_pairwise(spec, schedule = schedule)
  print(plan[c("mode", "criterion_ids", "presentations", "orientation", "intentional_repeats",
               "logical_tasks", "requests", "estimated_cost")])
  print(schedule[c("pair_uid", "trait_id", "presented_order", "repetition_index")])
  preview <- pairwiseLLM::preview_pairwise(spec, schedule$pair_uid[[1L]])
  cat(preview$data$text, "\n")
  # Provider usage and charges are unavailable for this synthetic study.
  invisible(list(spec = spec, schedule = schedule, plan = plan, preview = preview))
}


run_synthetic_study <- function(folder = "synthetic-writing-study", progress = interactive()) {
  study <- prepare_synthetic_study(folder)
  store <- file.path(folder, "store")
  if (!dir.create(store, mode = "0700")) stop("Could not create the study store.")
  reference <- file.path(folder, "writing.decisions-run.json")
  status <- pairwiseLLM::run_pairwise_decisions(study$spec, "writing-study", store, reference,
    progress = progress)
  message("Synthetic run status: ", status$run_status)
  save_synthetic_study(folder)
}

save_synthetic_study <- function(folder = "synthetic-writing-study", source_manifest_sha256 = NULL) {
  reference <- file.path(folder, "writing.decisions-run.json")
  setup <- pairwiseLLM::check_setup(quiet = TRUE, details = TRUE)
  stopifnot(identical(setup$build$status, "verified"))
  managed <- !is.null(setup$build$managed)
  cut <- if (managed) {
    destination <- tempfile("managed-decisions-", tmpdir = folder)
    message("Reserved managed export directory: ", destination)
    pairwiseLLM::publish_pairwise_decisions_result_cut(reference = reference,
      source_manifest_sha256 = source_manifest_sha256, destination = destination)
  } else pairwiseLLM::publish_pairwise_decisions_result_cut(reference = reference,
    source_manifest_sha256 = source_manifest_sha256)
  path <- file.path(folder, paste0("cut-", cut$provenance$handoff_sha256))
  if (!dir.create(path, mode = "0700")) stop("The selected cut already has an export.")
  if (managed) {
    handoff <- file.path(path, "handoff")
    if (!file.rename(cut$provenance$destination, handoff)) {
      stop("Could not move the verified handoff into the evidence folder. Keep the reserved export directory.")
    }
    cut$provenance$destination <- normalizePath(handoff, winslash = "/", mustWork = TRUE)
  }
  export_synthetic_study(cut, path)
}

reopen_synthetic_study <- function(folder = "synthetic-writing-study", handoff_sha256) {
  stopifnot(is.character(handoff_sha256), length(handoff_sha256) == 1L,
            grepl("^[0-9a-f]{64}$", handoff_sha256))
  reference <- file.path(folder, "writing.decisions-run.json")
  print(pairwiseLLM::list_pairwise_runs(folder))
  handoff <- file.path(folder, paste0("cut-", handoff_sha256), "handoff")
  cut <- pairwiseLLM::import_pairwise_decisions_result_cut(reference, handoff_sha256,
    destination = if (dir.exists(handoff)) handoff)
  print(cut$provenance$coverage)
  print(cut$scientific[c("pair_uid", "trait_id", "presented_order", "repetition_index", "winner_id")])
  invisible(cut)
}

synthetic_bt_data <- function(cut, criterion) {
  if (!is.character(criterion) || length(criterion) != 1L ||
      !criterion %in% cut$model$trait_id) {
    stop("Choose one criterion ID with admitted judgments, such as 'support'.")
  }
  pairwiseLLM::build_bt_data(cut$model[cut$model$trait_id == criterion, , drop = FALSE])
}

export_synthetic_study <- function(cut, folder) {
  # Keep the scientific denominator and physical usage separate. Missing
  # simulated usage is unknown. The synthetic run incurred no provider charges.
  scientific <- cut$scientific
  scientific$synthetic <- TRUE
  scientific$original_order <- vapply(scientific$original_order, paste, "", collapse = " ")
  scientific$presented_order <- vapply(scientific$presented_order, paste, "", collapse = " ")
  usage <- pairwiseLLM::pairwise_request_usage(cut)
  usage$synthetic <- TRUE
  utils::write.csv(scientific, file.path(folder, "synthetic-judgments.csv"), row.names = FALSE)
  utils::write.csv(usage, file.path(folder, "synthetic-physical-usage.csv"), row.names = FALSE)
  saveRDS(cut, file.path(folder, "synthetic-results.rds"))
  message("Synthetic evidence. Saved handoff SHA-256 ", cut$provenance$handoff_sha256)
  invisible(cut)
}
