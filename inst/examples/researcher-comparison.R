# Work through these sections in RStudio with pairwiseLLM 1.6.0.9001 and
# JudgmentLLM 0.1.0a4. The responses are invented.
# Full capture retains input and output in the local run record. Keep the
# project reference and export only the evidence you intend to share.
# If a reference is missing, find the original with pairwiseLLM::list_pairwise_runs().

# In RStudio set lesson to "local" to prepare and preview with no provider,
# "synthetic" for a complete mock rehearsal, or "reopen" in a fresh session.
lesson <- intersect(commandArgs(trailingOnly = TRUE), c("local", "synthetic", "reopen"))
if (!length(lesson)) lesson <- "design"
# Choose a writable project path for the saved run references.
study_path <- file.path(getwd(), "footbridge-comparison-study")

## ---- materials
task <- "Should our town keep the footbridge? State a position and give a reason."
responses <- data.frame(
  item_id = c("010", "001", "002"),
  text = c("Keep it. Pupils cross the bridge to get to school.",
           "Keep it. It is good for the town.",
           "Replace it. The uneven boards make it hard to use a wheelchair.")
)
# When importing your own CSV, keep item_id and text as character.
stopifnot(!anyDuplicated(responses$item_id))
criteria <- data.frame(
  trait_id = "reason", name = "Supporting reason",
  description = paste(task, "Prefer the response with the more concrete reason.")
)
# Start with authored pairs. make_pairs() can alternatively enumerate every
# pair. Compare the connected design with and without reversed presentations.
pairs <- data.frame(ID1 = c("010", "001", "010"), ID2 = c("001", "002", "002"))
all_pairs <- pairwiseLLM::make_pairs(data.frame(ID = responses$item_id, text = responses$text))
stopifnot(nrow(pairs) == nrow(all_pairs), all(pairs$ID1 != pairs$ID2))
pilot <- pairwiseLLM::make_pairwise_batch_schedule(pairs[1, , drop = FALSE], criteria)
schedule <- pairwiseLLM::make_pairwise_batch_schedule(pairs, criteria, repetitions = 1L,
                                                       include_reversals = TRUE)
schedule[c("pair_uid", "trait_id", "presented_order", "is_reversal")]
stopifnot(!anyDuplicated(schedule$pair_uid), nrow(schedule) == 2L * nrow(pairs))
# Each reversal is its own observation. Keep the actual order when you export.

## ---- another-task
maintenance <- data.frame(
  item_id = c("101", "102", "103"),
  text = c("Replace loose boards before winter.", "Take good care of it.",
           "Add high-grip strips where boards get wet.")
)
maintenance_criteria <- data.frame(
  trait_id = "reason", name = "Specific recommendation",
  description = "How should our town maintain the bridge? Prefer a specific action."
)
maintenance_pairs <- data.frame(ID1 = c("101", "102", "101"), ID2 = c("102", "103", "103"))
maintenance_schedule <- pairwiseLLM::make_pairwise_batch_schedule(
  maintenance_pairs, maintenance_criteria, include_reversals = TRUE
)
prompt_ids <- c("bridge", "maintenance")

## ---- saved-study
# Keep the selected cut for each prompt and mode even when preparing again.
index_path <- file.path(study_path, "prepared-runs.csv")
read_comparison_index <- function() {
  if (file.exists(index_path)) {
    index <- utils::read.csv(index_path, colClasses = "character")
    if (!"destination" %in% names(index)) index$destination <- rep(NA_character_, nrow(index))
    return(index)
  }
  data.frame(prompt_id = character(), mode = character(), run_id = character(),
             reference = character(), cut_id = character(), destination = character())
}
remember_comparison_run <- function(prompt_id, mode, run_id, reference,
                                     cut_id = NULL, destination = NULL) {
  index <- read_comparison_index()
  i <- which(index$prompt_id == prompt_id & index$mode == mode)
  if (length(i)) {
    stopifnot(length(i) == 1L, identical(index$run_id[i], run_id),
              identical(index$reference[i], reference))
    if (is.null(cut_id)) return(invisible(index[i, ]))
    index$cut_id[i] <- cut_id
    index$destination[i] <- if (is.null(destination)) NA_character_ else destination
  } else {
    index <- rbind(index, data.frame(prompt_id, mode, run_id, reference,
      cut_id = if (is.null(cut_id)) NA_character_ else cut_id,
      destination = if (is.null(destination)) NA_character_ else destination))
  }
  draft <- tempfile(".prepared-runs-", tmpdir = study_path)
  on.exit(unlink(draft), add = TRUE)
  utils::write.csv(index, draft, row.names = FALSE)
  fs::file_move(draft, index_path)
  invisible(index)
}

## ---- generative
mode <- intersect(commandArgs(trailingOnly = TRUE), c("live", "bulk_live", "batch_native", "native_choice"))
if (!length(mode)) mode <- "live" # Or use "bulk_live" or "batch_native" in separate originals.
if (lesson %in% c("local", "synthetic")) {
  dir.create(study_path, mode = "0700", showWarnings = FALSE)
  inputs <- file.path(study_path, paste0(prompt_ids, "-responses.jsonl"))
  schedules <- file.path(study_path, paste0(prompt_ids, "-pairs.jsonl"))
  # Use the same public writer to compare this draft with the original bytes.
  # A repeat can reuse identical inputs. An edit needs a different study folder.
  retain_input <- function(write, authored, path) {
    draft <- tempfile(".draft-", tmpdir = dirname(path))
    on.exit(unlink(draft), add = TRUE)
    write(authored, draft)
    if (isTRUE(suppressWarnings(file.link(draft, path)))) return(invisible(path))
    saved <- fs::file_info(path, follow = FALSE, fail = FALSE)
    if (!isTRUE(saved$type == "file")) {
      stop("Could not save a regular study input: ", basename(path), call. = FALSE)
    }
    if (!identical(digest::digest(draft, file = TRUE, algo = "sha256"),
                   digest::digest(path, file = TRUE, algo = "sha256"))) {
      stop("Authored input changed: ", basename(path),
           ". Choose a new study_path for these edits and keep the previous originals.", call. = FALSE)
    }
    invisible(path)
  }
  retain_input(pairwiseLLM::write_pairwise_responses, responses, inputs[1])
  retain_input(pairwiseLLM::write_pairwise_responses, maintenance, inputs[2])
  retain_input(pairwiseLLM::write_pairwise_pairs, schedule, schedules[1])
  retain_input(pairwiseLLM::write_pairwise_pairs, maintenance_schedule, schedules[2])
}
if (lesson == "local" && mode != "native_choice") {
  exemplars <- file.path(study_path, "bridge-reference.json")
  # A separate reference response and criterion-specific rationale. It is
  # illustrative context and is never a scheduled response.
  reference_example <- list(schema_version = 1L,
    exemplars = list(list(schema_version = 1L, exemplar_id = "bridge-reference",
      text = "Keep the bridge so patients can walk to the town clinic.",
      rationales = list(reason = "Names a concrete use and a destination."))))
  retain_input(function(value, path) jsonlite::write_json(value, path, auto_unbox = TRUE),
               reference_example, exemplars)
  spec <- pairwiseLLM::pairwise_spec(
    "anthropic", "messages", "claude-haiku-5-5", inputs[1], criteria, pairs = schedules[1],
    exemplars = exemplars, prompt = pairwiseLLM::pairwise_prompt(structured_output = "native"),
    execution = pairwiseLLM::pairwise_execution(mode, explanations = FALSE, cache_policy = "off"),
    generation = pairwiseLLM::pairwise_generation(max_output_tokens = 2048L), capture = "full"
  )
  second_spec <- pairwiseLLM::pairwise_spec(
    "anthropic", "messages", "claude-haiku-5-5", inputs[2], maintenance_criteria, pairs = schedules[2],
    prompt = pairwiseLLM::pairwise_prompt(structured_output = "native"),
    execution = pairwiseLLM::pairwise_execution(mode, explanations = FALSE, cache_policy = "off"),
    generation = pairwiseLLM::pairwise_generation(max_output_tokens = 2048L), capture = "full"
  )
  originals <- file.path(study_path, paste0(prompt_ids, "-", mode))
  if (mode == "batch_native") {
    run <- pairwiseLLM::prepare_pairwise_batch(spec, schedule, store = originals[1])
    second <- pairwiseLLM::prepare_pairwise_batch(second_spec, maintenance_schedule, store = originals[2])
    preview <- pairwiseLLM::preview_pairwise(run$reference, schedule$pair_uid[1], prepared = TRUE)$data
    stopifnot(preview$preparation_run_id == run$reference$run_id,
              preview$requests[[1]]$batch_member$member_key %in%
                vapply(run$crosswalk, `[[`, "", "member_key"))
    references <- originals
    ids <- c(run$reference$run_id, second$reference$run_id)
  } else {
    run <- pairwiseLLM::prepare_pairwise_live(spec, store = originals[1])
    second <- pairwiseLLM::prepare_pairwise_live(second_spec, store = originals[2])
    preview <- pairwiseLLM::preview_pairwise_live(run$saved_reference, schedule$pair_uid[1])
    references <- c(if (is.null(run$project_reference)) run$saved_reference else run$project_reference,
                    if (is.null(second$project_reference)) second$saved_reference else second$project_reference)
    ids <- c(run$run_id, second$run_id)
  }
  stopifnot(preview$availability == "exact")
  print(preview$requests[[1]]$payload_text)
  for (i in seq_along(prompt_ids)) {
    remember_comparison_run(prompt_ids[i], mode, ids[i], references[i])
  }
}

## ---- execute
# Execute only the original whose exact request you reviewed.
# pairwiseLLM::resume_pairwise_live_run(run$saved_reference) # Paid live/bulk-live
# pairwiseLLM::submit_pairwise_batch(run$reference)          # Paid native Batch

## ---- decisions
design <- pairwiseLLM::make_pairwise_decisions_design(pairs, include_reversals = TRUE)
choice <- pairwiseLLM::pairwise_spec(
  "openai", "decisions", "gpt-6-luna", input = responses, criteria = criteria,
  pair_presentations = design, capture = "full",
  execution = pairwiseLLM::pairwise_execution("live", request_grouping = list(mode = "single"))
)
choice_store <- file.path(study_path, "bridge-native-choice")
if (lesson == "local" && mode == "native_choice") {
  # Repeating identical preparation at this named location returns the same original.
  prepared <- pairwiseLLM::prepare_pairwise_decisions_run(choice, store = choice_store)
  remember_comparison_run("bridge", "native_choice", prepared$status$reference$run_id,
                          if (is.null(prepared$project_reference)) prepared$saved_reference else prepared$project_reference)
  print(pairwiseLLM::preview_pairwise(choice, prepared$pairs$backend_pair_uid[1], prepared = TRUE)$data)
}
# pairwiseLLM::start_pairwise_decisions_run(prepared$saved_reference) # Paid native Choice

## ---- select-cut
# After restart, open the same project folder and select one prompt and mode.
# Use an absolute study_path at the top when working from elsewhere.
# pairwiseLLM::list_pairwise_runs(path = study_path)
# selected <- subset(read_comparison_index(), prompt_id == "bridge" & mode == "live")
# stopifnot(nrow(selected) == 1L)
#
# The following are alternatives for the selected mode.
# For live or bulk-live, inspect local status and the latest cumulative cut.
# pairwiseLLM::pairwise_live_status(selected$reference)
# current <- pairwiseLLM::read_pairwise_live_run(selected$reference, view = "cumulative")
# chosen <- current$provenance$manifest$bundle_id
# destination <- NULL
#
# For native Batch, choose mode == "batch_native" above. Collection of accepted
# jobs may contact the provider. Explicit advancement or retries can send work.
# pairwiseLLM::pairwise_batch_status(selected$reference)
# batch <- pairwiseLLM::collect_pairwise_batch(selected$reference, wait_seconds = 30,
#                                              advance_waves = FALSE)
# pairwiseLLM::retry_pairwise_batch(selected$reference, inspect = TRUE)
# chosen <- batch$result_cut$bundle_id
# destination <- NULL
#
# If collection reports a terminal job error, inspect the same original and
# publish the evidence already saved locally. These calls use no API key.
# pairwiseLLM::pairwise_batch_status(selected$reference)
# local_cut <- pairwiseLLM::import_pairwise_batch_results(
#   reference = selected$reference, publish_current = TRUE)
# chosen <- local_cut$result_cut$bundle_id
# destination <- NULL
#
# For native Choice, choose mode == "native_choice" above. Check the original
# before continuing after an interruption. Resume can send eligible requests.
# pairwiseLLM::pairwise_decisions_status(selected$reference)     # Local
# pairwiseLLM::resume_pairwise_decisions_run(selected$reference) # May incur charges
# published <- pairwiseLLM::publish_pairwise_decisions_result_cut(reference = selected$reference)
# chosen <- published$provenance$handoff_sha256
# destination <- published$provenance$destination
#
# Save your selection only when the cut is available and you intend to analyze
# it. No available cut leaves any earlier cut selection in place.
# if (length(chosen) == 1L && !is.na(chosen) && nzchar(chosen)) {
#   remember_comparison_run(selected$prompt_id, selected$mode, selected$run_id,
#                           selected$reference, chosen, destination)
# } else message("No new cut is available. Keep the original and check its status later.")

## ---- synthetic-rehearsal
if (lesson == "synthetic") {
  original_refs <- file.path(study_path, paste0(prompt_ids, "-synthetic.decisions-run.json"))
  stores <- file.path(study_path, paste0(prompt_ids, "-synthetic"))
  destinations <- file.path(study_path, paste0(prompt_ids, "-synthetic-cut"))
  criteria_by_prompt <- list(criteria, maintenance_criteria)
  for (i in seq_along(prompt_ids)) {
    mock <- pairwiseLLM::pairwise_spec("mock", "synthetic", "offline-decisions",
      input = inputs[i], criteria = criteria_by_prompt[[i]], pairs = schedules[i],
      schema_version = 4L, execution = pairwiseLLM::pairwise_execution("live",
        request_grouping = list(mode = "single")))
    dir.create(stores[i], mode = "0700", showWarnings = FALSE)
    run_id <- paste0(prompt_ids[i], "-synthetic")
    if (!file.exists(original_refs[i])) {
      pairwiseLLM::run_pairwise_decisions(mock, run_id, stores[i], original_refs[i], progress = FALSE)
    }
    remember_comparison_run(prompt_ids[i], "synthetic_choice", run_id, original_refs[i])
    selected <- subset(read_comparison_index(),
                       prompt_id == prompt_ids[i] & mode == "synthetic_choice")
    if (is.na(selected$cut_id)) {
      cut <- pairwiseLLM::publish_pairwise_decisions_result_cut(reference = original_refs[i],
                                                                 destination = destinations[i])
      remember_comparison_run(prompt_ids[i], "synthetic_choice", run_id, original_refs[i],
                              cut$provenance$handoff_sha256, destinations[i])
    }
  }
}

## ---- reopen
open_comparison_cut <- function(selected) {
  stopifnot(nrow(selected) == 1L, !is.na(selected$cut_id))
  if (selected$mode == "batch_native") {
    return(pairwiseLLM::import_pairwise_batch_results(reference = selected$reference,
                                                        result_cut = selected$cut_id))
  }
  if (selected$mode %in% c("native_choice", "synthetic_choice")) {
    cut <- pairwiseLLM::import_pairwise_decisions_result_cut(selected$reference,
      handoff_sha256 = selected$cut_id, destination = selected$destination)
    stopifnot(identical(cut$provenance$handoff_sha256, selected$cut_id))
    return(cut)
  }
  cut <- pairwiseLLM::read_pairwise_live_run(selected$reference, bundle_id = selected$cut_id)
  stopifnot(identical(cut$provenance$manifest$bundle_id, selected$cut_id))
  cut
}

## ---- estimate
# Install the optional analysis engine once to fit Bradley–Terry scores.
# install.packages("brglm2")
# You can still inspect or export the judgments and usage without that engine.
export_comparison_cut <- function(cut, selected, trait = "reason", estimate = TRUE) {
  scientific <- subset(cut$scientific, trait_id == trait)
  if (!nrow(scientific)) stop("No planned comparisons for the selected trait.")
  model_rows <- subset(cut$model, trait_id == trait)
  model_rows <- model_rows[!is.na(model_rows$better_id) &
    (model_rows$better_id == model_rows$A_id | model_rows$better_id == model_rows$B_id), ]
  fields <- c("pair_uid", "status")
  if (selected$mode == "batch_native") {
    # A failed Batch job can leave no scientific judgment for its comparisons.
    # Read execution evidence for the exact selected cut alongside that status.
    verified <- pairwiseLLM::inspect_pairwise_batch(reference = selected$reference,
      result_cut = selected$cut_id, quiet = TRUE)
    position <- match(scientific$pair_uid, verified$comparisons$pair_uid)
    stopifnot(identical(verified$result_cut$bundle_id, selected$cut_id), !anyNA(position))
    scientific$execution_outcome <- verified$comparisons$execution_outcome[position]
    print(table(scientific$execution_outcome, useNA = "ifany"))
    fields <- c(fields, "execution_outcome")
  }
  print(table(scientific$status, useNA = "ifany"))
  print(scientific[scientific$status != "accepted", fields])
  usage <- pairwiseLLM::pairwise_request_usage(cut)
  print(pairwiseLLM::pairwise_request_usage_summary(usage))
  print(c(physical_rows = nrow(usage), unknown_total_tokens = sum(is.na(usage$total_tokens)),
          reported_zero = sum(usage$total_tokens == 0, na.rm = TRUE)))

  # Compare the full planned roster for this trait with the IDs in valid,
  # admitted outcomes. A connected subset is insufficient for a study ranking.
  bt_data <- pairwiseLLM::build_bt_data(model_rows)
  planned_ids <- unique(c(scientific$left_item_id, scientific$right_item_id))
  represented <- unique(c(bt_data$object1, bt_data$object2))
  missing_ids <- setdiff(planned_ids, represented)

  label <- function(x) {
    x$prompt_id <- rep(selected$prompt_id, nrow(x))
    x$cut_id <- rep(selected$cut_id, nrow(x))
    x
  }
  prefix <- file.path(study_path, paste(selected$prompt_id, selected$mode, trait,
                                         selected$cut_id, sep = "-"))
  out <- scientific[c("pair_uid", "trait_id", "left_item_id", "right_item_id",
                       "status", "attempt_id", "winner_id", "winner_pos", "confidence",
                       "p_left", "p_right", "p_first", "p_second")]
  if (selected$mode == "batch_native") out$execution_outcome <- scientific$execution_outcome
  out$presented_A <- vapply(scientific$presented_order, `[[`, "", 1L)
  out$presented_B <- vapply(scientific$presented_order, `[[`, "", 2L)
  print(out)
  utils::write.csv(label(out), paste0(prefix, "-coverage.csv"), row.names = FALSE)
  utils::write.csv(label(model_rows), paste0(prefix, "-admitted.csv"), row.names = FALSE)
  counters <- intersect(c("request_uid", "attempt_id", "submission_id", "input_tokens",
                          "output_tokens", "total_tokens"), names(usage))
  utils::write.csv(label(usage[counters]), paste0(prefix, "-usage.csv"), row.names = FALSE)
  utils::write.csv(label(data.frame(item_id = planned_ids, represented = planned_ids %in% represented)),
                   paste0(prefix, "-roster.csv"), row.names = FALSE)

  if (length(missing_ids)) {
    message("No valid admitted comparisons for: ", paste(missing_ids, collapse = ", "),
            ". A whole-study ranking is unavailable for this cut.")
    return(invisible(NULL))
  }
  if (!estimate) return(invisible(NULL))
  if (!requireNamespace("brglm2", quietly = TRUE)) {
    message('Judgments exported. Run install.packages("brglm2") and reopen to fit the model.')
    return(invisible(NULL))
  }
  # The estimator checks that the admitted comparisons connect the whole roster.
  fit <- pairwiseLLM::fit_bt_model(bt_data, engine = "brglm2", verbose = FALSE)
  estimates <- pairwiseLLM::summarize_bt_fit(fit)[, c("ID", "theta", "se", "reliability")]
  print(estimates)
  utils::write.csv(label(estimates), paste0(prefix, "-estimates.csv"), row.names = FALSE)
  invisible(estimates)
}

if (lesson %in% c("synthetic", "reopen")) {
  if (dir.exists(study_path)) print(pairwiseLLM::list_pairwise_runs(path = study_path))
  saved <- read_comparison_index()
  if (lesson == "synthetic") saved <- subset(saved, mode == "synthetic_choice")
  for (i in seq_len(nrow(saved))) {
    selected <- saved[i, , drop = FALSE]
    if (is.na(selected$cut_id)) {
      message(selected$prompt_id, " / ", selected$mode, ": no cut selected. Inspect the status of its original.")
    } else export_comparison_cut(open_comparison_cut(selected), selected)
  }
}
