# Work through the sections in ordinary RStudio. The responses are invented.
# Full capture retains input and output locally. Protect that study folder and
# send only material allowed by your study and provider account.

# In RStudio set lesson to "local" to prepare and preview with no provider,
# "synthetic" for a complete mock rehearsal, or "reopen" in a fresh session.
lesson <- intersect(commandArgs(trailingOnly = TRUE), c("local", "synthetic", "reopen"))
if (!length(lesson)) lesson <- "design"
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

## ---- generative
mode <- intersect(commandArgs(trailingOnly = TRUE), c("live", "bulk_live", "batch_native"))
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
if (lesson == "local") {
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
    references <- c(run$saved_reference, second$saved_reference)
    ids <- c(run$run_id, second$run_id)
  }
  stopifnot(preview$availability == "exact")
  print(preview$requests[[1]]$payload_text)
  mapping <- data.frame(prompt_id = prompt_ids, mode = mode, run_id = ids,
                        reference = references, cut_id = NA_character_)
  utils::write.csv(mapping, file.path(study_path, "prepared-runs.csv"), row.names = FALSE)
}

## ---- execute
# Run a paid command only after inspecting the exact request and actual order.
# pairwiseLLM::resume_pairwise_live_run(run$saved_reference)
# pairwiseLLM::submit_pairwise_batch(run$reference)
#
# In fresh R, reload prepared-runs.csv, select a prompt, and inspect its original.
# prepared_runs <- utils::read.csv(file.path(study_path, "prepared-runs.csv"), colClasses = "character")
# reference <- prepared_runs$reference[prepared_runs$prompt_id == "bridge"]
# pairwiseLLM::pairwise_live_status(reference)
# pairwiseLLM::pairwise_batch_status(reference)
# batch <- pairwiseLLM::collect_pairwise_batch(reference, wait_seconds = 30)
# pairwiseLLM::retry_pairwise_batch(reference, inspect = TRUE)
# cut <- pairwiseLLM::import_pairwise_batch_results(reference = reference, result_cut = batch$result_cut)
# cut <- pairwiseLLM::read_pairwise_live_run(reference)
# live_cut_id <- cut$provenance$manifest$bundle_id
# cut <- pairwiseLLM::read_pairwise_live_run(reference, bundle_id = live_cut_id)
# Keep the chosen cut ID with its original reference. Find current Gemini cache
# resources through pairwise_live_status() separately from cut-scoped usage.

## ---- decisions
design <- pairwiseLLM::make_pairwise_decisions_design(pairs, include_reversals = TRUE)
choice <- pairwiseLLM::pairwise_spec(
  "openai", "decisions", "gpt-6-luna", input = responses, criteria = criteria,
  pair_presentations = design, capture = "full",
  execution = pairwiseLLM::pairwise_execution("live", request_grouping = list(mode = "single"))
)
# For a paid native Choice study:
# prepared <- pairwiseLLM::prepare_pairwise_decisions_run(choice)
# pairwiseLLM::preview_pairwise(choice, prepared$pairs$backend_pair_uid[1], prepared = TRUE)
# pairwiseLLM::start_pairwise_decisions_run(prepared$saved_reference) # Paid
# pairwiseLLM::publish_pairwise_decisions_result_cut(reference = prepared$saved_reference)

## ---- synthetic-rehearsal
if (lesson == "synthetic") {
  original_refs <- file.path(study_path, paste0(prompt_ids, "-synthetic.decisions-run.json"))
  stores <- file.path(study_path, paste0(prompt_ids, "-synthetic"))
  destinations <- file.path(study_path, paste0(prompt_ids, "-synthetic-cut"))
  criteria_by_prompt <- list(criteria, maintenance_criteria)
  cuts <- character(length(prompt_ids))
  for (i in seq_along(prompt_ids)) {
    mock <- pairwiseLLM::pairwise_spec("mock", "synthetic", "offline-decisions",
      input = inputs[i], criteria = criteria_by_prompt[[i]], pairs = schedules[i],
      schema_version = 4L, execution = pairwiseLLM::pairwise_execution("live",
        request_grouping = list(mode = "single")))
    dir.create(stores[i], mode = "0700", showWarnings = FALSE)
    pairwiseLLM::run_pairwise_decisions(mock, paste0(prompt_ids[i], "-synthetic"),
                                       stores[i], original_refs[i], progress = FALSE)
    cut <- pairwiseLLM::publish_pairwise_decisions_result_cut(reference = original_refs[i],
                                                               destination = destinations[i])
    cuts[i] <- cut$provenance$handoff_sha256
  }
  mapping <- data.frame(prompt_id = prompt_ids, run_id = paste0(prompt_ids, "-synthetic"),
                        reference = original_refs, destination = destinations, cut_id = cuts)
  utils::write.csv(mapping, file.path(study_path, "synthetic-runs.csv"), row.names = FALSE)
}
if (lesson %in% c("synthetic", "reopen")) {
  mapping <- utils::read.csv(file.path(study_path, "synthetic-runs.csv"), colClasses = "character")
  for (i in seq_len(nrow(mapping))) {
    cut <- pairwiseLLM::import_pairwise_decisions_result_cut(mapping$reference[i], mapping$cut_id[i],
                                                             destination = mapping$destination[i])
    stopifnot(identical(cut$provenance$handoff_sha256, mapping$cut_id[i]))
    print(table(cut$scientific$status, useNA = "ifany"))
    print(pairwiseLLM::pairwise_request_usage_summary(pairwiseLLM::pairwise_request_usage(cut)))
    model_rows <- subset(cut$model, trait_id == "reason" & !is.na(better_id))
    bt_rows <- pairwiseLLM::build_bt_data(model_rows)
    utils::write.csv(bt_rows, file.path(study_path, paste0(mapping$prompt_id[i], "-judgments.csv")),
                     row.names = FALSE)
  }
}

## ---- estimate
# Offline analysis on a connected illustrative set. The last row failed.
illustrative <- data.frame(
  A_id = c("010", "001", "010", "002", "001", "002", "010"),
  B_id = c("001", "010", "002", "010", "002", "001", "002"),
  better_id = c("010", "010", "010", "002", "002", "001", NA),
  status = c(rep("accepted", 6L), "failed")
)
table(illustrative$status)
model_rows <- subset(illustrative, status == "accepted")
bt_data <- pairwiseLLM::build_bt_data(model_rows)
bt_data
# If needed, install the optional analysis engine:
# install.packages("brglm2")
if (requireNamespace("brglm2", quietly = TRUE)) {
  fit <- pairwiseLLM::fit_bt_model(bt_data, engine = "brglm2", verbose = FALSE)
  estimates <- pairwiseLLM::summarize_bt_fit(fit)[, c("ID", "theta", "se", "reliability")]
  print(estimates)
  # utils::write.csv(estimates, "bridge-estimates.csv", row.names = FALSE)
}
# utils::write.csv(model_rows, "bridge-judgments.csv", row.names = FALSE)
