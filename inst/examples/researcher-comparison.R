# Work through the sections in ordinary RStudio. The responses are invented.
# Full capture retains input and output locally. Protect that study folder and
# send only material allowed by your study and provider account.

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
# Supply your own ID1/ID2 pairs, or generate them before selecting a subset.
pairs <- pairwiseLLM::make_pairs(data.frame(ID = responses$item_id, text = responses$text))
schedule <- pairwiseLLM::make_pairwise_batch_schedule(pairs, criteria, include_reversals = TRUE)
schedule[c("pair_uid", "trait_id", "presented_order", "is_reversal")]
stopifnot(!anyDuplicated(schedule$pair_uid), nrow(schedule) == 2L * nrow(pairs))
# To use your own schedule, supply the selected ID1/ID2 rows as pairs.
# Change criteria to add another trait, or choose more repetitions when you
# need repeat judgments. Each repeat and reversal adds scientific comparisons.

## ---- generative
# Keep source files for this named study. Choose a new directory when changing inputs.
# dir.create("bridge-comparisons", mode = "0700", showWarnings = FALSE)
# input <- pairwiseLLM::write_pairwise_responses(responses, "bridge-comparisons/responses.jsonl")
# pairs_file <- pairwiseLLM::write_pairwise_pairs(schedule, "bridge-comparisons/pairs.jsonl")
# mode <- "live" # Or "bulk_live" or "batch_native" for a separate run.
# spec <- pairwiseLLM::pairwise_spec(
#   "anthropic", "messages", "claude-haiku-5-5", input, criteria, pairs = pairs_file,
#   prompt = pairwiseLLM::pairwise_prompt(structured_output = "native"),
#   execution = pairwiseLLM::pairwise_execution(mode, explanations = FALSE, cache_policy = "off"),
#   generation = pairwiseLLM::pairwise_generation(max_output_tokens = 2048L), capture = "full"
# )
# Local preparation and preview:
# run <- pairwiseLLM::prepare_pairwise_live(spec, store = paste0("bridge-cj-", mode))
# pairwiseLLM::preview_pairwise_live(run$saved_reference, schedule$pair_uid[1L])
# For Batch, select batch_native above and call:
# run <- pairwiseLLM::prepare_pairwise_batch(spec, schedule, store = "bridge-cj-batch")
# pairwiseLLM::preview_pairwise(spec, schedule$pair_uid[1L], prepared = TRUE)

## ---- execute
# Paid, deliberately uncomment only the selected execution call.
# pairwiseLLM::resume_pairwise_live_run(run$saved_reference)
# pairwiseLLM::submit_pairwise_batch(run$reference)
#
# In fresh R use list_pairwise_runs(path = getwd()) or the saved original path.
# pairwiseLLM::pairwise_live_status(chosen_reference)       # Local
# pairwiseLLM::pairwise_batch_status("bridge-cj-batch")     # Local
# batch <- pairwiseLLM::collect_pairwise_batch("bridge-cj-batch", wait_seconds = 30)
# pairwiseLLM::retry_pairwise_batch("bridge-cj-batch", inspect = TRUE) # Local eligibility
# cut <- pairwiseLLM::import_pairwise_batch_results(reference = "bridge-cj-batch",
#                                                   result_cut = batch$result_cut)
# cut <- pairwiseLLM::read_pairwise_live_run(chosen_reference, bundle_id = saved_bundle_id)
# table(cut$scientific$status, useNA = "ifany")
# head(cut$scientific)
# head(cut$audit$attempts)  # Physical request and attempt mappings, where retained
# pairwiseLLM::pairwise_request_usage_summary(pairwiseLLM::pairwise_request_usage(cut))
# model_rows <- cut$model
# model_rows <- model_rows[!is.na(model_rows$better_id), , drop = FALSE]
# bt_data <- pairwiseLLM::build_bt_data(model_rows)  # Select a single criterion first
# utils::write.csv(model_rows, "bridge-judgments.csv", row.names = FALSE)

## ---- decisions
# Native Choice supplies a selected response, probabilities and possibly
# confidence. Native Decisions does not have provider Batch.
design <- pairwiseLLM::make_pairwise_decisions_design(pairs, include_reversals = TRUE)
choice <- pairwiseLLM::pairwise_spec(
  "openai", "decisions", "gpt-6-luna", input = responses, criteria = criteria,
  pair_presentations = design, capture = "full",
  execution = pairwiseLLM::pairwise_execution("live", request_grouping = list(mode = "single"))
)
# prepared <- pairwiseLLM::prepare_pairwise_decisions_run(choice)
# pairwiseLLM::preview_pairwise(choice, prepared$pairs$backend_pair_uid[1L], prepared = TRUE)
# status <- pairwiseLLM::pairwise_decisions_status(prepared$saved_reference)
# utils::write.csv(data.frame(prompt_id = "bridge", run_id = status$reference$run_id,
#                             reference = prepared$saved_reference),
#                  "bridge-comparison-map.csv", row.names = FALSE)
# pairwiseLLM::start_pairwise_decisions_run(prepared$saved_reference) # Paid
# cut <- pairwiseLLM::publish_pairwise_decisions_result_cut(reference = prepared$saved_reference)
# In fresh R use the saved original reference to reopen its chosen cut:
# cut <- pairwiseLLM::import_pairwise_decisions_result_cut(original_reference)
# cut$scientific
# pairwiseLLM::pairwise_request_usage(cut)
# In an actual study, use cut$model for admitted judgments.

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
