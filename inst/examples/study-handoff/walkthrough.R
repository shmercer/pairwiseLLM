# Run this file in a fresh RStudio session from your project directory.
# It only writes local files and prepares a preview; it does not submit a job.
library(pairwiseLLM)

# Edit the invented writings, IDs and criterion for your study.
responses <- data.frame(
  item_id = c("001", "002"),
  text = c("A garden would give students a place to observe plants and learn science.",
           "A garden would be nice. Students could go outside.")
)
criterion <- list(trait_id = "support", name = "Support for the claim",
                  description = "Prefer specific examples and explanations connecting them to the claim.")

# Each row is one presentation. Keep IDs as character strings and make each
# pair_uid unique. presented_order controls which writing appears first.
schedule <- data.frame(
  pair_id = c("p1", "p1", "p1"), pair_uid = c("001", "002", "003"),
  left_item_id = "001", right_item_id = "002", trait_id = "support",
  source_pair_uid = c(NA_character_, "001", "001"),
  repetition_index = c(0L, 0L, 1L), is_reversal = c(FALSE, TRUE, FALSE)
)
schedule$presented_order <- list(c("001", "002"), c("002", "001"), c("001", "002"))

# Choose a NEW folder; keep it and its contents at the same path for recovery.
study_dir <- file.path(getwd(), "gemini-writing-study")
if (!dir.create(study_dir, showWarnings = FALSE)) stop("Choose a new study folder.")
study_dir <- normalizePath(study_dir)
responses_path <- file.path(study_dir, "responses.jsonl")
pairs_path <- file.path(study_dir, "pairs.jsonl")
criteria_path <- file.path(study_dir, "criteria.json")
prompt_path <- file.path(study_dir, "prompt.txt")
write_pairwise_responses(responses, responses_path)
write_pairwise_pairs(schedule, pairs_path)
jsonlite::write_json(list(schema_version = 1L, criteria = list(criterion)), criteria_path, auto_unbox = TRUE)
write_pairwise_template(pairwise_template(paste(
  "Compare the two writings using this criterion:", "{{ criterion }}",
  "First writing:", "{{ first_response }}", "Second writing:", "{{ second_response }}",
  "{{ output_instructions }}", sep = "\n\n")), prompt_path)

spec <- pairwise_spec(
  provider = "gemini", endpoint = "models.generate_content", model = "gemini-3.5-flash-lite",
  input = responses_path, criteria = criteria_path, pairs = pairs_path,
  prompt = pairwise_prompt(file = prompt_path, structured_output = "native",
    native_mechanism = "gemini.generate_content.response_json_schema", output_order = "together"),
  generation = pairwise_generation(max_output_tokens = 2048L),
  execution = pairwise_execution(mode = "batch_native", grouping = "independent",
    cache_policy = "off", explanations = FALSE), capture = "full", allow_ties = FALSE
)
# Gemini Batch has no ordinary rendered-only preview on this route. This
# supported prepared preview shows the exact initial request before submission.
preview <- preview_pairwise(spec, "002", prepared = TRUE)
print(preview$data$availability)
if (identical(preview$data$availability, "exact")) {
  cat(preview$data$requests[[1L]]$prompt_text, "\n")
  print(preview$data$requests[[1L]]$body)
}
prepared <- prepare_pairwise_batch(spec, schedule, run_id = "writing-study",
  store = file.path(study_dir, "batch"), backend_pin = "gemini_comparative_batch_stream")
saveRDS(list(reference = prepared$reference, schedule = schedule), file.path(study_dir, "study.rds"))
print(pairwise_batch_status(prepared$reference)$data$batch)

# Illustrative judgments only: these are invented, not provider results.
# This shows model-ready rows without credentials or collection.
illustrative <- data.frame(
  pair_uid = schedule$pair_uid, trait_id = schedule$trait_id,
  A_id = vapply(schedule$presented_order, `[`, "", 1L),
  B_id = vapply(schedule$presented_order, `[`, "", 2L),
  better_id = c("001", "001", "001")
)
print(build_bt_data(illustrative))
