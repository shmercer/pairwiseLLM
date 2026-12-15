# Anthropic comparative Batch: edit this section for your study.
# Source this file, then run the sections described in README.md.
library(pairwiseLLM)

study_dir <- "anthropic-study"  # Choose a NEW directory; keep it for recovery.
model <- "claude-haiku-5-5"
essays <- data.frame(
  item_id = c("essay_01", "essay_02"),
  text = c("Keep the library open late. Shift workers need somewhere quiet after dinner.",
           "Keep two late evenings and count visits for a month before extending the schedule.")
)
# Keep trait_id consistent in the criterion and schedule.
criterion <- c("schema_version: 1", "criteria:", "- trait_id: testability",
               "  name: Testability", "  description: Prefer a proposal with a concrete test.")
prompt <- c("Compare proposals for extending library hours.", "{{ criterion }}",
            "Choose the stronger proposal on that criterion alone.",
            "{{ output_instructions }}", "{{ first_response }}", "{{ second_response }}")

# 1. Prepare locally. Run once for a new study directory.
prepare_study <- function() {
  if (!dir.create(study_dir, mode = "0700", showWarnings = FALSE))
    stop("Choose a new study directory in an existing private workspace.")
  folder <- normalizePath(study_dir)
  responses <- file.path(folder, "responses.jsonl")
  criteria <- file.path(folder, "criteria.yaml")
  template <- file.path(folder, "prompt.txt")
  pairs_file <- file.path(folder, "pairs.jsonl")
  write_pairwise_responses(essays, responses)
  writeLines(criterion, criteria)
  writeLines(prompt, template)
  ids <- essays$item_id
  # Three planned presentations: original, reversal and original repeat.
  schedule <- data.frame(pair_id = "01", pair_uid = c("001", "002", "003"),
    left_item_id = ids[[1L]], right_item_id = ids[[2L]], trait_id = "testability",
    source_pair_uid = c(NA_character_, "001", "001"),
    repetition_index = c(0L, 0L, 1L), is_reversal = c(FALSE, TRUE, FALSE))
  schedule$presented_order <- list(ids, rev(ids), ids)
  write_pairwise_pairs(schedule, pairs_file)
  spec <- pairwise_spec("anthropic", "messages", model, responses, criteria, pairs_file,
    prompt = pairwise_prompt(file = template, structured_output = "native",
      native_mechanism = "anthropic.messages.output_config.format", output_order = "together"),
    generation = pairwise_generation(max_output_tokens = 2048L),
    execution = pairwise_execution(mode = "batch_native", cache_policy = "off",
      explanations = FALSE, grouping = "independent"),
    capture = "full", allow_ties = FALSE)
  preview <- preview_pairwise(spec, "002")
  saveRDS(preview, file.path(folder, "preview.rds"))
  prepared <- prepare_pairwise_batch(spec, schedule, "comparative-study",
                                     file.path(folder, "store"))
  saveRDS(list(reference = prepared$reference, schedule = schedule),
          file.path(folder, "preparation.rds"))
  print(prepared$data$batch)
  invisible(preview)
}

# 2. Reopen this original preparation in the same or a fresh R session.
open_study <- function() readRDS(file.path(study_dir, "preparation.rds"))
study_status <- function() pairwise_batch_status(open_study()$reference)$data

# 3. Explicit submission can incur charges. Call once, only when ready.
submit_study <- function() {
  saved <- open_study()
  submit_pairwise_batch(saved$reference, pairs = saved$schedule)
}

# 4. Collect accepted original jobs only; this does not start queued jobs.
collect_study <- function() {
  saved <- open_study()
  collect_pairwise_batch(saved$reference, pairs = saved$schedule,
    credential = "ordinary", wait_seconds = 60, progress = TRUE)
}

# 5. Optional multi-job continuation: this can start jobs and incur charges.
advance_study <- function() {
  saved <- open_study()
  collect_pairwise_batch(saved$reference, pairs = saved$schedule,
    credential = "ordinary", wait_seconds = 60, progress = TRUE, advance_waves = TRUE)
}

# 6. Snapshot locally, choose this snapshot, and save its verified reference.
snapshot_study <- function() {
  saved <- open_study()
  current <- import_pairwise_batch_results(saved$schedule, reference = saved$reference)
  bundle_id <- current$provenance$manifest$bundle_id
  cut <- verify_pairwise_batch_result_cut(saved$reference, bundle_id)
  saveRDS(cut, file.path(study_dir, "selected-cut.rds"))
  invisible(bundle_id)
}

# 7. Reopen the selected snapshot offline and inspect coverage and usage.
report_study <- function() {
  saved <- open_study()
  cut <- readRDS(file.path(study_dir, "selected-cut.rds"))
  imported <- import_pairwise_batch_results(saved$schedule, reference = saved$reference,
                                             result_cut = cut)
  result <- list(scientific = imported$scientific,
    coverage = pairwise_batch_coverage(saved$schedule, imported),
    usage = pairwise_request_usage(imported),
    model = build_bt_data(imported$model),
    scientific_complete = imported$provenance$scientific_complete)
  saveRDS(result, file.path(study_dir, "analysis.rds"))
  result
}
