# Source this file in your RStudio project, then follow generative-workflow.md.
# Sourcing defines the preparation and reopening steps.
library(pairwiseLLM)

# Edit these settings before preparing. Keep the same study_dir in fresh R.
study_dir <- "comparison-study"
materials_dir <- system.file("examples", "study-handoff", package = "pairwiseLLM")
trait_id <- "support_for_claim"
model <- "gpt-6-luna"

# Prepare one mode locally. Extra arguments configure native Batch preparation.
prepare_comparisons <- function(mode = c("live", "bulk_live", "batch_native"), ...) {
  mode <- match.arg(mode)
  if (mode != "batch_native" && length(list(...))) {
    stop("Pass job sizing or capacity settings only for native Batch.", call. = FALSE)
  }
  pairwisellm_backend(managed = TRUE)
  essays <- read.csv(file.path(materials_dir, "essays-synthetic.csv"),
                    colClasses = "character", na.strings = NULL, fileEncoding = "UTF-8")
  if (nrow(essays) != 2L || !identical(names(essays), c("essay_id", "essay"))) {
    stop("Supply two essays with columns essay_id and essay.", call. = FALSE)
  }
  ids <- essays$essay_id
  # These are three distinct occurrences of one pair under one criterion.
  schedule <- data.frame(
    pair_id = "01", pair_uid = c("001", "002", "003"),
    left_item_id = ids[1L], right_item_id = ids[2L], trait_id = trait_id,
    source_pair_uid = c(NA_character_, "001", "001"),
    repetition_index = c(0L, 0L, 1L), is_reversal = c(FALSE, TRUE, FALSE)
  )
  schedule$presented_order <- list(ids, rev(ids), ids)

  if (!dir.exists(study_dir) && !dir.create(study_dir, mode = "0700")) {
    stop("Choose a local study directory with an existing parent.", call. = FALSE)
  }
  run_dir <- file.path(study_dir, mode)
  if (!dir.create(run_dir, mode = "0700", showWarnings = FALSE)) {
    stop("This mode already has a directory. Open the existing reference or choose a new study directory.",
         call. = FALSE)
  }
  run_dir <- normalizePath(run_dir, winslash = "/", mustWork = TRUE)
  responses <- file.path(run_dir, "responses.jsonl")
  pairs <- file.path(run_dir, "pairs.jsonl")
  criteria <- file.path(run_dir, "criteria.yaml")
  prompt <- file.path(run_dir, "prompt.txt")
  write_pairwise_responses(data.frame(item_id = ids, text = essays$essay), responses)
  write_pairwise_pairs(schedule, pairs)
  stopifnot(file.copy(file.path(materials_dir, "criteria-synthetic.yaml"), criteria),
            file.copy(file.path(materials_dir, "prompt-synthetic.txt"), prompt))
  spec <- pairwise_spec(
    provider = "openai", endpoint = "responses", model = model,
    input = responses, criteria = criteria, pairs = pairs,
    prompt = pairwise_prompt(file = prompt, structured_output = "native",
                             native_mechanism = "openai.responses.text.format"),
    generation = pairwise_generation(max_output_tokens = 2048L),
    execution = pairwise_execution(mode = mode, grouping = "independent",
      concurrency = if (mode == "bulk_live") 2L else 1L,
      cache_policy = "off", explanations = FALSE),
    capture = "full", allow_ties = FALSE
  )
  store <- file.path(run_dir, "store")
  if (mode == "batch_native") {
    validation <- validate_pairwise(spec)
    if (!isTRUE(validation$valid)) {
      print(validation)
      stop("Resolve the validation issues before preparing this run.", call. = FALSE)
    }
    print(plan_pairwise(spec, schedule = schedule))
    prepared <- prepare_pairwise_batch(spec, schedule, mode, store, ...)
    reference <- prepared$reference
  } else {
    reference <- file.path(run_dir, "run.json")
    stopifnot(dir.create(store, mode = "0700"))
    # Preparation validates native outputs and plans the saved live run.
    prepared <- prepare_pairwise_live(spec, mode, store, reference)
    print(prepared$data[c("planned_tasks", "pending_tasks", "attempts", "unresolved_submissions")])
    print(schedule[c("pair_uid", "trait_id", "source_pair_uid", "presented_order")])
  }
  saveRDS(list(reference = reference, schedule = schedule),
          file.path(run_dir, "preparation.rds"))
  preview <- if (mode == "batch_native") {
    preview_pairwise(spec, schedule$pair_uid[2L], prepared = TRUE)$data
  } else {
    preview_pairwise_live(reference, schedule$pair_uid[2L])
  }
  saveRDS(preview, file.path(run_dir, "preview.rds"))
  if (identical(preview$availability, "exact")) {
    cat(preview$requests[[1L]]$prompt_text, "\n")
    print(jsonlite::parse_json(preview$requests[[1L]]$payload_text))
  } else {
    print(preview$availability)
  }
  invisible(preview)
}

open_comparisons <- function(mode = c("live", "bulk_live", "batch_native")) {
  mode <- match.arg(mode)
  readRDS(file.path(study_dir, mode, "preparation.rds"))
}
