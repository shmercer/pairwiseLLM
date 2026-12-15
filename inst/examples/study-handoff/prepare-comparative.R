library(pairwiseLLM)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 5L) {
  stop(paste("Use Rscript --vanilla prepare-comparative.R",
             "ESSAYS.csv CRITERIA.yaml PROMPT.txt TRAIT_ID NEW_DIR"),
       call. = FALSE)
}

essays <- read.csv(args[[1L]], colClasses = "character", na.strings = NULL)
if (!identical(names(essays), c("essay_id", "essay")) || nrow(essays) != 2L ||
    anyNA(essays) || any(!nzchar(trimws(essays$essay_id))) ||
    anyDuplicated(essays$essay_id) || any(!nzchar(trimws(essays$essay)))) {
  stop("Supply two invented essays with distinct IDs and columns essay_id and essay.",
       call. = FALSE)
}

criteria <- args[[2L]]
template <- args[[3L]]
trait_id <- args[[4L]]
role <- "gemini_comparative_batch_stream"
setup <- check_setup(provider = "gemini", details = TRUE, quiet = FALSE)
if (!identical(setup$build$status, "verified") || !role %in% setup$build$roles) {
  stop("Select the reviewed streamed Gemini Batch console. See ?pairwisellm_backend.",
       call. = FALSE)
}

out <- args[[5L]]
if (!dir.create(out, mode = "0700", showWarnings = FALSE)) {
  stop("Choose a new preparation directory in an existing private workspace.",
       call. = FALSE)
}
out <- normalizePath(out)
dir.create(file.path(out, "sources"))
criteria_copy <- file.path(out, "sources", "criteria.yaml")
template_copy <- file.path(out, "sources", "prompt.txt")
stopifnot(file.copy(criteria, criteria_copy), file.copy(template, template_copy))
responses_path <- file.path(out, "responses.jsonl")
pairs_path <- file.path(out, "pairs.jsonl")
write_pairwise_responses(data.frame(item_id = essays$essay_id, text = essays$essay),
                         responses_path)

# Keep the same pair and criterion while giving each presentation its own ID.
ids <- essays$essay_id
schedule <- data.frame(
  pair_id = "01", pair_uid = c("001", "002", "003"),
  left_item_id = ids[[1L]], right_item_id = ids[[2L]], trait_id = trait_id,
  source_pair_uid = c(NA_character_, "001", "001"),
  repetition_index = c(0L, 0L, 1L), is_reversal = c(FALSE, TRUE, FALSE)
)
schedule$presented_order <- list(ids, rev(ids), ids)
write_pairwise_pairs(schedule, pairs_path)

spec <- pairwise_spec(
  provider = "gemini", endpoint = "models.generate_content", model = "gemini-3.5-flash-lite",
  input = responses_path, criteria = criteria_copy, pairs = pairs_path,
  prompt = pairwise_prompt(
    file = template_copy, structured_output = "native",
    native_mechanism = "gemini.generate_content.response_json_schema", output_order = "together"
  ),
  generation = pairwise_generation(max_output_tokens = 2048L),
  execution = pairwise_execution(
    mode = "batch_native", grouping = "independent", cache_policy = "off", explanations = FALSE
  ),
  capture = "full", allow_ties = FALSE
)

# Inspect the reversed presentation and its native winner schema before sealing.
preview <- preview_pairwise(spec, "002", prepared = TRUE)
stopifnot(identical(preview$data$availability, "exact"))
saveRDS(preview, file.path(out, "preview.rds"))
writeLines(preview$data$requests[[1L]]$prompt_text, file.path(out, "preview-reversed.txt"))

prepared <- prepare_pairwise_batch(
  spec, schedule, run_id = "synthetic-comparative", store = file.path(out, "batch-store"),
  backend_pin = role
)
saveRDS(list(reference = prepared$reference, schedule = schedule),
        file.path(out, "preparation.rds"))
local <- pairwise_batch_status(prepared$reference)$data$batch
stopifnot(local$jobs == 1L, local$accepted_jobs == 0L, local$unresolved_operations == 0L,
          length(prepared$crosswalk) == nrow(schedule))
print(schedule[, c("pair_uid", "source_pair_uid", "repetition_index", "is_reversal", "presented_order")])
cat(nrow(schedule), "planned comparisons in one local job. Zero jobs accepted.\n")
