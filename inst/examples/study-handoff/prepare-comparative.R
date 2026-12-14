library(pairwiseLLM)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) {
  stop("Use Rscript --vanilla prepare-comparative.R ESSAYS.csv STUDY_NATIVE_DIR NEW_DIR",
       call. = FALSE)
}

essays <- read.csv(args[[1L]], colClasses = "character", na.strings = NULL)
if (!identical(names(essays), c("essay_id", "essay")) ||
    !identical(sort(essays$essay_id), c("001", "002")) ||
    any(!nzchar(trimws(essays$essay)))) {
  stop("Supply two invented essays with IDs 001 and 002 and columns essay_id and essay.",
       call. = FALSE)
}

study_sources <- file.path(args[[2L]], "sources", "cj")
criteria <- file.path(study_sources, "criteria_13_traits.yaml")
template <- file.path(study_sources, "prompts", "cj_13_independent_score_only.txt")
source_hashes <- c(
  "a921ce179d665fe3499b55afde61ddeb60daa2155bb4c634ca5986bcbd8409de",
  "25595fe19e4df9fb68d8a7869a97b64694714f327c1d25c4500cbe339e5aca77"
)
source_sha256 <- function(path) {
  as.character(openssl::sha256(readBin(path, "raw", n = file.size(path))))
}
if (!all(file.exists(c(criteria, template))) ||
    !identical(vapply(c(criteria, template), source_sha256, "", USE.NAMES = FALSE), source_hashes)) {
  stop("Use the original #39 criteria and prompt from JudgmentLLM examples/study-native.",
       call. = FALSE)
}

backend <- pairwisellm_backend()
setup <- check_setup(provider = "gemini", executable = backend$executable, details = TRUE)
role <- "gemini_comparative_batch_ordinary"
stopifnot(identical(setup$build$status, "verified"), role %in% setup$build$roles,
          identical(setup$build$package_payload_sha256,
                    "0e52a4fee086a03a09e0cf7540124725cb0405d5280ab897a9f36206c483520b"))

out <- args[[3L]]
if (!dir.create(out, mode = "0700", showWarnings = FALSE)) {
  stop("Choose a new preparation directory in an existing private workspace.", call. = FALSE)
}
out <- normalizePath(out)
stopifnot(all(file.copy(c(criteria, template), out)))
responses_path <- file.path(out, "responses.jsonl")
pairs_path <- file.path(out, "pairs.jsonl")
write_pairwise_responses(data.frame(item_id = essays$essay_id, text = essays$essay),
                         responses_path)

# Keep the same pair and criterion while giving each presentation its own ID.
schedule <- data.frame(
  pair_id = "01", pair_uid = c("001", "002", "003"),
  left_item_id = "001", right_item_id = "002", trait_id = "overall_writing_quality",
  source_pair_uid = c(NA_character_, "001", "001"),
  repetition_index = c(0L, 0L, 1L), is_reversal = c(FALSE, TRUE, FALSE)
)
schedule$presented_order <- list(c("001", "002"), c("002", "001"), c("001", "002"))
write_pairwise_pairs(schedule, pairs_path)

spec <- pairwise_spec(
  provider = "gemini", endpoint = "models.generate_content", model = "gemini-3.5-flash-lite",
  input = responses_path, criteria = file.path(out, basename(criteria)), pairs = pairs_path,
  prompt = pairwise_prompt(
    file = file.path(out, basename(template)), structured_output = "native",
    native_mechanism = "gemini.generate_content.response_json_schema", output_order = "together"
  ),
  generation = pairwise_generation(max_output_tokens = 2048L),
  execution = pairwise_execution(
    mode = "batch_native", grouping = "independent", cache_policy = "off", explanations = FALSE
  ),
  capture = "full", allow_ties = FALSE
)

# Inspect the reversed presentation and its native winner schema before sealing.
preview <- preview_pairwise(spec, "002", executable = backend$executable, prepared = TRUE)
stopifnot(identical(preview$data$availability, "exact"))
saveRDS(preview, file.path(out, "preview.rds"))
writeLines(preview$data$requests[[1L]]$prompt_text, file.path(out, "preview-reversed.txt"))

prepared <- prepare_pairwise_batch(
  spec, schedule, run_id = "synthetic-flash-lite-preparation", store = file.path(out, "batch-store"),
  executable = backend$executable, backend_pin = role
)
saveRDS(list(reference = prepared$reference, schedule = schedule),
        file.path(out, "preparation.rds"))
local <- pairwise_batch_status(prepared$reference, executable = backend$executable)$data$batch
stopifnot(local$jobs == 1L, local$accepted_jobs == 0L, local$unresolved_operations == 0L,
          length(prepared$crosswalk) == nrow(schedule))
print(schedule[, c("pair_uid", "source_pair_uid", "repetition_index", "is_reversal", "presented_order")])
cat(nrow(schedule), "planned comparisons in one local job. Zero jobs accepted.\n")
