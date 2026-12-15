args <- commandArgs(TRUE); root <- args[1]; console <- args[2]; src <- args[3]
model <- args[[6L]]
effort <- if (nzchar(args[[7L]])) args[[7L]]
capture <- args[[8L]]
stream <- identical(args[9L], "stream")
library(pairwiseLLM)
input <- file.path(root, 'items.jsonl'); schedule <- file.path(root, 'pairs.jsonl')
write_pairwise_responses(data.frame(item_id=c('001','002'), text=c('First invented essay.', 'Second invented essay.')), input)
pairs <- data.frame(pair_id='01',pair_uid=c('001','002','003'),left_item_id='001',right_item_id='002',trait_id=if (stream) 'proposal_evidence' else 'overall_writing_quality',source_pair_uid=c(NA,'001','001'),repetition_index=c(0L,0L,1L),is_reversal=c(FALSE,TRUE,FALSE)); pairs$presented_order <- list(c('001','002'),c('002','001'),c('001','002'))
write_pairwise_pairs(pairs, schedule)
criteria_dir <- file.path(root, "criteria")
stopifnot(dir.create(criteria_dir))
criteria <- file.path(criteria_dir, 'criteria.yaml'); template <- file.path(root, 'template.txt')
stopifnot(file.copy(file.path(src,'tests/testthat/fixtures/compare-batch-350/criteria_13_traits.yaml'), criteria), file.copy(file.path(src,'tests/testthat/fixtures/compare-batch-350/cj_13_independent_score_only.txt'), template))
if (stream) {
  writeLines(c("schema_version: 1", "criteria:",
    "- trait_id: proposal_evidence", "  name: Proposal Support",
    "  description: Compare how well the opening supports a proposal to reduce food waste."), criteria)
  writeLines(c("Compare the two proposals on the supplied criterion.", "{{ criterion }}",
    "{{ output_instructions }}", "Proposal A:", "{{ first_response }}",
    "Proposal B:", "{{ second_response }}"), template)
}
spec <- pairwise_spec("gemini", "models.generate_content", model, input, criteria, schedule,
  prompt = pairwise_prompt(file = template, structured_output = "native", output_order = "together",
    native_mechanism = "gemini.generate_content.response_json_schema"),
  generation = pairwise_generation(max_output_tokens = 2048L, effort = effort),
  execution = pairwise_execution(mode = "batch_native", cache_policy = "off",
    explanations = FALSE, grouping = "independent"), capture = capture, allow_ties = FALSE)
role <- if (stream) "gemini_comparative_batch_stream" else "gemini_comparative_batch_ordinary"
if (stream) {
  options(pairwisellm.backend = console)
  setup <- check_setup(provider = "gemini", details = TRUE)
  stopifnot(identical(setup$build$status, "verified"), identical(setup$build$roles, role))
}
a <- prepare_pairwise_batch(spec, pairs, "001", file.path(root, "store"),
  executable = if (!stream) console, backend_pin = role)
ref <- a$reference
if (stream) {
  status <- pairwise_batch_status(ref)
  stopifnot(identical(status$reference, ref), status$data$batch$accepted_jobs == 0L)
}
saveRDS(list(ref=ref,pairs=pairs),file.path(root,'saved.rds'))
if (!is.null(effort) && !stream) {
  stopifnot(identical(ref$backend$commit, "d4384b488010295452b4d872d2d2c8d458d1d2c8"))
  if (capture == "full") {
    preview <- preview_pairwise(spec, "002", executable = console, prepared = TRUE)$data$requests[[1L]]
    stopifnot(identical(preview$choice_alias_map$winner_id, c(essay_01 = "002", essay_02 = "001")),
      identical(preview$body$generationConfig$thinkingConfig, list(thinkingLevel = toupper(effort))))
  }
  offline <- file.path(root, "offline")
  refused <- tryCatch(prepare_pairwise_batch(spec, pairs, "002", offline, console),
    error = identity)
  stopifnot(inherits(refused, "pairwisellm_invalid_spec"), !file.exists(offline))
}
snapshot <- function(path) {
  paths <- sort(list.files(path, all.files=TRUE, recursive=TRUE, no..=TRUE, full.names=TRUE))
  setNames(vapply(paths, function(p) digest::digest(p, algo='sha256', file=TRUE), ''), paths)
}
before <- snapshot(ref$store)
Sys.unsetenv(c('GOOGLE_API_KEY','GEMINI_API_KEY'))
e <- tryCatch(submit_pairwise_batch(ref,console,pairs),error=identity); stopifnot(inherits(e,'pairwisellm_batch_missing_key'),!dir.exists(file.path(root,'store','.pairwise-gemini-submit-attempted')), identical(before,snapshot(ref$store)))
cat('MISSING_KEY_SAFE\n')
cat('PREPARED_MISSING_KEY_UNCHANGED\n')
