args <- commandArgs(TRUE); root <- args[1]; console <- args[2]; src <- args[3]
library(pairwiseLLM)
input <- file.path(root, 'items.jsonl'); schedule <- file.path(root, 'pairs.jsonl')
write_pairwise_responses(data.frame(item_id=c('001','002'), text=c('First invented essay.', 'Second invented essay.')), input)
pairs <- data.frame(pair_id='01',pair_uid=c('001','002','003'),left_item_id='001',right_item_id='002',trait_id='overall_writing_quality',source_pair_uid=c(NA,'001','001'),repetition_index=c(0L,0L,1L),is_reversal=c(FALSE,TRUE,FALSE)); pairs$presented_order <- list(c('001','002'),c('002','001'),c('001','002'))
write_pairwise_pairs(pairs, schedule)
criteria <- file.path(root, 'criteria.yaml'); template <- file.path(root, 'template.txt')
stopifnot(file.copy(file.path(src,'tests/testthat/fixtures/compare-batch-350/criteria_13_traits.yaml'), criteria), file.copy(file.path(src,'tests/testthat/fixtures/compare-batch-350/cj_13_independent_score_only.txt'), template))
spec <- pairwise_spec('gemini','models.generate_content','gemini-3.5-flash-lite', input,criteria,schedule,prompt=pairwise_prompt(file=template,structured_output='native',native_mechanism='gemini.generate_content.response_json_schema',output_order='together'),generation=pairwise_generation(max_output_tokens=2048L),execution=pairwise_execution(mode='batch_native',cache_policy='off',explanations=FALSE,grouping='independent'),capture='full',allow_ties=FALSE)
a <- prepare_pairwise_batch(spec,pairs,'001',file.path(root,'store'),console,backend_pin='gemini_comparative_batch_ordinary'); ref <- a$reference
saveRDS(list(ref=ref,pairs=pairs),file.path(root,'saved.rds'))
snapshot <- function(path) {
  paths <- sort(list.files(path, all.files=TRUE, recursive=TRUE, no..=TRUE, full.names=TRUE))
  setNames(vapply(paths, function(p) digest::digest(p, algo='sha256', file=TRUE), ''), paths)
}
before <- snapshot(ref$store)
Sys.unsetenv(c('GOOGLE_API_KEY','GEMINI_API_KEY'))
e <- tryCatch(submit_pairwise_batch(ref,console,pairs),error=identity); stopifnot(inherits(e,'pairwisellm_batch_missing_key'),!dir.exists(file.path(root,'store','.pairwise-gemini-submit-attempted')), identical(before,snapshot(ref$store)))
cat('MISSING_KEY_SAFE\n')
cat('PREPARED_MISSING_KEY_UNCHANGED\n')
