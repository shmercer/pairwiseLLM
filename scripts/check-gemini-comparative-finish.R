args <- commandArgs(TRUE); root <- args[1]; console <- args[2]; library(pairwiseLLM)
s <- readRDS(file.path(root,'saved.rds')); Sys.setenv(GEMINI_API_KEY='synthetic-gemini-developer-original')
stream <- identical(args[9L], "stream")
x <- collect_pairwise_batch(s$ref, console, wait_seconds = if (!stream) 10,
  credential = "ordinary", pairs = s$pairs, progress = TRUE, gemini_retry_download = stream)
stopifnot(identical(x$status, "ok"), x$data$batch$missing_members == 0L)
print(x$data$batch)
a <- import_pairwise_batch_results(s$pairs,s$ref$run_id,s$ref$store,s$ref$source_manifest_sha256,executable=console); stopifnot(identical(a$scientific$status,rep("accepted",3L)), identical(a$scientific$winner_id,c("001","002","001")), identical(a$scientific$winner_pos,rep(1L,3L)))
print(a$scientific[,c('pair_uid','winner_id','winner_pos','status')])
print(pairwise_batch_coverage(s$pairs,a))
u <- pairwise_request_usage(a)
thinking <- nzchar(args[[7L]])
stopifnot(nrow(u) == 3L, all(u$input_tokens == 7), all(u$output_tokens == 3),
  all(u$total_tokens == if (thinking) 12 else 10),
  if (thinking) all(u$reasoning_tokens == 2) else all(is.na(u$reasoning_tokens)))
print(u)
if (stream) {
  bt <- build_bt_data(a$model)
  stopifnot(identical(a$scientific$presented_order, s$pairs$presented_order),
    identical(a$scientific$source_pair_uid, s$pairs$source_pair_uid),
    identical(a$scientific$repetition_index, s$pairs$repetition_index),
    identical(a$scientific$is_reversal, s$pairs$is_reversal),
    identical(a$model$A_id, c("001", "002", "001")),
    identical(a$model$B_id, c("002", "001", "002")),
    identical(a$model$better_id, c("001", "002", "001")),
    identical(bt$object1, a$model$better_id), identical(bt$result, rep(1, 3)),
    identical(u$cache_read_tokens[match(a$model$attempt_id, u$attempt_id)], c(0, NA, 0)),
    pairwise_request_usage_summary(u)$n_attempts == 3L,
    any(vapply(a$audit$controls, function(row) {
      identical(row$kind, "cursor") && identical(row$record$exhausted, TRUE)
    }, logical(1))))
}
stopifnot(identical(a$provenance$manifest$schema_version,4L),
  identical(a$scientific$pair_uid, s$pairs$pair_uid),
  length(unique(u$request_uid)) == 3L, length(unique(u$member_key)) == 3L,
  setequal(u$attempt_id, a$model$attempt_id))
saveRDS(list(bundle = a$provenance$manifest$bundle_id, model = a$model,
  scientific = a$scientific, usage = u), file.path(root, 'cut.rds'))
if (stream) {
  settled <- verify_pairwise_batch_result_cut(s$ref, a$provenance$manifest$bundle_id, console)
  saveRDS(settled, file.path(root, "settled-cut.rds"))
}
cat('COLLECTED_V4_SAVED\n')
