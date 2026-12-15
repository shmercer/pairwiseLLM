args <- commandArgs(TRUE); root <- args[[1L]]; console <- args[[2L]]
library(pairwiseLLM)
s <- readRDS(file.path(root,'saved.rds')); saved <- readRDS(file.path(root,'cut.rds'))
snapshot <- function(path) {
  paths <- sort(list.files(path, all.files=TRUE, recursive=TRUE, no..=TRUE, full.names=TRUE))
  setNames(vapply(paths, function(p) digest::digest(p, algo='sha256', file=TRUE), ''), paths)
}
before <- snapshot(s$ref$store)
cut <- verify_pairwise_batch_result_cut(s$ref,saved$bundle,console)
b <- import_pairwise_batch_results(s$pairs,executable=console,reference=s$ref,result_cut=cut)
stopifnot(identical(saved$model,b$model), identical(saved$scientific, b$scientific),
  identical(saved$usage, pairwise_request_usage(b)), identical(before,snapshot(s$ref$store)))
cat('FRESH_NAMED_V4_STORE_UNCHANGED\n')
