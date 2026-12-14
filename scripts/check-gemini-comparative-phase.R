args <- commandArgs(TRUE)
root <- args[[1L]]; console <- args[[2L]]; phase <- args[[5L]]
library(pairwiseLLM)
s <- readRDS(file.path(root, 'saved.rds'))
Sys.unsetenv(c('GOOGLE_API_KEY', 'GEMINI_API_KEY'))
Sys.setenv(GEMINI_API_KEY = 'synthetic-gemini-developer-original')
claim <- file.path(s$ref$store, '.pairwise-gemini-submit-attempted')
collect <- function(...) collect_pairwise_batch(s$ref, console, credential='ordinary', pairs=s$pairs, ...)
expect_failure <- function(expr, class, category = NULL, text = NULL) {
  err <- tryCatch(force(expr), error = identity)
  cat('DIAGNOSTIC', paste(class(err), collapse=','), 'category=', err$category, 'message=', conditionMessage(err), '\n')
  stopifnot(inherits(err, class), is.null(category) || identical(err$category, category),
            is.null(text) || grepl(text, conditionMessage(err), fixed=TRUE))
}
if (phase == 'submit') {
  result <- tryCatch(submit_pairwise_batch(s$ref, console, s$pairs), error=identity)
  if (args[[4L]] == 'interrupted') stopifnot(inherits(result, 'pairwisellm_batch_submit_response_lost'))
  else stopifnot(is.list(result), identical(result$status, 'ok'), result$data$batch$accepted_jobs == 1L)
  stopifnot(dir.exists(claim)); cat('SUBMIT_OBSERVED\n')
} else if (phase == 'duplicate') {
  expect_failure(submit_pairwise_batch(s$ref, console, s$pairs), 'pairwisellm_invalid_spec', text='submission was already attempted')
  stopifnot(dir.exists(claim))
} else if (phase == 'changed-key') {
  Sys.setenv(GEMINI_API_KEY='synthetic-gemini-developer-changed')
  expect_failure(collect(progress=FALSE), 'pairwisellm_backend_command_error', category='validation')
} else if (phase == 'changed-source') {
  Sys.unsetenv('GEMINI_API_KEY'); Sys.setenv(GOOGLE_API_KEY='synthetic-gemini-developer-original')
  expect_failure(collect(progress=FALSE), 'pairwisellm_backend_command_error', category='validation')
} else if (phase == 'both-keys') {
  Sys.setenv(GOOGLE_API_KEY='synthetic-gemini-developer-changed')
  expect_failure(collect(progress=FALSE), 'pairwisellm_backend_command_error', category='validation')
} else if (phase == 'altered-source') {
  local({
    path <- file.path(root, 'criteria.yaml'); raw <- readBin(path,'raw',n=file.info(path)$size)
    on.exit(writeBin(raw, path), add=TRUE)
    cat('\n# altered synthetic source\n', file=path, append=TRUE)
    expect_failure(collect(progress=FALSE), 'pairwisellm_backend_command_error', category='execution')
  })
} else if (phase == 'receipt-mismatch') {
  expect_failure(collect(progress=FALSE), 'pairwisellm_backend_command_error', category='execution')
} else if (phase == 'pending') {
  messages <- character()
  result <- withCallingHandlers(collect(wait_seconds=1,poll_interval_seconds=30,progress=TRUE),
    message=function(m) { messages <<- c(messages, conditionMessage(m)); invokeRestart('muffleMessage') })
  print(result$data$batch); cat('PROGRESS', paste(messages, collapse=' | '), '\n')
  stopifnot(identical(result$status,'partial'), identical(result$exit_status,3L),
            result$data$batch$accepted_jobs==1L, result$data$batch$missing_members==3L,
            any(grepl('partial|pending|deadline', messages, ignore.case=TRUE)))
  a <- import_pairwise_batch_results(s$pairs,s$ref$run_id,s$ref$store,s$ref$source_manifest_sha256,executable=console)
  stopifnot(nrow(a$model)==0L, all(a$scientific$status=='missing'))
  cat('PENDING_NO_JUDGMENTS\n')
} else stop('Unknown phase')
