args <- commandArgs(TRUE)
root <- args[[1L]]; console <- args[[2L]]; phase <- args[[5L]]
library(pairwiseLLM)
s <- readRDS(file.path(root, 'saved.rds'))
Sys.unsetenv(c('GOOGLE_API_KEY', 'GEMINI_API_KEY'))
Sys.setenv(GEMINI_API_KEY = 'synthetic-gemini-developer-original')
claim <- file.path(s$ref$store, '.pairwise-gemini-submit-attempted')
collect <- function(...) collect_pairwise_batch(s$ref, console, credential='ordinary', pairs=s$pairs, ...)
criteria <- file.path(root, "criteria", "criteria.yaml")
expect_failure <- function(expr, class, category = NULL, text = NULL) {
  err <- tryCatch(force(expr), error = identity)
  cat('DIAGNOSTIC', paste(class(err), collapse=','), 'category=', err$category, 'message=', conditionMessage(err), '\n')
  stopifnot(inherits(err, class), is.null(category) || identical(err$category, category),
            is.null(text) || grepl(text, conditionMessage(err), fixed=TRUE))
}
if (phase == 'submit') {
  result <- tryCatch(submit_pairwise_batch(s$ref, console, s$pairs), error=identity)
  if (args[[4L]] %in% c('interrupted', 'lost')) {
    stopifnot(inherits(result, 'pairwisellm_batch_submit_response_lost'))
  } else {
    if (inherits(result, "error")) stop(result)
    stopifnot(identical(result$status, 'ok'), result$data$batch$accepted_jobs == 1L,
              identical(result$reference, s$ref))
  }
  stopifnot(dir.exists(claim)); cat('SUBMIT_OBSERVED\n')
} else if (phase == 'incompatible-build') {
  expect_failure(submit_pairwise_batch(s$ref, console, s$pairs),
    'pairwisellm_batch_backend_build_mismatch')
  stopifnot(!dir.exists(claim))
} else if (phase == 'bad-proof') {
  expect_failure(submit_pairwise_batch(s$ref, console, s$pairs), 'pairwisellm_unverified_native_batch')
  stopifnot(!file.exists(claim))
} else if (phase == 'replaced-criteria') {
  original <- readBin(criteria, "raw", n = file.info(criteria)$size)
  changed <- charToRaw(sub("Introductory Sentence", "Introductory SEntence",
    rawToChar(original), fixed = TRUE))
  stopifnot(length(changed) == length(original), !identical(changed, original))
  directory <- dirname(criteria)
  parked <- paste0(directory, "-original")
  stopifnot(file.rename(directory, parked))
  tryCatch({
    stopifnot(dir.create(directory))
    for (bytes in list(changed, original)) {
      writeBin(bytes, criteria)
      expect_failure(submit_pairwise_batch(s$ref, console, s$pairs),
        'pairwisellm_backend_command_error', text = 'batch verify-gemini-preparation')
      stopifnot(!file.exists(claim))
    }
  }, finally = {
    unlink(directory, recursive = TRUE)
    stopifnot(file.rename(parked, directory))
  })
} else if (phase %in% c('altered-configuration', 'altered-sealed-criteria')) {
  local({
    path <- file.path(s$ref$store, "pairwise-batch-config.json")
    if (phase == 'altered-sealed-criteria') {
      manifest <- Sys.glob(file.path(s$ref$store, "runs", "*", "manifest.json"))
      stopifnot(length(manifest) == 1L)
      sources <- jsonlite::read_json(manifest)$sources
      criterion <- Filter(function(source) identical(source$role, "criteria"), sources)
      stopifnot(length(criterion) == 1L, !is.null(criterion[[1L]]$snapshot$relative_path))
      path <- file.path(dirname(manifest), criterion[[1L]]$snapshot$relative_path)
    }
    original <- readBin(path, "raw", n = file.info(path)$size)
    changed <- if (phase == 'altered-configuration') {
      charToRaw(sub("2048", "2049", rawToChar(original), fixed = TRUE))
    } else {
      charToRaw(sub("Introductory Sentence", "Introductory SEntence", rawToChar(original), fixed = TRUE))
    }
    stopifnot(length(changed) == length(original), !identical(changed, original))
    tryCatch({
      writeBin(changed, path)
      expect_failure(submit_pairwise_batch(s$ref, console, s$pairs),
        'pairwisellm_backend_command_error', text = 'batch verify-gemini-preparation')
      stopifnot(!file.exists(claim))
    }, finally = writeBin(original, path))
    if (phase == 'altered-configuration') {
      expect_failure(submit_pairwise_batch(s$ref, console, s$pairs),
        'pairwisellm_backend_command_error', text = 'batch verify-gemini-preparation')
      stopifnot(!file.exists(claim))
    }
  })
} else if (phase == 'unresolved') {
  result <- collect(progress = FALSE)
  stopifnot(dir.exists(claim), identical(result$status, "partial"),
    result$data$batch$accepted_jobs == 0L, result$data$batch$unresolved_operations == 1L)
  cat("UNCERTAIN_CREATE_RETAINED\n")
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
    raw <- readBin(criteria, 'raw', n = file.info(criteria)$size)
    on.exit(writeBin(raw, criteria), add=TRUE)
    cat('\n# altered synthetic source\n', file=criteria, append=TRUE)
    expect_failure(collect(progress=FALSE), 'pairwisellm_backend_command_error', category='execution')
  })
} else if (phase == 'receipt-mismatch') {
  expect_failure(collect(progress=FALSE), 'pairwisellm_backend_command_error', category='execution')
} else if (phase == 'pending') {
  messages <- character()
  result <- withCallingHandlers(collect(wait_seconds = 3, poll_interval_seconds = 30, progress = TRUE),
    message=function(m) { messages <<- c(messages, conditionMessage(m)); invokeRestart('muffleMessage') })
  print(result$data$batch); cat('PROGRESS', paste(messages, collapse=' | '), '\n')
  stopifnot(identical(result$status,'partial'), identical(result$exit_status,3L),
            result$data$batch$accepted_jobs==1L, result$data$batch$missing_members==3L,
            any(grepl('partial|pending|deadline', messages, ignore.case=TRUE)))
  a <- import_pairwise_batch_results(s$pairs,s$ref$run_id,s$ref$store,s$ref$source_manifest_sha256,executable=console)
  stopifnot(nrow(a$model)==0L, all(a$scientific$status=='missing'))
  cat('PENDING_NO_JUDGMENTS\n')
} else stop('Unknown phase')
