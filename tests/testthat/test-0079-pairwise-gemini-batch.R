test_that('installed Gemini comparative Batch guards and recovery use the original job', {
  variables <- c('PAIRWISELLM_TEST_GEMINI_BATCH_DRIVER', 'PAIRWISELLM_TEST_GEMINI_BATCH_SOURCE',
                 'PAIRWISELLM_TEST_GEMINI_BATCH_CONSOLE', 'PAIRWISELLM_TEST_GEMINI_BATCH_PYTHON')
  values <- Sys.getenv(variables)
  skip_if(any(!nzchar(values)), 'Supply the reviewed installed Gemini synthetic fixture and driver.')
  scratch <- withr::local_tempdir(pattern='gemini-comparative-')
  result <- processx::run(values[[4L]], c(values[[1L]], values[[2L]], values[[3L]],
    .libPaths()[[1L]], scratch, 'interrupted'),
    env=c('current', R_LIBS_USER=paste(.libPaths(),collapse=.Platform$path.sep)),
    timeout=360000, error_on_status=FALSE)
  expect_identical(result$status, 0L, info=paste(result$stdout,result$stderr))
  if (!identical(result$status, 0L)) return(invisible(NULL))
  for (marker in c('PREPARED_MISSING_KEY_UNCHANGED', 'LEDGER_UNCHANGED duplicate',
                   'LEDGER_UNCHANGED changed-key', 'LEDGER_UNCHANGED changed-source',
                   'LEDGER_UNCHANGED both-keys', 'LEDGER_UNCHANGED altered-source',
                   'LEDGER_UNCHANGED receipt-mismatch', 'PENDING_NO_JUDGMENTS',
                   'PENDING_ORIGINAL_JOB_POLLS', 'FRESH_NAMED_V4_STORE_UNCHANGED')) {
    expect_match(result$stdout, marker, fixed=TRUE)
  }
})
