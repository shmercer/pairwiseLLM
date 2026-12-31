test_that("invalid managed Batch inputs leave the fresh project available for correction", {
  skip_if(!identical(Sys.getenv("PAIRWISELLM_TEST_F16_MANAGED"), "true"),
          "Use an isolated home with the verified managed kit and provider networking disabled.")
  expect_false(any(nzchar(Sys.getenv(c("PAIRWISELLM_BACKEND", "OPENAI_API_KEY",
                                       "ANTHROPIC_API_KEY", "GEMINI_API_KEY")))))
  setup <- check_setup(details = TRUE)
  expect_identical(setup$backend$kit, "current")
  expect_identical(setup$build$status, "verified")
  console <- setup$backend$executable
  folder <- withr::local_tempdir()
  fixture <- p4_study_spec(folder)

  bad_schedule <- fixture$pairs
  bad_schedule$presented_order[[2L]] <- bad_schedule$presented_order[[1L]]
  bad_model <- fixture$spec
  bad_model$model <- "gpt-6-luna-unknown"
  ties <- fixture$spec
  ties$allow_ties <- TRUE
  invalid <- list(
    model = list(spec = bad_model, pairs = fixture$pairs, reason = "model|gpt-6-luna"),
    ties = list(spec = ties, pairs = fixture$pairs, reason = "ties|forced choices"),
    schedule = list(spec = fixture$spec, pairs = bad_schedule, reason = "exact schedule")
  )
  project <- function(command, store, ...) {
    response <- processx::run(console, c("runs", command, paste0("--store=", store), ..., "--json"),
                              timeout = 60000)
    payload <- jsonlite::fromJSON(response$stdout, simplifyVector = FALSE)
    expect_identical(payload$status, "ok")
    payload$data
  }

  check_fresh <- function(input, label, existing) {
    store <- file.path(folder, label)
    if (existing) project("project-reserve", store, "--run=neighbor")
    before <- project("project-list", store)$runs
    expect_identical(length(before), as.integer(existing), info = label)
    error <- tryCatch(prepare_pairwise_batch(input$spec, input$pairs, "001", store,
                                            progress = FALSE), error = identity)
    expect_s3_class(error, "error")
    if (inherits(error, "error")) expect_match(conditionMessage(error), input$reason, ignore.case = TRUE)
    after <- project("project-list", store)$runs
    expect_identical(file.exists(store), existing, info = label)
    expect_identical(after, before, info = label)

    corrected <- tryCatch(prepare_pairwise_batch(fixture$spec, fixture$pairs, "001", store,
                                                progress = FALSE), error = identity)
    corrected_ok <- !inherits(corrected, "error")
    expect_true(corrected_ok, info = if (!corrected_ok) {
      paste(label, "same-location correction failed:", conditionMessage(corrected))
    })
    if (corrected_ok) {
      reopened <- pairwise_batch_status(store)
      saved <- project("project-list", store)$runs
      pairwise <- Filter(function(claim) identical(claim$slot, "pairwise"), saved)
      expect_identical(length(pairwise), 1L, info = label)
      expect_identical(pairwise[[1L]]$state, "published", info = label)
      expect_identical(pairwise[[1L]]$run_id, corrected$reference$run_id, info = label)
      expect_identical(setdiff(saved, pairwise), before, info = label)
      expect_identical(reopened$reference, corrected$reference, info = label)
      expect_identical(reopened$data$batch$accepted_jobs, 0L, info = label)
      expect_identical(reopened$data$batch$unresolved_operations, 0L, info = label)
    }
  }
  for (case in names(invalid)) {
    check_fresh(invalid[[case]], paste("empty", case), FALSE)
    check_fresh(invalid[[case]], paste("existing", case), TRUE)
  }
})
