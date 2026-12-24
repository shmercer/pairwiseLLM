test_that("saved Decisions comparison selectors preserve occurrences and stay offline", {
  ref <- list(run_id = "007", provider = "typesafe", store = "saved")
  calls <- list()
  payloads <- list()
  local_mocked_bindings(
    pairwise_has_ordinary_decisions_reference = function(...) FALSE,
    pairwise_decisions_read_run_ref = function(...) ref,
    pairwise_decisions_run_backend = function(...) list(executable = "fixture", managed = TRUE),
    pairwise_decisions_run_target = function(...) NULL,
    run_backend_process = function(executable, args, ..., managed_live_retry,
                                   openai_key, anthropic_key, gemini_env) {
      expect_identical(args[1:4], c("runs", "retry-decisions", "--run=007", "--store=saved"))
      expect_false(managed_live_retry)
      expect_null(openai_key)
      expect_null(anthropic_key)
      expect_null(gemini_env)
      calls[[length(calls) + 1L]] <<- args
      index <- match("--selection-file", args)
      if (!is.na(index)) payloads[[length(payloads) + 1L]] <<- readLines(args[index + 1L])
      list(status = 0L, stdout = jsonlite::toJSON(list(
        schema_version = 1L, command = "runs retry-decisions", status = "ok", run_id = "007",
        run_status = NULL, artifacts = setNames(list(), character()), error = NULL,
        data = list(automatic_retry = FALSE, cursor = "next")
      ), auto_unbox = TRUE, null = "null"))
    }
  )
  first <- retry_pairwise_decisions("saved", inspect = TRUE, page_size = 1L)
  retry_pairwise_decisions("saved", inspect = TRUE, cursor = first$cursor)
  retry_pairwise_decisions("saved", action = "outcome", operation_id = "older")
  retry_pairwise_decisions("saved", c("001", "001-reverse"), action = "new")
  retry_pairwise_decisions("saved", character())
  expect_true(all(c("--page-size", "1") %in% calls[[1L]]))
  expect_true(all(c("--cursor", "next") %in% calls[[2L]]))
  expect_true(all(c("--action=outcome", "older") %in% calls[[3L]]))
  expect_true("--action=new" %in% calls[[4L]])
  expect_identical(lapply(payloads[[1L]], jsonlite::parse_json),
                   list(list(pair_uid = "001"), list(pair_uid = "001-reverse")))
  expect_identical(payloads[[2L]], character())
  expect_error(retry_pairwise_decisions("saved", inspect = TRUE, action = "new"), "default retry")
  expect_error(retry_pairwise_decisions("saved", selection = "001", action = "resume"), "use a selector only")
})
