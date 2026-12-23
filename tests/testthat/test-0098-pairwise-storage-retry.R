test_that("retry storage evidence takes priority over generic retry errors", {
  reference <- list(run_id = "001", store = "/synthetic/original")
  failure <- list(phase = "recording a Batch provider receipt",
                  location = reference$store, available_bytes = 0L)
  reply <- list(run_id = reference$run_id, run_status = "partial",
                data = list(storage_failure = failure),
                error = list(category = "execution", message = "synthetic provider text"))
  error <- expect_error(pairwiseLLM:::pairwise_batch_retry_error(
    reply, 1L, "ANTHROPIC_API_KEY", reference),
    "recording a Batch provider receipt at /synthetic/original",
    class = "pairwisellm_backend_command_error")
  expect_match(conditionMessage(error), "original saved run")
  expect_identical(error$reference, reference)
  expect_identical(error$exit_status, 1L)
  expect_identical(error$run_status, "partial")
  expect_identical(error$storage_failure, failure)
})
