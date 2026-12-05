test_that("the bundled installed-backend contract has the reviewed provenance", {
  pin <- pairwiseLLM:::read_backend_pin()
  expect_identical(pin$schema_version, 1L)
  expect_identical(pin$backend$name, "judgmentllm")
  expect_identical(pin$backend$version, "0.1.0a3")
  expect_identical(pin$backend$commit, "2e1073becde390151d30232e93cce74d58a67822")
  expect_identical(pin$backend$wheel, "judgmentllm-0.1.0a3-py3-none-any.whl")
  expect_identical(pin$backend$wheel_sha256,
                   "78396f54dc1e8791e1eea51b269672e779b762c2ab3c1ba3e2bf572214b4e35b")
  expect_identical(pin$schemas, list(control_envelope = 1L, stderr_event = 1L))
})

test_that("missing and invalid backend selections diagnose their source", {
  skip_if_not_installed("fs")
  empty <- withr::local_tempdir()
  withr::local_options(pairwisellm.backend = NULL)
  withr::local_envvar(c(PAIRWISELLM_BACKEND = "", PATH = empty))
  failure <- function(executable = NULL) {
    error <- expect_error(
      pairwiseLLM::pairwisellm_backend(executable),
      class = "pairwisellm_backend_not_found"
    )
    expect_null(error$call)
    expect_false(grepl("private-path-sentinel", conditionMessage(error), fixed = TRUE))
    error$source
  }

  expect_identical(failure(), "`PATH`")
  expect_identical(failure(empty), "the `executable` argument")
  expect_identical(failure("judgmentllm"), "the `executable` argument")
  withr::local_envvar(PAIRWISELLM_BACKEND = "./private-path-sentinel")
  expect_identical(failure(), "`PAIRWISELLM_BACKEND`")
  withr::local_options(pairwisellm.backend = "")
  expect_identical(failure(), "the `pairwisellm.backend` option")
})

test_that("version checks require exactly the pinned console response", {
  check <- pairwiseLLM:::check_backend_version
  expected <- pairwiseLLM:::read_backend_pin()$backend$version
  expect_identical(check("judgmentllm 0.1.0a3\n", expected), expected)
  expect_identical(check("judgmentllm 0.1.0a3\r\n", expected), expected)
  for (version in c("0.1.0a2", "0.1.0a3+private-version-sentinel")) {
    error <- expect_error(
      check(paste("judgmentllm", version), expected),
      class = "pairwisellm_unsupported_backend_version"
    )
    expect_identical(error$expected_version, expected)
    expect_false(grepl("private-version-sentinel", conditionMessage(error), fixed = TRUE))
  }
  error <- expect_error(
    check("judgmentllm 0.1.0a3\nprivate-version-sentinel", expected),
    class = "pairwisellm_invalid_backend_version"
  )
  expect_false(grepl("private-version-sentinel", conditionMessage(error), fixed = TRUE))
})

test_that("control response parsing preserves payload and rejects bad schemas", {
  parse_control <- pairwiseLLM:::parse_backend_control
  json <- paste0(
    '{"schema_version":1,"command":"runs status","status":"ok","run_id":"001",',
    '"run_status":"failed","artifacts":{},"data":{"count":0,"warning":null},"error":null}'
  )
  response <- parse_control(json, "runs status")
  expect_identical(response$run_id, "001")
  expect_identical(response$run_status, "failed")
  expect_identical(response$data, list(count = 0L, warning = NULL))

  for (version in c("2", '"1"', "1.0")) {
    invalid <- sub('"schema_version":1', paste0('"schema_version":', version), json)
    expect_error(parse_control(invalid, "runs status"), class = "pairwisellm_unsupported_backend_schema")
  }
  for (invalid in c("", "private-output-sentinel", paste0(json, "\n{}"), "[]",
                    sub('"schema_version":1,', "", json, fixed = TRUE),
                    sub('"artifacts":{}', '"artifacts":[]', json, fixed = TRUE),
                    sub('"schema_version":1', '"schema_version":1,"schema_version":1', json))) {
    error <- expect_error(parse_control(invalid, "runs status"),
                          class = "pairwisellm_invalid_backend_control")
    expect_false(grepl("private-output-sentinel", conditionMessage(error), fixed = TRUE))
  }
  expect_error(parse_control(json, "runs list"), class = "pairwisellm_invalid_backend_control")
})
