test_that("saved inspection reuses only the verified preferred managed installation", {
  current <- strrep("a", 64L)
  old <- strrep("b", 64L)
  registry <- list(executable = "current-console", managed = list(package_payload_sha256 = current))
  intent <- list(backend_payload_sha256 = current)
  pin <- list(managed_project_storage_candidate = list(package_payload_sha256 = current),
              managed_project_storage_a3 = list(package_payload_sha256 = old))
  resolved <- registry$executable
  kind <- "current"
  checked <- 0L
  local_mocked_bindings(
    pairwise_project_reference_details = function(...) list(reference = "resolved", registry = registry),
    pairwise_read_original_live = function(reference, resolved) {
      stopifnot(identical(reference, "resolved"), isTRUE(resolved))
      intent
    },
    read_backend_pin = function() pin,
    judgment_selected_kit = function(...) kind,
    find_backend_executable = function(path) {
      checked <<- checked + 1L
      stopifnot(identical(path, registry$executable))
      if (is.null(resolved)) {
        stop(errorCondition("The launch chain changed.", class = "pairwisellm_backend_not_found"))
      }
      resolved
    },
    pairwise_original_live_backend = function(executable, intent, execution_deadline, verified_backend) {
      if (is.null(verified_backend)) "ordinary-discovery" else verified_backend$executable
    }
  )
  withr::local_options(pairwisellm.backend = NULL)
  withr::local_envvar(PAIRWISELLM_BACKEND = NA_character_)
  expect_identical(pairwise_original_live_inspection("project", NULL, NULL)$backend,
                   registry$executable)
  expect_identical(checked, 1L)
  expect_identical(pairwise_original_live_inspection("project", "explicit", NULL)$backend,
                   "ordinary-discovery")
  expect_identical(checked, 1L)
  resolved <- NULL
  expect_identical(pairwise_original_live_inspection("project", NULL, NULL)$backend,
                   "ordinary-discovery")
  expect_identical(checked, 2L)
  resolved <- "different-console"
  expect_identical(pairwise_original_live_inspection("project", NULL, NULL)$backend,
                   "ordinary-discovery")
  expect_identical(checked, 3L)
  resolved <- registry$executable
  kind <- "historical"
  expect_identical(pairwise_original_live_inspection("project", NULL, NULL)$backend,
                   "ordinary-discovery")
  expect_identical(checked, 4L)
  kind <- "current"
  intent$backend_payload_sha256 <- old
  expect_identical(pairwise_original_live_inspection("project", NULL, NULL)$backend,
                   "ordinary-discovery")
  expect_identical(checked, 4L)
})
