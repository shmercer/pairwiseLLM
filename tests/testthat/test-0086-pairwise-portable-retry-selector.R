test_that("explicit Batch retry selectors validate exact original request identifiers", {
  uid <- sprintf("request-%064d", 1L)
  bad <- list(NA_character_, toupper(uid), paste0(uid, "\n"), substr(uid, 1L, 71L),
              paste0("\ufeff", uid), c(uid, uid))
  for (selection in bad) {
    expect_error(pairwise_validate_batch_retry_uids(selection), "distinct original request UIDs")
  }
  expect_error(pairwise_validate_batch_retry_uids(character()), "16,384")
  expect_error(pairwise_validate_batch_retry_uids(rep(uid, 16385L)), "16,384")
})

test_that("full-sized retry selectors have bounded file encoding and older pins keep small argv", {
  selector <- sprintf("request-%064d", seq_len(16384L))
  expect_no_error(pairwise_validate_batch_retry_uids(selector))
  dir <- withr::local_tempdir(pattern = "batch selector ")
  path <- file.path(dir, "request-uids.txt")
  pairwise_write_batch_retry_uids(path, selector, function() stop("Selector write failed"))
  expect_equal(file.size(path), 16384 * 73)
  expect_identical(readLines(path), selector)
  if (.Platform$OS.type == "unix") expect_identical(file.mode(path), as.octmode("0600"))
  expect_error(pairwise_write_batch_retry_uids(file.path(dir, "missing", "selector"), selector,
                                             function() stop("Selector write failed")),
               "Selector write failed")

  args <- c("batch", "retry", "--json")
  expect_identical(pairwise_batch_retry_legacy_args("judgmentllm", args, selector[1:2]),
                   c(args, paste0("--request-uid=", selector[1:2])))
  expect_error(pairwise_batch_retry_legacy_args("judgmentllm", args, selector),
               "exceeds the command-line budget")
})
