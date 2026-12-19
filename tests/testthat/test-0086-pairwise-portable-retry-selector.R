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

test_that("study retry selectors use the sealed count and page the inspection file", {
  selector <- sprintf("request-%064d", seq_len(17000L))
  dir <- withr::local_tempdir(pattern = "study retry selector ")
  path <- file.path(dir, "selected.txt")
  fail <- function() stop("Selector write failed")
  expect_error(pairwise_write_batch_retry_uids(path, selector, fail), "16,384")
  expect_error(pairwise_write_batch_retry_uids(path, selector, fail, 10000L), "10,000")
  pairwise_write_batch_retry_uids(path, selector, fail, length(selector))
  expect_equal(file.size(path), length(selector) * 73)
  expect_gt(file.size(path), 1212416L)
  expect_identical(readLines(path), selector)

  sample <- selector[seq_len(2050L)]
  links <- lapply(sample, function(uid) list(request_uid = uid))
  sizes <- integer()
  page_files <- character()
  result <- pairwise_study_retry_inspect_pages(
    c("--bundle-id=fixture"), list(store = file.path(dir, "store")), links, 5,
    function(args, page, timeout) {
      expect_identical(args[1:2], c("--bundle-id=fixture", "--request-uid-file"))
      ids <- vapply(page, `[[`, "", "request_uid")
      expect_identical(readLines(args[[3L]]), ids)
      expect_identical(timeout, 5)
      sizes <<- c(sizes, length(ids))
      page_files <<- c(page_files, args[[3L]])
      list(requests = tibble::tibble(request_uid = ids), create_proof_sha256 = strrep("a", 64))
    }
  )
  expect_identical(sizes, c(2048L, 2L))
  expect_identical(result$requests$request_uid, sample)
  expect_false(any(file.exists(page_files)))

  expect_error(pairwise_study_retry_inspect_pages(character(), list(store = file.path(dir, "store")),
    links, 5, function(args, page, timeout) {
      list(requests = tibble::tibble(), create_proof_sha256 = page[[1L]]$request_uid)
    }), "same original create commitment")
})
