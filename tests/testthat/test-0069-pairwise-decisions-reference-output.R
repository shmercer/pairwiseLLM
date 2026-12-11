test_that("the Decisions result reference writer creates only supported outside paths", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if(!nzchar(Sys.getenv("PAIRWISELLM_TEST_DECISIONS_RESULT_READER")),
          "Run with the installed comparative Decisions qualification.")
  folder <- normalizePath(withr::local_tempdir())
  store <- file.path(folder, "store")
  parent <- file.path(folder, "references-caf\u00e9")
  os_path <- pairwiseLLM:::pairwise_os_path
  expect_true(dir.create(store))
  expect_true(dir.create(os_path(parent)))
  record <- list(kind = "synthetic", label = "caf\u00e9")
  bytes <- charToRaw(pairwiseLLM:::pairwise_jsonl_line(record))
  save <- function(path) pairwiseLLM:::pairwise_write_decisions_result_ref(path, store, record)
  read <- function(path) pairwiseLLM:::pairwise_decisions_retained_bytes(path, length(bytes))
  withr::local_dir(folder)

  for (path in c(file.path(parent, "cut.json"), "cut-caf\u00e9.json")) {
    written <- save(path)
    expect_identical(read(written), bytes)
    expect_error(save(path), class = "pairwisellm_file_write_failed")
    expect_identical(read(written), bytes)
  }

  alias <- file.path(folder, "alias")
  expect_true(file.symlink(os_path(parent), alias))
  existing <- file.path(folder, "existing")
  expect_true(file.symlink(file.path(os_path(parent), "cut.json"), existing))
  candidates <- c(file.path(store, "cut.json"), file.path(alias, "other.json"),
                  "missing/cut.json", "./cut.json", "store/../cut.json",
                  paste0(folder, "//cut.json"), "cut.json/", existing, parent)
  for (path in candidates) {
    expect_error(save(path), class = "pairwisellm_file_write_failed")
  }
  expect_error(pairwiseLLM:::pairwise_write_decisions_result_ref("different-mount.json", "/proc", record),
               class = "pairwisellm_file_write_failed")
  expect_false(file.exists("different-mount.json"))
  expect_identical(list.files(store, all.files = TRUE, no.. = TRUE), character())
  expect_identical(list.files(os_path(parent)), "cut.json")
  expect_true(nzchar(Sys.readlink(existing)))
  expect_false(file.exists("cut.json"))

  cut <- file.path(folder, "external")
  expect_true(dir.create(cut))
  check <- pairwiseLLM:::pairwise_check_decisions_output
  write <- pairwiseLLM:::pairwise_write_decisions_result_ref
  in_cut <- file.path(cut, "reference.json")
  sibling <- file.path(folder, "external-reference.json")
  expect_error(check(in_cut, store, "reference_out", cut = cut), class = "pairwisellm_file_write_failed")
  expect_error(write(in_cut, store, record, cut), class = "pairwisellm_file_write_failed")
  expect_false(file.exists(in_cut))
  expect_identical(check(sibling, store, "reference_out", cut = cut), sibling)
  expect_identical(write(sibling, store, record, cut), sibling)
  expect_identical(read(sibling), bytes)
})
