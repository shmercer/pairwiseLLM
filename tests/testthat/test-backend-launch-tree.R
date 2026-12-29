test_that("POSIX launcher inventory includes hidden paths without following links", {
  skip_on_os("windows")
  root <- file.path(withr::local_tempdir(), "backend caf\u00e9")
  outside <- withr::local_tempdir()
  expect_true(dir.create(root))
  expect_true(dir.create(file.path(root, "empty")))
  expect_true(all(file.create(file.path(root, ".hidden"), file.path(outside, "outside"))))
  expect_true(file.symlink(outside, file.path(root, "link")))

  tree <- pairwiseLLM:::judgment_posix_launch_tree(root)
  names <- basename(as.character(tree$path))
  expect_setequal(names, c(basename(root), "empty", ".hidden", "link"))
  expect_identical(as.character(tree$type[names == "link"]), "symlink")
})

test_that("POSIX launcher inventory walks native Unicode names in the C locale", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  child <- file.path(root, "caf\u00e9")
  expect_true(dir.create(child))
  expect_true(file.create(file.path(child, "contents")))

  withr::local_locale(c(LC_CTYPE = "C"))
  tree <- pairwiseLLM:::judgment_posix_launch_tree(root)
  expect_setequal(as.character(tree$type), c("directory", "file"))
  expect_identical(nrow(tree), 3L)
})
