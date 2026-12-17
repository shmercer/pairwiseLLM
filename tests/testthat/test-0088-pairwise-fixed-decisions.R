fixed_decisions_criteria <- function() {
  data.frame(trait_id = c("020", "003"), name = c("Support", "Clarity"),
    description = c("Compare the evidence.", "Compare the explanations."))
}

test_that("fixed Decisions writes ordered, separate sources and validates authored IDs", {
  root <- withr::local_tempdir()
  criteria <- fixed_decisions_criteria()
  pairs <- make_pairs(data.frame(ID = c("010", "001"), text = c("First.", "Second.")))
  pairs <- rbind(pairs, pairs)
  path <- file.path(root, "schedule.json")
  save <- function(x, ...) {
    write_pairwise_decisions_schedule(x, store = root, path = path, criteria = criteria, ...)
  }

  expect_error(save(transform(pairs, ID1 = 10)), "character item IDs")
  expect_error(save(transform(pairs, ID1 = ID2)), "two distinct items")
  expect_error(save(pairs, repetitions = 0), "repetitions")
  expect_error(save(pairs, include_reversals = NA), "include_reversals")
  expect_length(list.files(root, all.files = TRUE, no.. = TRUE), 0L)

  files <- save(pairs)
  source <- jsonlite::fromJSON(readLines(files$pair_presentations)[[1L]], simplifyVector = FALSE)
  expect_null(names(source$members))
  rows <- jsonlite::read_json(files$schedule_file)$occurrences
  expect_identical(vapply(rows, `[[`, "", "trait_id"), rep(c("020", "003"), 2L))
  expect_identical(vapply(rows, `[[`, "", "source_presentation_id"),
    rep(c("comparison-1", "comparison-2"), each = 2L))
  expect_identical(anyDuplicated(vapply(rows, `[[`, "", "source_pair_uid")), 0L)
  expect_identical(vapply(rows, `[[`, 0L, "repetition_index"), rep(0L, 4L))
  expect_identical(vapply(rows, `[[`, FALSE, "is_reversal"), rep(FALSE, 4L))
  expect_identical(lapply(rows, `[[`, "presented_order"), rep(list(list("010", "001")), 4L))
})

test_that("a wrapped reversal flag writes the same JSON boolean as a plain flag", {
  root <- withr::local_tempdir()
  sources <- lapply(list(TRUE, I(TRUE)), function(flag) {
    folder <- tempfile(tmpdir = root)
    dir.create(folder)
    saved <- write_pairwise_decisions_schedule(data.frame(ID1 = "010", ID2 = "001"),
      store = root, path = file.path(folder, "schedule.json"), criteria = fixed_decisions_criteria(),
      include_reversals = flag)
    readLines(saved$pair_presentations)
  })
  expect_identical(sources[[2L]], sources[[1L]])
  source <- jsonlite::fromJSON(sources[[2L]], simplifyVector = FALSE)
  expect_identical(source$schedule$include_reversals, TRUE)
})

test_that("fixed Decisions matches the verified explicit Jev crosswalk after installed reopening", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JEV_BOUND")
  skip_if(!nzchar(executable), "Set the exact bound Jev installed console")
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if_not_installed("filelock", "1.0.2")
  withr::local_envvar(c(TYPESAFE_API_KEY = NA_character_))
  root <- withr::local_tempdir()
  criteria <- fixed_decisions_criteria()
  responses <- write_pairwise_responses(
    data.frame(item_id = c("010", "001"), text = c("A tree provides shade.", "The bench blocks the walk.")),
    file.path(root, "responses.jsonl"))
  reversal <- rep(c(FALSE, FALSE, TRUE, TRUE), 2L)
  original <- c("010", "001")
  presented <- rep(list(original, original, rev(original), rev(original)), 2L)
  explicit <- data.frame(pair_id = "explicit-pair", pair_uid = paste0("explicit-", seq_len(8L)),
    left_item_id = "010", right_item_id = "001",
    trait_id = rep(c("020", "003"), 4L), source_presentation_id = "explicit-source",
    source_pair_uid = rep(c("explicit-support", "explicit-clarity"), 4L),
    repetition_index = rep(0:1, each = 4L), is_reversal = reversal)
  explicit$presented_order <- presented
  explicit_source <- file.path(root, "explicit.jsonl")
  writeLines(paste0(
    '{"source_presentation_id":"explicit-source","pair_id":"explicit-pair",',
    '"left_item_id":"010","right_item_id":"001","members":[',
    '{"pair_uid":"explicit-support","trait_id":"020"},{"pair_uid":"explicit-clarity","trait_id":"003"}],',
    '"schedule":{"repetitions":2,"include_reversals":true}}'
  ), explicit_source)

  variants <- c("authored", "explicit")
  references <- stats::setNames(file.path(root, paste0(variants, ".json")), variants)
  prepared <- lapply(variants, function(variant) {
    authored <- identical(variant, "authored")
    store <- file.path(root, variant)
    dir.create(store)
    path <- file.path(store, "schedule.json")
    saved <- if (authored) {
      write_pairwise_decisions_schedule(data.frame(ID1 = "010", ID2 = "001"),
        store = store, path = path, criteria = criteria, repetitions = 2L, include_reversals = I(TRUE))
    } else {
      write_pairwise_decisions_schedule(explicit, explicit_source, store, path)
    }
    spec <- pairwise_spec("typesafe", "systemone", "jev-1.14.0", responses, criteria,
      pair_presentations = saved$pair_presentations, strict_capabilities = FALSE,
      execution = pairwise_execution(mode = "live", explanations = FALSE,
        request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
    config <- write_pairwise_spec(spec, file.path(store, "config.json"))
    result <- prepare_pairwise_decisions_run(config, variant, store, saved$schedule_file,
      references[[variant]], executable, provider = "typesafe")
    expect_false(result$status$start_requested)
    expect_identical(result$status$data$decisions$physical_requests, 4L)
    expect_identical(result$status$data$results, 0L)
    result
  })

  fields <- c("trait_id", "left_item_id", "right_item_id", "original_order",
              "presented_order", "repetition_index", "is_reversal")
  scientific_rows <- lapply(prepared, function(result) {
    rows <- lapply(result$occurrences, `[[`, "pair")
    expect_length(rows, 8L)
    expect_length(unique(result$pairs$pair_uid), 8L)
    expect_length(unique(vapply(rows, `[[`, "", "pair_uid")), 8L)
    expect_length(unique(vapply(result$occurrences, `[[`, "", "task_id")), 8L)
    expect_identical(match(result$pairs$source_pair_uid, unique(result$pairs$source_pair_uid)), rep(1:2, 4L))
    presentation_ids <- vapply(result$occurrences, `[[`, "", "presentation_id")
    expect_identical(match(presentation_ids, unique(presentation_ids)), rep(1:4, each = 2L))
    reversal_groups <- vapply(rows, `[[`, "", "reversal_group")
    expect_identical(match(reversal_groups, unique(reversal_groups)), rep(1:2, each = 4L))
    expect_identical(lapply(rows, `[[`, "original_order"), rep(list(as.list(original)), 8L))
    expect_identical(lapply(rows, `[[`, "presented_order"), lapply(presented, as.list))
    expect_identical(vapply(rows, `[[`, "", "trait_id"), explicit$trait_id)
    lapply(rows, function(row) row[fields])
  })
  expect_identical(scientific_rows[[1L]], scientific_rows[[2L]])

  script <- file.path(root, "reopen.R")
  output <- file.path(root, "reopened.rds")
  writeLines(c(
    "library(pairwiseLLM)",
    "args <- commandArgs(TRUE)",
    "runs <- lapply(args[-(1:2)], recover_pairwise_decisions_run, executable = args[[1L]])",
    "stopifnot(all(vapply(runs, function(x) !x$status$start_requested, FALSE)))",
    "saveRDS(lapply(runs, function(x) x[c('pairs', 'occurrences')]), args[[2L]])"
  ), script)
  processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script, executable, output, unname(references)), timeout = 90000)
  expect_identical(readRDS(output), lapply(prepared, function(x) x[c("pairs", "occurrences")]))
})
