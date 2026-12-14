test_that("coverage uses every planned occurrence and the admitted view", {
  input <- p2_synthetic_mapping()
  extra <- input$pairs[1L, ]
  extra$pair_uid <- "005"
  extra$pair_id <- "02"
  extra$right_item_id <- "003"
  extra$presented_order <- list(c("001", "003"))
  second_trait <- extra
  second_trait$pair_uid <- "006"
  second_trait$trait_id <- "clarity"
  input$pairs <- rbind(input$pairs, extra, second_trait)
  input$schedule <- pairwiseLLM:::pairwise_batch_schedule(input$pairs)
  mapped <- do.call(pairwiseLLM:::pairwise_batch_map, input)
  imported <- c(list(mapping_version = 1L,
                     provenance = list(schedule_sha256 = pairwiseLLM:::pairwise_batch_schedule_commitment(input$schedule)$sha256),
                     crosswalk = input$links), mapped)
  coverage <- pairwise_batch_coverage(input$pairs, imported, condition = "model A")
  expect_equal(coverage$comparisons$planned, c(4L, 1L, 1L, 0L))
  expect_equal(coverage$comparisons$admitted, c(2L, 1L, 0L, 0L))
  expect_equal(coverage$essays$admitted[coverage$essays$item_id == "003" & coverage$essays$trait_id == "overall_writing_quality"], 0L)
  expect_equal(coverage$gaps$pair_uid, c("004", "005", "006"))
  expect_equal(coverage$gaps$status, c("missing", "missing", "missing"))
  expect_true(all(coverage$comparisons$condition == "model A"))
  classified <- imported
  classified$scientific$status[4:6] <- c("invalid", "unresolved", "errored")
  expect_identical(pairwise_batch_coverage(input$pairs, classified)$gaps$status,
                   c("invalid", "unresolved", "errored"))
  reversal_missing <- imported
  reversal_missing$scientific$status[2L] <- "missing"
  reversal_missing$model <- reversal_missing$model[-2L, ]
  reversal_summary <- pairwise_batch_coverage(input$pairs, reversal_missing)
  expect_equal(reversal_summary$comparisons$admitted[2L], 0L)
  expect_equal(reversal_summary$gaps$presentation[1L], "reversed")
  expect_identical(build_bt_data(imported$model), p2_frozen_binary())
  for (change in c("duplicate", "unknown", "trait", "orientation", "attempt", "task", "status")) {
    broken <- imported
    if (change == "duplicate") broken$model <- rbind(broken$model, broken$model[1L, ])
    if (change == "unknown") broken$model$pair_uid[1L] <- "unknown"
    if (change == "trait") broken$model$trait_id[1L] <- "wrong"
    if (change == "orientation") broken$model$A_id[1L] <- "002"
    if (change == "attempt") broken$model$attempt_id[1L] <- "other"
    if (change == "task") broken$model$task_id[1L] <- "other"
    if (change == "status") broken$scientific$status[1L] <- "invalid"
    expect_error(pairwise_batch_coverage(input$pairs, broken), "consistent scientific")
  }
  changed <- input$pairs
  changed$presented_order[[1L]] <- rev(changed$presented_order[[1L]])
  expect_error(pairwise_batch_coverage(changed, imported), "original schedule")
})
