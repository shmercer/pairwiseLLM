p2_live_schedule <- function(n) {
  presented <- rep(list(c("001", "002")), n)
  if (n > 1L) presented[[2L]] <- c("002", "001")
  tibble::tibble(
    pair_id = "01", pair_uid = sprintf("%03d", seq_len(n)),
    left_item_id = "001", right_item_id = "002",
    trait_id = "overall_writing_quality", presented_order = presented,
    source_pair_uid = c(NA_character_, rep("001", n - 1L)),
    reversal_group = "008",
    repetition_index = as.integer(pmax(seq_len(n) - 2L, 0L)),
    is_reversal = seq_len(n) == 2L
  )
}

test_that("the installed console imports both same-cut live routes after inputs are removed", {
  root <- Sys.getenv("PAIRWISELLM_TEST_LIVE_CUTS")
  skip_if(!nzchar(root), "Run the opt-in installed JudgmentLLM check.")
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  expect_true(nzchar(executable))
  for (mode in c("live", "bulk_live")) {
    folder <- file.path(root, mode)
    fixture <- jsonlite::read_json(file.path(folder, "fixture.json"))
    expect_false(any(file.exists(file.path(folder, c("items.jsonl", "pairs.jsonl", "config.json")))))
    pairs <- p2_live_schedule(7L)
    store <- file.path(folder, "store")
    out <- import_pairwise_live_results(pairs, fixture$run_id, store, fixture$seal, executable)
    manifest <- out$provenance$manifest
    expect_identical(out$provenance$mode, mode)
    expect_identical(out$provenance$schedule_sha256, fixture$schedule_sha256)
    expect_identical(manifest$source_manifest_sha256, fixture$seal)
    expect_identical(manifest$result_high_water_mark, 6L)
    expect_true(out$provenance$incomplete_source)
    expect_length(out$crosswalk, 7L)
    expect_identical(vapply(out$crosswalk, function(x) x$pair$pair_uid, ""), pairs$pair_uid)
    expect_identical(out$scientific$presented_order, pairs$presented_order)
    expect_identical(out$scientific$original_order, rep(list(c("001", "002")), 7L))
    expect_identical(out$scientific$reversal_group, rep("008", 7L))
    expect_identical(out$scientific$status, c(rep("accepted", 4L), rep("unresolved", 2L), "accepted"))
    expect_identical(out$scientific$winner_id, c("001", "001", "002", "001", NA, NA, "001"))
    expect_true(all(is.na(out$scientific$confidence)))
    expect_true(all(is.na(out$scientific$p_left)))
    expect_true(all(is.na(out$scientific$p_first)))
    attempts <- out$audit$attempts
    expect_equal(nrow(attempts), 8)
    expect_identical(sort(attempts$pair_uid[is.na(attempts$result_seq)]), c("005", "006"))
    expect_identical(attempts$attempt_state[is.na(attempts$result_seq)], rep("uncertain", 2L))
    usage <- lapply(attempts$physical, `[[`, "selected_usage")
    expect_true(all(vapply(usage, function(x) identical(x$invocation_kind,
      if (mode == "bulk_live") "managed_bulk_live" else "live"), logical(1L))))
    expect_identical(vapply(usage[!is.na(attempts$result_seq)], `[[`, 0L, "input_tokens"), rep(20L, 6L))
    expect_true(all(vapply(usage[is.na(attempts$result_seq)], function(x) is.null(x$input_tokens), logical(1L))))
    receipts <- lapply(attempts$physical, `[[`, "reservation")
    expect_true(all(vapply(receipts, is.null, logical(1L)) == (mode == "live")))
    retry <- attempts[attempts$pair_uid == "004", ]
    expect_identical(sort(retry$attempt_number), 1:2)
    expect_identical(retry$authorization_id[retry$attempt_number == 2L], "p2-offline-retry")
    expect_length(unique(retry$task_id), 1L)
    expect_length(unique(retry$request_uid), 1L)
    expect_length(unique(retry$attempt_id), 2L)
    expect_identical(out$audit$results$disposition[match(retry$attempt_id, out$audit$results$attempt_id)],
                     c("invalid", "selected")[retry$attempt_number])
    expect_identical(out$model$pair_uid, c("001", "002", "003", "004", "007"))
    expect_identical(out$model$attempt_number, c(1L, 1L, 1L, 2L, 1L))
    expect_identical(build_bt_data(out$model)[1:3, ], p2_frozen_binary())
    expect_identical(build_bt_data(out$model)$result, c(1, 0, 0, 1, 1))
    coverage <- pairwise_coverage(pairs, out)
    expect_equal(sum(coverage$comparisons$planned), 7)
    expect_equal(sum(coverage$comparisons$admitted), 5)
    physical_usage <- pairwise_request_usage(out)
    expect_equal(nrow(physical_usage), 8)
    expect_identical(physical_usage$input_tokens[match(out$model$attempt_id, physical_usage$attempt_id)],
                     rep(20, 5L))
    incorrect_winner <- out
    incorrect_winner$model$winner_pos[[2L]] <- 1L
    expect_error(pairwise_coverage(pairs, incorrect_winner), class = "pairwisellm_unverified_live_import")
    again <- import_pairwise_live_results(pairs, fixture$run_id, store, fixture$seal, executable)
    expect_identical(again$scientific, out$scientific)
    expect_identical(again$model, out$model)
    expect_identical(again$audit, out$audit)
  }
})

test_that("installed zero-result cuts retain sealed occurrences and result-less attempts", {
  root <- Sys.getenv("PAIRWISELLM_TEST_LIVE_CUTS")
  skip_if(!nzchar(root), "Run the opt-in installed JudgmentLLM check.")
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  for (mode in c("live", "bulk_live")) {
    folder <- file.path(root, paste0(mode, "-zero"))
    fixture <- jsonlite::read_json(file.path(folder, "fixture.json"))
    store <- file.path(folder, "store")
    zero <- import_pairwise_live_results(p2_live_schedule(1L), fixture$run_id, store,
                                         fixture$seal, executable)
    expect_identical(zero$provenance$manifest$result_high_water_mark, 0L)
    expect_identical(zero$provenance$schedule_sha256, fixture$schedule_sha256)
    expect_true(zero$provenance$incomplete_source)
    expect_length(zero$crosswalk, 1L)
    expect_identical(zero$audit$attempts$pair_uid, "001")
    expect_identical(zero$audit$attempts$result_seq, NA_integer_)
    expect_identical(zero$scientific$status, "unresolved")
    expect_identical(nrow(zero$audit$results), 0L)
    expect_identical(build_bt_data(zero$model), p2_frozen_binary()[integer(), ])
  }
})
