p2_console <- function() {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  executable
}

p2_cli <- function(executable, command, store, ..., status = 0L) {
  result <- pairwiseLLM:::run_backend_process(executable,
    c(command, paste0("--store=", store), "--run=001", ..., "--json"))
  expect_true(result$status %in% status, info = paste(command, collapse = " "))
  response <- pairwiseLLM:::parse_backend_control(result$stdout, paste(command, collapse = " "))
  expect_identical(response$run_id, "001")
  response
}

p2_study_sources <- function(folder) {
  fixture <- test_path("fixtures", "compare-batch-350")
  criteria <- normalizePath(file.path(fixture, "criteria_13_traits.yaml"))
  template <- normalizePath(file.path(fixture, "cj_13_independent_score_only.txt"))
  expect_identical(p2_manifest_sha(criteria),
    "a921ce179d665fe3499b55afde61ddeb60daa2155bb4c634ca5986bcbd8409de")
  expect_identical(p2_manifest_sha(template),
    "25595fe19e4df9fb68d8a7869a97b64694714f327c1d25c4500cbe339e5aca77")
  input <- file.path(folder, "sample data.jsonl")
  write_pairwise_responses(data.frame(item_id = c("001", "002"),
    text = c("First synthetic essay caf\u00e9.", "Second synthetic essay.")), input)
  list(input = input, criteria = criteria, template = template,
       traits = sub("^- trait_id: ", "", grep("^- trait_id: ",
         readLines(criteria, encoding = "UTF-8"), value = TRUE)))
}

test_that("the installed V3 CLI proves all thirteen official criterion mappings at zero results", {
  executable <- p2_console()
  folder <- withr::local_tempdir()
  source <- p2_study_sources(folder)
  expect_length(source$traits, 13L)
  pairs <- do.call(rbind, lapply(seq_along(source$traits), function(i) {
    part <- p2_schedule(source$traits[i], 3L)
    part$pair_uid <- paste0(sprintf("%02d", i), "-", part$pair_uid)
    part$source_pair_uid[2:3] <- part$pair_uid[1L]
    part
  }))
  pair_path <- file.path(folder, "pair data.jsonl")
  write_pairwise_pairs(pairs, pair_path)
  spec <- pairwise_spec("openai", "responses", "gpt-6-luna", source$input,
    source$criteria, pair_path, schema_version = 3L, capture = "minimal",
    prompt = pairwise_prompt(file = source$template, structured_output = "text"),
    execution = pairwise_execution(mode = "batch_native", grouping = "independent"))
  config <- file.path(folder, "config.json")
  write_pairwise_spec(spec, config)
  store <- file.path(folder, "prepared store")
  prepared <- p2_cli(executable, c("batch", "prepare"), store, paste0("--config=", config))
  expect_identical(prepared$data$batch$accepted_jobs, 0L)
  seal <- p2_manifest_sha(prepared$artifacts$manifest)
  schedule_sha <- p2_manifest_sha(pair_path)
  unlink(c(config, pair_path, source$input))

  research <- file.path(folder, "prepared research cut")
  imported <- import_pairwise_batch_results(pairs, "001", store, seal, executable, research)
  expect_identical(imported$mapping_version, 1L)
  expect_identical(imported$provenance$manifest$schema_version, 2L)
  expect_identical(imported$provenance$manifest$cut$source_manifest_sha256, seal)
  expect_identical(imported$provenance$manifest$cut$result_high_water_mark, 0L)
  expect_identical(imported$provenance$schedule_sha256, schedule_sha)
  expect_identical(imported$provenance$presentation_version, 2L)
  expect_length(imported$crosswalk, 39L)
  expect_identical(vapply(imported$crosswalk, `[[`, "", "trait_id"), pairs$trait_id)
  expect_identical(vapply(imported$crosswalk, `[[`, "", "pair_uid"), pairs$pair_uid)
  expect_identical(lapply(imported$crosswalk, function(x) unlist(x$original_order)),
                   rep(list(c("001", "002")), 39L))
  expect_identical(lapply(imported$crosswalk, function(x) unlist(x$presented_order)), pairs$presented_order)
  expect_identical(imported$scientific$status, rep("missing", 39L))
  expect_equal(nrow(imported$audit$results), 0)
  expect_length(imported$audit$controls, 0L)
  expect_equal(nrow(build_bt_data(imported$model)), 0)

  expect_error(import_pairwise_batch_results(pairs, "001", store, strrep("a", 64L), executable),
               class = "pairwisellm_unverified_batch_import")
  changed <- pairs
  changed$reversal_group <- NA_character_
  changed$reversal_group[2L] <- "another-group"
  expect_error(import_pairwise_batch_results(changed, "001", store, seal, executable),
               "preparation schedule commitment", class = "pairwisellm_unverified_batch_import")
  for (field in c("source_pair_uid", "repetition_index", "is_reversal", "presented_order")) {
    changed <- pairs
    changed[[field]][[2L]] <- switch(field, source_pair_uid = pairs$pair_uid[3L],
      repetition_index = 2L, is_reversal = FALSE, presented_order = c("001", "002"))
    expect_error(import_pairwise_batch_results(changed, "001", store, seal, executable),
                 "preparation schedule commitment", class = "pairwisellm_unverified_batch_import")
  }
  expect_error(import_pairwise_batch_results(pairs[rev(seq_len(nrow(pairs))), ], "001", store,
                                            seal, executable), "preparation schedule commitment",
               class = "pairwisellm_unverified_batch_import")
  unlink(store, recursive = TRUE)
  replayed <- replay_pairwise_batch_results(research, imported$research_export$manifest_sha256)
  expect_identical(replayed$provenance$manifest, imported$provenance$manifest)
  expect_identical(replayed$scientific, imported$scientific)
  expect_identical(replayed$bt_data, p2_frozen_binary()[integer(), ])
})

test_that("installed synthetic Batch results reconcile shuffled outcomes and a committed retry", {
  executable <- p2_console()
  folder <- withr::local_tempdir()
  source <- p2_study_sources(folder)
  pairs <- p2_schedule()
  pair_path <- file.path(folder, "pairs.jsonl")
  write_pairwise_pairs(pairs, pair_path)
  config <- file.path(folder, "config.json")
  # The installed mock Batch routes use V2. The V3 study preparation above
  # independently exercises the same criterion, template and presentation.
  pairwiseLLM:::write_pairwise_wire(list(
    schema_version = 2L, task_kind = "pairwise", provider = "mock", endpoint = "synthetic",
    model = "batch-synthetic", capture = "minimal", allow_ties = FALSE,
    input = source$input, criteria = source$criteria, pairs = pair_path,
    prompt = list(file = source$template, structured_output = "text"),
    execution = list(mode = "batch_native", cache_policy = "off", grouping = "independent")
  ), config)
  fixture <- file.path(folder, "fixture.json")
  pairwiseLLM:::write_pairwise_wire(list(schema_version = 1L, reverse_results = TRUE,
    input_tokens = 7L, output_tokens = 3L, rows = list(
      list(winner = "first", probabilities = TRUE), list(winner = "second", probabilities = TRUE),
      list(winner = "second"), list(outcome = "invalid")
    )), fixture)
  store <- file.path(folder, "synthetic store")
  prepared <- p2_cli(executable, c("batch", "prepare"), store,
                     paste0("--config=", config), paste0("--mock-fixture=", fixture))
  seal <- p2_manifest_sha(prepared$artifacts$manifest)
  p2_cli(executable, c("batch", "resume"), store, paste0("--config=", config),
         paste0("--mock-fixture=", fixture), status = c(0L, 3L))
  first_cut <- file.path(folder, "initial research cut")
  first <- import_pairwise_batch_results(pairs, "001", store, seal, executable, first_cut)
  expect_identical(first$scientific$status, c(rep("accepted", 3L), "invalid"))
  expect_identical(vapply(first$audit$results$record, `[[`, "", "pair_uid"), rev(pairs$pair_uid))
  expect_identical(first$scientific$p_left, c(.75, .75, NA_real_, NA_real_))
  expect_identical(first$scientific$p_first, c(.75, .25, NA_real_, NA_real_))
  expect_true(all(is.na(first$scientific$confidence)))
  expect_identical(build_bt_data(first$model), p2_frozen_binary())
  repeated <- first$crosswalk[[match("004", vapply(first$crosswalk, `[[`, "", "pair_uid"))]]
  expect_false(identical(repeated$request_uid, first$crosswalk[[1L]]$request_uid))
  p2_cli(executable, c("batch", "resume"), store, paste0("--config=", config),
         paste0("--mock-fixture=", fixture), paste0("--retry-task=", repeated$task_id),
         "--retry-id=p2-synthetic-retry", status = c(0L, 3L))
  retry_cut <- file.path(folder, "retry research cut")
  second <- import_pairwise_batch_results(pairs, "001", store, seal, executable, retry_cut)
  expect_length(second$crosswalk, 5L)
  retry <- second$crosswalk[[which(vapply(second$crosswalk, `[[`, 0L, "attempt_number") == 2L)]]
  expect_identical(retry$pair_uid, "004")
  expect_identical(retry$task_id, repeated$task_id)
  expect_identical(retry$request_uid, repeated$request_uid)
  expect_false(identical(retry$attempt_id, repeated$attempt_id))
  expect_false(identical(retry$member_key, repeated$member_key))
  expect_length(second$audit$jobs, 2L)
  expect_identical(second$audit$members[[1L]]$evidence$usage$input_tokens, 7L)
  expect_null(second$audit$members[[1L]]$evidence$usage$reported_cost)
  expect_identical(second$model[1:3, ], first$model)
  expect_identical(second$scientific$status, rep("accepted", 4L))
  expect_identical(second$model$attempt_id[4L], retry$attempt_id)
  expect_identical(second$model$better_id[4L], "001")
  expect_true(length(second$audit$controls) > 0L)
  reimported <- import_pairwise_batch_results(pairs, "001", store, seal, executable)
  expect_identical(reimported$scientific, second$scientific)
  expect_identical(reimported$model, second$model)
  expect_identical(reimported$audit, second$audit)
  expect_identical(reimported$provenance$manifest$cut$result_high_water_mark,
                   second$provenance$manifest$cut$result_high_water_mark)

  unlink(c(store, config, fixture, pair_path, source$input), recursive = TRUE)
  for (imported in list(first, second)) {
    ref <- imported$research_export
    replayed <- replay_pairwise_batch_results(ref$path, ref$manifest_sha256)
    expect_identical(replayed$provenance$manifest, imported$provenance$manifest)
    expect_identical(replayed$crosswalk, imported$crosswalk)
    expect_identical(replayed$audit, imported$audit)
    expect_identical(replayed$scientific, imported$scientific)
    expect_identical(replayed$model, imported$model)
    expect_identical(replayed$bt_data[1:3, ], p2_frozen_binary())
  }
  expect_error(replay_pairwise_batch_results(retry_cut, first$research_export$manifest_sha256),
               "manifest seal", class = "pairwisellm_unverified_batch_research")
})
