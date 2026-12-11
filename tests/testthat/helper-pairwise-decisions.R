p2_sched1_inputs <- function(folder, fixture) {
  source <- file.path(fixture, "sched1.jsonl")
  expect_identical(paste0(openssl::sha256(readBin(source, "raw", n = file.size(source)))),
    "4a5e08f7d65b45b932ae4dc91d1681729bb63ec78f3c296dc09d75009042a503")
  traits <- sprintf("%02d", seq_len(3L))
  pairs <- tibble::tibble(
    pair_uid = sprintf("%03d", seq_len(12L)), pair_id = "pair-001",
    source_presentation_id = "comparison-001", source_pair_uid = rep(paste0("criterion-", traits), 4L),
    trait_id = rep(traits, 4L), left_item_id = "001", right_item_id = "002",
    presented_order = rep(list(c("002", "001"), c("001", "002")), each = 3L, times = 2L),
    repetition_index = rep(0:1, each = 6L), is_reversal = rep(c(FALSE, TRUE), each = 3L, times = 2L),
    reversal_group = rep(c("01", "02"), each = 6L)
  )
  criteria <- data.frame(trait_id = traits, name = c("Introduction", "Transition", "Support"),
    description = c("There is an introductory sentence", "There is a transitional sentence",
                    "There is support for each pro-argument"))
  responses <- file.path(folder, "responses.jsonl")
  write_pairwise_responses(data.frame(item_id = c("001", "002"),
    text = c("First synthetic essay.", "Second synthetic essay.")), responses)
  list(source = source, pairs = pairs, criteria = criteria, responses = responses)
}

p3_bound_fixture <- function(folder, fixture, store_name = "bound store") {
  inputs <- p2_sched1_inputs(folder, fixture)
  store <- file.path(folder, store_name)
  dir.create(pairwiseLLM:::pairwise_os_path(store))
  saved <- write_pairwise_decisions_schedule(inputs$pairs, inputs$source, store,
                                             file.path(folder, "schedule.json"))
  config <- file.path(folder, "bound.json")
  spec <- pairwise_spec("openai", "decisions", "gpt-6-luna", inputs$responses, inputs$criteria,
    schema_version = 4L, capture = "minimal", pair_presentations = saved$pair_presentations,
    execution = pairwise_execution(mode = "live", concurrency = 1L, explanations = FALSE,
      request_grouping = list(mode = "auto", max_questions_per_request = 2L)))
  write_pairwise_spec(spec, config)
  list(inputs = inputs, store = store, saved = saved, config = config)
}
