# Source this example to define an editable Decisions specification.
# The preparation and preview examples are local. Use an explicit start
# call with supported ordinary provider credentials to execute.
ordinary_decisions_spec <- function(provider = "openai", endpoint = "decisions",
                                    model = "gpt-6-luna", mode = "live",
                                    grouping = list(mode = "auto", max_questions_per_request = 2L)) {
  responses <- data.frame(
    item_id = c("010", "001"),
    text = c("Plant a tree near the library to give readers shade.",
             "Place a bench near the library where readers can sit.")
  )
  criteria <- data.frame(
    trait_id = c("support", "clarity"),
    name = c("Support", "Clarity"),
    description = c("Compare the reasons supporting the proposal.",
                    "Compare how clearly the two proposals are expressed.")
  )
  pairs <- data.frame(ID1 = "010", ID2 = "001")
  design <- pairwiseLLM::make_pairwise_decisions_design(
    pairs, repetitions = 2L, include_reversals = TRUE
  )
  pairwiseLLM::pairwise_spec(
    provider, endpoint, model, input = responses, criteria = criteria,
    pair_presentations = design, capture = "full",
    execution = pairwiseLLM::pairwise_execution(
      mode = mode, explanations = FALSE,
      request_grouping = grouping
    )
  )
}
