# Source this script in RStudio. It defines an offline preparation function.
prepare_native_comparisons <- function(folder, provider = c("openai", "anthropic", "gemini"),
                                       max_job_requests = NULL, max_job_input_bytes = NULL) {
  provider <- match.arg(provider)
  route <- switch(provider,
    openai = c("responses", "gpt-6-luna", "openai.responses.text.format"),
    anthropic = c("messages", "claude-haiku-5-5", "anthropic.messages.output_config.format"),
    gemini = c("models.generate_content", "gemini-3.5-flash-lite",
               "gemini.generate_content.response_json_schema"))
  if (!dir.create(folder, mode = "0700")) stop("Choose a new study folder in an existing directory.")
  path <- function(name) file.path(folder, name)

  essays <- data.frame(item_id = c("essay_01", "002"), text = c(
    "Save the footbridge. It lets pupils cross the river to school.",
    "We should retain the crossing because it helps our town."
  ))
  criteria <- data.frame(trait_id = "01", name = "Specific evidence",
    description = "Choose the response whose reason is supported by a specific example.")
  pairs <- pairwiseLLM::make_pairwise_batch_schedule(
    data.frame(ID1 = essays$item_id[1L], ID2 = essays$item_id[2L]), criteria,
    repetitions = 2L, include_reversals = TRUE)
  spec <- pairwiseLLM::pairwise_spec(provider, route[1L], route[2L],
    pairwiseLLM::write_pairwise_responses(essays, path("responses.jsonl")), criteria,
    pairwiseLLM::write_pairwise_pairs(pairs, path("pairs.jsonl")),
    prompt = pairwiseLLM::pairwise_prompt(preset = "pairwise_forced_choice",
      structured_output = "native", native_mechanism = route[3L]),
    generation = pairwiseLLM::pairwise_generation(max_output_tokens = 2048L),
    execution = pairwiseLLM::pairwise_execution(mode = "batch_native", grouping = "independent",
      explanations = FALSE, cache_policy = "off"), allow_ties = FALSE, capture = "full")
  run <- pairwiseLLM::prepare_pairwise_batch(spec, pairs, "writing-study", path("store"),
    max_job_requests = max_job_requests, max_job_input_bytes = max_job_input_bytes)
  saved <- list(reference = run$reference, pairs = pairs)
  saveRDS(saved, path("prepared.rds"))
  print(run$data$batch)
  invisible(saved)
}
