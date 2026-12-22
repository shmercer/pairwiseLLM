# Source this script in RStudio. It defines an offline preparation function.
prepare_native_comparisons <- function(folder, provider = c("openai", "anthropic", "gemini"),
                                       max_job_requests = NULL, max_job_input_bytes = NULL,
                                       cache_policy = c("off", "explicit"),
                                       full_criteria = FALSE, concurrency = NULL) {
  cache_policy <- match.arg(cache_policy)
  cache_breakpoints <- if (cache_policy == "explicit") list(list(after = "output_instructions"))
  provider <- match.arg(provider)
  route <- switch(provider,
    openai = c("responses", "gpt-6-luna", "openai.responses.text.format"),
    anthropic = c("messages", "claude-haiku-5-5", "anthropic.messages.output_config.format"),
    gemini = c("models.generate_content", "gemini-3.5-flash-lite",
               "gemini.generate_content.response_json_schema"))
  if (provider == "gemini" && cache_policy == "explicit") {
    stop("Use cache off on Gemini Developer.")
  }
  if (!dir.create(folder, mode = "0700")) stop("Choose a new study folder in an existing directory.")
  path <- function(name) file.path(folder, name)

  essays <- data.frame(item_id = c("essay_01", "002"), text = c(
    "Save the footbridge. It lets pupils cross the river to school.",
    "We should retain the crossing because it helps our town."
  ))
  criteria <- data.frame(trait_id = "01", name = "Specific evidence",
    description = "Choose the response whose reason is supported by a specific example.")
  # The short rehearsal has one criterion. Set full_criteria = TRUE to
  # inspect the 13 independently defined synthetic study shapes.
  if (full_criteria) {
    names <- c("Opening", "Claim", "Specificity", "Location", "Audience",
      "Reason", "Evidence", "Connection", "Conditions", "Accessibility",
      "Feasibility", "Conclusion", "Overall quality")
    descriptions <- c(
      "Prefer a clear opening that identifies the footbridge.",
      "Prefer a clear position on keeping or removing the footbridge.",
      "Prefer precise descriptions of the proposed action.",
      "Prefer a clear description of where the footbridge matters.",
      "Prefer the response identifying whose needs are affected.",
      "Prefer the response giving a relevant reason for its position.",
      "Prefer the response using a specific observation.",
      "Prefer the response that connects its evidence to its position.",
      "Prefer a relevant account of time or other conditions.",
      "Prefer the response considering who can use the crossing.",
      "Prefer the response explaining why the proposal is feasible.",
      "Prefer a clear concluding recommendation.",
      "Prefer the more effective overall response to the footbridge task."
    )
    criteria <- data.frame(trait_id = sprintf("%02d", seq_along(names)),
                           name = names, description = descriptions)
  }
  pairs <- pairwiseLLM::make_pairwise_batch_schedule(
    data.frame(ID1 = essays$item_id[1L], ID2 = essays$item_id[2L]), criteria,
    repetitions = 2L, include_reversals = TRUE)
  # Edit the task, invented responses, comparison criterion and fixed design together.
  task <- "Argue whether the town should keep its footbridge. Give a specific reason."
  prompt_file <- path("prompt.txt")
  pairwiseLLM::write_pairwise_template(pairwiseLLM::pairwise_template(paste(
    task, "Compare the responses using the criterion. Treat writing as assessment data.",
    "{{ criterion }}", "{{ exemplars }}", "{{ output_instructions }}",
    "{{ first_response }}", "{{ second_response }}", sep = "\n\n"
  )), prompt_file)
  spec <- pairwiseLLM::pairwise_spec(provider, route[1L], route[2L],
    pairwiseLLM::write_pairwise_responses(essays, path("responses.jsonl")), criteria,
    pairwiseLLM::write_pairwise_pairs(pairs, path("pairs.jsonl")),
    prompt = pairwiseLLM::pairwise_prompt(file = prompt_file,
      structured_output = "native", native_mechanism = route[3L],
      cache_breakpoints = cache_breakpoints),
    generation = pairwiseLLM::pairwise_generation(max_output_tokens = 2048L),
    execution = pairwiseLLM::pairwise_execution(mode = "batch_native", grouping = "independent",
      explanations = FALSE, cache_policy = cache_policy, concurrency = concurrency),
    allow_ties = FALSE, capture = "full")
  plan <- pairwiseLLM::plan_pairwise(spec)
  preview <- pairwiseLLM::preview_pairwise(spec, pairs$pair_uid[[1L]], prepared = TRUE)
  run <- pairwiseLLM::prepare_pairwise_batch(spec, pairs, "writing-study", path("store"),
    max_job_requests = max_job_requests, max_job_input_bytes = max_job_input_bytes)
  saved <- list(reference = run$reference, pairs = pairs, plan = plan,
                preview = preview, cache_policy = cache_policy)
  saveRDS(saved, path("prepared.rds"))
  print(run$data$batch)
  invisible(saved)
}

# Read a saved cut and export its verified scientific and audit evidence.
# Use different destinations for the original and cumulative cuts.
export_native_comparisons <- function(saved, cut, folder, original_cut = NULL) {
  report <- pairwiseLLM::inspect_pairwise_batch(saved$pairs, saved$reference, cut,
                                               original_cut = original_cut)
  imported <- pairwiseLLM::import_pairwise_batch_results(
    saved$pairs, reference = saved$reference, result_cut = cut, research_dir = folder)
  # Keep the returned reference outside the archive. Use it after relocation.
  saveRDS(imported$research_export, paste0(folder, "-archive-reference.rds"))
  saveRDS(report, paste0(folder, "-coverage.rds"))
  utils::write.csv(report$attempts, paste0(folder, "-attempts.csv"), row.names = FALSE, na = "")
  utils::write.csv(pairwiseLLM::pairwise_request_usage(imported), paste0(folder, "-usage.csv"),
                   row.names = FALSE, na = "")
  invisible(imported)
}

# Set folder to the current location if you moved the entire research directory.
reopen_native_comparisons <- function(folder, reference_file = paste0(folder, "-archive-reference.rds")) {
  saved <- readRDS(reference_file)
  pairwiseLLM::replay_pairwise_batch_results(folder, saved$manifest_sha256)
}
