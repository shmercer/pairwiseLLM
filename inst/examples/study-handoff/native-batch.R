# Source this script in RStudio. It defines an offline preparation function.
prepare_native_comparisons <- function(folder, provider = c("openai", "anthropic", "gemini"),
                                       max_job_requests = NULL, max_job_input_bytes = NULL,
                                       cache_policy = c("off", "explicit"),
                                       full_criteria = FALSE, concurrency = NULL,
                                       automatic_retry = FALSE) {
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
    max_job_requests = max_job_requests, max_job_input_bytes = max_job_input_bytes,
    automatic_retry = automatic_retry)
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


# Complete inspection for the original saved reference. If a cursor expires
# or evidence changes, run this from the first page again.
comparison_retry_groups <- function(reference) {
  first <- pairwiseLLM::retry_pairwise_batch(reference, inspect = TRUE)
  if (!isTRUE(first$dispatch_qualified)) stop("Use the recovery guide for the saved Batch seal.")
  print(first[c("automatic_retry", "total", "eligible_explicit", "reasons")])
  page <- first
  groups <- list()
  repeat {
    eligible <- c(
      Filter(function(row) row$reason %in% c("verified_expiration", "verified_server_error"),
             page$requests),
      page$candidates
    )
    ids <- vapply(eligible, function(row) row$request_uid, character(1L))
    groups <- c(groups, Filter(function(group) group$request_uid %in% ids, page$groups))
    if (is.null(page$next_cursor)) return(groups)
    page <- pairwiseLLM::retry_pairwise_batch(reference, inspect = TRUE, cursor = page$next_cursor)
  }
}

# In a private project, run these sections individually. Retry and resume
# require the original configured account and can incur charges.
if (FALSE) {
  library(pairwiseLLM)
  list_pairwise_runs(".")
  folder <- "writing-study"
  saved <- readRDS(file.path(folder, "prepared.rds"))
  reference <- saved$reference
  pairwise_batch_status(reference)
  original <- collect_pairwise_batch(reference, advance_waves = FALSE)$result_cut
  stopifnot(!is.null(original))
  saveRDS(original, file.path(folder, "original-cut.rds"))

  groups <- comparison_retry_groups(reference)
  # Select every occurrence in one physical group. Use pair_uids <- NULL
  # to choose all eligible requests. Save the choice before forwarding.
  stopifnot(length(groups) > 0L)
  pair_uids <- unlist(groups[[1L]]$pair_uids)
  stopifnot(all(pair_uids %in% saved$pairs$pair_uid))
  saveRDS(list(pair_uids = pair_uids), file.path(folder, "retry-choice.rds"))
  retry_pairwise_batch(reference, pair_uids = pair_uids)
}

if (FALSE) {
  library(pairwiseLLM)
  folder <- "writing-study"
  saved <- readRDS(file.path(folder, "prepared.rds"))
  reference <- saved$reference
  choice <- readRDS(file.path(folder, "retry-choice.rds"))
  retry_pairwise_batch(reference, pair_uids = choice$pair_uids)
  outcome <- retry_pairwise_batch(reference, action = "outcome")$data$retry_operation
  if (identical(outcome$disposition, "pending")) {
    retry_pairwise_batch(reference, action = "resume", wait_seconds = 120)
    outcome <- retry_pairwise_batch(reference, action = "outcome")$data$retry_operation
  }
  print(outcome)
  # Repeat resume while pending and recoverable. Preserve any uncertain send.
  stopifnot(identical(outcome$disposition, "settled"))
  cumulative <- collect_pairwise_batch(reference, advance_waves = FALSE)$result_cut
  stopifnot(!is.null(cumulative))
  saveRDS(cumulative, file.path(folder, "cumulative-cut.rds"))
}

if (FALSE) {
  library(pairwiseLLM)
  folder <- "writing-study"
  saved <- readRDS(file.path(folder, "prepared.rds"))
  reference <- saved$reference
  original <- readRDS(file.path(folder, "original-cut.rds"))
  cumulative <- readRDS(file.path(folder, "cumulative-cut.rds"))
  before <- import_pairwise_batch_results(saved$pairs, reference = reference, result_cut = original)
  after <- import_pairwise_batch_results(saved$pairs, reference = reference, result_cut = cumulative)
  pairwise_batch_coverage(saved$pairs, before)
  pairwise_batch_coverage(saved$pairs, after)
  pairwise_request_usage(after)

  # Review any later disjoint group before using new. Preserve the earlier cuts.
  later <- comparison_retry_groups(reference)
  previously <- readRDS(file.path(folder, "retry-choice.rds"))$pair_uids
  if (!is.null(previously) && length(later)) {
    next_uids <- unlist(later[[1L]]$pair_uids)
    stopifnot(!any(next_uids %in% previously))
    saveRDS(list(pair_uids = next_uids), file.path(folder, "later-retry-choice.rds"))
    retry_pairwise_batch(reference, pair_uids = next_uids, action = "new")
    # If the reply is lost, repeat new with the same saved IDs.
  }
}
