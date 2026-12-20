test_that("V3 wire keeps explicit controls and exact JSON types", {
  spec <- pairwise_spec("openai", "responses", "gpt-6-luna",
    input = list(path = "responses.jsonl", allow_empty_text = FALSE),
    criteria = data.frame(trait_id = "01", name = "Clarity", description = "Choose clearly."),
    pairs = "pairs.jsonl", generation = pairwise_generation(temperature = 0, top_p = 0L,
      max_output_tokens = 32, effort = "none", reasoning_mode = "standard"),
    execution = pairwise_execution(mode = "bulk_live", explanations = FALSE,
      grouping = "independent", requests_per_minute = 4L, concurrency = 2L),
    prompt = pairwise_prompt(structured_output = "text", advanced = FALSE),
    seed = 0, strict_capabilities = FALSE, allow_ties = FALSE)
  json <- pairwise_spec_json(spec)
  wire <- jsonlite::parse_json(json)
  expect_identical(wire$schema_version, 3L)
  expect_identical(wire$task_kind, "pairwise")
  expect_identical(wire$criteria[[1L]]$trait_id, "01")
  expect_identical(wire$generation, list(temperature = 0, top_p = 0L, max_output_tokens = 32L,
                                        reasoning = list(effort = "none", mode = "standard")))
  expect_identical(wire$execution$bulk_limits, list(requests_per_minute = 4L))
  expect_identical(wire$execution$grouping, "independent")
  expect_false(wire$execution$explanations)
  expect_false(wire$input$allow_empty_text)
  expect_false(wire$strict_capabilities)
  expect_false(wire$allow_ties)
  expect_identical(wire$seed, 0L)
  spec$seed <- -1L
  expect_identical(jsonlite::parse_json(pairwise_spec_json(spec))$seed, -1L)
  spec$generation <- pairwise_generation(effort = NULL, temperature = NULL)
  spec$execution <- pairwise_execution()
  expect_false(any(c("generation", "execution") %in% names(jsonlite::parse_json(pairwise_spec_json(spec)))))
  spec$generation <- NULL
  expect_false("generation" %in% names(jsonlite::parse_json(pairwise_spec_json(spec))))
})

test_that("invalid controls and mutations fail without echoing supplied values", {
  for (x in list(TRUE, "0", NA_real_, Inf, 1i, numeric(), c(0, 1), -1)) {
    expect_error(pairwise_generation(temperature = x), class = "pairwisellm_invalid_spec")
  }
  for (x in list("32", TRUE, 0L, 1.5, .Machine$integer.max + 1)) {
    expect_error(pairwise_generation(max_output_tokens = x), class = "pairwisellm_invalid_spec")
  }
  expect_error(pairwise_generation(top_p = 1.01), class = "pairwisellm_invalid_spec")
  expect_error(pairwise_execution(requests_per_minute = 1L), class = "pairwisellm_invalid_spec")
  expect_identical(pairwise_execution(cache_policy = "explicit")$cache_policy, "explicit")
  expect_error(pairwise_execution(cache_policy = "invented"), class = "pairwisellm_invalid_spec")
  expect_error(pairwise_prompt(preset = "private-config-marker", file = "x"),
               class = "pairwisellm_invalid_spec")
  expect_error(pairwise_prompt(native_mechanism = "invented"), class = "pairwisellm_invalid_spec")
  expect_error(pairwise_prompt(advanced = TRUE), class = "pairwisellm_invalid_spec")

  make <- function(...) pairwise_spec("openai", "responses", "gpt-6-luna",
    "response.jsonl", "criteria.json", "pair.jsonl", ...)
  expect_error(make(prompt = pairwise_prompt(structured_output = "native")),
               class = "pairwisellm_invalid_spec")
  expect_error(make(prompt = pairwise_prompt(structured_output = "text"), allow_ties = TRUE),
               class = "pairwisellm_invalid_spec")
  native <- pairwise_prompt(structured_output = "native", native_mechanism = "openai.responses.text.format")
  expect_error(make(prompt = native, execution = pairwise_execution(cache_policy = "explicit")),
               class = "pairwisellm_invalid_spec")
  spec <- make(prompt = native)
  expect_identical(jsonlite::parse_json(pairwise_spec_json(spec))$prompt$structured_output, "native")
  spec$generation <- structure(list(private_field = "private-config-marker"), class = "pairwise_generation")
  error <- expect_error(pairwise_spec_json(spec), class = "pairwisellm_invalid_spec")
  expect_false(grepl("private-config-marker|private_field", conditionMessage(error)))
  spec$generation <- NULL
  spec$endpoint <- "invalid\nprivate-config-marker"
  expect_error(pairwise_spec_json(spec), class = "pairwisellm_invalid_spec")
  expect_error(pairwise_spec("openai", "responses", "m", "https://example.org/data", "c", "p",
    prompt = native), class = "pairwisellm_invalid_spec")
})

test_that("V4 keeps question controls and rejects generative combinations", {
  make <- function(...) pairwise_spec("openai", "decisions", "gpt-6-luna",
    "response.jsonl", "criteria.json", schema_version = 4, ...)
  instructions <- "  Choose caf\u00e9.\n{{ literal }}  "
  prompt <- pairwise_prompt(output_instructions = instructions,
    exemplar_ids_by_trait = list("01" = character(), "02" = c("009", "008")))
  grouping <- pairwise_execution(mode = "bulk_live",
    request_grouping = list(mode = "auto", max_questions_per_request = 1, grouping_version = 1),
    requests_per_minute = 2)
  spec <- make(pair_presentations = "scheduled.jsonl", prompt = prompt, execution = grouping,
               generation = pairwise_generation())
  wire <- jsonlite::parse_json(pairwise_spec_json(spec))
  expect_identical(wire$schema_version, 4L)
  expect_identical(wire$prompt$output_instructions, instructions)
  expect_identical(wire$prompt$exemplar_ids_by_trait, list("01" = list(), "02" = list("009", "008")))
  expect_identical(wire$execution$request_grouping$max_questions_per_request, 1L)
  expect_identical(wire$execution$request_grouping$mode, "auto")
  expect_false("generation" %in% names(wire))
  expect_false("pairs" %in% names(wire))
  expect_error(make(pairs = "p", execution = grouping), class = "pairwisellm_invalid_spec")
  expect_error(make(pairs = "p", pair_presentations = "s"), class = "pairwisellm_invalid_spec")
  expect_error(make(pairs = "p", generation = pairwise_generation(temperature = 0)),
               class = "pairwisellm_invalid_spec")
  expect_error(make(pairs = "p", execution = pairwise_execution(mode = "batch_native")),
               class = "pairwisellm_invalid_spec")
  expect_error(make(pairs = "p", prompt = pairwise_prompt(structured_output = "text")),
               class = "pairwisellm_invalid_spec")
  expect_error(pairwise_execution(request_grouping = list(mode = "auto")), class = "pairwisellm_invalid_spec")
  expect_error(pairwise_execution(request_grouping = list(mode = "single", max_questions_per_request = 2)),
               class = "pairwisellm_invalid_spec")
  expect_error(pairwise_prompt(output_instructions = " "), class = "pairwisellm_invalid_spec")
})

test_that("JSONL writers keep exact IDs, both orders and the previous file", {
  folder <- withr::local_tempdir()
  responses <- file.path(folder, "responses caf\u00e9.jsonl")
  pairs <- file.path(folder, "scheduled pairs.jsonl")
  write_pairwise_responses(data.frame(item_id = c("001", "002"), text = c("caf\u00e9\nLine 2", "")), responses)
  read_jsonl <- function(path) lapply(readLines(pairwiseLLM:::pairwise_os_path(path), encoding = "UTF-8"),
                                    jsonlite::parse_json)
  expect_identical(read_jsonl(responses), list(
    list(schema_version = 1L, item_id = "001", text = "caf\u00e9\nLine 2"),
    list(schema_version = 1L, item_id = "002", text = "")
  ))
  schedule <- data.frame(pair_id = c("01", "01"), pair_uid = c("01-a", "01-b"),
    left_item_id = "001", right_item_id = "002", trait_id = "01",
    source_pair_uid = c(NA_character_, "01-a"), is_reversal = c(FALSE, TRUE), repetition_index = 0L,
    presented_order = I(list(c("001", "002"), c("002", "001"))))
  write_pairwise_pairs(schedule, pairs)
  rows <- read_jsonl(pairs)
  expect_identical(rows[[2]]$pair_uid, "01-b")
  expect_identical(rows[[2]]$source_pair_uid, "01-a")
  expect_identical(rows[[1]]$original_order, rows[[2]]$original_order)
  expect_identical(rows[[1]]$presented_order, rev(rows[[2]]$presented_order))
  expect_false(rows[[1]]$is_reversal)
  expect_true(rows[[2]]$is_reversal)
  expect_error(write_pairwise_pairs(schedule, pairs), class = "pairwisellm_file_write_failed")
  expect_identical(read_jsonl(pairs), rows)
  bad <- file.path(folder, "bad.jsonl")
  schedule$presented_order[[2L]] <- c("002", "003")
  expect_error(write_pairwise_pairs(schedule, bad), class = "pairwisellm_invalid_spec")
  expect_false(file.exists(bad))
  expect_error(write_pairwise_responses(data.frame(item_id = 1L, text = "text"), bad),
               class = "pairwisellm_invalid_spec")
  expect_error(write_pairwise_responses(data.frame(item_id = c("001", "001"), text = "text"), bad),
               class = "pairwisellm_invalid_spec")
})

test_that("template persistence is explicit and config paths survive working directory changes", {
  folder <- withr::local_tempdir()
  project <- file.path(folder, "caf\u00e9 ; space")
  dir.create(pairwiseLLM:::pairwise_os_path(project))
  template <- pairwise_template("{{ criterion }}\n\nCaf\u00e9 {{ first_response }}")
  path <- file.path(project, "my prompt.txt")
  write_pairwise_template(template, path)
  expect_identical(read_pairwise_template(path), template)
  expect_error(write_pairwise_template(pairwise_template("replace"), path),
               class = "pairwisellm_file_write_failed")
  expect_identical(read_pairwise_template(path), template)
  expect_error(pairwise_template("CR\r\nLF"), class = "pairwisellm_invalid_spec")
  expect_error(pairwise_template("\ufeffBOM"), class = "pairwisellm_invalid_spec")
  inline <- pairwise_spec("openai", "responses", "gpt-6-luna", "input.jsonl", "criteria.json", "pairs.jsonl",
    base_dir = project, prompt = pairwise_prompt(template = template, structured_output = "text"))
  expect_error(pairwise_spec_json(inline), class = "pairwisellm_invalid_spec")
  inline$prompt <- pairwise_prompt(file = "my prompt.txt", structured_output = "text")
  withr::local_dir(folder)
  config <- file.path(folder, "portable by absolute paths.json")
  write_pairwise_spec(inline, config)
  wire <- jsonlite::read_json(config)
  native <- normalizePath(pairwiseLLM:::pairwise_os_path(project), winslash = "/")
  expect_identical(wire$input, file.path(pairwiseLLM:::pairwise_path_utf8(native), "input.jsonl"))
  expected_prompt <- normalizePath(pairwiseLLM:::pairwise_os_path(path), winslash = "/", mustWork = TRUE)
  expect_identical(wire$prompt$file, pairwiseLLM:::pairwise_path_utf8(expected_prompt))
})

test_that("offline command adapters reject malformed envelopes and redact command output", {
  wire <- list(schema_version = 4L)
  process <- function(data, exit = 0L, status = "ok", error = "null", version = "1", run = "null") {
    list(status = exit, stderr = "private-stderr-marker", stdout = sprintf(
      paste0('{"schema_version":%s,"command":"validate","status":"%s","run_id":%s,',
             '"run_status":null,"artifacts":{},"data":%s,"error":%s}'),
      version, status, run, data, error))
  }
  parse <- pairwiseLLM:::parse_pairwise_preflight
  response <- paste0('{"valid":false,"response_count":null,"pair_count":null,"source_count":null,',
    '"total_issues":2,"truncated":false,"issues":[',
    '{"severity":"error","code":"invalid_inputs","field":"input","message":"private-issue-marker"},',
    '{"severity":"warning","code":"private-code-marker","field":"private-field-marker","message":"private-message"}]}')
  failure <- '{"category":"validation","message":"private-error-marker","retryable":false}'
  result <- parse(process(response, 2L, "error", failure), "validate", wire)
  expect_false(result$valid)
  expect_null(result$source_count)
  expect_identical(result$issues, list(list(code = "invalid_inputs", severity = "error"),
                                       list(code = "other", severity = "warning")))
  bad <- expect_error(parse(process("{}", 1L, "error", failure), "validate", wire),
                      class = "pairwisellm_backend_command_error")
  expect_false(grepl("private-", conditionMessage(bad), fixed = TRUE))
  expect_error(parse(process(response, 0L, "error", failure), "validate", wire),
               class = "pairwisellm_invalid_backend_control")
  expect_error(parse(process(response, 2L, "error", failure, version = "2"), "validate", wire),
               class = "pairwisellm_unsupported_backend_schema")
  expect_error(parse(process(response, 2L, "error", failure, run = '"001"'), "validate", wire),
               class = "pairwisellm_invalid_backend_control")
})

test_that("Gemini Batch preview fails before looking for an executable", {
  spec <- pairwise_spec("gemini", "models.generate_content", "gemini-3.5-flash-lite",
    "response.jsonl", "criteria.json", "pairs.jsonl",
    execution = pairwise_execution(mode = "batch_native"),
    prompt = pairwise_prompt(structured_output = "text",
                              native_mechanism = "gemini.generate_content.response_json_schema"))
  expect_error(preview_pairwise(spec, "001", executable = "./missing"),
               class = "pairwisellm_preview_unavailable")
})
