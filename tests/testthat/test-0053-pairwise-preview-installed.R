p1b_console <- function() {
  console <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(console), "Run the opt-in installed JudgmentLLM check.")
  console
}

p1b_sources <- function(directory, repeat_forward = FALSE,
                        text = c("First sample caf\u00e9.\n{{ literal sample syntax }}",
                                 "Second sample \u6587.\nLine two.")) {
  responses <- data.frame(item_id = c("001", "002"), text = text)
  pairs <- data.frame(pair_id = "0001", pair_uid = c("00001", "00002"),
    left_item_id = "001", right_item_id = "002", trait_id = "01",
    source_pair_uid = c(NA_character_, "00001"), is_reversal = c(FALSE, TRUE),
    presented_order = I(list(c("001", "002"), c("002", "001"))))
  if (repeat_forward) {
    repeat_pair <- pairs[1L, ]
    repeat_pair$pair_uid <- "00003"
    repeat_pair$source_pair_uid <- "00001"
    pairs <- rbind(pairs, repeat_pair)
    pairs$repetition_index <- c(0L, 0L, 1L)
  }
  write_pairwise_responses(responses, file.path(directory, "sample data.jsonl"))
  write_pairwise_pairs(pairs, file.path(directory, "pair data.jsonl"))
  list(text = text, pairs = pairs, criteria = data.frame(
    trait_id = "01", name = "Clarity", description = "Choose the clearer sample."))
}

p1b_spec <- function(directory, sources, provider, endpoint, model, ..., schema_version = 3L) {
  pairwise_spec(provider, endpoint, model, "sample data.jsonl", sources$criteria,
    "pair data.jsonl", base_dir = directory, schema_version = schema_version, ...)
}

p1b_cli <- function(executable, args, command) {
  result <- pairwiseLLM:::run_backend_process(executable, c(args, "--json"))
  expect_identical(result$status, 0L)
  envelope <- pairwiseLLM:::parse_backend_control(result$stdout, command)
  expect_identical(envelope$status, "ok")
  envelope
}

p1b_sha <- function(bytes) paste0(openssl::sha256(bytes))

p1b_artifact <- function(directory, artifact) {
  expect_identical(artifact$schema_version, 1L)
  expect_match(artifact$relative_path, "^objects/[0-9a-f]{2}/[0-9a-f]{64}$")
  path <- file.path(directory, artifact$relative_path)
  bytes <- readBin(path, "raw", n = artifact$byte_length + 1L)
  expect_length(bytes, artifact$byte_length)
  expect_identical(p1b_sha(bytes), artifact$sha256)
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  text
}

p1b_audit_rows <- function(prepared, audit, name) {
  files <- audit$data$manifest$files
  file <- Filter(function(file) identical(file$name, name), files)
  expect_length(file, 1L)
  file <- file[[1L]]
  rows <- lapply(strsplit(p1b_artifact(prepared, file$artifact), "\n", fixed = TRUE)[[1L]],
                 jsonlite::parse_json)
  expect_length(rows, file$rows)
  rows
}

test_that("installed Decisions previews use ordered shared input and exact question text", {
  executable <- p1b_console()
  folder <- file.path(withr::local_tempdir(), "comparisons caf\u00e9 ;")
  dir.create(pairwiseLLM:::pairwise_os_path(folder))
  source <- p1b_sources(folder)
  instructions <- "  Choose the stronger sample.\nCaf\u00e9 {{ verbatim }}.  "
  template <- pairwise_template("{% for entry in traits %}{{ entry['block'] }}{% endfor %}\n{{ output_instructions }}",
                                advanced = TRUE)
  withr::local_envvar(c(OPENAI_API_KEY = "offline-oa-sentinel",
                        GEMINI_API_KEY = "offline-gemini-sentinel",
                        GOOGLE_API_KEY = "offline-google-sentinel",
                        TYPESAFE_API_KEY = "offline-jev-sentinel",
                        ANTHROPIC_API_KEY = "offline-anthropic-sentinel"))
  for (route in list(c("openai", "decisions", "gpt-6-luna"),
                     c("gemini", "decisions", "gemini-decision-1"),
                     c("typesafe", "systemone", "jev-1.14.0"))) {
    spec <- p1b_spec(folder, source, route[1], route[2], route[3], schema_version = 4L,
      prompt = pairwise_prompt(template = template, output_instructions = instructions))
    check <- validate_pairwise(spec, executable)
    expect_true(check$valid)
    expect_identical(check$pair_count, 2L)
    forward <- preview_pairwise(spec, "00001", executable)
    reverse <- preview_pairwise(spec, "00002", executable)
    expect_identical(forward$pair_uid, "00001")
    expect_identical(reverse$pair_uid, "00002")
    expect_identical(forward$configuration_sha256, reverse$configuration_sha256)
    expect_identical(forward$template_sha256, p1b_sha(charToRaw(template$text)))
    expect_identical(forward$data$shared_input, paste0("essay_01:\n", source$text[1L],
                                                     "\n\nessay_02:\n", source$text[2L]))
    expect_identical(reverse$data$shared_input, paste0("essay_01:\n", source$text[2L],
                                                     "\n\nessay_02:\n", source$text[1L]))
    questions <- lapply(list(forward, reverse), function(x) x$data$questions[[1L]])
    expect_identical(questions[[1L]]$trait_id, "01")
    expect_identical(questions[[1L]]$instructions, questions[[2L]]$instructions)
    expect_match(questions[[1L]]$instructions, instructions, fixed = TRUE)
    expect_false(identical(questions[[1L]]$task_id, questions[[2L]]$task_id))
    expect_false(grepl("offline-.*-sentinel", paste(capture.output(str(list(check, reverse))), collapse = "\n")))
    expect_error(preview_pairwise(spec, "missing-private-occurrence", executable),
                 class = "pairwisellm_backend_command_error")
  }
  expect_identical(Sys.getenv("OPENAI_API_KEY"), "offline-oa-sentinel")
  expect_identical(sort(list.files(pairwiseLLM:::pairwise_os_path(folder))),
                   c("pair data.jsonl", "sample data.jsonl"))
})

test_that("installed V4 preview accepts shared input that exceeds the ordinary stdout envelope", {
  executable <- p1b_console()
  folder <- withr::local_tempdir()
  text <- c(strrep("First sample.\n", 24000L), strrep("Second sample.\n", 24000L))
  source <- p1b_sources(folder, text = text)
  spec <- p1b_spec(folder, source, "openai", "decisions", "gpt-6-luna", schema_version = 4L)
  expect_true(validate_pairwise(spec, executable)$valid)

  view <- preview_pairwise(spec, "00001", executable)$data
  expected <- paste0("essay_01:\n", text[1L], "\n\nessay_02:\n", text[2L])
  expect_gt(2 * nchar(expected, type = "bytes"), 1024^2)
  expect_identical(view$shared_input, expected)
  expect_length(view$questions, 1L)
  expect_identical(view$text, paste(expected, view$questions[[1L]]$instructions, sep = "\n\n"))
})

test_that("installed prepared Decisions previews expose exact comparative bodies and Choice maps", {
  executable <- p1b_console()
  folder <- withr::local_tempdir()
  source <- p1b_sources(folder)
  presentations <- file.path(folder, "presentations.jsonl")
  writeLines(paste0(
    '{"source_presentation_id":"0007","pair_id":"0001","left_item_id":"001","right_item_id":"002",',
    '"members":[{"pair_uid":"00009","trait_id":"02"},{"pair_uid":"00001","trait_id":"01"}],',
    '"schedule":{"repetitions":1,"include_reversals":true}}'
  ), presentations)
  # Scheduled second-member selectors for this explicit presentation, in each order.
  selectors <- paste0("pair-", c(
    "879820e13b945691be41300861dd7703be76837911d545d286482fb05f1d1479",
    "836c9e26d5527c5d7a3a1c2bedcec7c6cba8913ce2a5e932e6d312bbb1e97f69"
  ))
  criteria <- rbind(source$criteria, data.frame(
    trait_id = "02", name = "Detail", description = "Choose the more detailed sample."))
  instructions <- "Choose one. Caf\u00e9."
  aliases <- c("essay_01", "essay_02")
  routes <- list(c("openai", "decisions", "gpt-6-luna", "input", "live"),
                 c("typesafe", "systemone", "jev-1.14.0", "state", "live"),
                 c("gemini", "decisions", "gemini-decision-1", "input", "bulk_live"))
  for (route in routes) {
    spec <- pairwise_spec(route[1], route[2], route[3], "sample data.jsonl", criteria,
      base_dir = folder, pair_presentations = presentations, schema_version = 4L,
      execution = pairwise_execution(mode = route[5],
        request_grouping = list(mode = "auto", max_questions_per_request = 2L)),
      prompt = pairwise_prompt(
        template = pairwise_template("{{ criterion }}\n{{ output_instructions }}"),
        output_instructions = instructions), capture = "full")
    for (i in seq_along(selectors)) {
      selector <- selectors[i]
      display <- preview_pairwise(spec, selector, executable)
      view <- preview_pairwise(spec, selector, executable, prepared = TRUE)
      expect_identical(view$pair_uid, selector)
      expect_identical(view$configuration_sha256, display$configuration_sha256)
      expect_identical(view$template_sha256, display$template_sha256)
      expect_identical(view$data$availability, "exact")
      expect_identical(view$data$mode, route[5])
      expect_identical(view$data$preparation_run_id, "preview")
      expect_length(view$data$requests, 1L)
      entry <- view$data$requests[[1L]]
      bytes <- charToRaw(enc2utf8(entry$payload_text))
      expect_identical(entry$payload$sha256, p1b_sha(bytes))
      expect_identical(entry$payload$byte_length, length(bytes))
      expect_identical(entry$body, jsonlite::parse_json(entry$payload_text))
      if (!is.null(entry$prompt_text)) {
        text_bytes <- charToRaw(enc2utf8(entry$prompt_text))
        expect_identical(entry$prompt$sha256, p1b_sha(text_bytes))
        expect_identical(entry$prompt$byte_length, length(text_bytes))
        expect_identical(entry$prompt_text, display$data$text)
      }
      questions <- entry$decisions$questions
      keys <- vapply(questions, `[[`, "", "key")
      expect_identical(keys, vapply(display$data$questions, `[[`, "", "key"))
      expect_identical(vapply(questions, `[[`, "", "trait_id"), c("02", "01"))
      expect_identical(questions[[2L]]$pair$pair_uid, selector)
      expect_identical(entry$decisions$source_presentation_id, "0007")
      order <- source$pairs$presented_order[[i]]
      expect_identical(entry$body[[route[4]]], paste0(
        "essay_01:\n", source$text[match(order[1L], c("001", "002"))],
        "\n\nessay_02:\n", source$text[match(order[2L], c("001", "002"))]))
      expect_identical(entry$body[[route[4]]], display$data$shared_input)
      named <- entry$body$questions
      if (identical(route[1], "openai")) {
        expect_identical(vapply(named, `[[`, "", "name"), keys)
      } else {
        expect_setequal(names(named), keys)
        named <- unname(named[keys])
      }
      expect_identical(lapply(named, `[[`, "instructions"),
                       lapply(display$data$questions, `[[`, "instructions"))
      expect_identical(entry$choice_alias_map, stats::setNames(
        rep(list(stats::setNames(order, aliases)), length(keys)), keys))
    }
  }

  spec$capture <- "minimal"
  minimal <- preview_pairwise(spec, selectors[1L], executable, prepared = TRUE)$data
  expect_identical(minimal$availability, "minimal_capture")
  expect_identical(minimal$requests, list())
  expect_null(minimal$provider)
  spec$capture <- "full"
  spec$prompt$output_instructions <- "Choose one. `/synthetic/private/marker.txt`."
  withheld <- preview_pairwise(spec, selectors[1L], executable, prepared = TRUE)$data
  expect_identical(withheld$availability, "withheld")
  expect_identical(withheld$requests, list())
  expect_null(withheld$preparation_run_id)
  expect_false(any(grepl("marker.txt", capture.output(str(withheld)), fixed = TRUE)))

  for (unsupported in list(
    p1b_spec(folder, source, "mock", "synthetic", "offline-decisions", schema_version = 4L),
    p1b_spec(folder, source, "gemini", "models.generate_content", "gemini-3.5-flash-lite",
      execution = pairwise_execution(mode = "batch_native"),
      prompt = pairwise_prompt(structured_output = "text"))
  )) {
    error <- expect_error(preview_pairwise(unsupported, "00001", executable, prepared = TRUE),
                          class = "pairwisellm_backend_command_error")
    expect_identical(error$category, "unsupported_capability")
  }
  expect_identical(sort(list.files(folder)),
                   c("pair data.jsonl", "presentations.jsonl", "sample data.jsonl"))

  # A same-length change to valid body JSON must fail the original commitment.
  data <- view$data
  entry <- data$requests[[1L]]
  entry[c("body", "choice_alias_map")] <- NULL
  wire <- pairwiseLLM:::pairwise_spec_wire(spec)
  read_entry <- function(entry) {
    data$requests[[1L]] <- entry
    process <- list(status = 0L, stdout = pairwiseLLM:::pairwise_encode_json(list(
      schema_version = 1L, command = "templates preview", status = "ok", run_id = NULL,
      run_status = NULL, artifacts = stats::setNames(list(), character()), data = data, error = NULL)))
    pairwiseLLM:::parse_pairwise_preflight(process, "templates preview", wire, selector,
                                         prepared = TRUE)$requests[[1L]]
  }
  bad_payload <- entry
  bad_payload$payload_text <- sub("First sample", "Other sample", entry$payload_text, fixed = TRUE)
  error <- expect_error(read_entry(bad_payload), class = "pairwisellm_invalid_backend_control")
  expect_false(grepl("Other sample", conditionMessage(error), fixed = TRUE))

  expect_false("prompt_text" %in% names(read_entry(entry[setdiff(names(entry), "prompt_text")])))
  entry["prompt_text"] <- list(NULL)
  expect_true("prompt_text" %in% names(read_entry(entry)))
  entry$prompt_text <- display$data$text
  bytes <- charToRaw(enc2utf8(entry$prompt_text))
  entry$prompt <- list(sha256 = p1b_sha(bytes), byte_length = length(bytes))
  expect_identical(read_entry(entry)$prompt_text, display$data$text)
  entry$prompt_text <- sub("First sample", "Other sample", entry$prompt_text, fixed = TRUE)
  error <- expect_error(read_entry(entry), class = "pairwisellm_invalid_backend_control")
  expect_false(grepl("Other sample", conditionMessage(error), fixed = TRUE))
})

test_that("installed withheld prepared previews omit the screened selector", {
  executable <- p1b_console()
  folder <- withr::local_tempdir()
  source <- p1b_sources(folder)
  screened <- "/synthetic/private/marker.txt"
  source$pairs$pair_uid[2L] <- screened
  pairs <- file.path(folder, "screened pairs.jsonl")
  write_pairwise_pairs(source$pairs, pairs)
  spec <- pairwise_spec("openai", "decisions", "gpt-6-luna", "sample data.jsonl",
    source$criteria, pairs, base_dir = folder, schema_version = 4L, capture = "full")

  withheld <- preview_pairwise(spec, screened, executable, prepared = TRUE)
  expect_identical(withheld$data$availability, "withheld")
  expect_true("pair_uid" %in% names(withheld))
  expect_null(withheld[["pair_uid"]])
  expect_false(any(grepl(screened, capture.output(dput(withheld)), fixed = TRUE)))

  available <- preview_pairwise(spec, "00001", executable, prepared = TRUE)
  expect_identical(available$data$availability, "exact")
  expect_identical(available$pair_uid, "00001")
})

test_that("preview bounds its larger stdout while retaining the ordinary stderr and validation limits", {
  skip_on_os("windows")
  folder <- withr::local_tempdir()
  executable <- file.path(folder, "output-limit-console")
  writeLines(c(
    "#!/bin/sh",
    'emit_kib() { dd if=/dev/zero bs=1024 count="$1" 2>/dev/null | tr "\\000" x; }',
    'case "$1" in',
    '  --version) printf "judgmentllm 0.1.0a3\\n" ;;',
    '  validate) printf private-output-sentinel; emit_kib 1024 ;;',
    '  templates) case "$*" in',
    '    *--pair-uid=00002) { printf private-output-sentinel; emit_kib 1024; } >&2 ;;',
    '    *--prepared*--pair-uid=00001) printf private-output-sentinel; emit_kib 16384 ;;',
    '    *) printf private-output-sentinel; emit_kib 8192 ;;',
    '  esac ;;',
    'esac'
  ), executable)
  Sys.chmod(executable, mode = "0755")
  source <- p1b_sources(folder)
  spec <- p1b_spec(folder, source, "mock", "synthetic", "offline-decisions", schema_version = 4L)

  stdout <- expect_error(preview_pairwise(spec, "00001", executable),
                         class = "pairwisellm_backend_output_limit")
  prepared <- expect_error(preview_pairwise(spec, "00001", executable, prepared = TRUE),
                           class = "pairwisellm_backend_output_limit")
  stderr <- expect_error(preview_pairwise(spec, "00002", executable),
                         class = "pairwisellm_backend_output_limit")
  validation <- expect_error(validate_pairwise(spec, executable),
                             class = "pairwisellm_backend_output_limit")
  expect_identical(stdout$stream, "stdout")
  expect_identical(prepared$stream, "stdout")
  expect_identical(stderr$stream, "stderr")
  expect_identical(validation$stream, "stdout")
  for (error in list(stdout, prepared, stderr, validation)) {
    expect_null(error$call)
    expect_false(grepl("private-output-sentinel", conditionMessage(error), fixed = TRUE))
  }
})

test_that("installed planning keeps grouped requests and comparative presentations distinct", {
  executable <- p1b_console()
  folder <- withr::local_tempdir()
  source <- p1b_sources(folder)
  criteria <- rbind(source$criteria, data.frame(
    trait_id = "02", name = "Detail", description = "Choose the more detailed sample."))
  saved <- write_pairwise_decisions_schedule(data.frame(ID1 = "001", ID2 = "002"),
    store = folder, path = file.path(folder, "schedule.jsonl"), criteria = criteria,
    repetitions = 2L, include_reversals = TRUE)
  spec <- pairwise_spec("mock", "synthetic", "offline-decisions", "sample data.jsonl", criteria,
    base_dir = folder, pair_presentations = saved$pair_presentations,
    execution = pairwise_execution(request_grouping = list(mode = "auto", max_questions_per_request = 2L)))

  plan <- plan_pairwise(spec, executable, schedule = saved$schedule_file)
  expect_identical(plan$criterion_ids, c("01", "02"))
  expect_identical(plan$mode, "live")
  expect_identical(plan$presentations, 4L)
  expect_identical(plan$logical_tasks, 8L)
  expect_identical(plan$requests, 4L)
  expect_identical(plan$orientation, c(forward = 4L, reversed = 4L))
  expect_identical(plan$intentional_repeats, 4L)
  expect_null(plan$estimated_input_tokens)
  expect_null(plan$estimated_output_tokens)
  expect_null(plan$estimated_cost)

  spec$execution <- pairwise_execution(request_grouping = list(mode = "single"))
  single <- plan_pairwise(spec, executable)
  expect_identical(single$logical_tasks, plan$logical_tasks)
  expect_identical(single$presentations, plan$presentations)
  expect_identical(single$requests, 8L)
})

test_that("installed validation enforces protected blocks, selectors and versioned sources", {
  executable <- p1b_console()
  folder <- withr::local_tempdir()
  source <- p1b_sources(folder)
  make <- function(template) p1b_spec(folder, source, "mock", "synthetic", "offline-decisions",
    schema_version = 4L, prompt = pairwise_prompt(template = pairwise_template(template)))
  omitted <- make("{{ output_instructions }}")
  duplicate <- make("{{ criterion }}\n{{ criterion }}\n{{ output_instructions }}")
  illegal <- make("{{ criterion }}\n{{ output_instructions }}\n{{ first_response }}")
  for (spec in list(omitted, duplicate, illegal)) {
    validation <- expect_error(validate_pairwise(spec, executable),
                               class = "pairwisellm_backend_command_error")
    expect_identical(validation$category, "execution")
    error <- expect_error(preview_pairwise(spec, "00001", executable),
                          class = "pairwisellm_backend_command_error")
    expect_false(grepl("First sample|Second sample", conditionMessage(error)))
  }

  spec <- p1b_spec(folder, source, "mock", "synthetic", "offline-decisions", schema_version = 4L)
  path <- file.path(folder, "pair data.jsonl")
  original <- readLines(path, encoding = "UTF-8")
  for (bad in c(sub('"schema_version":1', '"schema_version":1.0', original[1L], fixed = TRUE),
                sub('"pair_id":', '"pair_id":"duplicate","pair_id":', original[1L], fixed = TRUE),
                original[2L], "")) {
    writeLines(enc2utf8(c(bad, original[2])), path, useBytes = TRUE)
    check <- expect_error(validate_pairwise(spec, executable), class = "pairwisellm_backend_command_error")
    expect_identical(check$category, "execution")
  }

  presentations <- file.path(folder, "explicit presentation.jsonl")
  writeLines(paste0('{"source_presentation_id":"01","pair_id":"0001","left_item_id":"001",',
    '"right_item_id":"002","members":[{"pair_uid":"01","trait_id":"01"}],',
    '"schedule":{"repetitions":1,"include_reversals":true}}'), presentations)
  spec$pairs <- NULL
  spec$pair_presentations <- presentations
  spec$execution <- pairwise_execution(request_grouping = list(mode = "auto", max_questions_per_request = 2))
  expect_true(validate_pairwise(spec, executable)$valid)
})

test_that("installed preset authoring copies the reviewed source only on request", {
  executable <- p1b_console()
  folder <- withr::local_tempdir()
  expect_identical(list_pairwise_presets(executable), "pairwise_forced_choice")
  path <- file.path(folder, "editable caf\u00e9 ; copy.txt")
  copy_pairwise_preset(path, executable)
  template <- read_pairwise_template(path)
  expect_match(template$text, "{{ first_response }}", fixed = TRUE)
  expect_match(template$text, "{{ second_response }}", fixed = TRUE)
  expect_error(copy_pairwise_preset(path, executable), class = "pairwisellm_file_write_failed")
  expect_identical(read_pairwise_template(path), template)
})

test_that("installed V3 Batch previews and prepared requests have the same text payloads and counts", {
  executable <- p1b_console()
  skip_if(Sys.getenv("PAIRWISELLM_TEST_PAIRWISE_BATCH") != "true",
          "Install the pinned OpenAI and Anthropic SDKs for offline Batch parity.")
  folder <- withr::local_tempdir()
  source <- p1b_sources(folder, repeat_forward = TRUE)
  template <- pairwise_template(paste(
    "Compare the samples using this criterion.", "{{ criterion }}", "{{ exemplars }}",
    "{{ output_instructions }}", "{{ first_response }}", "{{ second_response }}", sep = "\n"))
  template_path <- file.path(folder, "authored caf\u00e9.txt")
  write_pairwise_template(template, template_path)

  for (route in list(c("openai", "responses", "gpt-6-luna", "13", "2"),
                     c("anthropic", "messages", "claude-haiku-5-5", "14", "3"))) {
    spec <- p1b_spec(folder, source, route[1], route[2], route[3],
      prompt = pairwise_prompt(file = template_path, structured_output = "text"),
      execution = pairwise_execution(mode = "batch_native", cache_policy = "off",
                                      explanations = FALSE, grouping = "independent"),
      capture = "full")
    expect_true(validate_pairwise(spec, executable)$valid)
    views <- lapply(source$pairs$pair_uid, function(id) preview_pairwise(spec, id, executable))
    config <- file.path(folder, paste0(route[1], ".json"))
    write_pairwise_spec(spec, config)
    store <- file.path(folder, paste0(route[1], " store"))
    prepared <- p1b_cli(executable, c("batch", "prepare", paste0("--config=", config),
      paste0("--store=", store), "--run=offline-pair"), "batch prepare")
    expect_identical(prepared$data$batch$accepted_jobs, 0L)
    manifest <- jsonlite::read_json(prepared$artifacts$manifest)
    expect_identical(manifest$schema_version, as.integer(route[4]))
    expect_identical(manifest$run_spec_version, 3L)
    audit <- p1b_cli(executable, c("results", "provenance", "--run=offline-pair",
                                  paste0("--store=", store)), "results provenance")
    expect_identical(audit$data$manifest$schema_version, as.integer(route[5]))
    members <- p1b_audit_rows(prepared$artifacts$run_directory, audit, "members.jsonl")
    expect_length(members, 3L)
    expect_length(unique(vapply(members, function(x) x$preparation$member_key, character(1L))), 3L)
    expect_identical(views[[1L]]$data$text, views[[3L]]$data$text)
    expect_false(identical(views[[1L]]$data$text, views[[2L]]$data$text))
    for (i in seq_along(views)) {
      view <- views[[i]]$data
      committed_pair <- view$output_commitment$contract$pair
      expect_identical(committed_pair$pair_uid, source$pairs$pair_uid[i])
      expect_identical(committed_pair$original_order, list("001", "002"))
      expect_identical(committed_pair$presented_order, as.list(source$pairs$presented_order[[i]]))
      expect_identical(view$output_schema$properties$winner_id$enum, list("essay_01", "essay_02"))
      expect_identical(view$output_commitment$selection$mechanism, "text")
      expect_match(view$text, view$output_commitment$schema_text, fixed = TRUE)
      order <- match(source$pairs$presented_order[[i]], c("001", "002"))
      positions <- vapply(source$text[order],
                          function(text) regexpr(text, view$text, fixed = TRUE)[[1L]], integer(1L))
      expect_true(all(positions > 0L))
      expect_lt(positions[1L], positions[2L])
    }
    # Check each member's payload and compare prompt texts including multiplicity.
    # The separate P2 tests verify the prepared occurrence crosswalk.
    prompts <- vapply(members, function(row) {
      member <- row$preparation
      prompt <- p1b_artifact(prepared$artifacts$run_directory, member$prompt)
      body <- jsonlite::parse_json(p1b_artifact(prepared$artifacts$run_directory, member$payload))
      expect_identical(body$model, route[3])
      expect_false(body$stream)
      if (route[1] == "openai") {
        expect_identical(body$input, list(list(role = "user",
          content = list(list(type = "input_text", text = prompt)))))
        expect_false(body$store)
        expect_false("max_output_tokens" %in% names(body))
        expect_false("text" %in% names(body))
      } else {
        expect_identical(body$messages, list(list(role = "user", content = prompt)))
        expect_false("system" %in% names(body))
        expect_false("output_config" %in% names(body))
      }
      expect_false(any(c("temperature", "top_p", "reasoning", "thinking") %in% names(body)))
      prompt
    }, character(1L))
    preview_texts <- vapply(views, function(view) view$data$text, character(1L))
    expect_identical(sort(prompts, method = "radix"), sort(preview_texts, method = "radix"))
  }

  native <- p1b_spec(folder, source, "openai", "responses", "gpt-6-luna",
    execution = pairwise_execution(mode = "batch_native"),
    prompt = pairwise_prompt(structured_output = "native", native_mechanism = "openai.responses.text.format"))
  expect_true(validate_pairwise(native, executable)$valid)
  local_view <- preview_pairwise(native, "00001", executable)$data
  expect_identical(local_view$output_commitment$selection$kind, "qualification_probe")
  expect_identical(local_view$output_commitment$selection$native_support, "unknown")
  expect_identical(local_view$output_commitment$selection$mechanism, "openai.responses.text.format")

  scoped <- p1b_spec(folder, source, "openai", "responses", "gpt-6-luna",
    execution = pairwise_execution(mode = "batch_native"),
    prompt = pairwise_prompt(structured_output = "text"),
    generation = pairwise_generation(temperature = 0, effort = "none"))
  expect_true(validate_pairwise(scoped, executable)$valid)
  preview <- preview_pairwise(scoped, "00001", executable)
  expect_identical(preview$data$output_commitment$reasoning_policy$requested, list(effort = "none"))
  scoped$generation <- pairwise_generation(temperature = 0)
  rejected <- validate_pairwise(scoped, executable)
  expect_false(rejected$valid)
  expect_true("incompatible_generation" %in% vapply(rejected$issues, `[[`, character(1L), "code"))
})

test_that("installed Gemini prepared previews reproduce the sealed native Batch requests", {
  executable <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_BATCH_PREVIEW")
  skip_if(!nzchar(executable),
          "Install the reviewed Gemini native Batch preview backend.")
  withr::local_options(pairwisellm.backend = executable)
  setup <- check_setup(details = TRUE)
  expect_identical(pairwisellm_backend()$executable, setup$backend$executable)
  expect_identical(setup$build$status, "verified")
  expect_identical(setup$build$roles, "gemini_comparative_batch_preview")
  expect_identical(setup$credentials$status, "not_checked")
  python <- file.path(dirname(executable), if (.Platform$OS.type == "windows") "python.exe" else "python")
  fixture <- normalizePath(test_path("fixtures", "judgmentllm-349", "gemini-prepared-seal.py"))

  for (configured in c(FALSE, TRUE)) {
    folder <- withr::local_tempdir()
    source <- p1b_sources(folder, text = c(
      "The observatory measures starlight by comparing two exposures.",
      "A flood map works best when neighbours can read its légende."
    ))
    model <- if (configured) "gemini-3.5-flash-lite" else "gemini-3.8-flash"
    generation <- if (configured) pairwise_generation(max_output_tokens = 113L, effort = "minimal")
    spec <- p1b_spec(folder, source, "gemini", "models.generate_content", model,
      generation = generation,
      execution = pairwise_execution(mode = "batch_native", cache_policy = "off",
                                      explanations = FALSE, grouping = "independent"),
      prompt = pairwise_prompt(structured_output = "native",
        native_mechanism = "gemini.generate_content.response_json_schema"),
      # Both CLI invocations must resolve the same path in the configuration
      # digest, even though the preview writes its configuration elsewhere.
      output_path = file.path(folder, "unused default output"), capture = "full")
    ids <- source$pairs$pair_uid
    previews <- lapply(ids, function(uid) preview_pairwise(spec, uid, prepared = TRUE))
    expect_identical(sort(list.files(folder)), c("pair data.jsonl", "sample data.jsonl"))
    expect_error(preview_pairwise(spec, ids[1L]), class = "pairwisellm_preview_unavailable")
    missing <- expect_error(preview_pairwise(spec, "0001", prepared = TRUE),
                            class = "pairwisellm_backend_command_error")
    expect_identical(missing$category, "not_found")
    minimal <- spec
    minimal$capture <- "minimal"
    view <- preview_pairwise(minimal, ids[1L], prepared = TRUE)$data
    expect_identical(view$availability, "minimal_capture")
    expect_identical(view$requests, list())

    config <- file.path(folder, "gemini.json")
    store <- file.path(folder, "local seal")
    write_pairwise_spec(spec, config)
    prepared <- p1b_cli(executable, c("batch", "prepare", paste0("--config=", config),
      paste0("--store=", store), "--run=preview"), "batch prepare")
    expect_identical(prepared$data$batch$accepted_jobs, 0L)
    crosswalk <- p1b_cli(executable, c("batch", "crosswalk", paste0("--store=", store),
      "--run=preview"), "batch crosswalk")$data$rows
    directory <- prepared$artifacts$run_directory
    # The public V15 crosswalk gives committed IDs. The installed Python
    # verifier opens the local seal to get the content-addressed artifact paths.
    seal_result <- processx::run(python, c("-I", "-B", fixture, store),
      env = pairwiseLLM:::backend_process_env(), timeout = 30000L)
    seal <- jsonlite::parse_json(seal_result$stdout)
    rows <- strsplit(p1b_artifact(directory, seal$input), "\n", fixed = TRUE)[[1L]]
    expect_length(rows, 2L)
    expect_identical(vapply(crosswalk, `[[`, character(1L), "pair_uid"), ids)

    for (i in seq_along(ids)) {
      report <- previews[[i]]
      expect_identical(report$pair_uid, ids[i])
      expect_identical(report$data$availability, "exact")
      expect_length(report$data$requests, 1L)
      entry <- report$data$requests[[1L]]
      link <- crosswalk[[i]]
      member <- seal$members[[i]]
      order <- source$pairs$presented_order[[i]]
      expect_identical(entry$batch_choice$original_order, list("001", "002"))
      expect_identical(entry$batch_choice$presented_order, as.list(order))
      expect_identical(entry$choice_alias_map$winner_id, stats::setNames(order, c("essay_01", "essay_02")))
      expect_identical(entry$tasks[[1L]]$pair_uid, link$pair_uid)
      expect_identical(entry$tasks[[1L]]$task_id, link$task_id)
      fields <- c("request_uid", "attempt_id", "dependency_sha256", "membership_sha256")
      expect_identical(entry[fields], member[fields])
      expect_identical(charToRaw(enc2utf8(entry$prompt_text)), charToRaw(p1b_artifact(directory, member$prompt)))
      expect_identical(charToRaw(enc2utf8(entry$payload_text)), charToRaw(p1b_artifact(directory, member$payload)))
      row <- charToRaw(enc2utf8(paste0(rows[i], "\n")))
      expect_identical(entry$batch_member, list(shard_id = link$shard_id, member_key = link$member_key,
        position = i - 1L, row_sha256 = p1b_sha(row), row_bytes = length(row)))
      expect_identical(jsonlite::parse_json(rows[i]), list(key = link$member_key, request = entry$body))
      expect_length(entry$body$contents, 1L)
      expect_identical(entry$body$contents[[1L]]$role, "user")
      expect_identical(entry$body$contents[[1L]]$parts, list(list(text = entry$prompt_text)))
      positions <- vapply(source$text[match(order, c("001", "002"))],
                         function(essay) regexpr(essay, entry$prompt_text, fixed = TRUE)[[1L]], integer(1L))
      expect_true(all(positions > 0L))
      expect_lt(positions[1L], positions[2L])
      expected <- list(candidateCount = 1L, responseMimeType = "application/json",
        responseJsonSchema = list(type = "object", properties = list(
          winner_id = list(type = "string", enum = list("essay_01", "essay_02"))),
          required = list("winner_id"), additionalProperties = FALSE, propertyOrdering = list("winner_id")))
      if (configured) {
        expected$maxOutputTokens <- 113L
        expected$thinkingConfig <- list(thinkingLevel = "MINIMAL")
      }
      actual <- entry$body$generationConfig
      expect_setequal(names(actual), names(expected))
      expect_identical(actual[names(expected)], expected)
    }

    wire <- pairwiseLLM:::pairwise_spec_wire(spec)
    read_preview <- function(data) pairwiseLLM:::read_pairwise_prepared_preview(
      data, wire, ids[1L], function() pairwiseLLM:::pairwise_backend_protocol_error("templates preview", 0L)
    )
    wrong_occurrence <- previews[[2L]]$data
    expect_error(read_preview(wrong_occurrence), class = "pairwisellm_invalid_backend_control")
    wrong_prompt <- previews[[1L]]$data
    wrong_prompt$requests[[1L]]$prompt_text <- paste0(wrong_prompt$requests[[1L]]$prompt_text, "x")
    expect_error(read_preview(wrong_prompt), class = "pairwisellm_invalid_backend_control")

    unsupported <- spec
    unsupported$generation <- pairwise_generation(temperature = 0.3)
    error <- expect_error(preview_pairwise(unsupported, ids[1L], prepared = TRUE),
                          class = "pairwisellm_backend_command_error")
    expect_identical(error$category, "validation")
  }
})

test_that("installed older backend fails closed for Gemini prepared preview", {
  older <- Sys.getenv("PAIRWISELLM_TEST_GEMINI_BATCH_PREVIEW_OLDER")
  skip_if(!nzchar(older), "Install the older JudgmentLLM backend for the unsupported-route check.")
  folder <- withr::local_tempdir()
  source <- p1b_sources(folder, text = c("A clock marks the tide.", "The bridge crosses a narrow inlet."))
  spec <- p1b_spec(folder, source, "gemini", "models.generate_content", "gemini-3.5-flash-lite",
    execution = pairwise_execution(mode = "batch_native"),
    prompt = pairwise_prompt(structured_output = "native",
      native_mechanism = "gemini.generate_content.response_json_schema"))
  expect_identical(pairwisellm_backend(older)$version, "0.1.0a3")
  for (capture in c("full", "minimal")) {
    spec$capture <- capture
    error <- expect_error(preview_pairwise(spec, source$pairs$pair_uid[1L], older, prepared = TRUE),
                          class = "pairwisellm_backend_command_error")
    expect_identical(error$category, "unsupported_capability")
  }
  expect_identical(sort(list.files(folder)), c("pair data.jsonl", "sample data.jsonl"))
})

test_that("installed synthetic V4 preview matches public prepared Decisions commitments", {
  executable <- p1b_console()
  folder <- withr::local_tempdir()
  source <- p1b_sources(folder)
  template_path <- file.path(folder, "question.txt")
  write_pairwise_template(pairwise_template("{{ criterion }}\n{{ output_instructions }}"), template_path)
  spec <- p1b_spec(folder, source, "mock", "synthetic", "offline-decisions", schema_version = 4L,
    prompt = pairwise_prompt(file = template_path, output_instructions = "Choose one. Caf\u00e9."))
  views <- lapply(source$pairs$pair_uid, function(id) preview_pairwise(spec, id, executable))
  inline <- spec
  inline$prompt <- pairwise_prompt(template = read_pairwise_template(template_path),
                                   output_instructions = spec$prompt$output_instructions)
  simple <- preview_pairwise(inline, "00001", executable)
  inline$prompt$template$advanced <- TRUE
  advanced <- preview_pairwise(inline, "00001", executable)
  expect_identical(simple$template_sha256, advanced$template_sha256)
  expect_identical(simple$data, advanced$data)
  expect_false(identical(simple$configuration_sha256, advanced$configuration_sha256))
  config <- file.path(folder, "mock.json")
  write_pairwise_spec(spec, config)
  store <- file.path(folder, "mock-only-store")
  # The public wheel exposes Decisions preparation through the synthetic run.
  # Its local provenance is readable once the requests are prepared, even if
  # the mock scheduler has yet to finish.
  result <- tryCatch(pairwiseLLM:::run_backend_process(executable,
    c("run", paste0("--config=", config), paste0("--store=", store), "--json"), timeout = 10),
    pairwisellm_backend_timeout = function(e) NULL)
  if (!is.null(result)) expect_true(result$status %in% c(0L, 3L))
  listing <- p1b_cli(executable, c("runs", "list", paste0("--store=", store)), "runs list")
  expect_length(listing$data$runs, 1L)
  run <- listing$data$runs[[1L]]
  manifest <- jsonlite::read_json(run$artifacts$manifest)
  expect_identical(manifest$run_spec_version, 4L)
  expect_identical(manifest$question_renderer_version, 2L)
  audit <- p1b_cli(executable, c("results", "provenance", paste0("--run=", run$run_id),
    paste0("--store=", store)), "results provenance")
  questions <- p1b_audit_rows(run$artifacts$run_directory, audit, "questions.jsonl")
  physical <- p1b_audit_rows(run$artifacts$run_directory, audit, "physical.jsonl")
  expect_length(questions, 2L)
  expect_length(physical, 2L)
  for (i in seq_along(views)) {
    view <- views[[i]]$data
    question <- Filter(function(x) identical(x$question$pair$pair_uid, views[[i]]$pair_uid), questions)
    expect_length(question, 1L)
    question <- question[[1L]]
    request <- Filter(function(x) identical(x$identity, question$identity), physical)
    expect_length(request, 1L)
    request <- request[[1L]]
    expect_identical(question$source_record_id, source$pairs$pair_uid[i])
    expect_identical(question$question$pair$original_order, list("001", "002"))
    expect_identical(question$question$pair$presented_order, as.list(source$pairs$presented_order[[i]]))
    expect_identical(question$question$kind, "choice")
    expect_identical(question$question$key, view$questions[[1]]$key)
    expect_identical(question$question$task_id, view$questions[[1]]$task_id)
    expect_identical(question$question$trait_id, view$questions[[1]]$trait_id)
    expect_identical(question$question$question_sha256, p1b_sha(charToRaw(view$questions[[1]]$instructions)))
    expect_identical(question$shared_input_sha256, p1b_sha(charToRaw(view$shared_input)))
    expect_identical(request$shared_input_sha256, question$shared_input_sha256)
    expect_identical(request$prompt_sha256, p1b_sha(charToRaw(view$text)))
    expect_null(request$provider_remote_id)
  }
})
test_that("storage advisories summarize available capacity in decimal units", {
  estimate <- list(storage_estimate_version = 1L, forecast_shortage = TRUE,
                   estimated_peak_additional_bytes = 1.5e9, available_bytes = 2.5e8)
  expect_message(pairwiseLLM:::pairwise_storage_advisory(estimate),
                 "1.50 GB with 250.00 MB available", fixed = TRUE)
  estimate$forecast_shortage <- FALSE
  expect_no_message(pairwiseLLM:::pairwise_storage_advisory(estimate))
})
test_that("saved Pairwise previews keep valid IDs outside the combined bounds", {
  reference <- list(source_manifest_sha256 = strrep("a", 64))
  commands <- list()
  deadlines <- list()
  reply <- NULL
  local_mocked_bindings(
    pairwise_verify_native_batch_reference = function(...) reference,
    read_backend_pin = function(...) list(),
    pairwise_is_study_batch = function(...) TRUE,
    pairwise_study_batch_backend = function(...) list(backend = list(executable = "fixture", managed = list())),
    judgment_has_inspection_protocol = function(...) TRUE,
    pairwise_native_batch_args = function(...) character(),
    pairwise_verify_batch_preview_report = function(report, ref, uid) {
      expect_identical(report$pair_uid, uid)
      report
    },
    parse_backend_control = function(...) reply,
    run_backend_process = function(executable, args, ..., execution_deadline) {
      commands[[length(commands) + 1L]] <<- args
      deadlines[[length(deadlines) + 1L]] <<- execution_deadline
      combined <- grep("^--selectors-json=", args, value = TRUE)
      data <- if (length(combined)) {
        selection <- jsonlite::fromJSON(sub("^--selectors-json=", "", combined), simplifyVector = FALSE)
        list(prepared_preview_selection_version = 1L, reports = selection$selectors)
      } else list(pair_uid = sub("^--pair-uid=", "", grep("^--pair-uid=", args, value = TRUE)))
      reply <<- list(status = "ok", data = data)
      list(status = 0L, stdout = "")
    }
  )
  preview <- function(ids) {
    commands <<- list()
    deadlines <<- list()
    result <- preview_pairwise(reference, ids, prepared = TRUE)
    expect_identical(unname(vapply(result, function(item) item$data$pair_uid, "")), ids)
    expect_true(all(vapply(deadlines, identical, FALSE, deadlines[[1L]])))
    commands
  }
  combined <- preview(c("first", "again", "first"))
  expect_length(combined, 1L)
  expect_true(any(startsWith(combined[[1L]], "--selectors-json=")))
  long <- preview(c(strrep("x", 257L), "again"))
  expect_length(long, 2L)
  expect_true(all(vapply(long, function(args) any(startsWith(args, "--pair-uid=")), FALSE)))
  wide <- preview(rep(strrep(intToUtf8(0x1F642), 256L), 16L))
  expect_length(wide, 16L)
  expect_true(all(vapply(wide, function(args) any(startsWith(args, "--pair-uid=")), FALSE)))
})
