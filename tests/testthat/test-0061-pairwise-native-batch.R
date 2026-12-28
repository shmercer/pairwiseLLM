p4_store_snapshot <- function(store) {
  paths <- list.files(pairwiseLLM:::pairwise_os_path(store), all.files = TRUE,
                      recursive = TRUE, full.names = TRUE)
  vapply(paths[!endsWith(paths, "-shm")], p2_manifest_sha, "")
}

p4_fresh_status <- function(receipt, executable) {
  output <- tempfile("fresh-status-", tmpdir = dirname(receipt))
  process <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
    paste0("args <- commandArgs(TRUE); library(pairwiseLLM); ",
           "original <- readRDS(args[1L]); ",
           "status <- tryCatch(pairwise_batch_status(original$reference, args[2L]), error = identity); ",
           "saveRDS(status, args[3L])"),
    receipt, executable, output),
    env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    error_on_status = FALSE, timeout = 30000L)
  expect_identical(process$status, 0L, info = process$stderr)
  readRDS(output)
}

p4_gemini_members <- function(imported, links, model) {
  manifest <- imported$provenance$manifest
  expect_identical(manifest$schema_version, 4L)
  expect_identical(manifest$cut$operation_count, 0L)
  expect_identical(manifest$cut$member_receipt_count, 0L)
  expect_identical(nrow(imported$audit$results), 0L)
  expect_length(imported$audit$members, 39L)
  expect_length(imported$audit$jobs, 3L)
  run_directory <- dirname(dirname(dirname(imported$provenance$manifest_path)))
  keys <- vapply(links, `[[`, "", "member_key")
  wire <- list()
  for (job in imported$audit$jobs) {
    expect_null(job$remote_id)
    expect_null(job$submission_id)
    shard <- job$preparation
    expect_identical(shard$context$protocol, "gemini-developer-batch-execution-v1")
    expect_identical(shard$context$endpoint, "models.generate_content")
    expect_identical(shard$context$model, model)
    input <- shard$input
    path <- file.path(run_directory, input$relative_path)
    expect_identical(input$media_type, "application/x-ndjson")
    expect_identical(p2_manifest_sha(path), input$sha256)
    expect_equal(file.size(pairwiseLLM:::pairwise_os_path(path)), input$byte_length)
    rows <- lapply(readLines(pairwiseLLM:::pairwise_os_path(path), encoding = "UTF-8"), jsonlite::parse_json)
    expect_length(rows, shard$member_count)
    expect_setequal(vapply(rows, `[[`, "", "key"),
                    keys[vapply(links, `[[`, "", "shard_id") == shard$shard_id])
    wire <- c(wire, rows)
  }
  shard_sizes <- lengths(split(keys, vapply(links, `[[`, "", "shard_id")))
  expect_identical(sort(unname(shard_sizes)), c(7L, 16L, 16L))
  expect_length(wire, 39L)
  index <- match(vapply(wire, `[[`, "", "key"), keys)
  expect_identical(sort(index), seq_len(39L))
  prompts <- character(39L)
  for (i in seq_along(wire)) {
    row <- wire[[i]]
    expect_named(row, c("key", "request"), ignore.order = TRUE)
    request <- row$request
    expect_named(request, c("contents", "generationConfig"), ignore.order = TRUE)
    config <- request$generationConfig
    expect_named(config, c("candidateCount", "maxOutputTokens", "responseMimeType", "responseJsonSchema"),
                 ignore.order = TRUE)
    expect_identical(config$candidateCount, 1L)
    expect_identical(config$maxOutputTokens, 2048L)
    expect_identical(config$responseMimeType, "application/json")
    expect_identical(config$responseJsonSchema, list(type = "object",
      properties = list(winner_id = list(type = "string", enum = list("essay_01", "essay_02"))),
      required = list("winner_id"), additionalProperties = FALSE, propertyOrdering = list("winner_id")))
    expect_length(request$contents, 1L)
    content <- request$contents[[1L]]
    expect_named(content, c("parts", "role"), ignore.order = TRUE)
    expect_identical(content$role, "user")
    expect_length(content$parts, 1L)
    expect_named(content$parts[[1L]], "text")
    prompts[index[i]] <- content$parts[[1L]]$text
  }
  prompts
}

test_that("Gemini reopens the native winner-only preparation and reconciles all 13 criteria", {
  executable <- p2_console()
  for (model in c("gemini-3.5-flash-lite", "gemini-3.8-flash")) {
    folder <- withr::local_tempdir(pattern = "Gemini study ; ")
    study <- p4_study_spec(folder, model)
    pairs <- study$pairs
    expect_length(unique(pairs$trait_id), 13L)
    store <- file.path(folder, "private store")
    prepared <- prepare_pairwise_batch(study$spec, pairs, "0001", store, executable)
    ref <- prepared$reference
    links <- prepared$crosswalk
    expect_identical(ref$kind, "pairwise_gemini_developer_batch")
    expect_identical(ref$run_id, "0001")
    expect_identical(ref$store, pairwiseLLM:::pairwise_base_dir(store))
    expect_identical(ref$schedule_sha256, p2_manifest_sha(study$spec$pairs))
    expect_identical(prepared$data$batch$accepted_jobs, 0L)
    expect_identical(prepared$data$batch$missing_members, 39L)
    expect_identical(vapply(links, `[[`, "", "pair_uid"), pairs$pair_uid)
    expect_identical(vapply(links, `[[`, "", "pair_id"), pairs$pair_id)
    expect_identical(vapply(links, `[[`, "", "trait_id"), pairs$trait_id)
    expect_identical(lapply(links, function(x) unlist(x$original_order)), rep(list(c("001", "002")), 39L))
    expect_identical(lapply(links, function(x) unlist(x$presented_order)), pairs$presented_order)
    expect_identical(vapply(links, `[[`, 0L, "attempt_number"), rep(1L, 39L))
    for (field in c("task_id", "request_uid", "attempt_id", "member_key")) {
      expect_length(unique(vapply(links, `[[`, "", field)), 39L)
    }

    receipt <- file.path(folder, "original.rds")
    saveRDS(list(pairs = pairs, reference = ref), receipt)
    expect_identical(unlink(study$paths), 0L)
    expect_false(any(file.exists(study$paths)))
    before <- p4_store_snapshot(store)
    if (nzchar(system.file("tests", package = "pairwiseLLM")) &&
        !isTRUE(getOption("pkgload.test"))) {
      expect_identical(p4_fresh_status(receipt, executable), prepared)
    }
    original <- readRDS(receipt)
    expect_identical(pairwise_batch_status(original$reference, executable), prepared)
    expect_identical(p4_store_snapshot(store), before)
    for (command in list("submit", c("status", "--refresh"), "collect", "resume", "cancel")) {
      result <- pairwiseLLM:::run_backend_process(executable,
        c("batch", command, paste0("--run=", ref$run_id), paste0("--store=", ref$store), "--json"))
      expect_identical(result$status, 2L)
      envelope <- pairwiseLLM:::parse_backend_control(result$stdout, paste("batch", command[[1L]]))
      expect_identical(envelope$error$category, "unsupported_capability")
    }
    expect_identical(p4_store_snapshot(store), before)
    imported <- import_pairwise_batch_results(original$pairs, ref$run_id, ref$store,
                                               ref$source_manifest_sha256, executable)
    expect_identical(imported$crosswalk, links)
    expect_identical(imported$scientific[names(pairs)], tibble::as_tibble(pairs))
    expect_identical(imported$scientific$status, rep("missing", 39L))
    expect_true(all(is.na(imported$scientific[c("winner_id", "p_left", "p_right", "confidence")])))
    expect_equal(nrow(build_bt_data(imported$model)), 0)
    expect_identical(imported$provenance$manifest$cut$result_high_water_mark, 0L)

    prompts <- p4_gemini_members(imported, links, model)
    for (i in seq_along(prompts)) {
      prompt <- prompts[i]
      expect_match(prompt, paste0("Criterion ID: `", pairs$trait_id[i], "`"), fixed = TRUE)
      essays <- c("First synthetic essay", "Second synthetic essay")
      if (pairs$is_reversal[i]) essays <- rev(essays)
      expect_match(prompt, paste0("essay_01:\n", essays[1L]), fixed = TRUE)
      expect_match(prompt, paste0("essay_02:\n", essays[2L]), fixed = TRUE)
    }
    expect_identical(prompts[seq(1L, 39L, 3L)], prompts[seq(3L, 39L, 3L)])
    expect_length(unique(prompts), 26L)

    altered <- pairs
    altered$repetition_index[3L] <- 2L
    expect_error(import_pairwise_batch_results(altered, ref$run_id, ref$store,
                                               ref$source_manifest_sha256, executable),
                 "preparation schedule commitment", class = "pairwisellm_unverified_batch_import")
  }
})

test_that("the pinned console seals each #39 criterion and prepares each presentation once", {
  executable <- p2_console()
  run_process <- pairwiseLLM:::run_backend_process
  commands <- character()
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    commands <<- c(commands, paste(head(args, 2L), collapse = " "))
    run_process(executable, args, ...)
  }, .package = "pairwiseLLM")

  for (model in c("gpt-6-luna", "gpt-6.1-terra", "claude-haiku-5-5", "claude-sonnet-5-5")) {
    folder <- withr::local_tempdir(pattern = "native study ; ")
    study <- p4_study_spec(folder, model)
    anthropic <- study$spec$provider == "anthropic"
    pairs <- study$pairs
    run_id <- "0001"
    store <- file.path(folder, "private store")
    views <- lapply(pairs$pair_uid[1:2], function(id) preview_pairwise(study$spec, id, executable)$data)
    commands <- character()
    prepared <- prepare_pairwise_batch(study$spec, pairs, run_id, store, executable)
    expect_identical(commands, c("installed-identity --json", "installed-identity --json", "--version",
                                 if (anthropic) "installed-identity --json",
                                 "batch prepare", "batch crosswalk"))
    ref <- prepared$reference
    links <- prepared$crosswalk
    expect_identical(ref$run_id, run_id)
    expect_identical(ref$store, pairwiseLLM:::pairwise_base_dir(store))
    expect_identical(ref$schedule_sha256, p2_manifest_sha(study$spec$pairs))
    expect_identical(prepared$data$batch$accepted_jobs, 0L)
    expect_identical(prepared$data$batch$missing_members, 39L)
    expect_identical(vapply(links, `[[`, "", "pair_uid"), pairs$pair_uid)
    expect_identical(vapply(links, `[[`, "", "trait_id"), pairs$trait_id)
    expect_identical(lapply(links, function(x) unlist(x$original_order)), rep(list(c("001", "002")), 39L))
    expect_identical(lapply(links, function(x) unlist(x$presented_order)), pairs$presented_order)
    expect_identical(vapply(links, `[[`, 0L, "attempt_number"), rep(1L, 39L))
    for (field in c("task_id", "request_uid", "attempt_id", "member_key")) {
      expect_length(unique(vapply(links, `[[`, "", field)), 39L)
    }

    before <- p4_store_snapshot(store)
    commands <- character()
    reopened <- prepare_pairwise_batch(study$spec, pairs, run_id, store, executable)
    expect_identical(reopened$reference, ref)
    expect_identical(reopened$crosswalk, links)
    expect_identical(reopened$data$batch$accepted_jobs, 0L)
    expect_identical(reopened$data$batch$unresolved_operations, 0L)
    expect_true(all(c("batch status", "batch crosswalk") %in% commands))
    expect_false(any(grepl("^batch (prepare|submit|resume|collect)$", commands)))
    commands <- character()
    edited <- study$spec
    edited$generation$max_output_tokens <- 4096L
    expect_error(prepare_pairwise_batch(edited, pairs, run_id, store, executable),
                 "choose a new location", class = "pairwisellm_invalid_spec")
    expect_identical(commands, "installed-identity --json")
    expect_identical(p4_store_snapshot(store), before)
    receipt <- file.path(folder, "original.rds")
    saveRDS(list(pairs = pairs, reference = ref), receipt)
    expect_true(all(unlink(study$paths) == 0L))
    expect_false(any(file.exists(study$paths)))
    before <- p4_store_snapshot(store)
    if (nzchar(system.file("tests", package = "pairwiseLLM")) &&
        !isTRUE(getOption("pkgload.test"))) {
      expect_identical(p4_fresh_status(receipt, executable), prepared)
    }
    original <- readRDS(receipt)
    ref <- original$reference
    commands <- character()
    status <- pairwise_batch_status(original$reference, executable)
    expect_identical(status$data$source_manifest_sha256, ref$source_manifest_sha256)
    expect_identical(status, prepared)
    expect_identical(commands, c("--version", "installed-identity --json", "--version",
                                 "batch status", "batch crosswalk"))
    expect_identical(p4_store_snapshot(store), before)

    imported <- import_pairwise_batch_results(original$pairs, ref$run_id, ref$store,
                                               ref$source_manifest_sha256, executable)
    expect_identical(imported$crosswalk, links)
    expect_identical(imported$scientific[names(pairs)], tibble::as_tibble(pairs))
    expect_identical(imported$scientific$status, rep("missing", 39L))
    expect_true(all(is.na(imported$scientific[c("winner_id", "p_left", "p_right", "confidence")])))
    expect_equal(nrow(build_bt_data(imported$model)), 0)
    expect_identical(imported$provenance$manifest$cut$result_high_water_mark, 0L)
    expect_null(imported$audit$jobs[[1L]]$remote_id)
    expect_null(imported$audit$jobs[[1L]]$submission_id)
    expect_length(imported$audit$jobs, 1L)

    # The public jobs companion points at the retained Batch input.
    job <- imported$audit$jobs[[1L]]$preparation
    input <- job$input
    run_directory <- dirname(dirname(dirname(imported$provenance$manifest_path)))
    path <- file.path(run_directory, input$relative_path)
    expect_identical(p2_manifest_sha(path), input$sha256)
    expect_equal(file.size(pairwiseLLM:::pairwise_os_path(path)), input$byte_length)
    if (anthropic) {
      expect_identical(ref$kind, "pairwise_anthropic_messages_batch")
      expect_identical(job$context$protocol, "anthropic-native-batch-v1")
      expect_identical(input$media_type, "application/json")
      document <- jsonlite::read_json(pairwiseLLM:::pairwise_os_path(path))
      expect_named(document, "requests")
      wire <- document$requests
    } else {
      wire <- lapply(readLines(pairwiseLLM:::pairwise_os_path(path), encoding = "UTF-8"), jsonlite::parse_json)
    }
    expect_length(wire, 39L)
    index <- match(vapply(wire, `[[`, "", "custom_id"), vapply(links, `[[`, "", "member_key"))
    expect_identical(sort(index), seq_len(39L))
    prompts <- character(39L)
    for (i in seq_along(wire)) {
      row <- wire[[i]]
      if (anthropic) {
        expect_named(row, c("custom_id", "params"))
        body <- row$params
        expect_named(body, c("max_tokens", "messages", "model", "output_config", "service_tier", "stream"),
                     ignore.order = TRUE)
        expect_identical(body$max_tokens, 2048L)
        expect_identical(body$service_tier, "standard_only")
        expect_false(body$stream)
        expect_length(body$messages, 1L)
        expect_named(body$messages[[1L]], c("role", "content"), ignore.order = TRUE)
        expect_identical(body$messages[[1L]]$role, "user")
        expect_named(body$output_config, "format")
        schema <- body$output_config$format
        expect_named(schema, c("type", "schema"), ignore.order = TRUE)
        expect_identical(schema$schema$type, "object")
        expect_identical(schema$schema$properties$winner_id$type, "string")
        prompt <- body$messages[[1L]]$content
      } else {
        body <- row$body
        schema <- body$text$format
        expect_identical(row$method, "POST")
        expect_identical(row$url, "/v1/responses")
        expect_identical(body$max_output_tokens, 2048L)
        expect_false(any(c("temperature", "top_p", "reasoning") %in% names(body)))
        expect_identical(body$service_tier, "default")
        expect_identical(body$prompt_cache_options, list(mode = "explicit"))
        expect_true(schema$strict)
        prompt <- body$input[[1L]]$content[[1L]]$text
      }
      expect_identical(body$model, model)
      expect_identical(schema$type, "json_schema")
      expect_identical(schema$schema$required, list("winner_id"))
      expect_identical(names(schema$schema$properties), "winner_id")
      expect_false(schema$schema$additionalProperties)
      expect_identical(schema$schema$properties$winner_id$enum, list("essay_01", "essay_02"))
      expect_match(prompt, paste0("Criterion ID: `", pairs$trait_id[index[i]], "`"), fixed = TRUE)
      first <- regexpr("First synthetic essay", prompt, fixed = TRUE)
      second <- regexpr("Second synthetic essay", prompt, fixed = TRUE)
      expect_true(first > 0L && second > 0L)
      expect_identical(first > second, pairs$is_reversal[index[i]])
      prompts[index[i]] <- prompt
    }
    expect_identical(prompts[seq(1L, 39L, 3L)], prompts[seq(3L, 39L, 3L)])
    expect_length(unique(prompts), 26L)
    for (i in seq_along(views)) {
      expect_identical(views[[i]]$text, prompts[i])
      commitment <- views[[i]]$output_commitment
      expect_identical(commitment$selection$kind, "qualification_probe")
      expect_identical(commitment$selection$native_support, "unknown")
      fragment <- commitment$projection$format_fragment_text
      member <- wire[[match(i, index)]]
      format <- if (anthropic) list(output_config = member$params$output_config) else list(text = member$body$text)
      expect_identical(jsonlite::parse_json(fragment), format)
    }

    changed <- pairs
    changed$repetition_index[3L] <- 2L
    expect_error(import_pairwise_batch_results(changed, ref$run_id, ref$store,
                                               ref$source_manifest_sha256, executable),
                 "preparation schedule commitment", class = "pairwisellm_unverified_batch_import")
  }
})

test_that("Batch status rejects missing, malformed or different response seals", {
  pin <- pairwiseLLM:::read_backend_pin()
  pins <- list(pairwise_openai_responses_batch = pin$previous_backends$openai_preparation,
               pairwise_anthropic_messages_batch = pin$previous_backends$anthropic_preparation,
               pairwise_gemini_developer_batch = pin$backend)
  commands <- character()
  response <- NULL
  local_mocked_bindings(
    pairwisellm_backend = function(executable) list(executable = "stub"),
    run_backend_process = function(executable, args, ...) {
      commands <<- c(commands, paste(head(args, 2L), collapse = " "))
      list(status = 0L, stdout = pairwiseLLM:::pairwise_encode_json(response))
    },
    pairwise_batch_source_manifest = function(...) stop("Status seal must be checked before artifact reads."),
    .package = "pairwiseLLM"
  )
  seal <- strrep("a", 64L)
  unverified <- list(list(source_manifest_sha256_other = seal),
                     list(source_manifest_sha256 = NULL),
                     list(source_manifest_sha256 = "invalid"),
                     list(source_manifest_sha256 = list(seal)),
                     list(source_manifest_sha256 = strrep("b", 64L)))
  for (kind in names(pins)) {
    store <- pairwiseLLM:::pairwise_base_dir(withr::local_tempdir())
    ref <- list(kind = kind, schema_version = 1L, backend = pins[[kind]],
                run_id = "001", store = store, source_manifest_sha256 = seal,
                schedule_sha256 = strrep("c", 64L), crosswalk_sha256 = strrep("d", 64L))
    writeLines(pairwiseLLM:::pairwise_encode_json(ref), file.path(store, "pairwise-batch.json"),
               useBytes = TRUE)
    directory <- paste0(store, "/runs/", strrep("e", 64L))
    response <- list(schema_version = 1L, command = "batch status", status = "ok",
                     run_id = ref$run_id, run_status = "submitted",
                     artifacts = list(store = store, run_directory = directory,
                                      manifest = paste0(directory, "/manifest.json")),
                     data = NULL, error = NULL)
    batch <- list(schema_version = 1L, jobs = 1L, accepted_jobs = 0L,
                  missing_members = 1L, unresolved_operations = 0L, conflicts = 0L)
    for (fields in unverified) {
      response$data <- c(list(outcome = "ok", batch = batch), fields)
      commands <- character()
      expect_error(pairwise_batch_status(ref), "preparation seal in the status response",
                   class = "pairwisellm_unverified_native_batch")
      expect_identical(commands, "batch status")
    }
  }
})

test_that("strict Anthropic Batch capabilities are rejected before claiming the store", {
  executable <- p2_console()
  folder <- withr::local_tempdir()
  study <- p4_study_spec(folder, "claude-haiku-5-5")
  store <- file.path(folder, "private store")
  spec <- study$spec
  spec$strict_capabilities <- TRUE

  expect_error(prepare_pairwise_batch(spec, study$pairs, "001", store, executable),
               "strict_capabilities", class = "pairwisellm_invalid_spec")
  expect_false(file.exists(store))

  spec$strict_capabilities <- FALSE
  prepared <- prepare_pairwise_batch(spec, study$pairs, "001", store, executable)
  expect_true(file.exists(file.path(store, "pairwise-batch.json")))
  expect_identical(prepared$reference$store, pairwiseLLM:::pairwise_base_dir(store))
  expect_identical(prepared$data$batch$accepted_jobs, 0L)
  expect_identical(vapply(prepared$crosswalk, `[[`, "", "pair_uid"), study$pairs$pair_uid)
})

test_that("native Batch rejects unsupported routes and preserves the sealed local run", {
  executable <- p2_console()
  folder <- withr::local_tempdir()
  study <- p4_study_spec(folder)
  study$spec$capture <- "minimal"
  pairs <- study$pairs
  spec <- study$spec
  store <- file.path(folder, "test store")
  variant <- function(expr, original = spec) {
    structure(eval(substitute(within(unclass(original), expr))), class = "pairwise_spec")
  }
  changed <- list(
    variant(provider <- "anthropic"), variant(provider <- "gemini"),
    variant(provider <- "together"), variant(endpoint <- "chat.completions"),
    variant(model <- "gpt-6-luna-unknown"),
    variant(execution$mode <- "live"), variant(execution$mode <- "bulk_live"),
    variant(prompt$structured_output <- "text"), variant(prompt$structured_output <- "auto"),
    variant(allow_ties <- TRUE), variant(execution$explanations <- TRUE),
    variant(execution$cache_policy <- "auto"), variant(execution$tier <- "flex"),
    variant(generation$temperature <- 0), variant(generation$reasoning <- list(effort = "low"))
  )
  decisions <- pairwise_spec("openai", "decisions", "gpt-6-luna", spec$input,
    spec$criteria, spec$pairs, schema_version = 4L, execution = pairwise_execution(mode = "live"))
  for (other in c(changed, list(decisions))) {
    expect_error(prepare_pairwise_batch(other, pairs, "001", store, executable),
                 class = "pairwisellm_invalid_spec")
    expect_false(dir.exists(store))
  }
  haiku <- p4_study_spec(withr::local_tempdir(), "claude-haiku-5-5")$spec
  for (other in list(variant(endpoint <- "responses", haiku), variant(model <- "claude-haiku-5", haiku),
                     variant(model <- "gpt-6-luna", haiku), variant(account_scope <- "scope", haiku),
                     variant(prompt$native_mechanism <- "openai.responses.text.format", haiku))) {
    expect_error(prepare_pairwise_batch(other, pairs, "001", store, executable),
                 class = "pairwisellm_invalid_spec")
    expect_false(dir.exists(store))
  }
  gemini <- p4_study_spec(withr::local_tempdir(), "gemini-3.5-flash-lite")$spec
  for (other in list(variant(provider <- "vertex", gemini),
                     variant(model <- "gemini-3.5-flash-lite-preview", gemini),
                     variant(endpoint <- "generate_content", gemini),
                     variant(prompt$native_mechanism <- "gemini.generate_content.response_schema", gemini),
                     variant(prompt$structured_output <- "auto", gemini),
                     variant(prompt$structured_output <- "text", gemini),
                     variant(execution$explanations <- TRUE, gemini), variant(allow_ties <- TRUE, gemini),
                     variant(strict_capabilities <- TRUE, gemini), variant(account_scope <- "scope", gemini),
                     variant(execution$concurrency <- 5L, gemini))) {
    expect_error(prepare_pairwise_batch(other, pairs, "001", store, executable),
                 class = "pairwisellm_invalid_spec")
    expect_false(dir.exists(store))
  }
  altered <- pairs
  altered$presented_order[[2L]] <- altered$presented_order[[1L]]
  expect_error(prepare_pairwise_batch(spec, altered, "001", store, executable),
               "exact schedule", class = "pairwisellm_invalid_spec")
  expect_false(dir.exists(store))

  ref <- prepare_pairwise_batch(spec, pairs, "001", store, executable)$reference
  before <- p4_store_snapshot(store)
  for (command in list("submit", c("status", "--refresh"), "collect", "resume", "cancel")) {
    response <- pairwiseLLM:::run_backend_process(executable,
      c("batch", command, "--run=001", paste0("--store=", ref$store), "--json"))
    expect_identical(response$status, 2L)
    envelope <- pairwiseLLM:::parse_backend_control(response$stdout, paste("batch", command[[1L]]))
    expect_identical(envelope$error$category, "unsupported_capability")
  }
  expect_identical(p4_store_snapshot(store), before)

  ref_path <- file.path(store, "pairwise-batch.json")
  write_ref <- function(value) {
    writeLines(pairwiseLLM:::pairwise_encode_json(value), ref_path, useBytes = TRUE)
  }
  for (field in c("source_manifest_sha256", "schedule_sha256", "crosswalk_sha256")) {
    altered <- ref
    altered[[field]] <- strrep("a", 64L)
    write_ref(altered)
    expect_error(pairwise_batch_status(ref, executable), "original preparation reference")
    expect_error(pairwise_batch_status(altered, executable), "preparation seal in the status response|sealed schedule")
  }
  altered <- ref
  altered$run_id <- "unknown"
  write_ref(altered)
  expect_error(pairwise_batch_status(ref, executable), "original preparation reference")
  missing <- expect_error(pairwise_batch_status(altered, executable), class = "pairwisellm_backend_command_error")
  expect_identical(missing$category, "not_found")
  write_ref(ref)

  run_process <- pairwiseLLM:::run_backend_process
  local_mocked_bindings(run_backend_process = function(executable, args, ...) {
    response <- run_process(executable, args, ...)
    if (identical(head(args, 2L), c("batch", "crosswalk"))) {
      payload <- jsonlite::parse_json(response$stdout)
      expect_true("--file" %in% args)
      payload$data$file$byte_length <- payload$data$file$byte_length + 1L
      response$stdout <- pairwiseLLM:::pairwise_encode_json(payload)
    }
    response
  }, .package = "pairwiseLLM")
  expect_error(pairwise_batch_status(ref, executable), "sealed schedule and crosswalk",
               class = "pairwisellm_unverified_native_batch")
  expect_error(import_pairwise_batch_results(pairs, "001", store, ref$source_manifest_sha256, executable),
               "sealed schedule and crosswalk", class = "pairwisellm_unverified_batch_import")
})

test_that("paged crosswalk encoding preserves the original reference digest", {
  fields <- pairwiseLLM:::pairwise_batch_crosswalk_fields
  rows <- lapply(257:1, function(i) {
    stats::setNames(list(sprintf("%03d", i), "001", "café", list("A", "B"),
                        list("B", "A"), "task", "request", "attempt", 1L,
                        "shard", "member"), fields)
  })
  rows[[1L]] <- rev(rows[[1L]])
  retry <- rows[[2L]]
  retry$attempt_number <- 2L
  sorted <- rev(rows)
  schedule_sha <- strrep("a", 64L)
  manifest <- list(batch_member_count = length(rows), batch_shard_count = 1L,
                   sources = list(list(role = "pair", raw_sha256 = schedule_sha,
                                       record_count = length(rows))))
  crosswalk <- list(rows = c(rows, list(retry)), presentation_version = 2L)
  expected <- paste0(openssl::sha256(charToRaw(pairwiseLLM:::pairwise_encode_json(sorted))))
  expect_identical(pairwiseLLM:::pairwise_native_batch_initial_sha(crosswalk, manifest, schedule_sha),
                   expected)
})

test_that("the retained reference rejects same-path replacements with the same schedule and run ID", {
  executable <- p2_console()
  for (models in list(c("gpt-6-luna", "gpt-6.1-terra"), c("claude-haiku-5-5", "claude-sonnet-5-5"),
                      c("gemini-3.5-flash-lite", "gemini-3.8-flash"))) {
    folder <- withr::local_tempdir()
    study <- p4_study_spec(folder, models[1L])
    if (study$spec$provider == "gemini") study$spec$capture <- "minimal"
    store <- file.path(folder, "store")
    original_store <- file.path(folder, "original-store")
    run_id <- "001"
    prepare <- function() prepare_pairwise_batch(study$spec, study$pairs, run_id, store, executable)
    prepared <- if (study$spec$provider %in% c("openai", "gemini")) {
      pin <- pairwiseLLM:::read_backend_pin()
      pin$backend <- if (study$spec$provider == "openai") pin$previous_backends$openai_preparation else
        pin$previous_backends$gemini_preparation
      with_mocked_bindings(prepare(), read_backend_pin = function() pin, .package = "pairwiseLLM")
    } else {
      prepare()
    }
    # The receipt digest must still match the pre-file, V1 inline algorithm.
    inline <- p2_cli(executable, c("batch", "crosswalk"), store)$data$rows
    uid <- vapply(inline, `[[`, "", "pair_uid")
    canonical <- lapply(inline[order(uid, method = "radix")], `[`,
                        pairwiseLLM:::pairwise_batch_crosswalk_fields)
    expect_identical(prepared$reference$crosswalk_sha256,
      paste0(openssl::sha256(charToRaw(pairwiseLLM:::pairwise_encode_json(canonical)))))
    receipt <- file.path(folder, "original.rds")
    saveRDS(list(pairs = study$pairs, reference = prepared$reference), receipt)
    if (study$spec$provider == "anthropic") {
      receipt_path <- file.path(store, "pairwise-batch.json")
      altered <- prepared$reference
      altered$kind <- "pairwise_openai_responses_batch"
      writeLines(pairwiseLLM:::pairwise_encode_json(altered), receipt_path, useBytes = TRUE)
      expect_error(pairwise_batch_status(altered, executable), "sealed native route and settings",
                   class = "pairwisellm_unverified_native_batch")
      writeLines(pairwiseLLM:::pairwise_encode_json(prepared$reference), receipt_path, useBytes = TRUE)
    }
    expect_true(file.rename(store, original_store))
    original <- readRDS(receipt)
    ref <- original$reference
    for (missing in list(ref$store, ref)) {
      expect_error(pairwise_batch_status(missing, executable), "original local directory",
                   class = "pairwisellm_unverified_native_batch")
    }

    for (model in models) {
      study$spec$model <- model
      replacement <- prepare_pairwise_batch(study$spec, study$pairs, run_id, store, executable)
      expect_identical(replacement$reference[c("store", "run_id", "schedule_sha256")],
                       ref[c("store", "run_id", "schedule_sha256")])
      expect_false(identical(replacement$reference$source_manifest_sha256, ref$source_manifest_sha256))
      expect_identical(pairwise_batch_status(replacement$reference, executable), replacement)
      expect_error(pairwise_batch_status(ref, executable), "original preparation reference",
                   class = "pairwisellm_unverified_native_batch")
      expect_error(import_pairwise_batch_results(original$pairs, ref$run_id, ref$store,
                                                 ref$source_manifest_sha256, executable),
                   "audit cut and preparation seal", class = "pairwisellm_unverified_batch_import")
      # Even a matching receipt in the replacement cannot authenticate its status.
      expect_true(file.copy(file.path(original_store, "pairwise-batch.json"),
                            file.path(store, "pairwise-batch.json"), overwrite = TRUE))
      expect_error(pairwise_batch_status(ref, executable), "preparation seal in the status response",
                   class = "pairwisellm_unverified_native_batch")
      if (model == models[2L] && nzchar(system.file("tests", package = "pairwiseLLM")) &&
          !isTRUE(getOption("pkgload.test"))) {
        expect_s3_class(p4_fresh_status(receipt, executable), "pairwisellm_unverified_native_batch")
      }
      expect_true(file.rename(store, file.path(folder, paste0("replacement-", model))))
    }

    expect_identical(unlink(study$paths), 0L)
    expect_true(file.rename(original_store, store))
    expect_identical(pairwise_batch_status(ref, executable), prepared)
    imported <- import_pairwise_batch_results(original$pairs, ref$run_id, ref$store,
                                               ref$source_manifest_sha256, executable)
    expect_identical(imported$crosswalk, prepared$crosswalk)
  }
})

test_that("native Batch references from the outgoing grouped Decisions pin reopen locally", {
  executable <- p2_console()
  previous <- Sys.getenv("PAIRWISELLM_TEST_PRE_PROOF_JUDGMENTLLM", executable)
  pin <- pairwiseLLM:::read_backend_pin()
  pin$backend <- pin$previous_backends$grouped_decisions_preparation
  for (model in c("gpt-6-luna", "claude-haiku-5-5", "gemini-3.5-flash-lite")) {
    folder <- withr::local_tempdir()
    study <- p4_study_spec(folder, model)
    store <- file.path(folder, "outgoing store")
    original <- with_mocked_bindings(
      prepare_pairwise_batch(study$spec, study$pairs, "001", store, previous),
      read_backend_pin = function() pin, .package = "pairwiseLLM")
    ref <- original$reference
    expect_identical(ref$backend, pin$backend)
    expect_identical(unlink(study$paths), 0L)
    before <- p4_store_snapshot(store)
    reopened <- pairwise_batch_status(ref, executable)
    expect_identical(reopened, original)
    expect_identical(reopened$data$batch$accepted_jobs, 0L)
    expect_identical(p4_store_snapshot(store), before)
    imported <- import_pairwise_batch_results(study$pairs, ref$run_id, ref$store,
                                               ref$source_manifest_sha256, executable)
    expect_identical(imported$crosswalk, original$crosswalk)
    expect_identical(imported$scientific$pair_uid, study$pairs$pair_uid)
    expect_equal(nrow(imported$model), 0L)
  }
})
