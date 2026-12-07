p2_schedule <- function(trait_id = "overall_writing_quality", n = 4L) {
  pairs <- data.frame(
    pair_id = "01", pair_uid = sprintf("%03d", 1:4),
    left_item_id = "001", right_item_id = "002", trait_id = trait_id,
    source_pair_uid = c(NA_character_, rep("001", 3L)),
    repetition_index = c(0L, 0L, 1L, 2L), is_reversal = c(FALSE, TRUE, FALSE, FALSE)
  )
  pairs$presented_order <- list(c("001", "002"), c("002", "001"),
                                c("001", "002"), c("001", "002"))
  pairs[seq_len(n), ]
}

p2_manifest_sha <- function(path) {
  con <- file(pairwiseLLM:::pairwise_os_path(path), "rb")
  on.exit(close(con))
  paste0(openssl::sha256(con))
}

p2_frozen_binary <- function() {
  tibble::tibble(object1 = c("001", "002", "001"),
                 object2 = c("002", "001", "002"), result = c(1, 0, 0))
}

p2_synthetic_mapping <- function() {
  pairs <- p2_schedule()
  schedule <- lapply(seq_len(nrow(pairs)), function(i) {
    pairwiseLLM:::pairwise_pair_wire(lapply(as.list(pairs), `[[`, i))
  })
  seal <- strrep("a", 64L)
  links <- lapply(seq_along(schedule), function(i) {
    c(schedule[[i]][c("pair_uid", "pair_id", "trait_id", "original_order", "presented_order")],
      list(task_id = paste0("task-", i), request_uid = paste0("request-", i),
           attempt_id = paste0("attempt-", i), attempt_number = 1L, shard_id = "shard-1",
           member_key = strrep(as.character(i), 64L)))
  })
  retry <- links[[3L]]
  retry[c("attempt_id", "attempt_number", "shard_id", "member_key")] <-
    list("attempt-5", 2L, "shard-2", strrep("5", 64L))
  links[[5L]] <- retry
  result <- function(i, status, winner = NULL) {
    link <- links[[i]]
    pair <- schedule[[match(link$pair_uid, pairs$pair_uid)]]
    c(pair, link[c("task_id", "request_uid", "attempt_id")],
      list(task_kind = "pairwise", run_id = "001", manifest_sha256 = seal, mode = "batch_native",
           status = status, winner_id = winner, tie = FALSE, allow_ties = FALSE))
  }
  rows <- list(result(1L, "complete", "001"), result(2L, "complete", "001"),
               result(3L, "refused"), result(5L, "complete", "002"))
  for (i in c(1L, 2L)) {
    rows[[i]][c("p_left", "p_right", "confidence", "probability_sum_tolerance")] <-
      list(.49, .51, .83, 1e-8)
  }
  unknown <- rows[[1L]]
  unknown$attempt_id <- "unknown"
  members <- lapply(c(as.list(1:3), list(integer(), 4L)), function(x) list(result_ids = as.list(x)))
  list(pairs = pairs, schedule = schedule, links = links, members = members,
       raw = c(rows[c(4, 2, 3, 1)], list(unknown)), run_id = "001", seal = seal, schema = 1L,
       conflicted = rep(FALSE, length(links)))
}

p2_console <- function() {
  executable <- Sys.getenv("PAIRWISELLM_TEST_JUDGMENTLLM")
  skip_if(!nzchar(executable), "Run the opt-in installed JudgmentLLM check.")
  executable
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

p4_study_spec <- function(folder, model = "gpt-6-luna") {
  src <- p2_study_sources(folder)
  # Keep disposable copies so status can be tested after removing every source.
  local_sources <- file.path(folder, basename(c(src$criteria, src$template)))
  stopifnot(all(file.copy(c(src$criteria, src$template), local_sources)))
  pairs <- do.call(rbind, lapply(seq_along(src$traits), function(i) {
    part <- p2_schedule(src$traits[i], 3L)
    part$pair_uid <- paste0(sprintf("%02d", i), "-", part$pair_uid)
    part$source_pair_uid[2:3] <- part$pair_uid[1L]
    part$reversal_group <- paste0("reversal-", i)
    part
  }))
  schedule <- file.path(folder, "pair data.jsonl")
  write_pairwise_pairs(pairs, schedule)
  route <- if (startsWith(model, "claude-")) {
    c("anthropic", "messages", "anthropic.messages.output_config.format")
  } else if (startsWith(model, "gemini-")) {
    c("gemini", "models.generate_content", "gemini.generate_content.response_json_schema")
  } else {
    c("openai", "responses", "openai.responses.text.format")
  }
  spec <- pairwise_spec(route[1L], route[2L], model, src$input, local_sources[1L], schedule,
    prompt = pairwise_prompt(file = local_sources[2L], structured_output = "native",
      native_mechanism = route[3L], output_order = "together"),
    generation = pairwise_generation(max_output_tokens = 2048L),
    execution = pairwise_execution(mode = "batch_native", cache_policy = "off",
      explanations = FALSE, grouping = "independent"),
    capture = "full", allow_ties = FALSE)
  list(spec = spec, pairs = pairs, paths = c(src$input, schedule, local_sources))
}

p2_cli <- function(executable, command, store, ..., status = 0L) {
  result <- pairwiseLLM:::run_backend_process(executable,
    c(command, paste0("--store=", store), "--run=001", ..., "--json"))
  expect_true(result$status %in% status, info = paste(command, collapse = " "))
  response <- pairwiseLLM:::parse_backend_control(result$stdout, paste(command, collapse = " "))
  expect_identical(response$run_id, "001")
  response
}

p2_research_fixture <- function(dir, empty = FALSE, edit = identity) {
  skip_if_not_installed("fs")
  input <- p2_synthetic_mapping()
  store <- file.path(dir, "local store")
  dir.create(store)
  # The CLI reports paths under the resolved store.
  reported_store <- normalizePath(store, winslash = "/", mustWork = TRUE)
  run_dir <- file.path(reported_store, "runs", strrep("a", 64L))
  dir.create(file.path(run_dir, "batch", "audits"), recursive = TRUE)
  pair_path <- file.path(dir, "pairs.jsonl")
  write_pairwise_pairs(input$pairs, pair_path)
  schedule_sha <- p2_manifest_sha(pair_path)
  prep <- file.path(run_dir, "manifest.json")
  pairwiseLLM:::write_pairwise_wire(list(kind = "executable_run_manifest", schema_version = 12L,
    run_id = input$run_id, task_kind = "pairwise", sources = list(list(
      role = "pair", format = "jsonl", schema_version = 1L, record_count = nrow(input$pairs),
      byte_length = file.size(pair_path), raw_sha256 = schedule_sha))), prep)
  seal <- p2_manifest_sha(prep)
  unlink(pair_path)

  links <- input$links
  members <- Map(function(link, member) {
    list(preparation = c(list(run_id = input$run_id), link),
         result_ids = if (empty) list() else member$result_ids)
  }, links, input$members)
  jobs <- lapply(c("shard-1", "shard-2"), function(id) {
    list(preparation = list(run_id = input$run_id, shard_id = id))
  })
  raw <- if (empty) list() else lapply(input$raw, function(row) {
    row$manifest_sha256 <- seal
    row
  })
  companions <- edit(list(results = raw, members = members, jobs = jobs, controls = list()))
  files <- lapply(names(companions), function(name) {
    rows <- companions[[name]]
    staged <- file.path(dir, "companion")
    write_rows <- function(con) {
      on.exit(close(con))
      for (row in rows) writeBin(charToRaw(pairwiseLLM:::pairwise_jsonl_line(row)), con)
    }
    write_rows(file(staged, "wb"))
    digest <- p2_manifest_sha(staged)
    size <- file.size(staged)
    relative <- paste0("objects/", substr(digest, 1L, 2L), "/", digest)
    artifact <- file.path(run_dir, relative)
    dir.create(dirname(artifact), recursive = TRUE, showWarnings = FALSE)
    if (file.exists(artifact)) unlink(staged) else stopifnot(file.rename(staged, artifact))
    list(schema_version = 1L, name = paste0(name, ".jsonl"), rows = length(rows),
         artifact = list(schema_version = 1L, sha256 = digest, relative_path = relative,
                         media_type = "application/x-ndjson", byte_length = size))
  })
  bundle_id <- strrep("b", 64L)
  manifest_path <- file.path(run_dir, "batch", "audits", paste0(bundle_id, ".json"))
  manifest <- list(schema_version = 1L, kind = "native_batch_audit", run_id = input$run_id,
    normalized_result_schema = 1L, bundle_id = bundle_id, files = files,
    cut = list(schema_version = 1L, source_manifest_sha256 = seal, event_high_water_mark = 9L,
               result_high_water_mark = if (empty) 0L else 4L,
               fact_high_water_mark = length(companions$controls),
               operation_count = 0L, member_receipt_count = 0L))
  pairwiseLLM:::write_pairwise_wire(manifest, manifest_path)
  bytes <- charToRaw(paste(vapply(links, pairwiseLLM:::pairwise_jsonl_line, ""), collapse = ""))
  digest <- paste0(openssl::sha256(bytes))
  relative <- paste0("objects/", substr(digest, 1L, 2L), "/", digest)
  crosswalk_path <- file.path(run_dir, relative)
  dir.create(dirname(crosswalk_path), recursive = TRUE, showWarnings = FALSE)
  writeBin(bytes, crosswalk_path)
  list(
    import = function(path, ...) import_pairwise_batch_results(input$pairs, input$run_id, store, seal,
                                                                research_dir = path, ...),
    backend = function(...) list(version = "0.1.0a3", schemas = pairwiseLLM:::read_backend_pin()$schemas),
    query = function(backend, command, args, run_id, ...) {
      if (identical(command, c("results", "provenance"))) {
        return(list(run_id = run_id, run_status = "running", artifacts = list(store = reported_store,
          export = manifest_path), data = list(manifest_path = manifest_path, manifest = manifest)))
      }
      stopifnot(identical(command, c("batch", "crosswalk")), "--file" %in% args,
                paste0("--bundle-id=", bundle_id) %in% args)
      list(artifacts = list(crosswalk = crosswalk_path), data = list(crosswalk_file_version = 1L,
        row_schema = "batch-occurrence-link-v1", presentation_version = 2L,
        source_manifest_sha256 = seal, row_count = length(links),
        file = list(schema_version = 1L, sha256 = digest, relative_path = relative,
                    media_type = "application/x-ndjson", byte_length = length(bytes)),
        audit = list(schema_version = 1L, bundle_id = bundle_id, cut = manifest$cut,
                     manifest_sha256 = p2_manifest_sha(manifest_path))))
    },
    store = store, crosswalk = crosswalk_path,
    first_object = file.path(run_dir, files[[1L]]$artifact$relative_path)
  )
}

p2_research_controls <- function(n, padding = "") {
  lapply(seq_len(n), function(i) list(
    schema_version = 1L, fact_seq = i, entity_id = "shard-1",
    receipt_sha256 = sprintf("%064d", i), kind = "cursor",
    record = list(schema_version = 1L, padding = padding)
  ))
}
