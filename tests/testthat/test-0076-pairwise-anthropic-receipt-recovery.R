test_that("the #239 reader is scoped to read-only Haiku cuts originally prepared by #219", {
  folder <- withr::local_tempdir()
  study <- p4_study_spec(folder, "claude-haiku-5-5")
  pairs <- study$pairs[1:3, ]
  unlink(study$spec$pairs)
  write_pairwise_pairs(pairs, study$spec$pairs)

  pin <- read_backend_pin()
  reader <- pin$anthropic_comparative_haiku_reader
  identity <- list(installed_identity_version = reader$installed_identity_version,
    package_version = reader$version, package_payload_sha256 = reader$package_payload_sha256,
    named_batch_audit_verification = list(schema_version = reader$named_batch_audit_verification_version,
                                          audit_schema_versions = list(3L)))
  ref <- list(kind = pairwise_native_batch_routes$anthropic$kind,
    backend = pin$anthropic_comparative_lifecycle, run_id = "001",
    store = file.path(folder, "original"),
    schedule_sha256 = pairwise_batch_schedule_commitment(pairwise_batch_schedule(pairs))$sha256)
  bundle_id <- strrep("a", 64L)
  proof <- list(state = "accepted")
  model <- "claude-haiku-5-5"
  commands <- list()
  local_mocked_bindings(
    # Automatic preparation resolves a console before it probes the study Batch identity.
    find_backend_executable = function(...) file.path(folder, "judgmentllm"),
    check_installed_backend = function(executable, pin, execution_deadline = NULL) {
      list(executable = executable, version = reader$version)
    },
    probe_backend_identity = function(...) list(status = "ok", data = identity),
    pairwise_verify_native_batch_reference = function(reference, executable = NULL, deadline = NULL) reference,
    pairwise_batch_source_manifest = function(...) list(manifest = list(
      generation = list(model = model), batch_shard_count = 1L, batch_member_count = nrow(pairs))),
    pairwise_verify_native_batch_manifest = function(...) NULL,
    pairwise_batch_query = function(backend, command, args, ...) {
      commands[[length(commands) + 1L]] <<- command
      expect_identical(command, c("batch", "result-cut"))
      expect_true(paste0("--reader-sha256=", reader$package_payload_sha256) %in% args)
      path <- file.path(folder, "crosswalk.jsonl")
      list(artifacts = list(crosswalk = path), data = list(
        result_cut_version = reader$result_cut_version, reader = identity,
        audit_manifest = list(bundle_id = bundle_id, schema_version = 3L),
        crosswalk = list(schema_version = 1L, run_id = ref$run_id, artifacts = list(crosswalk = path))))
    },
    pairwise_batch_checked_bundle = function(...) list(run_directory = folder),
    pairwise_check_batch_crosswalk_descriptor = function(...) {
      stop(errorCondition("Reached read-only crosswalk verification.", class = "test_haiku_reader_selected"))
    },
    .package = "pairwiseLLM"
  )
  expect_error(verify_pairwise_batch_result_cut(ref, bundle_id), class = "test_haiku_reader_selected")

  model <- "claude-sonnet-5-5"
  expect_error(verify_pairwise_batch_result_cut(ref, bundle_id), "original Haiku Messages")
  legacy <- utils::modifyList(ref, list(backend = pin$anthropic_comparative_ordinary))
  openai <- utils::modifyList(ref, list(kind = pairwise_native_batch_routes$openai$kind,
                                      backend = pin$openai_comparative_ordinary))
  mismatch <- "pairwisellm_batch_backend_build_mismatch"
  expect_error(recover_pairwise_batch_receipt(ref), class = mismatch)
  expect_error(pairwise_batch_status(ref), class = mismatch)
  expect_error(verify_pairwise_batch_result_cut(legacy, bundle_id), class = mismatch)
  expect_error(verify_pairwise_batch_result_cut(openai, bundle_id), class = mismatch)

  store <- file.path(folder, "unprepared")
  expect_error(prepare_pairwise_batch(study$spec, pairs, "001", store), class = mismatch)
  expect_false(file.exists(store))
  expect_error(submit_pairwise_batch(ref, pairs = pairs), class = mismatch)
  expect_error(collect_pairwise_batch(ref, credential = "ordinary", pairs = pairs, create_proof = proof),
               class = mismatch)
  expect_identical(commands, rep(list(c("batch", "result-cut")), 2L))
})

p4_check_anthropic_receipt_recovery <- function(lifecycle = FALSE) {
  folder <- withr::local_tempdir()
  older <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_RECOVERY")
  if (lifecycle) {
    fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5",
      Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LIFECYCLE"),
      Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LIFECYCLE_SOURCE"))
    withr::local_envvar(c(PAIRWISELLM_BACKEND = fixture$console))
    withr::local_options(list(pairwisellm.backend = NULL))
    recovery <- submit_console <- NULL
  } else {
    source <- Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_RECOVERY_SOURCE")
    skip_if(!all(nzchar(c(older, source))), "Supply the verified recovery console and fixture source.")
    fixture <- p4_anthropic_fixture(folder, "claude-haiku-5-5")
    submit_console <- fixture$console
    recovery <- fixture$wrap(older, source, "synthetic recovery console")
  }
  pairs <- fixture$pairs
  store <- file.path(folder, "store")
  prepared <- if (lifecycle) {
    prepare_pairwise_batch(fixture$spec, pairs, "001", store)
  } else {
    prepare_pairwise_batch(fixture$spec, pairs, "001", store, submit_console,
                           backend_pin = "anthropic_comparative_ordinary")
  }
  ref <- prepared$reference
  if (lifecycle) {
    expect_identical(ref$backend, read_backend_pin()$anthropic_comparative_lifecycle)
    expect_identical(pairwise_batch_status(ref), prepared)
    if (nzchar(older)) {
      refused_store <- file.path(folder, "incompatible")
      expect_error(prepare_pairwise_batch(fixture$spec, pairs, "001", refused_store, older),
                   class = "pairwisellm_batch_backend_build_mismatch")
      expect_false(file.exists(refused_store))
      expect_error(pairwise_batch_status(ref, older), class = "pairwisellm_batch_backend_build_mismatch")
    }
  }
  saved <- file.path(folder, "original.rds")
  saveRDS(list(reference = ref, pairs = pairs), saved)
  no_submit <- file.path(folder, "recovery-only")
  withr::local_envvar(c(ANTHROPIC_API_KEY = "synthetic-must-be-filtered",
                       OPENAI_API_KEY = "synthetic-must-be-filtered",
                       DBUS_SESSION_BUS_ADDRESS = "synthetic-must-be-filtered"))
  file.create(no_submit)
  incompatible <- if (lifecycle) older else submit_console
  if (nzchar(incompatible)) {
    expect_error(recover_pairwise_batch_receipt(ref, incompatible),
                 class = "pairwisellm_batch_backend_build_mismatch")
  }
  expect_error(recover_pairwise_batch_receipt(ref, recovery), "accepted original Anthropic create proof")
  expect_identical(fixture$events(), list())
  unlink(no_submit)

  original_key <- c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key")
  writeLines("after_ordinary_create_binding", fixture$fault)
  lost <- withr::with_envvar(original_key,
    expect_error(submit_pairwise_batch(ref, submit_console, pairs),
                 class = "pairwisellm_batch_submit_response_lost"))
  expect_identical(lost$reference, ref)
  unlink(fixture$fault)
  sent <- list(c("LOOKUP", "anthropic"), c("POST", "/v1/messages/batches"))
  expect_identical(fixture$events(), sent)
  expect_identical(pairwise_batch_status(ref, submit_console)$data$batch$accepted_jobs, 0L)

  store_files <- function() {
    paths <- sort(list.files(store, all.files = TRUE, recursive = TRUE, no.. = TRUE))
    setNames(vapply(file.path(store, paths), p2_manifest_sha, ""), paths)
  }
  before <- store_files()
  file.create(no_submit)
  output <- file.path(folder, "proof.rds")
  fresh <- function(expr) {
    processx::run(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "-e", paste("a <- commandArgs(TRUE); library(pairwiseLLM);",
        "s <- readRDS(a[1L]); saveRDS(", expr, ", a[2L])"), saved, output),
      env = c(fixture$env, PAIRWISELLM_BACKEND = recovery %||% fixture$console,
              ANTHROPIC_API_KEY = "synthetic-must-be-filtered"), timeout = 60000L)
    readRDS(output)
  }
  proof <- fresh("recover_pairwise_batch_receipt(s$reference)")
  expect_identical(store_files(), before)
  expect_identical(fixture$events(), sent)
  expect_identical(proof$state, "accepted")
  expect_identical(proof$source_manifest_sha256, ref$source_manifest_sha256)
  acceptance <- proof$acceptance
  expect_identical(acceptance$source_manifest_sha256, ref$source_manifest_sha256)
  expect_identical(acceptance$run_id, "001")
  expect_identical(acceptance$shard_id, prepared$crosswalk[[1L]]$shard_id)
  receipt <- acceptance$create_receipt
  expect_identical(receipt$instance_id, acceptance$submission_id)
  expect_identical(receipt$remote_id, "msgbatch_1")
  expect_identical(receipt$outcome, "accepted")
  acceptance <- acceptance[sort(names(acceptance), method = "radix")]
  acceptance$create_receipt <- receipt[sort(names(receipt), method = "radix")]
  commitment <- pairwise_encode_json(list(1L, "anthropic-batch-create-proof-v1", acceptance))
  expect_identical(proof$create_proof_sha256, paste0(openssl::sha256(charToRaw(commitment))))

  # The saved R reference and its store copy agree on a seal the backend rejects.
  store_ref <- file.path(store, "pairwise-batch.json")
  original_bytes <- readBin(store_ref, "raw", file.size(store_ref))
  wrong <- ref
  wrong$source_manifest_sha256 <- strrep("0", 64L)
  expect_error(recover_pairwise_batch_receipt(wrong, recovery), "store receipt against the original")
  writeLines(pairwise_encode_json(wrong), store_ref)
  expect_error(recover_pairwise_batch_receipt(wrong, recovery), "original Anthropic create proof")
  writeBin(original_bytes, store_ref)
  expect_identical(store_files(), before)
  expect_identical(fixture$events(), sent)
  unlink(no_submit)

  collect <- function(saved_proof = proof) collect_pairwise_batch(
    ref, recovery, credential = "ordinary", pairs = pairs, create_proof = saved_proof,
    progress = FALSE)
  wrong <- proof
  wrong$acceptance$create_receipt$remote_id <- "msgbatch_wrong"
  testthat::with_mocked_bindings(
    {
      expect_error(collect(NULL), "create_proof")
      expect_error(collect(wrong), "original Anthropic create proof")
    },
    pairwise_batch_key = function(...) stop("unexpected R credential lookup"), .package = "pairwiseLLM"
  )
  expect_identical(fixture$events(), sent)
  fixture$drive("settle")
  collected <- withr::with_envvar(original_key, collect())
  expect_identical(collected$exit_status, 0L)
  expect_identical(collected$reference, ref)
  expect_identical(collected$data$source_manifest_sha256, ref$source_manifest_sha256)
  expect_identical(collected$data$create_proof_sha256, proof$create_proof_sha256)
  expect_identical(collected$data$batch$accepted_jobs, 1L)
  expect_identical(collected$data$batch$missing_members, 0L)
  events <- fixture$events()
  expect_identical(Filter(function(x) x[1L] == "POST", events), sent[2L])
  gets <- Filter(function(x) x[1L] == "GET", events)
  expect_gt(length(gets), 0L)
  job <- paste0("/v1/messages/batches/", receipt$remote_id)
  expect_true(all(vapply(gets, function(x) x[2L] %in% c(job, paste0(job, "/results")), logical(1L))))
  if (lifecycle) {
    expect_identical(collected$collection_backend, ref$backend)
    published <- import_pairwise_batch_results(pairs, ref$run_id, ref$store, ref$source_manifest_sha256)
    expect_identical(published$provenance$compatibility_pin, ref$backend)
    before <- store_files()
    cut <- verify_pairwise_batch_result_cut(ref, published$provenance$manifest$bundle_id)
    saveRDS(list(reference = ref, pairs = pairs, cut = cut), saved)
    reopened <- fresh("import_pairwise_batch_results(s$pairs, reference = s$reference, result_cut = s$cut)")
    expect_identical(store_files(), before)
    expect_identical(fixture$events(), events)
    expect_true(reopened$provenance$scientific_complete)
    expect_identical(reopened$scientific$winner_id, c("001", "001", "002"))
    expect_identical(reopened$scientific$winner_pos, c(1L, 2L, 2L))
    expect_identical(build_bt_data(reopened$model), p2_frozen_binary())
    usage <- lapply(reopened$audit$members, function(x) x$evidence$usage)
    expect_identical(vapply(usage, `[[`, 0L, "input_tokens"), rep(7L, 3L))
    expect_identical(vapply(usage, `[[`, 0L, "output_tokens"), rep(3L, 3L))
  }
  expect_false(file.exists(file.path(folder, "forbidden-io")))
}

test_that("installed local Anthropic receipt recovery preserves the original Batch", {
  p4_check_anthropic_receipt_recovery()
})

test_that("one installed Anthropic lifecycle console recovers and reopens the original Batch", {
  p4_check_anthropic_receipt_recovery(lifecycle = TRUE)
})

test_that("installed ordinary Batch seals and reopens researcher-authored materials", {
  folder <- withr::local_tempdir(pattern = "Garden essay study ")
  sources <- file.path(folder, "materials")
  dir.create(sources)
  paths <- setNames(file.path(sources, c("criteria.json", "prompt.txt", "essays.jsonl", "pairs.jsonl")),
                    c("criteria", "template", "input", "pairs"))
  criteria <- data.frame(
    trait_id = c("soil_evidence", "maintenance_plan"),
    name = c("Soil evidence", "Maintenance plan"),
    description = c("Support the proposal with an observation about soil drainage.",
                    "Explain who will do the garden work during summer.")
  )
  essays <- c("The school should plant a rain garden. Water pools beside the gym after storms.",
              "A rain garden would look good. The garden club could weed it every Friday in July.")
  task <- "Compare essays written in response to: Should our school plant a rain garden?"
  jsonlite::write_json(list(schema_version = 1L, criteria = criteria), paths[["criteria"]],
                       auto_unbox = TRUE)
  write_pairwise_template(pairwise_template(paste(task, "Select the better essay on this criterion.",
    "{{ criterion }}", "{{ first_response }}", "{{ second_response }}", "{{ output_instructions }}",
    sep = "\n\n")), paths[["template"]])
  write_pairwise_responses(data.frame(item_id = c("001", "002"), text = essays), paths[["input"]])
  pairs <- rbind(p2_schedule(criteria$trait_id[1L], 2L), p2_schedule(criteria$trait_id[2L], 1L))
  pairs$pair_uid[3L] <- "003"
  write_pairwise_pairs(pairs, paths[["pairs"]])
  model <- "claude-haiku-5-5"
  spec <- pairwise_spec("anthropic", "messages", model, paths[["input"]], paths[["criteria"]],
    paths[["pairs"]], prompt = pairwise_prompt(file = paths[["template"]], structured_output = "native",
      native_mechanism = "anthropic.messages.output_config.format"),
    generation = pairwise_generation(max_output_tokens = 512L),
    execution = pairwise_execution(mode = "batch_native", cache_policy = "off"), capture = "full")
  fixture <- p4_anthropic_fixture(folder, model, Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LIFECYCLE"),
    Sys.getenv("PAIRWISELLM_TEST_ANTHROPIC_LIFECYCLE_SOURCE"), study = list(spec = spec, pairs = pairs))
  withr::local_envvar(c(PAIRWISELLM_BACKEND = fixture$console, ANTHROPIC_API_KEY = NA_character_))
  withr::local_options(list(pairwisellm.backend = NULL))
  store <- file.path(folder, "store")
  prepared <- prepare_pairwise_batch(spec, pairs, "001", store)
  ref <- prepared$reference
  expect_identical(ref$backend, read_backend_pin()$anthropic_comparative_lifecycle)
  publish <- function() import_pairwise_batch_results(pairs, ref$run_id, ref$store,
                                                       ref$source_manifest_sha256)
  pending <- publish()
  expect_identical(pending$scientific$status, rep("missing", 3L))
  run_dir <- dirname(dirname(dirname(pending$provenance$manifest_path)))
  manifest_path <- file.path(run_dir, "manifest.json")
  manifest <- jsonlite::read_json(manifest_path)
  expect_identical(vapply(manifest$traits, `[[`, "", "trait_id"), criteria$trait_id)
  wire <- pairwiseLLM:::pairwise_spec_wire(spec)
  materials <- pairwiseLLM:::pairwise_native_batch_source_commitments(wire)
  source <- function(role) which(vapply(manifest$sources, `[[`, "", "role") == role)
  criterion <- source("criteria")
  template <- source("template")
  for (role in c("criteria", "template")) {
    entry <- manifest$sources[[source(role)]]
    expect_identical(entry$raw_sha256, p2_manifest_sha(paths[[role]]))
    expect_identical(entry$original_location, normalizePath(paths[[role]], mustWork = TRUE))
  }
  verify <- function(changed) pairwiseLLM:::pairwise_verify_native_batch_manifest(changed, ref$kind, materials)
  changed <- manifest
  changed$sources[[criterion]]$role <- "template"
  expect_error(verify(changed), "sealed criteria and template sources")
  changed <- manifest
  bytes <- c("raw_sha256", "byte_length", "snapshot")
  changed$sources[[template]][bytes] <- manifest$sources[[criterion]][bytes]
  expect_error(verify(changed), "sealed criteria and template sources")
  changed <- manifest
  changed$sources[[template]]$snapshot$sha256 <- strrep("0", 64L)
  expect_error(verify(changed), "sealed criteria and template sources")
  changed <- manifest
  changed$sources[[criterion]]$original_location <- paths[["template"]]
  expect_error(verify(changed), "sealed criteria and template sources")
  changed$sources[[criterion]]$source_id <- manifest$sources[[template]]$source_id
  original_manifest <- readBin(manifest_path, "raw", file.size(manifest_path))
  writeLines(pairwise_encode_json(changed), manifest_path)
  expect_error(pairwise_batch_status(ref))
  writeBin(original_manifest, manifest_path)
  expect_identical(p2_manifest_sha(manifest_path), ref$source_manifest_sha256)

  input <- pending$audit$jobs[[1L]]$preparation$input
  request_path <- file.path(run_dir, input$relative_path)
  expect_identical(p2_manifest_sha(request_path), input$sha256)
  request <- jsonlite::read_json(request_path)$requests
  keys <- vapply(prepared$crosswalk, `[[`, "", "member_key")
  expect_identical(vapply(request, `[[`, "", "custom_id"), keys)
  for (i in seq_along(request)) {
    params <- request[[i]]$params
    prompt <- params$messages[[1L]]$content
    expect_match(prompt, task, fixed = TRUE)
    expect_match(prompt, paste0("Criterion ID: `", pairs$trait_id[i], "`"), fixed = TRUE)
    expect_match(prompt, criteria$description[match(pairs$trait_id[i], criteria$trait_id)], fixed = TRUE)
    position <- vapply(essays, function(text) as.integer(regexpr(text, prompt, fixed = TRUE)), 0L)
    expect_true(all(position > 0L))
    expect_identical(position[[1L]] > position[[2L]], pairs$is_reversal[i])
    schema <- params$output_config$format$schema
    expect_identical(schema$required, list("winner_id"))
    expect_identical(schema$properties$winner_id$enum, list("essay_01", "essay_02"))
    expect_false(schema$additionalProperties)
  }

  synthetic_key <- c(ANTHROPIC_API_KEY = "synthetic-anthropic-carrier-alpha-key")
  writeLines("after_ordinary_create_binding", fixture$fault)
  withr::with_envvar(synthetic_key, expect_error(submit_pairwise_batch(ref, pairs = pairs),
    class = "pairwisellm_batch_submit_response_lost"))
  unlink(fixture$fault)
  displaced <- file.path(folder, "materials offline")
  expect_true(file.rename(sources, displaced))
  expect_false(any(file.exists(paths)))
  expect_identical(jsonlite::parse_json(fixture$drive("body"))$requests, request)
  sent <- list(c("LOOKUP", "anthropic"), c("POST", "/v1/messages/batches"))
  expect_identical(fixture$events(), sent)
  saved <- file.path(folder, "reference.rds")
  output <- file.path(folder, "fresh.rds")
  original <- list(reference = ref, pairs = pairs)
  saveRDS(original, saved)
  fresh <- function(expr) {
    processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
      paste("a <- commandArgs(TRUE); library(pairwiseLLM); s <- readRDS(a[1L]);",
            "saveRDS(", expr, ", a[2L])"), saved, output),
      env = c(fixture$env, PAIRWISELLM_BACKEND = fixture$console), timeout = 60000L)
    readRDS(output)
  }
  proof <- fresh("recover_pairwise_batch_receipt(s$reference)")
  expect_identical(proof$acceptance$create_receipt$remote_id, "msgbatch_1")
  expect_identical(proof$source_manifest_sha256, ref$source_manifest_sha256)
  expect_identical(pairwise_batch_status(ref)$crosswalk, prepared$crosswalk)
  collect <- function(proof) collect_pairwise_batch(ref, credential = "ordinary", pairs = pairs,
                                                     create_proof = proof, progress = FALSE)
  wrong <- proof
  wrong$acceptance$create_receipt$remote_id <- "msgbatch_wrong"
  expect_error(collect(wrong), "original Anthropic create proof")
  expect_identical(fixture$events(), sent)
  expect_true(file.rename(displaced, sources))
  fixture$drive("settle")
  collected <- withr::with_envvar(synthetic_key, collect(proof))
  expect_identical(collected$exit_status, 0L)
  expect_identical(collected$data$create_proof_sha256, proof$create_proof_sha256)
  settled <- publish()
  original$cut <- verify_pairwise_batch_result_cut(ref, settled$provenance$manifest$bundle_id)
  saveRDS(original, saved)
  unlink(sources, recursive = TRUE)
  expect_false(any(file.exists(paths)))
  events <- fixture$events()
  reopened <- fresh("import_pairwise_batch_results(s$pairs, reference = s$reference, result_cut = s$cut)")
  expect_true(reopened$provenance$scientific_complete)
  expect_identical(reopened$scientific, settled$scientific)
  expect_identical(reopened$scientific$trait_id, pairs$trait_id)
  expect_identical(reopened$scientific$winner_id, c("001", "001", "002"))
  expect_identical(reopened$scientific$winner_pos, c(1L, 2L, 2L))
  expect_identical(build_bt_data(reopened$model), p2_frozen_binary())
  expect_identical(fixture$events(), events)
  expect_identical(Filter(function(x) x[1L] == "POST", events), sent[2L])
})
