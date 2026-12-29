test_that("the bundled installed-backend contract has the reviewed provenance", {
  pin <- pairwiseLLM:::read_backend_pin()
  expect_identical(pin$schema_version, 1L)
  expect_identical(pin$backend$name, "judgmentllm")
  expect_identical(pin$backend$version, "0.1.0a3")
  expect_identical(pin$backend$commit, "59c59af275d3cb640170f955e964de6ba11d3de2")
  expect_identical(pin$backend$uv_lock_sha256,
                   "01a11b5fb0bfbd0d738c41cb8947be2b87632645053ed3030311337b0f674469")
  expect_identical(pin$backend$wheel, "judgmentllm-0.1.0a3-py3-none-any.whl")
  expect_identical(pin$backend$wheel_sha256,
                   "10027f04bd6213d90d89839a9ed7d1a78f808fb3dee7feae9202b7f032dfb759")
  collection <- pin$backend
  collection$commit <- "399353f0a58e3f8369e161b0bdfaa342db313af6"
  collection$wheel_sha256 <- "e679fe7dbfebf57a67fe782f36ad16a54d61e69d320385152ee81d01ddaacb88"
  expect_identical(pin$openai_comparative_collection, collection)
  ordinary <- collection
  ordinary$commit <- "d4e55f6b772dc0530c172d1462fdabf0085c3ea3"
  ordinary$wheel_sha256 <- "30745f33b41556cd69486efef6c737d76ca0bb9c9514be36f64d2b84c6d8aace"
  expect_identical(pin$openai_comparative_ordinary_previous, ordinary)
  expect_named(pin$previous_backends, c("grouped_decisions_preparation",
    "batch_occurrence_crosswalk", "gemini_preparation", "anthropic_preparation", "openai_preparation"))
  expect_identical(pin$openai_comparative_ordinary, list(
    name = "judgmentllm", version = "0.1.0a3",
    commit = "3903c6c737f035c3f8d5c5f80d59c6536e5e1ab6",
    tree = "d6c613c5feab4dc243921b8471abd3cc0b3e4541",
    reviewed_source_commit = "54808d8602ed41f2a84087224c6dc4eef18509d6",
    source_archive_sha256 = "f3141b39be57a6c6af585cf2e387c47221345a2c06a83b5a03eeacfb2528572c",
    uv_lock_sha256 = pin$backend$uv_lock_sha256, wheel = pin$backend$wheel,
    wheel_sha256 = "cce6759a4c453616818de7936e769443b1e4856b29735aae10dd6e6cdc8b30d9",
    installed_identity_version = 1L,
    package_payload_sha256 = "47b8dbbf77ce34f53ebd889bb3891fc207135de4baa990813a39bcb401551b6b"
  ))
  progress <- append(ordinary, list(tree = "b7ce750a75ebdde6f88b3662ddc252fc33454436"),
                     after = match("commit", names(ordinary)))
  progress$commit <- "87f0057bb5fcbdfc464cd48ac7b09d3944145838"
  progress$wheel_sha256 <- "5bbe6f0873e7a83eca86a9d8ececc39bea046af8f2cb31bb95edcd80ba30cfd6"
  expect_identical(pin$openai_comparative_progress, progress)
  expect_identical(pin$gemini_comparative_decisions, list(
    name = "judgmentllm", version = "0.1.0a3",
    commit = "cef14225e0fb8cc5edeb3ad447641cc62907aafa",
    tree = "8c3d683263855d04949f4181c2c2c08456934e05",
    uv_lock_sha256 = pin$backend$uv_lock_sha256, wheel = pin$backend$wheel,
    wheel_sha256 = "b2a2d3dcb776d22623bd1fea62aa3b08a42815fe099c7653ae34a7d59d8bc7dc",
    installed_identity_version = 1L,
    package_payload_sha256 = "2c79def30e69be6c51cdab634daa37186ba1e9795838bd77c53e828aba961896",
    handoff_version = 2L
  ))
  expect_identical(pin$gemini_comparative_decisions_live, list(
    name = "judgmentllm", version = "0.1.0a3",
    commit = "92ecc53a44eb14fd274b9e91f0b193fa0e53fa7b",
    tree = "3ddfae434315510f0ab07cfe59b3461684abdeb9",
    source_archive_sha256 = "97427a9ccc3df7f9107af9b8068df976e7fa1574343c756e136fc3212dd6560b",
    uv_lock_sha256 = pin$backend$uv_lock_sha256, wheel = pin$backend$wheel,
    wheel_sha256 = "07ff7d7db2fbf48b5b2bf4ff6897060038e2f0193e331b1054631a301a671bd7",
    installed_identity_version = 1L,
    package_payload_sha256 = "267d9eb5c309a53d5d00a2ef88d11aa8f6aa775ce4b5c25e8fca71457eb3c499",
    preparation_binding_version = 1L,
    handoff_version = 2L
  ))
  expect_identical(pin$jev_comparative_decisions_live, list(
    name = pin$backend$name, version = pin$backend$version,
    commit = "731249e443443ef21830d0a1ae3b541fec3854c7",
    tree = "f057ae2ec6ad5fa2aac016d4ed323b84c716a15f",
    source_archive_sha256 = "3685164acc4c99919e87d5ec1edae33ca3e703782b3f706705fb1959c7d4813c",
    uv_lock_sha256 = pin$backend$uv_lock_sha256, wheel = pin$backend$wheel,
    wheel_sha256 = "590e10c1c8f624ed32c9da46461c3e482e5585e299088e43143944cc26489abf",
    installed_identity_version = 1L,
    package_payload_sha256 = "d82d9d2010f35351ee3006e8e452d96b58b1a71e6e68ec2828eac8e22f635381",
    preparation_binding_version = 1L,
    handoff_version = 2L
  ))
  expect_identical(pin$jev_comparative_decisions_bound, list(
    name = pin$backend$name, version = pin$backend$version,
    commit = "2ada0dea59a82e0fc5405a01a8b33cf6d76ec976",
    tree = "f143567b11206caa3328da4a18a8269d57cdf7b7",
    source_archive_sha256 = "231373eb4ba9ef598288e8a2dfc983d81957d4d8ea33be9581d8e5ec2ffd8e49",
    uv_lock_sha256 = pin$backend$uv_lock_sha256, wheel = pin$backend$wheel,
    wheel_sha256 = "668334e824ab08dc8fe11ffe94ce5f4a6745b7a99c3df19dab40d52eac00a97a",
    installed_identity_version = 1L,
    package_payload_sha256 = "7c05c96c66008415a5bba3fb8c382f5c49811058b94c9b9c2dfe3d572661b221",
    preparation_binding_version = 1L,
    handoff_version = 2L
  ))
  previous <- pin$backend
  previous$commit <- "f08effdd5a63d312ba125a074ec57838f6da207b"
  previous$wheel_sha256 <- "6777b9cc5486c686af00210beb2b38c1bd2a6fcea7a00ff5d219844cc9d90ccb"
  expect_identical(pin$previous_backends$grouped_decisions_preparation, previous)
  previous$commit <- "f86a497fa98721938450bde557329652596f1c08"
  previous$wheel_sha256 <- "40d068ea1010e771247c8b7bb0f4ac8624db8d7314698b18c6618489631dba59"
  expect_identical(pin$previous_backends$batch_occurrence_crosswalk, previous)
  previous$commit <- "b8ba0997b3e404c36ce9e85ba3a9cc72e5c208cd"
  previous$wheel_sha256 <- "e787fa404fb4536e5f9c592bf3847c4d5ba749f16a4d6906b9c0fc062d0b2571"
  expect_identical(pin$previous_backends$gemini_preparation, previous)
  previous$commit <- "daba1e5b0921e6bec377392594f3e963ee67a49e"
  previous$wheel_sha256 <- "a6c89b2580e509b88a88a28e52645b229ba88b98ea127bcf15d68c19286d6dc5"
  expect_identical(pin$previous_backends$anthropic_preparation, previous)
  previous$commit <- "19a396b1fae974e4bdade73ab303688d5d2cbcbf"
  previous$wheel_sha256 <- "0b6b149a2f40da8f660d6720e0e1a8daff8b3c3c5a6a3c62c8a63d6a8cd933a1"
  expect_identical(pin$previous_backends$openai_preparation, previous)
  expect_identical(pin$schemas, list(control_envelope = 1L, stderr_event = 1L, batch_progress_event = 1L,
    prepared_request_preview = 1L,
    batch_crosswalk = 1L, batch_crosswalk_file = 1L, batch_crosswalk_row = "batch-occurrence-link-v1",
    batch_audit = as.list(1:5), normalized_result = 1L,
    live_provenance = 1L, live_occurrences = 1L,
    decisions_executable = 9L, decisions_preparation = 1L,
    decisions_preparation_identity = 1L, decisions_preparation_proof = 1L,
    decisions_report = 2L, decisions_manifest = 2L,
    decisions_physical = 2L, decisions_question = 1L, decisions_choice_evidence = 1L,
    decisions_grouped_report = 5L, decisions_grouped_manifest = 5L, decisions_occurrence = 1L,
    decisions_jev_executable = 10L, decisions_jev_report = 3L, decisions_jev_manifest = 3L,
    decisions_jev_physical = 3L, decisions_gemini_executable = 11L,
    decisions_gemini_physical = 4L))
})

test_that("ordinary Batch checks bounded identity metadata on the selected console", {
  pin <- read_backend_pin()
  expected <- pin$openai_comparative_ordinary
  envelope <- list(schema_version = pin$schemas$control_envelope, command = "installed-identity",
    status = "ok", run_id = NULL, run_status = NULL, artifacts = stats::setNames(list(), character()),
    data = list(installed_identity_version = expected$installed_identity_version,
                package_version = expected$version,
                package_payload_sha256 = expected$package_payload_sha256), error = NULL)
  encode <- function(value) jsonlite::toJSON(value, auto_unbox = TRUE, null = "null")
  output <- encode(envelope)
  calls <- list()
  local_mocked_bindings(
    find_backend_executable = function(executable) {
      expect_null(executable)
      "/resolved/judgmentllm"
    },
    run_backend_process = function(executable, args, timeout, max_output_bytes, ...) {
      calls[[length(calls) + 1L]] <<- list(executable, args, timeout, max_output_bytes)
      list(status = 0L, stdout = if (identical(args, "--version")) {
        paste("judgmentllm", expected$version)
      } else output)
    },
    .package = "pairwiseLLM"
  )
  checked <- pairwise_check_ordinary_batch_backend(NULL, pin)
  expect_identical(checked$executable, "/resolved/judgmentllm")
  expect_identical(calls, list(
    list(checked$executable, "--version", 5, 4096L),
    list(checked$executable, c("installed-identity", "--json"), 5, 4096L)
  ))
  changed <- envelope
  changed$data$package_payload_sha256 <- strrep("0", 64)
  output <- encode(changed)
  expect_error(pairwise_check_ordinary_batch_backend(NULL, pin),
               class = "pairwisellm_batch_backend_build_mismatch")
  for (fields in list(list(installed_identity_version = 2L), list(package_version = "0.1.0a2"),
                      list(package_payload_sha256 = "private-output-sentinel"))) {
    changed$data <- utils::modifyList(envelope$data, fields)
    output <- encode(changed)
    error <- expect_error(pairwise_check_ordinary_batch_backend(NULL, pin),
                          class = "pairwisellm_batch_backend_identity_unavailable")
    expect_false(grepl("private-output-sentinel", conditionMessage(error), fixed = TRUE))
  }
})

test_that("missing and invalid backend selections diagnose their source", {
  skip_if_not_installed("fs")
  empty <- withr::local_tempdir()
  withr::local_options(pairwisellm.backend = NULL)
  withr::local_envvar(c(PAIRWISELLM_BACKEND = "", PATH = empty))
  failure <- function(executable = NULL) {
    error <- expect_error(
      pairwiseLLM::pairwisellm_backend(executable),
      class = "pairwisellm_backend_not_found"
    )
    expect_null(error$call)
    expect_false(grepl("private-path-sentinel", conditionMessage(error), fixed = TRUE))
    error$source
  }

  expect_identical(failure(), "`PATH`")
  expect_identical(failure(empty), "the `executable` argument")
  expect_identical(failure("judgmentllm"), "the `executable` argument")
  withr::local_envvar(PAIRWISELLM_BACKEND = "./private-path-sentinel")
  expect_identical(failure(), "`PAIRWISELLM_BACKEND`")
  withr::local_options(pairwisellm.backend = "")
  expect_identical(failure(), "the `pairwisellm.backend` option")
})

test_that("version checks require exactly the pinned console response", {
  check <- pairwiseLLM:::check_backend_version
  expected <- pairwiseLLM:::read_backend_pin()$backend$version
  expect_identical(check("judgmentllm 0.1.0a3\n", expected), expected)
  expect_identical(check("judgmentllm 0.1.0a3\r\n", expected), expected)
  for (version in c("0.1.0a2", "0.1.0a3+private-version-sentinel")) {
    error <- expect_error(
      check(paste("judgmentllm", version), expected),
      class = "pairwisellm_unsupported_backend_version"
    )
    expect_identical(error$expected_version, expected)
    expect_identical(error$version, if (identical(version, "0.1.0a2")) version)
    expect_false(grepl("private-version-sentinel", conditionMessage(error), fixed = TRUE))
  }
  error <- expect_error(
    check("judgmentllm 0.1.0a3\nprivate-version-sentinel", expected),
    class = "pairwisellm_invalid_backend_version"
  )
  expect_false(grepl("private-version-sentinel", conditionMessage(error), fixed = TRUE))
})

test_that("control response parsing preserves payload and rejects bad schemas", {
  parse_control <- pairwiseLLM:::parse_backend_control
  json <- paste0(
    '{"schema_version":1,"command":"runs status","status":"ok","run_id":"001",',
    '"run_status":"failed","artifacts":{},"data":{"count":0,"warning":null},"error":null}'
  )
  response <- parse_control(json, "runs status")
  expect_identical(response$status, "ok")
  expect_identical(response$run_id, "001")
  expect_identical(response$run_status, "failed")
  expect_identical(response$data, list(count = 0L, warning = NULL))
  expect_null(response$error)

  for (version in c("2", '"1"', "1.0")) {
    invalid <- sub('"schema_version":1', paste0('"schema_version":', version), json)
    expect_error(parse_control(invalid, "runs status"), class = "pairwisellm_unsupported_backend_schema")
  }
  for (invalid in c("", "private-output-sentinel", paste0(json, "\n{}"), "[]",
                    sub('"schema_version":1,', "", json, fixed = TRUE),
                    sub('"artifacts":{}', '"artifacts":[]', json, fixed = TRUE),
                    sub('"schema_version":1', '"schema_version":1,"schema_version":1', json))) {
    error <- expect_error(parse_control(invalid, "runs status"),
                          class = "pairwisellm_invalid_backend_control")
    expect_false(grepl("private-output-sentinel", conditionMessage(error), fixed = TRUE))
  }
  expect_error(parse_control(json, "runs list"), class = "pairwisellm_invalid_backend_control")

  extra <- sub('"error":null', '"error":null,"private-extra-field":"private-extra-value"',
               json, fixed = TRUE)
  error <- expect_error(parse_control(extra, "runs status"),
                        class = "pairwisellm_invalid_backend_control")
  expect_identical(conditionMessage(error), "JudgmentLLM returned an invalid control response.")
})

test_that("control parsing preserves partial results and explicit nulls", {
  parse_control <- pairwiseLLM:::parse_backend_control
  partial <- paste0(
    '{"schema_version":1,"command":"run","status":"partial","run_id":"001",',
    '"run_status":"partial","artifacts":{"store":"/durable/store","results_jsonl":null},',
    '"data":{"count":1,"usage":null},',
    '"error":{"category":"partial_completion","message":"Unresolved work.","retryable":false}}'
  )
  response <- parse_control(partial, "run")
  expect_identical(response$status, "partial")
  expect_identical(response$run_status, "partial")
  expect_identical(response$artifacts, list(store = "/durable/store", results_jsonl = NULL))
  expect_identical(response$data, list(count = 1L, usage = NULL))
  expect_identical(response$error, list(category = "partial_completion",
                                       message = "Unresolved work.", retryable = FALSE))
  for (path in c("C:/durable/store", "C:\\durable\\store", "\\\\server\\share\\store")) {
    windows <- sub('"/durable/store"', jsonlite::toJSON(path, auto_unbox = TRUE),
                   partial, fixed = TRUE)
    expect_identical(parse_control(windows, "run")$artifacts$store, path)
  }

  missing <- paste0(
    '{"schema_version":1,"command":"runs status","status":"error","run_id":null,',
    '"run_status":null,"artifacts":{},"data":{},',
    '"error":{"category":"not_found","message":"Run not found.","retryable":false}}'
  )
  response <- parse_control(missing, "runs status")
  expect_null(response$run_id)
  expect_null(response$run_status)
  expect_identical(response$error$category, "not_found")
})

test_that("control parsing rejects malformed common fields without exposing output", {
  parse_control <- pairwiseLLM:::parse_backend_control
  fields <- c(schema_version = "1", command = '"runs status"', status = '"ok"',
              run_id = '"001"', run_status = '"failed"', artifacts = "{}", data = "{}",
              error = "null")
  invalid_values <- list(
    command = c("1", '["runs status"]'),
    status = c("null", '["ok"]', '"success"'),
    run_id = c("42", "true", '["001"]', '{"id":"001"}'),
    run_status = c("1", '["failed"]', '"private-control-sentinel"'),
    artifacts = c("null", '{"store":1}', '{"store":["/durable"]}', '{"store":"relative/path"}',
                  '{"store":"C:relative"}', '{"store":"/one","store":"/two"}'),
    data = c("null", "true", "[]"),
    error = c('"private-control-sentinel"', "false", "[]", "{}",
              '{"category":"execution","message":"Safe message"}',
              '{"category":"private-control-sentinel","message":"Safe message","retryable":false}',
              '{"category":["execution"],"message":"Safe message","retryable":false}',
              '{"category":"execution","message":null,"retryable":false}',
              '{"category":"execution","message":"Safe message","retryable":0}',
              '{"category":"execution","message":"Safe message","retryable":"false"}',
              '{"category":"execution","message":"Safe message","retryable":null}',
              '{"category":"execution","message":"Safe message","retryable":[false]}')
  )
  for (field in names(invalid_values)) {
    for (value in invalid_values[[field]]) {
      malformed <- fields
      malformed[[field]] <- value
      json <- paste0("{", paste(sprintf('"%s":%s', names(malformed), malformed),
                                collapse = ","), "}")
      error <- expect_error(parse_control(json, "runs status"),
                            class = "pairwisellm_invalid_backend_control")
      expect_identical(conditionMessage(error), "JudgmentLLM returned an invalid control response.")
    }
  }
})

test_that("grouped Decisions reject filelock 1.0.1 before launching or writing", {
  skip_if_not_installed("fs")
  skip_if_not_installed("filelock")
  store <- normalizePath(withr::local_tempdir(), winslash = "/")
  backend <- pairwiseLLM:::read_backend_pin()$backend
  seal <- strrep("a", 64L)
  config <- file.path(store, "config.json")
  schedule <- file.path(store, "schedule.json")
  reference <- file.path(store, "run.json")
  pending <- file.path(store, "pending.json")
  identity <- list(backend = backend, run_id = "001", store = store,
                   schedule_file = schedule, schedule_sha256 = seal,
                   preparation_identity = "synthetic")
  write <- pairwiseLLM:::pairwise_write_decisions_record
  write(reference, c(list(kind = "pairwise_grouped_decisions_run", schema_version = 3L,
                          source_manifest_sha256 = seal, configuration_sha256 = seal), identity))
  write(paste0(pending, ".prepare.json"),
        c(list(kind = "pairwise_grouped_decisions_preparation", schema_version = 2L,
               config = config, config_sha256 = seal), identity))
  inventory <- function() tools::md5sum(list.files(store, all.files = TRUE, recursive = TRUE, full.names = TRUE))
  before <- inventory()
  version <- utils::packageVersion
  testthat::local_mocked_bindings(packageVersion = function(pkg, ...) {
    if (identical(pkg, "filelock")) package_version("1.0.1") else version(pkg, ...)
  }, .package = "utils")
  testthat::local_mocked_bindings(
    run_backend_process = function(...) stop("The backend must not launch"),
    pairwise_write_decisions_record = function(...) stop("No record may be written"),
    .package = "pairwiseLLM")
  for (action in list(
    function() prepare_pairwise_decisions_run(config, "002", store, schedule, file.path(store, "new.json")),
    function() recover_pairwise_decisions_preparation(pending),
    function() start_pairwise_decisions_run(reference)
  )) {
    expect_error(action(), "filelock >= 1\\.0\\.2", class = "pairwisellm_backend_dependency_missing")
  }
  expect_identical(inventory(), before)
})

test_that("the setup report diagnoses missing, invalid and unavailable discovery", {
  skip_if_not_installed("fs")
  withr::local_options(pairwisellm.backend = NULL)
  root <- withr::local_tempdir()
  withr::local_envvar(c(PATH = root, R_USER_DATA_DIR = root, PAIRWISELLM_BACKEND = "",
                        OPENAI_API_KEY = "synthetic-setup-key"))
  expect_silent(value <- withVisible(check_setup(provider = "openai", quiet = TRUE)))
  expect_false(value$visible)
  expect_identical(value$value$backend$status, "missing")
  expect_match(value$value$backend$message, "pairwiseLLM::install_backend()", fixed = TRUE)
  expect_identical(value$value$build$status, "not_checked")
  expect_identical(value$value$credentials$status, "present")

  withr::local_envvar(PAIRWISELLM_BACKEND = "./private-path-sentinel")
  expect_message(report <- check_setup(quiet = FALSE, details = TRUE), "PAIRWISELLM_BACKEND")
  expect_identical(report$backend$status, "unusable")
  expect_match(report$backend$message, "check_setup()", fixed = TRUE)
  expect_null(report$backend$executable)
  expect_false(grepl("private-path-sentinel", report$backend$message, fixed = TRUE))

  report <- with_mocked_bindings(
    check_setup(quiet = TRUE),
    requireNamespace = function(package, ...) FALSE,
    .package = "base"
  )
  expect_identical(report$backend$status, "unusable")
  expect_match(report$backend$message, "optional R package fs")
  expect_identical(report$build$status, "not_checked")
})

test_that("setup distinguishes a wrong version from missing or unrecognized identity", {
  pin <- read_backend_pin()
  expected <- pin$openai_comparative_ordinary
  version <- "0.1.0a2"
  payload <- expected$package_payload_sha256
  calls <- 0L
  local_mocked_bindings(
    find_backend_executable = function(executable) "/resolved/judgmentllm",
    run_backend_process = function(executable, args, timeout, max_output_bytes, ...) {
      expect_identical(executable, "/resolved/judgmentllm")
      expect_identical(timeout, 5)
      expect_identical(max_output_bytes, 4096L)
      if (identical(args, "--version")) {
        return(list(status = 0L, stdout = paste("judgmentllm", version)))
      }
      calls <<- calls + 1L
      expect_identical(args, c("installed-identity", "--json"))
      list(status = 0L, stdout = jsonlite::toJSON(list(
        schema_version = pin$schemas$control_envelope, command = "installed-identity",
        status = "ok", error = NULL, run_id = NULL, run_status = NULL,
        artifacts = stats::setNames(list(), character()),
        data = list(installed_identity_version = expected$installed_identity_version,
                    package_version = expected$version, package_payload_sha256 = payload)
      ), auto_unbox = TRUE, null = "null"))
    },
    .package = "pairwiseLLM"
  )
  report <- check_setup(quiet = TRUE, details = TRUE)
  expect_identical(report$backend$status, "incompatible")
  expect_identical(report$backend$version, version)
  expect_identical(report$backend$executable, "/resolved/judgmentllm")
  expect_match(report$backend$message, expected$version, fixed = TRUE)
  expect_identical(report$build$status, "not_checked")
  expect_identical(calls, 0L)

  version <- expected$version
  expect_identical(check_setup(quiet = TRUE, details = TRUE)$build$roles,
                   "openai_comparative_ordinary")
  payload <- "dca5a62ee8ce3c7a302a3a6489a594dae42a76529a9ba4ab1e8b478b0994d791"
  shared <- check_setup(quiet = TRUE, details = TRUE)
  expect_identical(shared$build$status, "verified")
  expect_identical(shared$build$roles, "anthropic_comparative_partitioned_result_reader")
  expect_error(
    pairwise_check_batch_backend_identity(NULL, pin, "anthropic_comparative_partitioned_retry",
                                         "comparative Batch result cuts"),
    class = "pairwisellm_batch_backend_build_mismatch"
  )
  payload <- strrep("0", 64L)
  report <- check_setup(quiet = TRUE)
  expect_identical(report$backend$status, "available")
  expect_identical(report$build$status, "unrecognized")
  expect_null(report$build$package_payload_sha256)
  payload <- "private-output-sentinel"
  report <- check_setup(quiet = TRUE, details = TRUE)
  expect_identical(report$build$status, "unavailable")
  expect_false(grepl(payload, report$build$message, fixed = TRUE))
})

test_that("setup reports only selected credential presence and leaves access unknown", {
  local_mocked_bindings(find_backend_executable = function(executable) {
    stop(errorCondition("JudgmentLLM missing", class = "pairwisellm_backend_not_found",
                        source = "`PATH`"))
  }, .package = "pairwiseLLM")
  withr::local_envvar(c(GOOGLE_API_KEY = "synthetic-setup-key", GEMINI_API_KEY = " \t ",
                       VERTEX_API_KEY = "", OPENAI_API_KEY = "unselected-setup-key"))
  messages <- capture_messages(report <- check_setup("gemini", quiet = FALSE))
  expect_identical(report$credentials$presence, c(GOOGLE_API_KEY = TRUE, GEMINI_API_KEY = FALSE))
  expect_identical(report$credentials$status, "present")
  expect_identical(report$credentials$authentication, "unknown")
  expect_identical(report$credentials$route_access, "unknown")
  expect_false(any(grepl("setup-key|OPENAI_API_KEY", c(messages, capture.output(str(report))))))
  expect_identical(check_setup("vertex", quiet = TRUE)$credentials$status, "missing")
  expect_identical(check_setup("ollama", quiet = TRUE)$credentials$status, "not_applicable")
  expect_identical(check_setup(quiet = TRUE)$credentials$status, "not_checked")
})


test_that("TypeSafe handoff refuses commands outside a sealed start", {
  skip_if_not_installed("fs")
  skip_if_not_installed("processx")
  run <- pairwiseLLM:::run_backend_process
  seal <- paste0("--preparation-seal=", strrep("a", 64L))
  key <- "synthetic-typesafe-sentinel"
  for (args in list(c("runs", "prepare", seal), c("runs", "status", seal),
                    c("results", "open-decisions", seal), c("runs", "start"),
                    c("runs", "start", seal, "--preparation-seal=invalid"))) {
    expect_error(run("unresolved-console", args, typesafe_key = key), class = "simpleError")
  }
  expect_error(run("unresolved-console", c("runs", "start", seal), typesafe_key = key,
                   openai_key = "synthetic-openai-sentinel"), class = "simpleError")
  expect_error(run("unresolved-console", c("runs", "start", seal),
                   typesafe_key = intToUtf8(233L)), class = "simpleError")
})


test_that("bound Jev keys match the pinned printable ASCII rule", {
  valid <- pairwiseLLM:::pairwise_typesafe_start_key_valid
  expect_true(valid(intToUtf8(33:126)))
  invalid <- c("", NA_character_, "key with space", "key\t", "key\n",
               intToUtf8(31L), intToUtf8(127L), intToUtf8(233L),
               paste0("key", intToUtf8(160L)), paste0("key", intToUtf8(8203L)))
  expect_false(any(vapply(invalid, valid, logical(1L))))
})

test_that("setup reports an unverified explicit managed console without launching it", {
  root <- withr::local_tempdir()
  console <- file.path(root, "unverified-console.exe")
  writeLines("incomplete installation", console)
  Sys.chmod(console, "0700")
  local_mocked_bindings(
    judgment_install_root = function() root,
    run_backend_process = function(...) stop("unexpected launch")
  )
  report <- check_setup(executable = console, quiet = TRUE)
  expect_identical(report$backend$status, "unusable")
  expect_match(report$backend$message, "failed verification", fixed = TRUE)
  expect_match(report$backend$message, "install_backend()", fixed = TRUE)
  expect_false(grepl("unverified-console", report$backend$message, fixed = TRUE))
  expect_identical(report$build$status, "not_checked")
})

test_that("a managed path cannot redirect explicit selection to an external console", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  external <- withr::local_tempfile()
  writeLines("synthetic console", external)
  Sys.chmod(external, "0700")
  redirected <- file.path(root, "judgmentllm")
  expect_true(file.symlink(external, redirected))
  local_mocked_bindings(judgment_install_root = function() root)
  expect_identical(find_backend_executable(external), normalizePath(external))
  expect_error(find_backend_executable(redirected), "failed verification")
})
