test_that("model compatibility registry has a stable unique schema", {
  path <- system.file("extdata", "model_compatibility.csv", package = "pairwiseLLM")
  registry <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  expected <- c(
    "backend", "provider", "model_id", "endpoint", "live_tested",
    "batch_tested", "reasoning_mode", "package_version", "test_date",
    "status", "notes", "official_catalog_url"
  )

  expect_identical(names(registry), expected)
  expect_true(all(registry$status %in% c(
    "tested-current", "tested-legacy", "retired", "unverified"
  )))
  expect_true(all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", registry$test_date)))
  expect_false(anyDuplicated(registry[c(
    "backend", "model_id", "endpoint", "reasoning_mode", "test_date"
  )]) > 0L)
  decision <- registry$endpoint %in% c("decisions", "systemone")
  expect_true(all(registry$package_version[!decision] == "1.3.1"))
  qualified <- registry[decision, ]
  expect_equal(nrow(qualified), 2L)
  expect_setequal(paste(qualified$backend, qualified$model_id, qualified$endpoint),
                  c("openai gpt-6-luna decisions", "typesafe jev-1.13.0 systemone"))
  expect_true(all(qualified$package_version == "1.6.0"))
  expect_true(all(qualified$test_date == "2026-10-16"))
  expect_identical(as.logical(qualified$live_tested), c(TRUE, TRUE))
  expect_identical(as.logical(qualified$batch_tested), c(FALSE, FALSE))
  expect_true(all(grepl("^https://", registry$official_catalog_url)))
})

test_that("provider smoke matrix covers live and implemented batch surfaces", {
  path <- system.file("extdata", "model_smoke_matrix.csv", package = "pairwiseLLM")
  skip_if(!nzchar(path), "Repository smoke matrix is unavailable in installed-package tests.")
  matrix <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)

  expect_identical(names(matrix), c(
    "test_id", "backend", "provider", "model_id", "mode", "endpoint",
    "request_profile", "reasoning_mode", "env_var", "catalog_status",
    "catalog_checked_on", "catalog_url"
  ))
  expect_false(anyDuplicated(matrix$test_id) > 0L)
  expect_setequal(unique(matrix$backend[matrix$mode == "live"]), c(
    "openai", "anthropic", "gemini", "vertex", "together", "typesafe"
  ))
  expect_setequal(unique(matrix$backend[matrix$mode == "batch"]), c(
    "openai", "anthropic", "gemini"
  ))
  expect_true(all(matrix$env_var %in% c(
    "OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GEMINI_API_KEY",
    "VERTEX_API_KEY", "TOGETHER_API_KEY", "TYPESAFE_API_KEY"
  )))
})

test_that("dated provider smoke evidence is internally consistent", {
  matrix_path <- system.file("extdata", "model_smoke_matrix.csv", package = "pairwiseLLM")
  live_path <- system.file(
    "extdata", "model_smoke_results_2026-09-05.csv", package = "pairwiseLLM"
  )
  batch_path <- system.file(
    "extdata", "model_batch_smoke_results_2026-09-05.csv", package = "pairwiseLLM"
  )
  skip_if(
    !all(nzchar(c(matrix_path, live_path, batch_path))),
    "Repository smoke evidence is unavailable in installed-package tests."
  )
  evidence <- rbind(
    utils::read.csv(live_path, stringsAsFactors = FALSE),
    utils::read.csv(batch_path, stringsAsFactors = FALSE)
  )
  matrix <- utils::read.csv(matrix_path, stringsAsFactors = FALSE)

  expect_false(anyDuplicated(evidence$test_id) > 0L)
  historical <- matrix[matrix$catalog_checked_on == "2026-09-05", ]
  expect_setequal(evidence$test_id, historical$test_id)
  expect_true(all(evidence$status %in% c("passed", "failed-error-row", "failed-remote")))
  passed <- evidence$status == "passed"
  expect_true(all(evidence$status_code[passed] == 200L))
  parsed_winner <- as.character(evidence$parsed_winner) %in% c("TRUE", "1")
  expect_true(all(parsed_winner[passed]))
  expect_false(any(parsed_winner[!passed]))
  expect_true(all(evidence$test_date == "2026-09-05"))
  expect_true(all(evidence$catalog_checked_on == "2026-09-05"))
})

test_that("Task 07 export audit and reference grouping cover every export", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  audit_path <- file.path(root, "tasklists", "evidence", "07-export-audit.csv")
  skip_if(
    !file.exists(audit_path),
    "Tasklist evidence is unavailable in installed-package tests."
  )

  namespace <- readLines(file.path(root, "NAMESPACE"), warn = FALSE)
  exports <- sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", namespace, value = TRUE))
  audit <- utils::read.csv(audit_path, stringsAsFactors = FALSE, check.names = FALSE)
  expected_workflows <- c(
    "pairing/data", "prompts/traits", "live backends", "batch backends",
    "normalization", "cost", "bias", "frequentist models", "Bayesian models",
    "adaptive lifecycle", "adaptive inspection", "persistence", "Ollama"
  )
  audit_fields <- c(
    "title_purpose", "arguments", "return_value", "side_effects", "failures",
    "example", "workflow_links", "terminology", "roxygen_source"
  )

  expect_false(anyDuplicated(audit[["function"]]) > 0L)
  expect_setequal(audit[["function"]], exports)
  expect_setequal(unique(audit$workflow), expected_workflows)
  expect_true(all(audit$priority %in% c("high", "standard")))
  expect_true(all(vapply(audit[audit_fields], function(x) all(nzchar(x)), logical(1L))))

  pkgdown <- readLines(file.path(root, "_pkgdown.yml"), warn = FALSE)
  reference_start <- grep("^reference:$", pkgdown)
  reference_text <- pkgdown[seq.int(reference_start + 1L, length(pkgdown))]
  reference_names <- sub(
    "^[[:space:]]*- [[:space:]]*", "",
    grep("^      - [a-zA-Z]", reference_text, value = TRUE)
  )
  additional_topics <- c(
    "example_writing_samples", "example_writing_samples1000", "example_writing_pairs",
    "example_writing_results", "example_openai_batch_output",
    "print.pairwiseLLM_cost_estimate", "print.adaptive_state", "pairwiseLLM"
  )
  expect_setequal(reference_names, c(exports, additional_topics))
  expect_false(anyDuplicated(reference_names) > 0L)
})

test_that("every exported function has workflow links and family metadata", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  pairing_source <- file.path(root, "R", "pairing.R")
  skip_if(
    !file.exists(file.path(root, "NAMESPACE")) || !file.exists(pairing_source),
    "Repository Roxygen sources are unavailable in installed-package tests."
  )
  pairing_lines <- readLines(pairing_source, warn = FALSE)
  skip_if(
    !any(grepl("^make_pairs <- function", pairing_lines)) ||
      !any(grepl("^#' @export", pairing_lines)),
    "Original repository Roxygen sources are unavailable in coverage tests."
  )
  exports <- sub(
    "^export\\((.*)\\)$", "\\1",
    grep("^export\\(", readLines(file.path(root, "NAMESPACE")), value = TRUE)
  )
  sources <- list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE)

  for (fun in exports) {
    found <- FALSE
    for (source in sources) {
      lines <- readLines(source, warn = FALSE)
      idx <- grep(paste0("^[[:space:]]*", fun, " <- function"), lines)
      if (length(idx) != 1L) {
        next
      }
      found <- TRUE
      export_idx <- max(which(seq_along(lines) < idx & grepl("^#' @export", lines)))
      block_start <- max(c(
        0L,
        which(seq_along(lines) < export_idx & !grepl("^#'", lines))
      )) + 1L
      block <- lines[block_start:export_idx]
      shared <- grep("^#' @rdname ", block, value = TRUE)
      if (length(shared)) {
        topic <- sub("^#' @rdname ", "", shared)
        manual <- readLines(file.path(root, "man", paste0(topic, ".Rd")))
        expect_true(any(grepl("\\\\seealso", manual)), info = fun)
        expect_true(any(grepl("\\\\concept", manual)), info = fun)
      } else {
        expect_true(any(grepl("@seealso", block)), info = fun)
        expect_true(any(grepl("@family", block)), info = fun)
      }
      break
    }
    expect_true(found, info = fun)
  }
})

test_that("Task 07 workflow articles retain their public contracts", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  skip_if(
    !file.exists(file.path(root, "vignettes", "bayesian-btl.Rmd")),
    "Repository vignette sources are unavailable in installed-package tests."
  )
  read_article <- function(name) {
    paste(readLines(file.path(root, "vignettes", name), warn = FALSE), collapse = "\n")
  }
  bayes <- read_article("bayesian-btl.Rmd")
  data_prompts <- read_article("data-and-prompts.Rmd")
  recovery <- read_article("provider-controls-and-recovery.Rmd")
  adaptive <- read_article("adaptive-pairing.Rmd")

  expect_true(grepl("build_btl_results_data", bayes, fixed = TRUE))
  expect_true(all(vapply(c("btl", "btl_e", "btl_b", "btl_e_b"), function(x) {
    grepl(paste0('`"', x, '"`'), bayes, fixed = TRUE)
  }, logical(1L))))
  expect_true(grepl("register_prompt_template", data_prompts, fixed = TRUE))
  expect_true(grepl("normalized results", data_prompts, fixed = TRUE))
  expect_true(grepl("failed_attempts", recovery, fixed = TRUE))
  expect_true(grepl("ensure_only_ollama_model_loaded", recovery, fixed = TRUE))
  expect_true(grepl("2026-09-05", recovery, fixed = TRUE))
  expect_true(grepl("adaptive_rank_start", adaptive, fixed = TRUE))
  expect_true(grepl("internal scenario harness is test", adaptive, fixed = TRUE))
})

test_that("active documentation excludes retired IDs and removed controls", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  skip_if(
    !file.exists(file.path(root, "README.Rmd")),
    "Repository documentation sources are unavailable in installed-package tests."
  )
  sources <- c(
    file.path(root, "README.Rmd"),
    list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE),
    setdiff(
      list.files(file.path(root, "vignettes"), pattern = "[.]Rmd$", full.names = TRUE),
      file.path(root, "vignettes", "prompt-template-bias.Rmd")
    )
  )
  text_by_file <- lapply(sources, readLines, warn = FALSE)
  r_sources <- grepl("/R/[^/]+[.]R$", sources)
  text_by_file[r_sources] <- lapply(
    text_by_file[r_sources],
    function(x) x[grepl("^#'", x)]
  )
  text <- unlist(text_by_file, use.names = FALSE)

  retired_ids <- paste(
    "gemini-3-pro-preview|claude-4-5-sonnet|deepseek-ai/DeepSeek-V3|",
    "moonshotai/Kimi-K2-Instruct-0905|Qwen3-235B-A22B-Instruct-2507-tput",
    sep = ""
  )
  expect_false(any(grepl(retired_ids, text)))
  expect_false(any(grepl("multi_spoke_mode|hub_lock_mode", text)))
})

test_that("all R Markdown chunks parse, including unevaluated examples", {
  skip_if_not_installed("knitr")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  skip_if(
    !file.exists(file.path(root, "README.Rmd")),
    "Repository documentation sources are unavailable in installed-package tests."
  )
  sources <- c(
    file.path(root, "README.Rmd"),
    list.files(file.path(root, "vignettes"), pattern = "[.]Rmd$", full.names = TRUE)
  )

  for (source in sources) {
    code <- tempfile(fileext = ".R")
    knitr::purl(source, output = code, documentation = 0L, quiet = TRUE)
    expect_no_error(parse(code))
  }
})

test_that("release documentation keeps navigation and citation contracts", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  skip_if(
    !file.exists(file.path(root, "README.Rmd")),
    "Repository documentation sources are unavailable in installed-package tests."
  )

  readme <- paste(readLines(file.path(root, "README.Rmd"), warn = FALSE), collapse = "\n")
  pkgdown <- paste(readLines(file.path(root, "_pkgdown.yml"), warn = FALSE), collapse = "\n")
  description <- read.dcf(file.path(root, "DESCRIPTION"))
  vignette_paths <- list.files(
    file.path(root, "vignettes"), pattern = "[.]Rmd$", full.names = TRUE
  )
  vignette_text <- lapply(vignette_paths, function(path) {
    paste(readLines(path, warn = FALSE), collapse = "\n")
  })

  version <- unname(description[1L, "Version"])
  stable_version <- sub("[.]9[0-9]{3}$", "", version)
  citation <- paste(readLines(file.path(root, "inst", "CITATION")), collapse = "\n")
  codemeta <- jsonlite::fromJSON(file.path(root, "codemeta.json"))
  news <- readLines(file.path(root, "NEWS.md"))
  expect_match(citation, paste("R package version", version), fixed = TRUE)
  expect_match(readme, paste0("(Version ", stable_version, ")"), fixed = TRUE)
  expect_match(readme, paste0("shmercer/pairwiseLLM@v", stable_version), fixed = TRUE)
  expect_identical(codemeta$version, version)
  expect_identical(codemeta$citation$description, paste("R package version", version))
  news_headings <- news[grepl("^# ", news)]
  if (!identical(version, stable_version)) {
    expect_identical(news_headings[[1L]], paste("# pairwiseLLM", version))
    news_headings <- news_headings[-1L]
  }
  expect_identical(news_headings[[1L]], paste("# pairwiseLLM", stable_version))
  expect_true(grepl("badge/dynamic/regex", readme, fixed = TRUE))
  expect_true(grepl("raw.githubusercontent.com", readme, fixed = TRUE))
  expect_true(grepl("## Research Studies Using pairwiseLLM", readme, fixed = TRUE))
  expect_true(grepl("https://osf.io/preprints/edarxiv/4k9r8_v2", readme, fixed = TRUE))
  expect_false(grepl("https://osf.io/preprints/edarxiv/4k9r8_v1", readme, fixed = TRUE))

  expect_true(grepl("guides", pkgdown, fixed = TRUE))
  expect_true(grepl("Statistical Design", pkgdown, fixed = TRUE))
  expect_false(grepl("provider_batch", pkgdown, fixed = TRUE))
  expect_false(grepl("modeling_bias", pkgdown, fixed = TRUE))
  expect_false(grepl("template_positional_bias", pkgdown, fixed = TRUE))
  expect_true(grepl("articles/prompt-template-bias.html", pkgdown, fixed = TRUE))

  judgmentllm_guides <- c("researcher-comparison", "judgmentllm-settings",
                         "judgmentllm-live", "judgmentllm-batch", "native-decisions")
  expect_true(all(paste0(judgmentllm_guides, ".Rmd") %in% basename(vignette_paths)))
  expect_length(vignette_paths, 16L + length(judgmentllm_guides))
  expect_true(all(vapply(vignette_text, function(text) {
    normalized <- gsub("\n> ", " ", text, fixed = TRUE)
    grepl("Citation", normalized, fixed = TRUE) &&
      grepl("[R package vignette]. Comprehensive R Archive Network", normalized, fixed = TRUE) &&
      grepl("https://doi.org/10.32614/CRAN.package.pairwiseLLM", text, fixed = TRUE)
  }, logical(1L))))

  design_text <- paste(
    vignette_text[grepl("(within-set-adaptive|adaptive-linking-design)[.]Rmd$", vignette_paths)],
    collapse = "\n"
  )
  expect_false(grepl("## Applied Example", design_text, fixed = TRUE))
  expect_false(grepl("## Foundational References", design_text, fixed = TRUE))
  expect_false(grepl("## Foundational references", design_text, fixed = TRUE))
  expect_false(grepl("4k9r8_v1", design_text, fixed = TRUE))

  elo_source <- paste(
    readLines(file.path(root, "R", "elo_model.R"), warn = FALSE), collapse = "\n"
  )
  expect_true(grepl(
    'if (requireNamespace("EloChoice", quietly = TRUE))', elo_source, fixed = TRUE
  ))
  bt_helper_source <- paste(
    readLines(file.path(root, "R", "bt_helpers.R"), warn = FALSE), collapse = "\n"
  )
  expect_true(grepl(
    'if (requireNamespace("sirt", quietly = TRUE))', bt_helper_source, fixed = TRUE
  ))
  expect_true(grepl(
    'if (requireNamespace("BradleyTerry2", quietly = TRUE))',
    bt_helper_source,
    fixed = TRUE
  ))
})

test_that("integrated CJ guide links the existing topic documentation", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  path <- file.path(root, "vignettes", "adaptive-cj-workflow.Rmd")
  skip_if_not(file.exists(path), "Source vignette unavailable in installed-package tests")
  guide <- paste(readLines(path, warn = FALSE), collapse = "\n")
  topics <- c("getting-started", "bayesian-btl", "adaptive-pairing",
    "within-set-adaptive-design", "bt-bootstrap")
  for (topic in topics) {
    expect_match(guide, paste0(topic, ".html"), fixed = TRUE)
    source <- paste(readLines(file.path(root, "vignettes", paste0(topic, ".Rmd"))), collapse = "\n")
    expect_match(source, "adaptive-cj-workflow.html", fixed = TRUE)
  }
  for (topic in c("fit_bt_model", "scale_separation_reliability", "bootstrap_bt_model",
      "fit_bayes_btl_mcmc", "adaptive_rank", "adaptive_results_history",
      "summarize_refits", "predict.pairwiseLLM_bt_lapse")) {
    rd <- paste(readLines(file.path(root, "man", paste0(topic, ".Rd"))), collapse = "\n")
    expect_match(rd, "adaptive-cj-workflow.html", fixed = TRUE)
  }
  for (term in c("Five related questions", "Scale Separation Reliability (SSR)",
      "Bayesian BTL and EAP reliability", "Empirical recovery and scale dispersion",
      "Held-out predictive evaluation", "Schedule-aware parametric bootstrap",
      "Experimental lapse and positional-bias model matching",
      "base", "expand_locality", "uncertainty_pool", "dup_relax", "global_safe")) {
    expect_match(guide, term, fixed = TRUE)
  }
  expect_false(grepl("ELLIPSE|D108|R-libs|ellipse-adaptive-pairing|pairwiseLLM:::", guide))
})

test_that("standalone Bayesian BTL vignette uses current summary columns", {
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
  skip_if(
    !file.exists(file.path(root, "vignettes", "bayesian-btl.Rmd")),
    "Repository documentation sources are unavailable in installed-package tests."
  )
  vignette <- paste(
    readLines(file.path(root, "vignettes", "bayesian-btl.Rmd"), warn = FALSE),
    collapse = "\n"
  )

  expect_true(grepl(
    '"round_id", "total_pairs", "diagnostics_pass"',
    vignette,
    fixed = TRUE
  ))
  expect_false(grepl('"total_pairs_done"', vignette, fixed = TRUE))
})

test_that("README output records the current README source hash", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  skip_if(
    !file.exists(file.path(root, "README.Rmd")),
    "Repository documentation sources are unavailable in installed-package tests."
  )
  source <- readLines(file.path(root, "README.Rmd"), warn = FALSE)
  output <- readLines(file.path(root, "README.md"), warn = FALSE)
  marker_pattern <- "<!-- README-source-md5: [0-9a-f]{32} -->"
  source_marker <- grep(marker_pattern, source, value = TRUE)
  output_marker <- grep(marker_pattern, output, value = TRUE)

  expect_length(source_marker, 1L)
  expect_identical(output_marker, source_marker)

  normalized <- sub(marker_pattern, "<!-- README-source-md5: PENDING -->", source)
  path <- tempfile()
  writeLines(normalized, path, useBytes = TRUE)
  expected <- unname(tools::md5sum(path))
  recorded <- sub("^<!-- README-source-md5: ([0-9a-f]{32}) -->$", "\\1", source_marker)
  expect_identical(recorded, expected)
})

test_that("README article navigation is portable and uses descriptive labels", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  skip_if(
    !file.exists(file.path(root, "README.Rmd")),
    "Repository documentation sources are unavailable in installed-package tests."
  )
  source <- readLines(file.path(root, "README.Rmd"), warn = FALSE)
  readme <- paste(source, collapse = "\n")
  concepts_start <- match("## Try an offline example", source)
  vignettes_start <- match("## Existing guides and statistical background", source)
  vignettes_end <- match("## Research Studies Using pairwiseLLM", source)

  expect_false(any(grepl("^title:", source)))
  expect_identical(sum(grepl("^# pairwiseLLM:", source)), 1L)
  expect_false(grepl('vignette("', readme, fixed = TRUE))
  expect_false(anyNA(c(concepts_start, vignettes_start, vignettes_end)))
  expect_lt(concepts_start, vignettes_start)
  expect_lt(vignettes_start, vignettes_end)

  vignette_navigation <- paste(
    source[seq.int(vignettes_start + 1L, vignettes_end - 1L)],
    collapse = "\n"
  )

  article_slugs <- c(
    "getting-started",
    "data-and-prompts",
    "provider-controls-and-recovery",
    "bayesian-btl",
    "adaptive-cj-workflow",
    "bt-bootstrap",
    "rubric-calibration",
    "advanced-batch-workflows",
    "prompt-template-bias",
    "model-compatibility",
    "within-set-adaptive-design",
    "adaptive-linking",
    "adaptive-linking-design"
  )
  article_urls <- paste0(
    "vignettes/",
    article_slugs,
    ".Rmd"
  )
  expect_true(all(vapply(
    article_urls,
    grepl,
    logical(1L),
    x = vignette_navigation,
    fixed = TRUE
  )))
})

test_that("corrected documentation examples retain their contracts", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  skip_if(
    !file.exists(file.path(root, "README.Rmd")),
    "Repository documentation sources are unavailable in installed-package tests."
  )
  adaptive <- readLines(file.path(root, "vignettes", "adaptive-pairing.Rmd"), warn = FALSE)
  advanced <- readLines(
    file.path(root, "vignettes", "advanced-batch-workflows.Rmd"),
    warn = FALSE
  )

  expect_true(any(grepl('id_col = "ID"', adaptive, fixed = TRUE)))
  expect_false(any(grepl('id_col = "sample_id"', adaptive, fixed = TRUE)))
  expect_true(any(grepl("dplyr::select(", advanced, fixed = TRUE)))
  expect_identical(nrow(pairwiseLLM::make_pairs(pairwiseLLM::example_writing_samples)), 190L)
  expect_identical(pairwiseLLM:::adaptive_defaults(20L)$refit_pairs_target, 20L)
})

test_that("Task 06 documentation distinguishes statistics and estimator inputs", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  skip_if(
    !file.exists(file.path(root, "README.Rmd")),
    "Repository documentation sources are unavailable in installed-package tests."
  )
  readme <- paste(readLines(file.path(root, "README.Rmd"), warn = FALSE), collapse = "\n")
  bias <- paste(
    readLines(file.path(root, "vignettes", "prompt-template-bias.Rmd"), warn = FALSE),
    collapse = "\n"
  )
  getting_started <- paste(
    readLines(file.path(root, "vignettes", "getting-started.Rmd"), warn = FALSE),
    collapse = "\n"
  )

  recovery <- paste(
    readLines(file.path(root, "vignettes", "provider-controls-and-recovery.Rmd"), warn = FALSE),
    collapse = "\n"
  )
  expect_true(grepl("mean output tokens", recovery, fixed = TRUE))
  expect_true(grepl("budget_quantile", recovery, fixed = TRUE))
  expect_true(grepl("vignettes/provider-controls-and-recovery.Rmd", readme, fixed = TRUE))
  expect_false(grepl("using median output tokens", getting_started, fixed = TRUE))
  expect_true(grepl("exact paired test", bias, fixed = TRUE))
  expect_true(grepl("non-significant test as evidence", bias, fixed = TRUE))
  expect_true(grepl("provider calls ran were not recorded", bias, fixed = TRUE))
  expect_true(grepl("compute_reverse_consistency()` does not group", bias, fixed = TRUE))
})

test_that("practical adaptive vignette keeps the wrapper-first within-set contract", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  skip_if(
    !file.exists(file.path(root, "vignettes", "adaptive-pairing.Rmd")),
    "Repository vignette sources are unavailable in installed-package tests."
  )
  adaptive <- readLines(file.path(root, "vignettes", "adaptive-pairing.Rmd"), warn = FALSE)
  text <- paste(adaptive, collapse = "\n")

  expect_gte(sum(grepl("adaptive_rank\\(", adaptive)), 4L)
  expect_true(grepl("n_steps = 22L", text, fixed = TRUE))
  expect_true(grepl("refit_pairs_target` is 20", text, fixed = TRUE))
  expect_true(grepl("validate_session_dir(session_dir)", text, fixed = TRUE))
  expect_true(grepl("load_adaptive_session(session_dir)", text, fixed = TRUE))
  expect_true(grepl("adaptive_results_history(out$state)", text, fixed = TRUE))
  expect_true(grepl("model = \"gpt-5.6-luna\"", text, fixed = TRUE))
  expect_true(grepl('endpoint = "responses"', text, fixed = TRUE))
  expect_true(grepl("utils::read.csv(", text, fixed = TRUE))
  expect_true(grepl('Sys.getenv("OPENAI_API_KEY")', text, fixed = TRUE))
  expect_true(grepl("live$items[, c(", text, fixed = TRUE))
  expect_true(grepl("live$refits[, c(", text, fixed = TRUE))
  expect_true(grepl("judge_invalid_reason", text, fixed = TRUE))
  expect_true(grepl("prompt_tokens", text, fixed = TRUE))
  expect_true(grepl("completion_tokens", text, fixed = TRUE))
  expect_true(grepl("include_raw = TRUE", text, fixed = TRUE))
  expect_true(grepl("resume = FALSE", text, fixed = TRUE))
  expect_true(grepl("resume = TRUE", text, fixed = TRUE))
  expect_gte(sum(grepl("session_dir = live_session", adaptive, fixed = TRUE)), 2L)

  linking_only_controls <- c(
    "run_mode =", "hub_id =", "phase_a_mode =", "phase_a_artifacts =",
    "linking_samples", "link_stage_log"
  )
  expect_false(any(vapply(
    linking_only_controls,
    function(control) grepl(control, text, fixed = TRUE),
    logical(1L)
  )))

  expect_identical(pairwiseLLM:::adaptive_defaults(2L)$refit_pairs_target, 20L)
  expect_identical(pairwiseLLM:::adaptive_defaults(20L)$refit_pairs_target, 20L)
})

test_that("linking guides advertise only supported explicit-evidence workflows", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  paths <- file.path(root, "vignettes", c("adaptive-linking.Rmd", "adaptive-linking-design.Rmd"))
  skip_if_not(all(file.exists(paths)))
  for (path in paths) {
    text <- paste(readLines(path, warn = FALSE), collapse = "\n")
    for (term in c("prepare_link_input()", "fit_link()", "start_link_session()",
        "fixed_shape_offset", "gaussian_posterior_bridge", "joint_offset")) expect_match(text, term, fixed = TRUE)
    expect_false(grepl("anchored_joint_spoke_prior|anchored_joint_sd_floor|hard-locked hub", text))
  }
})

test_that("within-set design vignette tracks current adaptive contracts", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  path <- file.path(root, "vignettes", "within-set-adaptive-design.Rmd")
  skip_if(
    !file.exists(path),
    "Repository vignette sources are unavailable in installed-package tests."
  )

  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  active_sources <- c(
    file.path(root, "README.Rmd"),
    file.path(root, "vignettes", "adaptive-pairing.Rmd"),
    file.path(root, "_pkgdown.yml")
  )
  active_text <- paste(unlist(lapply(active_sources, readLines, warn = FALSE)), collapse = "\n")

  expect_false(file.exists(file.path(
    root, "vignettes", "bayesian-btl-adaptive-pairing-design.Rmd"
  )))
  expect_false(grepl("bayesian-btl-adaptive-pairing-design", active_text, fixed = TRUE))
  expect_true(grepl("within-set-adaptive-design", active_text, fixed = TRUE))
  expect_true(grepl("B_{\\mathrm{refit}}=\\operatorname{clamp}", text, fixed = TRUE))
  expect_true(grepl("not classical test-score", text, fixed = TRUE))
  expect_true(grepl("## Foundational concepts", text, fixed = TRUE))
  expect_false(grepl("## How to read this document", text, fixed = TRUE))
  acronym_definitions <- c(
    "comparative judgment (CJ)",
    "Bradley--Terry--Luce (BTL)",
    "Markov chain Monte Carlo (MCMC)",
    "expected a posteriori (EAP)",
    "effective sample size (ESS)"
  )
  expect_true(all(vapply(
    acronym_definitions,
    function(definition) grepl(definition, text, fixed = TRUE),
    logical(1L)
  )))
  stage_explanations <- c(
    "`anchor_link` (anchor link)",
    "`long_link` (long link)",
    "`mid_link` (mid link)",
    "`local_link` (local link)",
    "Conceptual example of one adaptive step"
  )
  expect_true(all(vapply(
    stage_explanations,
    function(explanation) grepl(explanation, text, fixed = TRUE),
    logical(1L)
  )))
  phase_b_mentions <- gregexpr("linking Phase B", text, fixed = TRUE)[[1L]]
  expect_lte(sum(phase_b_mentions > 0L), 1L)

  selector <- pairwiseLLM:::adaptive_defaults(100L)
  expect_identical(selector$refit_pairs_target, 50L)
  expect_identical(selector$round_pairs_target, 25L)
  expect_identical(selector$anchor_frac_total, 0.10)
  expect_identical(selector$anchor_count_min, 10L)
  expect_identical(
    c(selector$anchor_top_weight, selector$anchor_mid_weight, selector$anchor_bottom_weight),
    c(0.30, 0.40, 0.30)
  )
  expect_identical(selector$dup_max_obs, 2L)
  expect_identical(selector$dup_max_obs_relaxed, 3L)
  expect_identical(c(selector$p_long_low, selector$p_long_high), c(0.10, 0.90))

  btl <- pairwiseLLM:::.adaptive_btl_defaults(100L)
  expect_identical(btl$model_variant, "btl_e_b")
  expect_identical(btl$ess_bulk_min, 400)
  expect_identical(btl$ess_bulk_min_near_stop, 1000)
  expect_identical(btl$eap_reliability_min, 0.90)
  expect_identical(btl$stability_lag, 2L)
  expect_identical(btl$theta_corr_min, 0.95)
  expect_identical(btl$theta_sd_rel_change_max, 0.10)
  expect_identical(btl$rank_spearman_min, 0.95)

  scores <- stats::setNames(seq(100, 1), as.character(seq_len(100L)))
  anchors <- pairwiseLLM:::.adaptive_select_rolling_anchors(scores, selector)
  expect_length(anchors, 10L)

  stan_dir <- system.file("stan", package = "pairwiseLLM")
  for (model in c("btl.stan", "btl_e.stan", "btl_b.stan", "btl_e_b.stan")) {
    stan <- paste(readLines(file.path(stan_dir, model), warn = FALSE), collapse = "\n")
    expect_true(grepl("theta_raw - mean(theta_raw)", stan, fixed = TRUE))
    expect_true(grepl("theta_raw ~ normal(prior_mean, prior_sd)", stan, fixed = TRUE))
  }
})

test_that("adaptive-linking design vignette tracks the normative Phase A/B contract", {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  path <- file.path(root, "vignettes", "adaptive-linking-design.Rmd")
  skip_if(
    !file.exists(path),
    "Repository vignette sources are unavailable in installed-package tests."
  )

  design <- readLines(path, warn = FALSE)
  text <- paste(design, collapse = "\n")
  practical <- paste(
    readLines(file.path(root, "vignettes", "adaptive-linking.Rmd"), warn = FALSE),
    collapse = "\n"
  )
  pairing_guide <- paste(
    readLines(file.path(root, "vignettes", "adaptive-pairing.Rmd"), warn = FALSE),
    collapse = "\n"
  )
  pairing_design <- paste(
    readLines(file.path(root, "vignettes", "within-set-adaptive-design.Rmd"), warn = FALSE),
    collapse = "\n"
  )
  pkgdown <- paste(readLines(file.path(root, "_pkgdown.yml"), warn = FALSE), collapse = "\n")
  readme <- paste(readLines(file.path(root, "README.Rmd"), warn = FALSE), collapse = "\n")

  vignette_titles <- c(
    "Guide: Adaptive Pairing" = pairing_guide,
    "Design: Adaptive Pairing" = pairing_design,
    "Guide: Adaptive Linking" = practical,
    "Design: Adaptive Linking" = text
  )
  for (title in names(vignette_titles)) {
    source <- vignette_titles[[title]]
    expect_true(grepl(paste0('title: "', title, '"'), source, fixed = TRUE))
    expect_true(grepl(paste0("VignetteIndexEntry{", title, "}"), source, fixed = TRUE))
  }

  pkgdown_labels <- c(
    'text: "Guide: Adaptive Pairing"',
    'text: "Guide: Adaptive Linking"',
    'text: "Design: Adaptive Pairing"',
    'text: "Design: Adaptive Linking"'
  )
  pkgdown_positions <- vapply(
    pkgdown_labels,
    function(label) regexpr(label, pkgdown, fixed = TRUE)[[1L]],
    integer(1L)
  )
  expect_true(all(pkgdown_positions > 0L))
  expect_true(all(diff(pkgdown_positions) > 0L))

  expect_true(grepl("adaptive-linking-design.html", practical, fixed = TRUE))
  expect_true(grepl("adaptive-linking-design", pkgdown, fixed = TRUE))
  expect_true(grepl("vignettes/adaptive-linking-design.Rmd", readme, fixed = TRUE))
  expect_true(grepl("adaptive-linking.html", text, fixed = TRUE))
  expect_true(grepl("within-set-adaptive-design.html", text, fixed = TRUE))

  required_sections <- c(
    "## Coordinates, identification, and the judge model",
    "## E1: fixed-shape offset",
    "## E2: full-covariance Gaussian posterior bridge",
    "## E3: single-use joint-offset model",
    "## Evidence, prediction, and uncertainty contracts",
    "## Selection, probes, and stopping",
    "## Persistence, multiple spokes, and rubric transport"
  )
  expect_true(all(vapply(
    required_sections,
    function(section) grepl(section, text, fixed = TRUE),
    logical(1L)
  )))

  for (id in c("fixed_shape_offset", "gaussian_posterior_bridge", "joint_offset")) {
    expect_match(text, id, fixed = TRUE)
    expect_match(practical, id, fixed = TRUE)
  }
  expect_match(text, "pairwiseLLM_unsupported_legacy_link_state", fixed = TRUE)
  expect_match(text, "Adaptive Phase B D-optimal execution is unavailable", fixed = TRUE)
  expect_null(pairwiseLLM:::.adaptive_controller_defaults(300L)$link_estimation_mode)
})
