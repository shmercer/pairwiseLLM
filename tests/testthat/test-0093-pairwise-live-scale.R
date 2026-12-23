test_that("a study-size comparative live cut reopens in schedule order", {
  root <- Sys.getenv("PAIRWISELLM_TEST_LARGE_LIVE")
  skip_if(!nzchar(root), "Generate the opt-in large live fixture with probe-large-live-cut.py.")
  fixture <- jsonlite::read_json(file.path(root, "fixture.json"))
  connection <- file(file.path(root, "pairs.jsonl"), open = "rb")
  on.exit(close(connection))
  scheduled <- jsonlite::stream_in(connection, verbose = FALSE)
  pairs <- tibble::as_tibble(scheduled[setdiff(names(scheduled), "schema_version")])
  positions <- seq_len(fixture$comparisons)
  usage_rows <- 0L
  known_input <- 0
  known_output <- 0
  admitted <- 0L
  first <- 1L
  peak_page <- 0L

  local_mocked_bindings(
    pairwisellm_backend = function(...) list(schemas = pairwiseLLM:::read_backend_pin()$schemas),
    pairwise_batch_query = function(backend, command, args, ...) {
      if (identical(command, c("results", "provenance"))) return(fixture$provenance)
      stopifnot(identical(command, c("results", "export")),
                "--high-water-mark=100000" %in% args)
      fixture$results
    },
    .package = "pairwiseLLM"
  )
  read_cut <- function(...) import_pairwise_live_results(pairs, fixture$run_id, root, fixture$seal, ...)
  pages <- function(table) {
    n <- nrow(table$scientific)
    rows <- positions[seq.int(first, length.out = n)]
    expected <- ifelse(rows == 100000L, "refused",
                       ifelse(rows == 99999L, "unresolved", "accepted"))
    stopifnot(
      identical(table$scientific$pair_uid, pairs$pair_uid[rows]),
      identical(table$scientific$presented_order, pairs$presented_order[rows]),
      identical(table$scientific$status, expected),
      identical(table$model$winner_pos, 1L + as.integer(table$model$better_id == table$model$B_id)),
      nrow(table$usage) == n, all(table$usage$scientific_slots == 1L),
      !anyDuplicated(table$usage$attempt_id)
    )
    first <<- first + n
    peak_page <<- max(n, peak_page)
    admitted <<- admitted + nrow(table$model)
    usage_rows <<- usage_rows + nrow(table$usage)
    known_input <<- known_input + sum(table$usage$input_tokens, na.rm = TRUE)
    known_output <<- known_output + sum(table$usage$output_tokens, na.rm = TRUE)
  }
  paged <- !identical(Sys.getenv("PAIRWISELLM_TEST_LARGE_LIVE_MODE"), "frame")
  elapsed <- if (paged) {
    system.time(provenance <- read_cut(on_chunk = pages, chunk_size = 2048L))
  } else {
    system.time({
      cut <- read_cut(include_audit = FALSE)
      pages(list(scientific = cut$scientific, model = cut$model, usage = pairwise_request_usage(cut)))
      coverage <- pairwise_coverage(pairs, cut)
      stopifnot(sum(coverage$comparisons$planned) == fixture$comparisons,
                sum(coverage$comparisons$admitted) == 99998L,
                sum(coverage$essays$planned) == 2L * fixture$comparisons,
                nrow(coverage$gaps) == 2L)
      provenance <- cut$provenance
    })
  }
  expect_true(provenance$incomplete_source)
  expect_identical(provenance$manifest$result_high_water_mark, 100000L)
  expect_identical(admitted, 99998L)
  expect_identical(usage_rows, 100000L)
  expect_equal(known_input, 99999 * 20)
  expect_equal(known_output, 99998 * 10)
  if (paged) expect_equal(peak_page, 2048L)
  size <- sum(vapply(provenance$manifest$files, function(x) x$artifact$byte_length, 0)) +
    provenance$export$files[[1L]]$byte_length
  expect_gt(size, 16 * 1024^2)
  rss <- if (file.exists("/proc/self/status")) {
    grep("^VmHWM:", readLines("/proc/self/status"), value = TRUE)
  } else ""
  message(sprintf("Comparative %s: %d scheduled, %d normalized, %d admitted, %d usage rows; %.0f bytes, %.2f s, largest page %d. %s",
                  if (paged) "pages" else "frame", fixture$comparisons, fixture$rows, admitted,
                  usage_rows, size, elapsed[["elapsed"]], peak_page, rss))
})
