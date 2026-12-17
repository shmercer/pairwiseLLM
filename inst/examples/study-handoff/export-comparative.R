library(pairwiseLLM)

args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% c(3L, 4L) || !nzchar(trimws(args[[2L]]))) {
  stop("Use Rscript --vanilla export-comparative.R PREPARATION.rds CONDITION NEW_DIR [SAVED_CUT.rds]",
       call. = FALSE)
}
saved <- readRDS(args[[1L]])
reference <- saved$reference
schedule <- saved$schedule
condition <- args[[2L]]
out <- path.expand(args[[3L]])
parent <- normalizePath(dirname(out), winslash = "/", mustWork = TRUE)
store <- normalizePath(reference$store, winslash = "/", mustWork = TRUE)
out <- file.path(parent, basename(out))
path_key <- if (.Platform$OS.type == "windows") tolower else identity
directory_prefix <- function(path) paste0(sub("/$", "", path_key(path)), "/")
if (startsWith(directory_prefix(parent), directory_prefix(store)) ||
    file.exists(out)) {
  stop("Choose a new export directory outside the original store.", call. = FALSE)
}

export_study <- function() {
  reserved <- FALSE
  complete <- FALSE
  on.exit(if (reserved && !complete) unlink(out, recursive = TRUE), add = TRUE)
  reserve_output <- function() {
    if (!dir.create(out, mode = "0700", showWarnings = FALSE)) {
      stop("Choose a new writable export directory outside the original store.", call. = FALSE)
    }
    TRUE
  }

  if (length(args) == 4L) {
    cut <- readRDS(args[[4L]])
    if (is.null(cut)) stop("Supply a saved result cut.", call. = FALSE)
  } else {
    reserved <- reserve_output()  # A current snapshot can publish an audit in the store.
    snapshot <- import_pairwise_batch_results(
      schedule, reference$run_id, reference$store, reference$source_manifest_sha256
    )
    cut <- verify_pairwise_batch_result_cut(reference, snapshot$provenance$manifest$bundle_id)
  }
  imported <- import_pairwise_batch_results(schedule, reference = reference, result_cut = cut)
  coverage <- pairwise_batch_coverage(schedule, imported, condition = condition)
  bt <- build_bt_data(imported$model)
  model_rows <- cbind(imported$model, bt)
  model_rows$condition <- rep(condition, nrow(model_rows))
  usage <- pairwise_request_usage(imported)
  usage_summary <- pairwise_request_usage_summary(usage)

  # Keep the typed views and flatten the two-element identity columns for CSV.
  occurrences <- imported$scientific
  occurrences$condition <- rep(condition, nrow(occurrences))
  for (order in c("original_order", "presented_order")) {
    occurrences[[paste0(order, "_first")]] <- vapply(occurrences[[order]], `[[`, "", 1L)
    occurrences[[paste0(order, "_second")]] <- vapply(occurrences[[order]], `[[`, "", 2L)
    occurrences[[order]] <- NULL
  }

  if (!reserved) reserved <- reserve_output()

  write_table <- function(rows, name, na = "NA") {
    write.csv(rows, file.path(out, paste0(name, ".csv")), row.names = FALSE, na = na)
  }
  write_table(coverage$comparisons, "coverage-comparisons")
  write_table(coverage$essays, "coverage-essays")
  write_table(coverage$gaps, "coverage-gaps")
  write_table(occurrences, "occurrences", na = "")
  write_table(model_rows, "bradley-terry")
  write_table(usage, "request-usage", na = "")
  if (length(args) == 4L) write_table(usage_summary$tokens, "usage-tokens", na = "")
  saveRDS(list(condition = condition, reference = reference, result_cut = cut, schedule = schedule,
               coverage = coverage, scientific = imported$scientific, model_rows = model_rows,
               usage = usage, usage_summary = usage_summary), file.path(out, "analysis.rds"))
  complete <- TRUE

  print(usage_summary)
  cat(nrow(schedule), "planned,", nrow(model_rows), "admitted,", nrow(coverage$gaps), "gaps.\n")
}

export_study()
