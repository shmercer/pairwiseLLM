library(pairwiseLLM)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 4L || !nzchar(trimws(args[[3L]]))) {
  stop("Use Rscript --vanilla export-comparative.R PREPARATION.rds BUNDLE_ID CONDITION NEW_DIR",
       call. = FALSE)
}
saved <- readRDS(args[[1L]])
reference <- saved$reference
schedule <- saved$schedule
if (!identical(reference$backend$package_payload_sha256,
               "0e52a4fee086a03a09e0cf7540124725cb0405d5280ab897a9f36206c483520b") ||
    is.null(schedule)) {
  stop("Supply the original ordinary Gemini preparation reference and R schedule.", call. = FALSE)
}
backend <- pairwisellm_backend()
cut <- verify_pairwise_batch_result_cut(reference, args[[2L]], executable = backend$executable)
imported <- import_pairwise_batch_results(
  schedule, reference = reference, result_cut = cut, executable = backend$executable
)
if (!identical(imported$provenance$manifest$schema_version, 4L)) {
  stop("Supply a named Gemini V4 audit.", call. = FALSE)
}
condition <- args[[3L]]
coverage <- pairwise_batch_coverage(schedule, imported, condition = condition)
bt <- build_bt_data(imported$model)
stopifnot(nrow(bt) == nrow(imported$model))
model_rows <- cbind(imported$model, bt)
model_rows$condition <- rep(condition, nrow(model_rows))
usage <- pairwise_request_usage(imported)

# Keep the typed views and flatten the two-element identity columns for CSV.
occurrences <- imported$scientific
occurrences$condition <- rep(condition, nrow(occurrences))
for (order in c("original_order", "presented_order")) {
  occurrences[[paste0(order, "_first")]] <- vapply(occurrences[[order]], `[[`, "", 1L)
  occurrences[[paste0(order, "_second")]] <- vapply(occurrences[[order]], `[[`, "", 2L)
  occurrences[[order]] <- NULL
}

out <- args[[4L]]
parent <- normalizePath(dirname(out), mustWork = TRUE)
store <- normalizePath(reference$store, mustWork = TRUE)
if (identical(parent, store) || startsWith(parent, paste0(store, "/")) ||
    !dir.create(out, mode = "0700", showWarnings = FALSE)) {
  stop("Choose a new export directory outside the original store.", call. = FALSE)
}
write.csv(coverage$comparisons, file.path(out, "coverage-comparisons.csv"), row.names = FALSE)
write.csv(coverage$essays, file.path(out, "coverage-essays.csv"), row.names = FALSE)
write.csv(coverage$gaps, file.path(out, "coverage-gaps.csv"), row.names = FALSE)
write.csv(occurrences, file.path(out, "occurrences.csv"), row.names = FALSE, na = "")
write.csv(model_rows, file.path(out, "bradley-terry.csv"), row.names = FALSE)
saveRDS(list(condition = condition, reference = reference, result_cut = cut, schedule = schedule,
             coverage = coverage, scientific = imported$scientific,
             model_rows = model_rows, usage = usage), file.path(out, "analysis.rds"))
cat("Run", cut$run_id, "| named audit", cut$bundle_id, "\n")
cat(nrow(schedule), "planned,", nrow(model_rows), "admitted,", nrow(coverage$gaps), "gaps.\n")
