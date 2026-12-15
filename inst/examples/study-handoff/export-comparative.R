library(pairwiseLLM)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L || !nzchar(trimws(args[[2L]]))) {
  stop("Use Rscript --vanilla export-comparative.R PREPARATION.rds CONDITION NEW_DIR",
       call. = FALSE)
}
saved <- readRDS(args[[1L]])
reference <- saved$reference
schedule <- saved$schedule
condition <- args[[2L]]
out <- args[[3L]]
parent <- normalizePath(dirname(out), mustWork = TRUE)
store <- normalizePath(reference$store, mustWork = TRUE)
if (identical(parent, store) || startsWith(parent, paste0(store, "/")) ||
    !dir.create(out, mode = "0700", showWarnings = FALSE)) {
  stop("Choose a new export directory outside the original store.", call. = FALSE)
}

# The public snapshot call takes its coordinates from the saved reference.
snapshot <- import_pairwise_batch_results(
  schedule, reference$run_id, reference$store, reference$source_manifest_sha256
)
cut <- verify_pairwise_batch_result_cut(reference, snapshot$provenance$manifest$bundle_id)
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

write.csv(coverage$comparisons, file.path(out, "coverage-comparisons.csv"), row.names = FALSE)
write.csv(coverage$essays, file.path(out, "coverage-essays.csv"), row.names = FALSE)
write.csv(coverage$gaps, file.path(out, "coverage-gaps.csv"), row.names = FALSE)
write.csv(occurrences, file.path(out, "occurrences.csv"), row.names = FALSE, na = "")
write.csv(model_rows, file.path(out, "bradley-terry.csv"), row.names = FALSE)
write.csv(usage, file.path(out, "request-usage.csv"), row.names = FALSE, na = "")
saveRDS(list(condition = condition, reference = reference, result_cut = cut, schedule = schedule,
             coverage = coverage, scientific = imported$scientific,
             model_rows = model_rows, usage = usage, usage_summary = usage_summary), file.path(out, "analysis.rds"))
print(usage_summary)
cat(nrow(schedule), "planned,", nrow(model_rows), "admitted,", nrow(coverage$gaps), "gaps.\n")
