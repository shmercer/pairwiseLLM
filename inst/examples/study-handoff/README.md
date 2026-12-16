# Gemini Batch: a writing comparison in RStudio

This example starts with invented writings and three presentations: the original pair, its reversal, and a repeat. Find the installed file with `system.file("examples", "study-handoff", "walkthrough.R", package = "pairwiseLLM")`. Copy `walkthrough.R` into an RStudio project, edit the writings, criterion and schedule, then run it in a fresh R session. It creates a new local folder and an exact prepared preview. Sourcing the file does not submit or collect a job. It also prints model-ready rows for explicitly invented judgments; these are not provider results or coverage of a collected run. Choose a new folder each time you change the inputs; keep the original folder and its contents in place afterwards. If you change `study_dir` in the script, use that same chosen path in every later block, including when reopening the study in a fresh session.

Use an installation with the `gemini_comparative_batch_stream` role. Run `library(pairwiseLLM); check_setup(provider = "gemini", details = TRUE)` to check. See the [installation notes](../../judgmentllm-compatibility.json) and [detailed troubleshooting](troubleshooting.md). The troubleshooting page also describes the separate older path using `prepare-comparative.R` and `export-comparative.R`; those scripts are not needed for this walkthrough. The preview is available during offline preparation, before submission. This route does not provide a separate rendered-only Gemini Batch preview. When availability is `exact`, the printed prompt and request body show the prepared initial request. Check the order and criterion before continuing.

The current route supports one job of up to 16 comparisons. It does not start new attempts for failed comparisons; held multi-job work is not available here. This example uses independent winner-only judgments, no ties or explanations, and a 2,048-token output cap.

## Submit deliberately

Only run this block when you intend to send the job and incur provider charges. Configure `GOOGLE_API_KEY` or `GEMINI_API_KEY` in your session; if both are set, Google takes precedence. Use the same credential and account for collection. These blocks are separate from the sourceable example.

```r
library(pairwiseLLM)
study_dir <- file.path(getwd(), "gemini-writing-study")
saved <- readRDS(file.path(study_dir, "study.rds"))
submitted <- submit_pairwise_batch(saved$reference, pairs = saved$schedule)
```

Run submission once. If the response is interrupted, keep the saved study and proceed to collection; do not submit again. If acceptance cannot be established, the run remains unresolved. See [troubleshooting](troubleshooting.md).

## Wait and collect the same job

In the original session or a fresh R session in the same project, run:

```r
library(pairwiseLLM)
study_dir <- file.path(getwd(), "gemini-writing-study")
saved <- readRDS(file.path(study_dir, "study.rds"))
collected <- collect_pairwise_batch(saved$reference, pairs = saved$schedule,
  credential = "ordinary", wait_seconds = 60, progress = TRUE)
collected$data$batch
collected$data$collection$codes
```

If still pending, run collection again. If the codes include `collection_retry_download_required`, run the next block to resume downloading the **same original accepted output File** into the same saved comparison run. It does not submit a new job. If interrupted again and the same code returns, run it again. The File may be reread to verify earlier rows.

```r
collected <- collect_pairwise_batch(saved$reference, pairs = saved$schedule,
  credential = "ordinary", wait_seconds = 60, progress = TRUE,
  gemini_retry_download = TRUE)
collected$data$batch
collected$data$collection$codes
```

## Review partial or final results

Run this after a collection pass. A snapshot can be partial; repeat after further collection to see later coverage. Save each cut if you need to reopen that exact view later. The original store must remain in place.

```r
ref <- saved$reference
current <- import_pairwise_batch_results(saved$schedule, ref$run_id, ref$store,
  ref$source_manifest_sha256)
cut <- verify_pairwise_batch_result_cut(ref, current$provenance$manifest$bundle_id)
saveRDS(cut, file.path(study_dir, "result-cut.rds"))
results <- import_pairwise_batch_results(saved$schedule, reference = ref, result_cut = cut)
coverage <- pairwise_batch_coverage(saved$schedule, results, condition = "flash-lite")
coverage$comparisons
coverage$essays
coverage$gaps
results$scientific
results$provenance$scientific_complete
results$model                         # admitted comparisons in presented order
build_bt_data(results$model)          # model-ready comparison rows
usage <- pairwise_request_usage(results) # per physical attempt
usage
pairwise_request_usage_summary(usage)
```

For a fresh session, load `saved` as above, read `cut <- readRDS(file.path(study_dir, "result-cut.rds"))`, and rerun the import and analysis lines. Review gaps before modeling: a settled job can contain failures. Usage can be unavailable; count one snapshot per run to avoid counting an attempt twice. The writings are invented; this example does not establish scientific validity or qualify live provider behavior. See the [Data and Prompts article](https://shmercer.github.io/pairwiseLLM/articles/data-and-prompts.html) for analysis.
