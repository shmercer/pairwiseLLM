# Compare essays with Anthropic Batch

This example prepares three presentations of one pair: the original order,
its reversal, and a repeat. It uses invented essays. Edit the texts, criterion
and prompt in `study.R` for your study. Keep the placeholders in the prompt
and the criterion ID consistent with the schedule. For a different design,
edit the schedule carefully: each presentation needs a distinct character ID,
and reversals and repeats retain their source and order. Review the schedule
before submission. See `?write_pairwise_pairs` for its fields.

Use a compatible pairwiseLLM and JudgmentLLM study installation. In RStudio,
locate the example, copy **both files** to a private working directory, open
`study.R`, edit it, and source it. Sourcing defines functions; it does not
submit a job. Set your working directory to that copy. Keep the generated
study directory at its original path, including the input files, store and
`preparation.rds`. Use a new directory if you change inputs after preparation.

```r
system.file("examples", "anthropic-comparative", package = "pairwiseLLM")
pairwiseLLM::check_setup("anthropic", details = TRUE, quiet = FALSE)
source("study.R")
```

Check that the installation is compatible. A credential-presence check does
not establish provider authentication. Preview and preparation run offline:

```r
preview <- prepare_study()
preview
study_status()$batch
```

Inspect `preview.rds` and the saved inputs. The example's three comparisons
fit in one original job. Preparation does not submit it; the accepted job
count should be zero. The prompt preview is not a cost estimate. Assess the
number of comparisons, provider pricing, privacy and data permissions before
sending; token use and actual charges are not known at preparation.

## Submit and collect one job

Set `ANTHROPIC_API_KEY` securely in the R session when you are ready; do not
put a key in the script. Use the same provider account for later collection.
Submission starts a potentially billable job. Run it once for this saved
preparation.

```r
submitted <- submit_study()  # Billable provider action
submitted$data$batch
```

Collect only reads accepted original jobs; it does not start queued jobs.
The wait is bounded to 60 seconds. A timeout or pending status does not mean the
job failed; inspect status and collect again. Collection contacts the provider.
Progress uses the platform-aware default.

```r
collected <- collect_study()
collected$exit_status  # 3: pending or incomplete; 0: pass settled
collected$data$batch
study_status()$original_jobs
```

## Restart and recover

After an interruption, open R in the same working directory, source `study.R`,
and inspect `study_status()` using the original saved preparation. Do not
prepare or submit again. For a lost submission response, the following reads
a retained acceptance locally; it does not submit. If no acceptance was
retained and acceptance is uncertain, leave the job unresolved for diagnosis
rather than submitting again. Restore the same account credential before
collection, then run `collect_study()` again.

```r
saved <- open_study()
recovered <- recover_pairwise_batch_receipt(saved$reference)
study_status()$original_jobs
```

## Optional: multiple original jobs

Larger schedules may be partitioned into multiple original jobs. The number
of comparisons and encoded input size both affect the number of jobs. Inspect
the prepared job plan before submission. Only one job may be outstanding for
the run. Inspect `study_status()$original_jobs` and `study_status()$batch` for
prepared and accepted jobs. Collect-only reads accepted jobs. When you
explicitly approve additional billable starts, run the following and repeat as
needed, checking status between passes:

```r
advanced <- advance_study()  # Can start another billable original job
advanced$data$batch
```

These passes start original jobs. Inspect scientific coverage after settlement.
To retry verified expirations across several follow-up jobs, prepare a new
study with the `anthropic_comparative_partitioned_retry` pin and the verified
JudgmentLLM #264 wheel. On a fresh study directory, use
`prepare_study(backend_pin = "anthropic_comparative_partitioned_retry")`
in step 1. Submit and settle the originals before saving a verified original
cut and selecting occurrences.

```r
saved <- open_study()
snapshot_study()
original_cut <- readRDS(file.path(study_dir, "selected-cut.rds"))
eligibility <- retry_pairwise_batch(saved$reference, original_cut, inspect = TRUE)
selected <- eligibility$pair_uid[eligibility$dispatch_ready]
retry <- retry_pairwise_batch(saved$reference, original_cut, pair_uids = selected)
retry$next_action
collect_study()
```

Save `original_cut` and `selected` together. After collecting each accepted
job through settlement, repeat the same retry call explicitly to advance.
If a create remains unresolved, the backend holds the remaining jobs. After
the selection has been accepted and collected, save a new snapshot for the
cumulative results.

## Select a snapshot and inspect results

After collection, `snapshot_study()` selects and verifies the current local
snapshot and saves its reference. It may be partial. Calling it again replaces
the selected reference with a new snapshot, so save a copy first if you need
both. To select an earlier snapshot, use its saved identifier explicitly with
`verify_pairwise_batch_result_cut()` and save the returned reference; there is
no automatic final-cut selection. Keep the original preparation and store.

```r
snapshot_study()
result <- report_study()
result$scientific_complete
result$scientific
result$coverage$comparisons
result$coverage$essays
result$coverage$gaps
result$model
result$usage
# Later, even in a clean R session without a key:
readRDS(file.path("anthropic-study", "analysis.rds"))
```

A settled pass (exit 0) can still include terminal failures; inspect coverage.
The scientific schedule is the coverage denominator, including reversals and
repeats. Inspect gaps and status before fitting a model; `result$model` is the
admitted Bradley–Terry input, not proof that the design is complete. Physical
usage has one row per observed attempt, including failures. `NA` means a
counter or cost was unavailable, while zero means a reported zero. Count one
snapshot per run to avoid counting the same attempts twice. The saved
`analysis.rds` can be reopened without credentials. For a fresh import, source
`study.R` and call `report_study()` with the original store and selected cut
in place.
