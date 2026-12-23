# Compare essays with Anthropic Batch

For a new study using the managed JudgmentLLM installation, use the
[current study Batch example](../study-handoff/README.md#study-batch-with-openai-anthropic-or-gemini-developer).
This example covers the earlier Anthropic Batch pins and their saved runs.

This example uses invented essays and schedules three presentations of one pair:
the original order, its reversal, and a repeat. Edit the texts, criterion, and
prompt in `study.R` for your study. Keep the prompt placeholders and criterion
ID consistent with the schedule. For a different design, give each presentation
a distinct character `pair_uid` and preserve the source and order of reversals
and repeats. See `?write_pairwise_pairs`.

For the historical timed retry workflow on Pop!_OS, use the verified
JudgmentLLM #273 wheel. Copy both example files to a
private working directory on a local filesystem that supports hard links. Set
R's working directory to the copy and choose a new study directory in
`study.R`. Keep that directory at the same path for the life of the study.
Sourcing `study.R` only defines the study and its functions. Preparation,
retry inspection and selection, and reporting from saved results run offline.

```r
system.file("examples", "anthropic-comparative", package = "pairwiseLLM")
source("study.R")
preview <- prepare_study(backend_pin = "anthropic_comparative_retry_wait")
preview
study_status()$batch
```

For the separate larger-input option, use the preparation step at the end of
this guide.

Inspect the saved inputs, `preview.rds`, and the prepared job plan. The accepted
job count should be zero. Assess the number of comparisons, provider pricing,
and permission to send the texts before submission. Actual usage and charges
are unavailable at preparation.

## Submit and finish the original jobs

Set `ANTHROPIC_API_KEY` securely in the R session when ready. Keep the key out of
the script and restore the exact original key for retry dispatch or recovery.
Submission can start billable work. Run it once for this preparation.

```r
submitted <- submit_study()
submitted$data$batch
collected <- collect_study()
collected$exit_status
study_status()$batch
```

Collection contacts Anthropic to read accepted jobs and waits up to 60 seconds.
Exit 3 can mean work is still pending. Inspect status and collect again.
Larger schedules may have queued original jobs listed in
`study_status()$original_jobs`. When ready to authorize additional billable
starts, call `advance_study()` and inspect status before repeating. Once every
original job has been accepted, use `collect_study()` through settlement.

```r
# Optional, after collecting some results. Save one checkpoint to revisit later.
snapshot_study("partial")

# After every original job settles, use the latest collection pass.
snapshot_study("original", collected)
original <- report_study("original")
original$coverage$gaps
```

The original snapshot requires verified collection for every planned original
job. A settled job can contain expired or failed comparisons. The original,
partial, and final snapshots are saved under separate names. Each is kept
once saved. Use `report_study()` with the stage name to reopen it.

If the original submission response was lost, source the script in the same
working directory and check `study_status()`.
`recover_pairwise_batch_receipt(open_study()$reference)` reads a retained
original acceptance locally. If acceptance remains uncertain, leave it for
diagnosis. Continue collection using the same saved preparation.

## Inspect and save a retry selection offline

Inspect the verified original snapshot for expirations. A missing result or an
unverified original source needs collection or diagnosis. Only a verified
expiration can become dispatch-ready. Select by `pair_uid`,
the stable ID of an individual planned presentation, including a reversal or
repeat. Save all ready IDs, a subset of those IDs, or `character()` to record
that no comparisons should be retried. Run this selection step once.

```r
inspection <- inspect_retries()
inspection[, c("pair_uid", "eligible", "dispatch_ready", "reason")]
ready <- inspection$pair_uid[inspection$eligible & inspection$dispatch_ready]
ready
```

After reviewing those rows, choose which IDs to retry. This example saves the
first ready ID. Edit `chosen` to match your decision before saving.

```r
chosen <- head(ready, 1L)
save_retry_selection(chosen)
```

`retry-selection.rds` saves the exact verified original cut and the chosen IDs
together before any follow-up can start. An empty selection sends nothing.
Use the saved original report if you chose no IDs.

## Explicitly start or resume the saved retry

`retry_study()` can start a billable follow-up job. It reads the saved selection
each time. The backend can split a selection across jobs and each call can
advance up to one job. Check `next_action`, collect accepted jobs, and repeat
the same explicit call when directed. Use `collect_study()` for follow-ups.
Once all selected jobs have been accepted, collect again until they settle.

```r
retry <- retry_study()
if (!is.null(retry)) {
  retry$exit_status
  retry$next_action
  collected <- collect_study()
}
```

On a #273 run, when `length(retry$data$retry_shard_ids) > 1L`, the
selection is registered across several jobs. Continue it in one bounded wait
that can collect accepted jobs and start additional jobs as they become ready.

```r
retry <- retry_study(wait_seconds = 600)
retry$status
retry$next_action
```

A timed `"ok"` means verified terminal collection, which can include failed
comparisons. A `"partial"` response can include every create receipt while
results are still pending. Repeat the same timed call to continue. For a
single retry job or a saved #264 study, use the untimed call and collection
above.

After restarting R, source `study.R` in the same working directory. Check
`study_status()`, restore the exact original key, and repeat the
retry using the saved selection. If the first call stopped before
registration, repeat it without `wait_seconds`. The backend holds further
starts while a create remains unresolved. Keep
`preparation.rds`, the inputs, the store, the snapshots, and the selection
file together. If an interrupted session left `retry.lock`, confirm the old
session and its retry process have ended before removing that empty
directory. Then reopen the same saved retry. A second session stops while the
lock exists.

## Reopen the reconciled results and usage

After all selected retries are accepted and collected through settlement, save
and verify the combined snapshot. It preserves the original attempts and
includes the linked follow-ups. The original and partial snapshots remain
available for comparison.

```r
collected <- collect_study()
snapshot_study("final", collected)
result <- report_study("final")
result$scientific_complete
result$scientific
result$coverage$comparisons
result$coverage$essays
result$coverage$gaps
result$model
result$usage
result$usage_summary
```

For a study without retries, use `report_study("original")`. You can source the
script in a fresh session and reopen any saved snapshot without a key. The
planned schedule is the coverage denominator. Review gaps and dispositions
before fitting a model with the admitted Bradley–Terry input. Usage tracks
physical attempts, including failures. An unavailable counter or cost is
`NA`. A reported zero is `0`. Use one snapshot per study for usage totals,
since the final snapshot already includes original attempts.

## Larger Anthropic Batch inputs on Pop!_OS

For a new full-capture study that needs the larger encoded job-input envelope
above 4 MiB and up to 32 MiB per job, use the reviewed
[JudgmentLLM #276 wheel](https://github.com/shmercer/judgmentLLM/pull/276).
Use the same example files with your larger inputs and a new study directory.
Use this preparation in place of the short example's #273 preparation.

```r
source("study.R")
preview <- prepare_study(backend_pin = "anthropic_comparative_large_input_retry")
preview
study_status()$batch
```

Follow the original settlement and offline selection steps above. For #276,
use `retry_study()` with no arguments for both dispatch and restart, and
`collect_study()` for accepted retry work.

For a bounded continuation after one follow-up job is registered, select the
reviewed [JudgmentLLM #279 console](https://github.com/shmercer/judgmentLLM/pull/279)
in `options(pairwisellm.backend = ...)` and repeat the saved retry with
`retry_study(wait_seconds = 600)` and the original key. Keep the same study
and saved selection across interruptions. Select #276 again for the example's
saved-cut publication and reporting steps.

Once the selected retry work settles, `snapshot_study("final", collected)`
publishes the combined evidence and verifies it with `include_retries = TRUE`.
`report_study("original")` and `report_study("final")` each reopen their own
verified cut in a fresh R session without a key. Use the final cut for
cumulative usage. The larger route was exercised with a synthetic service
and blocked network sockets on Pop!_OS.
