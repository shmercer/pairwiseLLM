# Fixed comparisons with generative models in RStudio

This example compares two invented essays about online experiences and travel
using one criterion. The fixed schedule contains an original presentation,
its reversal, and an intentional repeat. Each has its own occurrence ID.

## Install and check your setup

Install the reviewed pairwiseLLM R package and a compatible JudgmentLLM
installation. The supported offline bundle is available as a fallback through
your study team. Restart RStudio and run these checks to verify the local
backend. [Installation guide](https://github.com/shmercer/judgmentllm/blob/main/docs/install-judgmentllm-for-r.md)

```r
pairwiseLLM::check_setup(quiet = FALSE)
pairwiseLLM::pairwisellm_backend(managed = TRUE)
```

For launch, configure `OPENAI_API_KEY` in your R environment. You can enter it
in your private user-level `.Renviron` outside the project using a local
editor, then restart R. Keep the file on private local storage with access
limited to your user. The following check reports presence without printing
the key. Use the original account's configured credential for continuation
and remote collection. Local preparation and reopening are credential-free.

```r
pairwiseLLM::check_setup(provider = "openai", quiet = FALSE)
```

Copy the installed example into an RStudio project and edit it before
preparing a run. Point `materials_dir` to a local copy of the supplied essay,
criterion and prompt files if you want to edit those inputs. On Windows use
a short private local NTFS path such as `C:/jllm/cj` for `study_dir`.
On Pop!_OS use a private local ext4 directory. On Intel macOS use a private
local APFS directory.

```r
file.copy(system.file("examples", "study-handoff", "generative-workflow.R",
                      package = "pairwiseLLM"), "generative-workflow.R")
source("generative-workflow.R")
```

## Prepare an exact preview

Choose a mode and run its local preparation. For native Batch, the script
prints validation and planning information before preparing. For live and
bulk-live, saved preparation validates the native configuration and reports
the planned work. Inspect the printed reversed prompt and native schema.
The preview contains essay text. Keep it with your private study files. For
bulk-live the example allows two simultaneous requests. A separate directory
holds each mode's preparation.
The status label `submitted` can appear after a local preparation. For Batch,
check `status$data$batch$accepted_jobs` for provider acceptance.

```r
prepare_comparisons("live")
# prepare_comparisons("bulk_live")
# prepare_comparisons("batch_native")
```

The native Batch default job size is up to 5,000 physical requests or 32 MiB
of encoded input. You can choose smaller jobs or larger supported bounds
before preparation. Leave `batch_capacity` unset to let the provider determine
current availability. If you know that your OpenAI project has 50,000 queued
input tokens available for the selected model, you can use the optional
remaining-allowance setting below. A `"total"` capacity describes the total
allowance, including outstanding work. The backend estimates token demand
locally and reports its known overlapping work. Refresh your own allowance if
other applications also submit to the project.

```r
prepare_comparisons("batch_native", max_job_requests = 2L,
                    max_job_input_bytes = 4L * 1024L^2,
                    batch_capacity = list(basis = "available", amount = 50000L))
```

### Use explicit prompt caching

Use a current managed backend that supports explicit caching for your provider
and mode. In the editable script, set `cache_policy = "explicit"` inside
`pairwise_execution()` and add the following argument inside `pairwise_prompt()`.
Retain the native output mechanism for your route.

```r
cache_breakpoints = list(list(after = "assessment"))
```

Prepare a new saved run and inspect the preview. Preparation is offline.
Executing the prepared cache-on run can incur provider charges. Supported
Gemini Developer runs manage named-cache resources within the saved run.
`gemini_cache_ttl_seconds` sets a lifetime and `gemini_cache_max_creates`
limits attempted creates, including rejected or uncertain attempts. For Batch
the configured lifetime must cover the supported provider queue and processing
window. A reported unresolved create may have incurred a charge. Keep the
original reference for recovery. Gemini cache resource estimates and charges
are reported separately from physical member token usage. Provider-reported
implicit cache hits can appear on cache-off runs.

## Execute or continue the saved work

These calls may incur charges. Use the prepared mode you intend to run. For
ordinary live or managed bulk-live, start from the saved preparation with
`resume_pairwise_live_run()`. Progress appears in R. Change `"live"` to
`"bulk_live"` if that is the mode you prepared.

```r
saved <- open_comparisons("live")
resume_pairwise_live_run(saved$reference, progress = TRUE)
pairwise_live_status(saved$reference)
```

If you interrupt execution, reopen the same reference and inspect status.
Call `resume_pairwise_live_run()` again when you want to advance eligible
untouched work. A send of uncertain acceptance stays unresolved. Local
interruption does not imply remote cancellation.

For native Batch, submit from the prepared reference. Status is a local read.
Collect-only checks accepted jobs and reads results. On the managed backend,
`resume_pairwise_batch()` also reconciles and collects existing work. To
advance eligible originals when capacity becomes available, opt in with
`advance_waves = TRUE` during the wait. On managed OpenAI Responses this
can also continue the first job after a pre-dispatch failure or with its
retained upload receipt. Fix any reported local problem and use the original
reference and configured key.
Use `pairwise_batch_status(reference)` for the saved originals, provider
observations and missing local results. A recorded rate-limit response can
leave acceptance uncertain. Keep the saved reference and collect accepted
jobs without wave advancement until the uncertain operation is reconciled.

```r
batch <- open_comparisons("batch_native")
submit_pairwise_batch(batch$reference, pairs = batch$schedule)
pairwise_batch_status(batch$reference)

collect_pairwise_batch(batch$reference, pairs = batch$schedule,
                       credential = "ordinary", wait_seconds = 60)

# Choose this call when you also want to submit eligible queued jobs.
collect_pairwise_batch(batch$reference, pairs = batch$schedule,
                       credential = "ordinary", wait_seconds = 60,
                       advance_waves = TRUE)
```

For a managed Gemini Developer Batch preparation, pass
`deadline_seconds = 30 * 60` to `submit_pairwise_batch()` for a 30-minute
budget. It includes verifying the saved reference and waiting for the
submission reply. If the reply is unavailable, check the same saved run for
accepted or uncertain work before continuing.

After a stop, timeout or pending reply, keep the same reference. Check the
local status for accepted jobs, queued work and uncertainty. A bounded wait
can leave accepted results to collect. Resume or collect from that reference
as appropriate. Keep the original directory, source
files and reference files in place. An uncertain create needs reconciliation
before another attempt can be considered. If capacity is temporarily
unavailable, the pending originals remain eligible when the provider makes
room. If a sealed job exceeds a chosen allowance, check the allowance and
prepared job size before proceeding.

## Reopen and save analytical results

In a fresh RStudio session, source the same script and use the original
`study_dir`. You can reopen partial or completed results without credentials.
For live and bulk-live, use the saved occurrence schedule to verify which
winners were admitted and which comparisons remain unresolved. Physical
usage belongs to attempts. An unavailable token count or charge stays
missing.

```r
source("generative-workflow.R")
saved <- open_comparisons("live")
results <- read_pairwise_live_run(saved$reference, saved$schedule, include_audit = FALSE)
coverage <- pairwise_coverage(saved$schedule, results)
coverage$comparisons
coverage$gaps
usage <- pairwise_request_usage(results)
saveRDS(list(scientific = results$scientific, model = results$model,
             coverage = coverage, usage = usage, summary = pairwise_request_usage_summary(usage),
             provenance = results$provenance), "comparison-analysis.rds")
```

Once Batch results have been collected, reopen the same original directory.
For a portable verified Batch research export, supply a new `research_dir`
and retain the returned manifest digest. Record a named cut when you want to
reopen the same snapshot later.

```r
batch <- open_comparisons("batch_native")
results <- import_pairwise_batch_results(batch$schedule, reference = batch$reference,
                                         research_dir = "batch-analysis")
coverage <- pairwise_batch_coverage(batch$schedule, results)
usage <- pairwise_request_usage(results)
saveRDS(list(coverage = coverage, usage = usage, export = results$research_export),
        "batch-analysis-summary.rds")
cut <- verify_pairwise_batch_result_cut(batch$reference, results$provenance$manifest$bundle_id)
saveRDS(cut, "batch-cut.rds")
```

In fresh R, use `source("generative-workflow.R")` and
`batch <- open_comparisons("batch_native")` to reopen that exact snapshot:

```r
cut <- readRDS("batch-cut.rds")
results <- import_pairwise_batch_results(batch$schedule, reference = batch$reference,
                                         result_cut = cut)
```

Interactive R shows local verification and assembly progress. Use
`progress = TRUE` to show it in a script. Use `inspect_pairwise_batch()`
separately when you need current retry diagnostics.

These analysis exports can be copied for analysis. Keep the executable stores
and their references in their original locations for continued execution.
For larger generative runs, see `?read_pairwise_live_run` for incremental
result and usage pages.

## Inspect and select a supported Batch retry

Use the original named Batch cut to inspect eligibility without credentials.
Once you have reviewed the eligible statuses, supply only the occurrence IDs
you expressly want to retry. This is a separate billable operation. Keep its
response and repeat collection from the original reference. Retry support
depends on the route and retained evidence.

```r
batch <- open_comparisons("batch_native")
cut <- readRDS("batch-cut.rds")
eligible <- retry_pairwise_batch(batch$reference, cut, inspect = TRUE)
eligible[eligible$dispatch_ready %in% TRUE, ]

# After selecting eligible IDs, pass them explicitly.
# retry_pairwise_batch(batch$reference, cut, pair_uids = c("002"))
```

### Stop and collect

Call `stop_pairwise_live_run(reference)` or `stop_pairwise_batch(reference)`
from a second R session to stop local scheduling on the saved run. The stop
is permanent and needs no provider credential or traffic. Work admitted
before the stop can still settle. Ctrl+C or a timeout interrupts a call
without itself recording a durable stop. Inspect the original saved
reference to see what committed.

On managed OpenAI Responses and Anthropic Messages native Batch,
`cancel_pairwise_batch(reference)` uses the original credential to request
cancellation of a checked set of accepted jobs. Saving a valid cancellation
snapshot also stops local scheduling. A busy executor or unsupported route
refuses the request without queuing it. Stop a busy run locally and let the
executor drain before requesting provider cancellation. The cancellation
reply describes the selected jobs and whether any remain to address.
Acknowledgments can precede late successful results. See
`?cancel_pairwise_batch` for the pass report and when to request another
explicit cancellation. Gemini Developer Batch supports local stop and
original collection. Remote cancellation is unavailable on that route.

Use the original Batch reference and schedule from `open_comparisons()`.
The collect-only call can read accepted jobs with the original configured
credential. Even a stop before any verified job acceptance can return a
named cut.

```r
batch <- open_comparisons("batch_native")
collected <- collect_pairwise_batch(batch$reference, advance_waves = FALSE)
early_cut <- collected$result_cut
saveRDS(early_cut, "batch-stopped-cut.rds")
```

Reopen the cut offline. Coverage includes all planned comparisons. The
usage table counts each physical attempt once. Use one cut per run for
usage totals.

```r
early_cut <- readRDS("batch-stopped-cut.rds")
early <- import_pairwise_batch_results(
  batch$schedule, reference = batch$reference, result_cut = early_cut
)
coverage <- pairwise_batch_coverage(batch$schedule, early)
usage <- pairwise_request_usage(early)
early$scientific
coverage$comparisons
usage
```

When accepted jobs may have settled, collect again with the original
credential and keep the later cut separately. The earlier cut still opens
with its original evidence.

```r
later <- collect_pairwise_batch(batch$reference, advance_waves = FALSE, wait_seconds = 15)
later_cut <- later$result_cut
saveRDS(later_cut, "batch-later-cut.rds")
earlier <- import_pairwise_batch_results(
  batch$schedule, reference = batch$reference, result_cut = early_cut
)
latest <- import_pairwise_batch_results(
  batch$schedule, reference = batch$reference, result_cut = later_cut
)
```
