# Planned comparisons and saved results in RStudio

[Fixed generative comparisons](generative-workflow.md) covers ordinary live,
managed bulk-live and native Batch with an editable installed R script.

## Set up JudgmentLLM

Run `pairwiseLLM::check_setup(quiet = FALSE)` to check the installation.
Both R packages can use the same reviewed backend on PATH. With a current
compatible installation, `pairwiseLLM::pairwisellm_backend(managed = TRUE)`
finds it. For the exact fallback, open the project in the offline bundle from
your study maintainer and run the one-time setup in RStudio.
[Install JudgmentLLM for R](https://github.com/shmercer/judgmentLLM/blob/9d1465eb7c064d4aa1d6373700e18e1b033ba9a1/docs/install-judgmentllm-for-r.md)

```r
source("setup.R")
install_study_backend()
```

Restart RStudio, source `setup.R` again and run `open_study()`. If the console
is unavailable on PATH, use `open_study(use_bundled_backend = TRUE)` in that
project. The current reviewed build is required for newly supported features.

## Ordinary provider-backed Decisions

Source the editable example and prepare a supported route using the shared
installed backend. The example defines data-frame responses, criteria, pairs,
repetitions and reversals. The preparation and exact preview run locally.

```r
source(system.file("examples", "study-handoff", "ordinary-decisions.R",
                   package = "pairwiseLLM", mustWork = TRUE))
spec <- ordinary_decisions_spec()
prepared <- pairwiseLLM::prepare_pairwise_decisions_run(spec)
preview <- pairwiseLLM::preview_pairwise(
  spec, prepared$pairs$backend_pair_uid[[1L]], prepared = TRUE
)
reference <- prepared$saved_reference
```

To execute, configure the ordinary credential for the selected route in your R
session, then explicitly call
`pairwiseLLM::start_pairwise_decisions_run(reference)`. If an interruption
leaves eligible untouched original requests, check
`pairwiseLLM::pairwise_decisions_status(reference)` and explicitly continue
through `pairwiseLLM::resume_pairwise_decisions_run(reference)`.
Use `pairwiseLLM::list_pairwise_runs()` to find a reference in the managed
local data folder. Pass a project path to list references stored elsewhere.

```r
cut <- pairwiseLLM::publish_pairwise_decisions_result_cut(reference = reference)
saveRDS(cut$result_reference, "comparative-result-reference.rds")
```

In a new R session, reopen the exact verified cut with the saved reference.
The import requires no provider credentials. It preserves the complete planned
schedule, admitted comparisons, and physical usage.

```r
cut <- pairwiseLLM::import_pairwise_decisions_result_cut(
  readRDS("comparative-result-reference.rds")
)
pairwiseLLM::pairwise_request_usage_summary(pairwiseLLM::pairwise_request_usage(cut))
```

## Offline Decisions from plan to saved results in RStudio

Install the reviewed R package and shared offline JudgmentLLM bundle supplied
by the study maintainer. Restart RStudio and use the installer's selection if
needed. Run `pairwiseLLM::check_setup(quiet = FALSE)` and
`pairwiseLLM::pairwisellm_backend(managed = TRUE)`. In a joint study,
`rubricLLM::check_setup()` should find the same reviewed console. Copy the
installed script into a local RStudio project and edit the fictional writing
or criteria. Run it with its study folder on qualified private local storage.
[Install JudgmentLLM for R](https://github.com/shmercer/judgmentLLM/blob/9d1465eb7c064d4aa1d6373700e18e1b033ba9a1/docs/install-judgmentllm-for-r.md)

```r
script <- "pairwiseLLM-synthetic-study.R"
if (dir.exists(script)) stop("Choose a project where this script path is available.")
if (!file.exists(script) &&
    !file.copy(system.file("examples", "study-handoff", "synthetic-study.R",
                           package = "pairwiseLLM", mustWork = TRUE),
               script, overwrite = FALSE)) {
  stop("Could not copy the pairwiseLLM example. Check that the project is writable.")
}
file.edit(script)
```

An existing editable copy is opened as-is. Save your edits before running
the example.

```r
source("pairwiseLLM-synthetic-study.R")
cut <- run_synthetic_study()
handoff_sha256 <- cut$provenance$handoff_sha256
writeLines(handoff_sha256, "synthetic-writing-study/handoff.sha256")
```

The script plans and previews eight comparisons across two criteria, both
orientations and two repetitions. It uses ordinary Decisions execution with
the explicit `mock` provider and `synthetic` endpoint. That configuration
cannot fall back to a live provider. Progress reports local responses on
supported systems. Use `prepare_synthetic_study()` with a new folder to stop
after planning and preview.

Ordinary synthetic Decisions uses JSONL schedules. If your schedule is in a
data frame, keep the item and occurrence IDs as character columns and use
`write_pairwise_pairs()` to save a new `.jsonl` file. Then use that path as
`pairs` in `pairwise_spec()` for a new run.

For a fresh RStudio session in the same project, source the script and reopen
the exact cut. Discovery lists recognized runs. The saved digest identifies the
one cut to open. These steps use no credentials or provider connectivity.

```r
source("pairwiseLLM-synthetic-study.R")
handoff_sha256 <- readLines("synthetic-writing-study/handoff.sha256", n = 1L)
cut <- reopen_synthetic_study("synthetic-writing-study", handoff_sha256)
support <- synthetic_bt_data(cut, criterion = "support")
clarity <- synthetic_bt_data(cut, criterion = "clarity")
pairwiseLLM::pairwise_request_usage_summary(pairwiseLLM::pairwise_request_usage(cut))
```

Each analysis table contains four judgments for one criterion. The saved cut
and exports retain all eight judgments and their criterion IDs. Managed runs
keep the portable handoff in `cut-<handoff_sha256>/handoff`. Keep that folder
with the original run reference and saved digest.

### Recover or regenerate a managed publication

In the same RStudio project, run this setup for either recovery path. If you
chose a different study folder, use it here.

```r
library(pairwiseLLM)
study_dir <- file.path(getwd(), "synthetic-writing-study")
reference <- file.path(study_dir, "writing.decisions-run.json")
stopifnot(file.exists(reference))
```

If R loses the publication reply, copy the path printed after
`Reserved managed export directory:` by `save_synthetic_study()`. Use that
directory to recover its receipt with the original saved run reference.

```r
reserved_destination <- readline("Paste the reserved managed export directory: ")
stopifnot(dir.exists(reserved_destination))
cut <- recover_pairwise_decisions_result_cut(reference = reference,
                                             destination = reserved_destination)
handoff_sha256 <- cut$provenance$handoff_sha256
saveRDS(list(reference = reference, handoff_sha256 = handoff_sha256,
             destination = cut$provenance$destination),
        file.path(study_dir, "recovered-receipt.rds"))
```

If publication instead reports that it could not complete and includes
`cut_id = "..."`, copy the sealed cut ID from that message. Use the same
original reference and choose a fresh export directory outside the active
store. The sealed cut ID selects the snapshot to regenerate. Save the
returned handoff digest with the new directory and the original reference
for reopening.

```r
sealed_cut_id <- readline("Paste the reported sealed cut ID: ")
fresh_destination <- file.path(study_dir, "recovered-cut")
stopifnot(grepl("^[a-f0-9]{64}$", sealed_cut_id), !file.exists(fresh_destination))
cut <- publish_pairwise_decisions_result_cut(reference = reference,
                                              destination = fresh_destination,
                                              cut_id = sealed_cut_id)
handoff_sha256 <- cut$provenance$handoff_sha256
saveRDS(list(reference = reference, handoff_sha256 = handoff_sha256,
             destination = cut$provenance$destination),
        file.path(study_dir, "regenerated-cut.rds"))
```

In fresh R, open the reference file from the recovery path you used. This
uses the export directory recorded by that path.

```r
library(pairwiseLLM)
study_dir <- file.path(getwd(), "synthetic-writing-study")
saved <- readRDS(file.path(study_dir, "recovered-receipt.rds"))
# After sealed-cut regeneration, read "regenerated-cut.rds" instead.
cut <- import_pairwise_decisions_result_cut(reference = saved$reference,
                                            handoff_sha256 = saved$handoff_sha256,
                                            destination = saved$destination)
```

Keep the original store, inputs, saved configuration and reference files in
place. If the preparation seal is already saved, call
`pairwise_decisions_status(reference)` for offline inspection. If the local
preparation reply was lost before the seal was saved, use
`recover_pairwise_decisions_run(reference)` instead. It requires proof of the original
preparation and of a clean pre-dispatch state. Both checks are local.

```r
library(pairwiseLLM)
study_dir <- file.path(getwd(), "synthetic-writing-study")
reference <- file.path(study_dir, "writing.decisions-run.json")
pairwise_decisions_status(reference)
# recover_pairwise_decisions_run(reference)  # Only for a missing preparation seal.
# resume_pairwise_decisions_run(reference)   # Explicitly continue eligible original work.
# cut <- save_synthetic_study(study_dir)      # Save the outcomes after inspection.
```

If recovery cannot verify a clean original preparation, keep the saved
materials and inspect the reported failure. Leave that run ID reserved.
A legacy unsealed run can still be opened by its saved cut digest using its
reviewed backend. An independently saved original preparation seal also
permits status inspection or publication via
`save_synthetic_study("synthetic-writing-study", source_manifest_sha256)`.

The export includes one CSV row per planned presentation, one usage CSV row
per physical attempt and an RDS with the analysis-ready result structures.
Read CSV identifiers such as `001` and `007` as character columns. Usage in
this example is simulated and can be unknown. The run incurs no provider
charges. For an authorized provider study, choose its provider, endpoint,
model, execution mode, grouping, controls and credentials in a new project
folder. See [Study Batch with OpenAI, Anthropic or Gemini Developer](#study-batch-with-openai-anthropic-or-gemini-developer)
for the provider Batch workflow.

## Choose a saved-run action

| Action | What it can do |
| --- | --- |
| Find or reopen saved results | `list_pairwise_runs()` shows recognized project runs and their last verified local status. Explicitly open the original saved reference or result cut. No credentials or provider connectivity are needed. |
| Read original provider job status or collect | Use the existing accepted job and original credential. A collection-only pass reads provider status and results without submitting work. |
| Continue original work | An explicit continuation can send authorized untouched work, such as another original Batch wave. An interruption does not by itself authorize continuing. Work with uncertain acceptance is held. |
| Stop locally | A terminal local stop prevents later continuation of the stopped work. Provider cancellation, where available, is a separate action. |
| Retry an eligible failure | Inspect verified eligibility first. Retrying is an explicit request for a new attempt on the selected eligible work. |

If a folder was moved or copied, the verified executable reference may still
require its original location. Open a portable research export with its replay
reader for offline analysis after relocation.

## Gemini Batch walkthrough

This section uses the earlier Gemini V19 walkthrough build.

This example starts with invented writings and three presentations: the original pair, its reversal, and a repeat. Find the installed file with `system.file("examples", "study-handoff", "walkthrough.R", package = "pairwiseLLM")`. Copy `walkthrough.R` into an RStudio project, edit the writings, criterion and schedule, then run it in a fresh R session. It creates a new local folder and an exact prepared preview. Sourcing the file does not submit or collect a job. It also prints model-ready rows for explicitly invented judgments; these are not provider results or coverage of a collected run. Choose a new folder each time you change the inputs; keep the original folder and its contents in place afterwards. If you change `study_dir` in the script, use that same chosen path in every later block, including when reopening the study in a fresh session.

Use an installation with the `gemini_comparative_batch_stream` role. Run `pairwiseLLM::check_setup(provider = "gemini", details = TRUE)` to check. See the [installation notes](../../judgmentllm-compatibility.json) and [detailed troubleshooting](troubleshooting.md). The troubleshooting page also describes the separate older path using `prepare-comparative.R` and `export-comparative.R`; those scripts are not needed for this walkthrough. The preview is available during offline preparation, before submission. This route does not provide a separate rendered-only Gemini Batch preview. When availability is `exact`, the printed prompt and request body show the prepared initial request. Check the order and criterion before continuing.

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

## Study Batch with OpenAI, Anthropic or Gemini Developer

Use the shared managed JudgmentLLM installation for a new study. Restart R
and run `pairwiseLLM::check_setup(quiet = FALSE)` and
`pairwiseLLM::pairwisellm_backend(managed = TRUE)`. The same reviewed console
prepares and runs all three routes. For previously saved historical Batch
runs, use the reviewed build selected for that preparation.

Source [native-batch.R](native-batch.R) and call
`prepare_native_comparisons("my-writing-study", "anthropic")` to seal four
synthetic occurrences without contacting a provider. The helper saves the
original reference and schedule to `prepared.rds`. It uses one original
pair, two repetitions and both presentation orders. Edit its inputs and
criterion for your study. Optional `max_job_requests = 2L` demonstrates a
two-job preparation. For managed Anthropic Messages, add `concurrency = 2L`
to allow two outstanding original jobs after explicit wave advancement.
With concurrency omitted, the backend admits eligible jobs within provider
capacity and invocation limits. Messages defaults to 5,000 physical requests
or 32 MiB of encoded input per job, whichever comes first. Pass
`max_job_requests` or `max_job_input_bytes` to change the targets, up to 25,000
requests and 128 MiB per job on the managed study backend.

```r
# Prepare two jobs on a new original without contacting Anthropic.
prepare_native_comparisons("my-writing-study", "anthropic",
  max_job_requests = 2L, concurrency = 2L)
```

The retry sections in [native-batch.R](native-batch.R) inspect all eligible
pages, choose a complete group, continue a saved operation and reopen named
original and cumulative cuts. Automatic retry defaults to off. Pass
`automatic_retry = TRUE` only if later advancing calls should be able to
start eligible automatic retries. Plain collection reads accepted jobs.

Configure the intended provider credential in R before choosing to submit.
Use `OPENAI_API_KEY` for Responses, `ANTHROPIC_API_KEY` for Messages, or
`GOOGLE_API_KEY` or `GEMINI_API_KEY` for Gemini Developer. Submission and
explicit advancement may incur charges. These calls are separate from the
offline script.

For a new managed Batch store, supply a private local directory on ext4
with barriers (Linux), APFS (Intel macOS), or fixed NTFS (Windows). Use a
short path under your Windows user profile. Your RStudio project and inputs
can stay in their usual locations. Preparation checks the store locally
before provider execution. Keep the original location for recovery.

```r
library(pairwiseLLM)
s <- readRDS("my-writing-study/prepared.rds")
pairwise_batch_status(s$reference)
# Choose this call when ready to submit the original job.
# submit_pairwise_batch(s$reference, pairs = s$pairs)
# Read accepted jobs without starting more.
# partial <- collect_pairwise_batch(s$reference, pairs = s$pairs, wait_seconds = 60)
# Explicitly allow eligible original jobs during the bounded wait.
# For managed Responses this can continue the first job after a
# pre-dispatch failure or with a retained upload receipt.
# original <- collect_pairwise_batch(s$reference, pairs = s$pairs, wait_seconds = 120,
#                                    advance_waves = TRUE)
```

An interrupted command leaves the original store in place. In a new session,
use `list_pairwise_runs("my-writing-study")` to find the saved store and
`pairwise_batch_status(s$reference)` to inspect original jobs without credentials.
For managed OpenAI Responses, fix any reported local problem and explicitly
advance the same reference when the first job is `ready` or `upload_accepted`
and eligible. Use the original configured key. An `acceptance_uncertain`
upload or create stays held for reconciliation. Use plain
`collect_pairwise_batch()` to read independently accepted jobs. Use an Anthropic
`original_only = TRUE` pass when you need its locked original-only audit.
Save the `result_cut` returned by each completed pass whose snapshot you want
to keep. If receipt recovery is pending, recover and collect again for a new cut.

```r
# saveRDS(original$result_cut, "my-writing-study/original-cut.rds")
# cut <- readRDS("my-writing-study/original-cut.rds")
# results <- import_pairwise_batch_results(s$pairs, reference = s$reference, result_cut = cut)
# pairwise_batch_coverage(s$pairs, results)
# pairwise_request_usage(results)
# build_bt_data(results$model)
```

An accepted job can still be awaiting output. Use coverage for planned versus
admitted comparisons and usage for physical attempts. Reopening a saved cut
requires no provider credential and preserves its original scientific outcome.

After the original jobs settle, use `retry_pairwise_batch(s$reference, cut,
inspect = TRUE)` to see verified retry eligibility. On OpenAI or Anthropic,
save the original cut and the exact `pair_uid` selection before calling
`retry_pairwise_batch(s$reference, cut, pair_uids = selected, wait_seconds = 120)`.
An explicit empty vector is rejected locally. Omit `pair_uids` only when you
intend to retry all eligible occurrences. Rehearse all and subset selections
on different original runs. Save whether you used omission or exact IDs with
the original cut. Repeat the same call with the
saved selection to advance an authorized retry after a restart. Save its
`cumulative_cut` separately and reopen it using the original preparation
reference. Gemini Developer retry inspection is available. Dispatch awaits
provider qualification.

### Inspect gaps and export a study table

Use the same reference and saved cut for the full planned schedule and a
physical-attempt ledger. This is a local read. To inspect a cumulative cut
with current eligibility information, also supply the saved original cut as
`original_cut`. In scripts set `quiet = FALSE` for a count of successful,
failed, unresolved and retry-eligible physical attempts.

```r
# report <- inspect_pairwise_batch(s$pairs, s$reference, cut, quiet = FALSE)
# gaps <- subset(report$comparisons, !admitted)
# failed <- subset(report$attempts, outcome == "terminal_failure")
# merge(gaps, failed, by = "pair_uid", all.x = TRUE, sort = FALSE)
# study_table <- report$comparisons
# study_table$presented_order <- vapply(study_table$presented_order,
#   paste, collapse = " > ", FUN.VALUE = character(1))
# study_table$original_order <- vapply(study_table$original_order,
#   paste, collapse = " > ", FUN.VALUE = character(1))
# write.csv(study_table, "my-writing-study/comparison-outcomes.csv", row.names = FALSE)
# write.csv(report$attempts, "my-writing-study/request-attempts.csv", row.names = FALSE)
```

Join comparison rows to your essays by `left_item_id` and `right_item_id` and
to your criterion table by `trait_id`. Retain comparisons without an admitted
judgment in the study table. Report how many comparisons are missing and how
you account for missingness in analysis. Review pending or uncertain jobs
using the same saved run. A terminal Gemini code 13 or 14 can be visible as a
verified candidate while production retry remains gated. Any separately
approved scoring run needs its own recorded design and provenance.

The installed script's `export_native_comparisons()` opens a named cut, saves
a portable research bundle and exports per-attempt records and usage. To read
the original and cumulative cuts later, keep separate directories and the
matching archive reference files. Use the installed script's
`reopen_native_comparisons()` in a clean session. It calls the public
`replay_pairwise_batch_results()` reader. Failed jobs without a
verified File remain separate from verified unsuccessful member results,
pending or incompletely collected work, and unresolved acceptance or
disputed evidence. `report$counts` gives both the number of distinct
terminal jobs and the number of physical attempts they affect.

`job_error_code` reports a verified Gemini Job code when available.
`provider_code` describes verified member evidence. A Job code alone leaves
the comparative judgment missing and supplies no retry candidate. The
diagnostic column describes the verified local state without copying raw
provider text.

## Offline cache inspection

For supported OpenAI Responses and Anthropic Messages native Batch
specifications, the default cache policy is OFF. For an offline comparison of
prepared payloads, set `pairwise_execution(mode = "batch_native",
cache_policy = "explicit", grouping = "independent")` and pass ordered
semantic selectors through `pairwise_prompt(cache_breakpoints = ...)`.
Then call `preview_pairwise(spec, pair_uid, prepared = TRUE)`. An example
selector is `list(list(after = "output_instructions"))`. Anthropic preview
also accepts `anthropic_cache_ttl = "5m"` or `"1h"`.

The preview verifies the original and presented IDs, exact prompt and payload,
and committed cache prefixes. Matching counts describe the bounded preview.
Only observed usage establishes cache activity. Prepare managed OpenAI and
Anthropic explicit-cache runs locally with `prepare_native_comparisons(...,
cache_policy = "explicit")`. Inspect the saved plan, exact preview and original
status. On a supported managed route, explicitly submitting the saved
cache-enabled run uses your configured provider credential and the saved
cache policy. Gemini Developer selected-member retry remains unavailable in
ordinary execution.

For native generative fixed comparisons, prepare
the saved V3 run through `prepare_pairwise_live()` and explicitly launch
or continue it with `resume_pairwise_live_run()` and normal provider
credentials. Preserve the saved reference and original schedule for offline
status and analysis. [Shared public R workflow](https://github.com/shmercer/judgmentLLM/blob/main/docs/study-handoff/public-r-execution.md)
