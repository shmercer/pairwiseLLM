# Run a small comparative study with OpenAI Batch

Compare two invented proposals to improve a bus stop. The schedule presents
the same pair in its original order, in reverse order, and as an intentional
repeat. Each presentation has its own `pair_uid`, so you can tell
which version received each judgment. Use a separate schedule and run for each
model and settings condition.

## Prepare, submit, and collect one job

Use the development version of pairwiseLLM and its compatible JudgmentLLM
installation on Linux. See the [OpenAI Batch setup and scope][openai-setup].
Preparation and analysis are local. For an authorized provider run, configure
your original `OPENAI_API_KEY` in the R environment. Keep credentials outside
the script and study directory.

Open the installed `walkthrough.R` in R or RStudio. You can find
it with `system.file("examples", "openai-wave-study", "walkthrough.R",
package = "pairwiseLLM")`. Source the script to load its functions, then set
`study_dir` to the absolute path of a new, private directory you will keep between sessions. Run the
lines inside the relevant sections as you work through the example. Sourcing
the whole file makes no provider requests.

1. Run `prepare_study()` and review the printed job count. The preparation
   saves the original schedule and Batch reference in
   `preparation.rds`. Keep the store and input files at their original paths.
2. Run `submit_study()` when you are ready to start the billable Batch job.
3. Run `collected <- collect_study()` to read the accepted job. The default wait
   is two minutes, with polling at the backend's 30-second minimum interval.
   Check `collected$exit_status`. Exit `3` means collection is pending or
   incomplete. Check `study_status()` and collect again later. With exit
   `0`, run `save_original_cut(collected)` to check that all expected jobs
   and result sources have settled, then run
   `original <- analyze_cut("original")`.

After closing R, source the script, set the same `study_dir`, and pick up from
the relevant step. You can reopen a saved cut for analysis without a
credential. For a one-job study with no retry, the settled original cut is
the result you analyze. A settled cut can still contain failures. Review the
disposition of every scheduled presentation before using the Bradley–Terry
input in `original$bt_data`.

## Collect a partial result or advance several jobs

By default, `collect_study()` only reads accepted jobs. To review the results
collected so far, run `save_study_cut("partial")` followed by
`partial <- analyze_cut("partial")`. This labels the export as partial and
keeps the saved original or final cut separate. In another session, run
`analyze_cut("partial")` to reopen the same snapshot.

If preparation returned more than one job, `advance_study()` can start more
billable original jobs when capacity is available during its one-minute wait.
Collect again with the same reference. Repeat as needed until
`save_original_cut(collected)` accepts the settlement evidence. The backend
can end a bounded wait at an earlier expiration before polling a later
accepted job. In that case, run `resume_study()` for a bounded pass, then
collect again. If an original job is still waiting to start, that pass can
start one billable job.

If R closes during collection, reopen the saved reference and use
`collect_study()` to continue reading accepted work. This can include fetching
result data again for the same accepted job. The installed OpenAI workflow
has no separate public R control to force a same-job re-download. Uncertain
upload or create acceptance can hold capacity. Check `study_status()` and keep
the existing store and reference while acceptance remains unresolved.

## Follow one saved run across two jobs in RStudio

### Read a provisioned export offline

Start with a trusted `analysis.rds` exported from a verified saved cut in
section 6. The data in that file come from one snapshot. This path opens
the provisioned export with base R and writes local CSV files. It cannot
dispatch a job or contact OpenAI and incurs no charges.

In a fresh R or RStudio session, edit the two paths below. Use a new output
directory under an existing private directory.

```r
analysis <- readRDS("/path/to/verified/analysis.rds")
analysis$coverage$comparisons
head(analysis$coverage$gaps)
analysis$usage_summary$tokens

out <- "/path/to/private-project/offline-export"
stopifnot(dir.create(out, mode = "0700"))
write.csv(analysis$coverage$comparisons, file.path(out, "coverage.csv"), row.names = FALSE)
write.csv(analysis$judgments, file.path(out, "bradley-terry.csv"), row.names = FALSE)
write.csv(analysis$usage, file.path(out, "request-usage.csv"), row.names = FALSE, na = "")
```

Keep the original RDS for typed IDs and the reference that identifies the
cut. If you have no provisioned export, use the retained synthetic
results as a worked example. The maintainer-only #441 fixture proof ran
with its original socket-isolated harness and reviewed JudgmentLLM #274
backend. It sealed two jobs with 512 and 1 invented comparisons. After
interruption and reopening, ordinary collection admitted 512 of 513
planned comparisons and left the second job waiting. Explicit advancement
started it. The settled cut admitted all 513 comparisons and contained
513 distinct physical attempts, with 10,260 known input tokens and 5,130
known output tokens.

### Run an authorized paid study

Copy [`multi-job.R`](multi-job.R) into your private project. Find the
installed copy with `system.file("examples", "openai-wave-study",
"multi-job.R", package = "pairwiseLLM")`. Edit the two paths in section 1.
Select the lines inside each numbered section as needed. Sourcing the
file or rendering this guide leaves the transport steps inactive.

For this Linux OpenAI Responses route, prepare with
`backend_pin = "openai_comparative_expanded_waves"` and save a
`preparation.rds` list with the original `reference` and `schedule`.
Inspect the job count before submission. The current backend envelope
allows up to 512 requests or 32 MiB per job. The synthetic proof covers
two jobs with small inputs. Qualify a full study with its own materials,
model, account capacity and budget. Use the original configured account
for provider reads and sends.

1. Open the saved preparation and inspect the counts and job states. Run
   section 2 only when authorized to submit the first billable job.
2. Collect with progress in section 3. It reads accepted jobs and never
   submits a job. Waiting jobs remain queued. If you interrupt the local
   wait, accepted provider jobs continue running. Restart R, rerun
   section 1, and collect again from the original reference. Exit 3 can
   persist while the next job waits.
3. After collecting the first job's results, separately authorize and run
   section 4 to allow submission of the next billable job. Inspect status
   after an interrupted advance. If the new job is already accepted,
   continue with ordinary collection. If acceptance is uncertain, retain
   the saved store and reference and check status before any further send.
4. Repeat the collect-only lines in section 5 until settlement, then save
   the verified cut. Section 5 never submits a job. Settlement can include
   terminal failures. Check coverage before fitting a model.
5. Run sections 1 and 6 in a fresh R session to reopen the exact cut locally
   and produce `analysis.rds`. Both sections work without a provider key.
   The Bradley–Terry data and request usage come from that same cut. Use
   one cut per run when totaling usage.

### Recover slow output from an accepted original job

If an accepted job's saved output prefix is slow to replay, reopen the same
`preparation.rds` in a fresh R session. Use the original store and OpenAI
account. Select the reviewed JudgmentLLM #278 console identified by
`openai_comparative_original_output_replay` in the package compatibility
record. This route applies to the original Responses V2 multi-job run from
the preceding section.

```r
saved <- readRDS(file.path(study_dir, "preparation.rds"))
collected <- collect_pairwise_batch(
  saved$reference, executable = replay_console, wait_seconds = 1800
)
collected$data$batch
```

Set `replay_console` to the path of the reviewed executable. Supply an
overall wait above 60 seconds and omit `deadline_seconds`. JudgmentLLM
can spend up to 90 seconds of that wait rereading and verifying a saved
output prefix. Waiting jobs stay queued. Exit 3 can still report partial
results. Use the preparation console to inspect status or publish a local
result cut. You can use the replay console to verify and reopen a named
original cut without the provider credential.

## Retry a verified expiration

Prepare new runs with the installed JudgmentLLM #263 backend. Save the
settled original cut and run `inspect_retries()` to read local eligibility
and reasons. The script selects all ready `pair_uid` values. You can choose a
subset of those IDs. If there are none, continue with the original analysis.
Historical runs prepared with the #251 wave-retry pin still use that pin and
its one-job retry limit. The earlier ordinary single-job receipt route has
no linked retry control in pairwiseLLM.

Run `save_retry_selection(chosen)` with the selected IDs, then
`retry <- retry_study()` to authorize one eligible follow-up job.
JudgmentLLM partitions larger selections under the original limits. Keep
the saved original cut and occurrence IDs after an interruption or uncertain
acceptance. In a fresh R session, source the script, set the same
`study_dir`, and call `retry_study()` with your original credential. This
uses the same selection even if current eligibility has changed.

Read `retry$next_action`, `retry$unresolved_operations` and the selected,
retried and successful counts in `retry$data`. Exit 3 can include a receipt
for the latest accepted follow-up. Run `collected <- collect_study()` to
read accepted jobs. Collection never dispatches a retry. If a wait returns
early at an original expiration, use `resume_study()` for a bounded pass
and collect again. Repeat `retry_study()` as directed to reconcile or
advance the saved selection. After every job has been accepted and all
results have settled, run
`save_final_cut(collected)` and `final <- analyze_cut("final")`. The example
keeps one active retry selection in the study directory.

### Wait for a registered retry selection

For a new run on Linux with the reviewed JudgmentLLM #272 console, start
with `prepare_study(backend_pin = "openai_comparative_retry_wait")`. Follow
the steps above to settle the original jobs and save your selection. The
three-presentation schedule fits in one retry job at normal limits. In a
study with enough verified expirations to span multiple retry jobs, run
these steps with your saved selection.

```r
retry <- retry_study()                    # Register and start the selection.
retry <- retry_study(wait_seconds = 600) # Continue it using the original account.
retry$next_action
```

In a fresh R session, source the script and set the same `study_dir` before
calling the timed step again. Exit 3 means the selection is still pending,
even if all follow-up jobs have been accepted. If the first call stopped
before registration, repeat that call to register the selection. Exit 0
means the selection's results have settled, including any failures. Then
collect and save the combined cut with `save_final_cut(collect_study())`.

## Read the analysis and usage

The analysis RDS includes the scientific dispositions, fit-ready
Bradley–Terry rows, and physical request usage. The observations used for
modeling are accepted judgments. Coverage uses the original schedule as the
denominator. If the coverage helper cannot summarize a verified cut, use the
saved schedule and the imported scientific dispositions to review the gaps.

Use the usage table from the cut you are analyzing. Each physical attempt
appears once, so a retried occurrence can contribute two attempts and still
supply only one reconciled judgment. Successive cuts can contain the same
attempts. The table can include attempts for which no result was observed.
Missing usage or cost stays unknown, and the usage summary reports how many
attempts supplied each counter.

You can also use Rscript for individual steps, for example
`Rscript --vanilla walkthrough.R /path/to/private-study status`. See the
[data and prompts guide][data-guide] for the scientific schedule and the
[comparative study handoff][study-handoff] for related preparation and export
examples.

## Export one saved cut offline

After saving a cut, run this in a fresh R session with the compatible local
backend available. Keep the study inputs and run store at their original
paths. Choose a new output directory under an existing private parent outside
the run store.

```r
study_dir <- "/path/to/private-study"
export_dir <- file.path(study_dir, "export-final")
exporter <- system.file("examples", "study-handoff", "export-comparative.R",
                        package = "pairwiseLLM", mustWork = TRUE)
status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(c(
  "--vanilla", exporter, file.path(study_dir, "preparation.rds"),
  "luna", export_dir, file.path(study_dir, "final-cut.rds")
)))
stopifnot(status == 0L)
```

Use `original-cut.rds` for the settled original jobs or `partial-cut.rds`
for a saved interim view, and choose a new export directory each time. The
fourth argument selects the exact cut. Export needs no provider credential
and can reopen an original cut after the retries have completed.

The coverage CSVs count planned and admitted presentations by criterion and
order. They include essays with zero admitted appearances in the planned
schedule. `occurrences.csv` retains the occurrence IDs, lineage, repetition
index and both orders. `bradley-terry.csv` includes the admitted model rows.
`request-usage.csv` reports each physical attempt once. `usage-tokens.csv`
reports the known subtotal and the number of attempts reporting or missing
each counter. Blank usage values are unknown and reported zeros stay zero.
Use one export per run when totaling usage across conditions because original
and final cuts can share attempts. Read `analysis.rds` to retain typed IDs
with leading zeros and the exact saved reference and cut.

## Offline verification

The existing source-checkout driver uses the installed pairwiseLLM package
and the [JudgmentLLM #263 fixture and wheel](https://github.com/shmercer/judgmentllm/pull/263).
The wheel SHA-256 is
`4b5c39b54a3829602f329f1efbc2bf0d69d7c2fbe66e8888bc504541a9b67287`.

```sh
mkdir -p /path/to/scratch/r-library /path/to/scratch/runs
R CMD INSTALL --install-tests --library=/path/to/scratch/r-library .
/path/to/verified-j263/bin/python -IB scripts/check-openai-study-example.py \
  /path/to/j263/scripts/openai_batch_fixture.py \
  /path/to/scratch/r-library /path/to/scratch/runs
```

The driver blocks IP sockets, uses synthetic credentials, and starts a fresh
R process for each step. Its test fixture reduces the partition limit to two
members to create two original jobs. It interrupts collection after the
synthetic wrapper starts and before the transport is reached, then reopens
the partial cut. For the fixture, the command-line `inspect` step also saves
the dispatch-ready IDs for the subsequent retry step. Its `final` step
checks that all originals have been accepted before the bounded resume and
collection pass. The one-job fixture
requires one upload and create and has no retry cut. The interruption check
covers the pre-transport collection boundary. See the
[separate retry and recovery evidence][openai-setup] for acceptance and retry
boundaries.

The separate timed retry driver uses the [JudgmentLLM #272 fixture and
wheel](https://github.com/shmercer/judgmentllm/pull/272). With that reviewed
wheel installed, run it in the same scratch library and runs directory.

```sh
/path/to/verified-j272/bin/python -IB scripts/check-openai-wave-retry.py \
  --timed /path/to/j272/scripts/openai_batch_fixture.py \
  /path/to/scratch/r-library /path/to/scratch/runs
```

[openai-setup]: https://github.com/shmercer/pairwiseLLM/blob/master/dev/migration/p4-openai-ordinary-batch.md
[data-guide]: https://github.com/shmercer/pairwiseLLM/blob/master/vignettes/data-and-prompts.Rmd
[study-handoff]: https://github.com/shmercer/pairwiseLLM/tree/master/inst/examples/study-handoff
