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

## Retry a verified expiration

The backend supports linked retries for the partitioned workflow. A study
with the ordinary single-job receipt has no linked retry control. For a
partitioned run, save the settled original cut and run `inspect_retries()`.
It uses local evidence. For this walkthrough, choose one `pair_uid` whose
row has `eligible` and `dispatch_ready` both set to `TRUE` and represents
one physical request. The script shows how to select the first ready ID.
If there are none, continue with the original analysis. The one-comparison
rule applies to this example. The backend applies its own limits to other
retry workflows.

Run `save_retry_selection(chosen)` with the selected ID, then `retry_study()`
to authorize billable work. The saved file holds the original cut and
occurrence ID and can be created once in the study directory. Keep it after
an interruption, an error, or uncertain acceptance. In a fresh R session,
source the script, set the same `study_dir`, and call `retry_study()` with
your original credential. It reopens the same selection even if a new
inspection would show different eligibility. If an older saved selection
lists several IDs, this walkthrough stops before dispatch and preserves
that file.

Run `collected <- collect_study()` to collect the accepted retry. If the wait
returns early at an original expiration, use `resume_study()` for a bounded
pass and collect again. The original jobs have already settled at this point.
Once both the original jobs and the retry have settled, run
`save_final_cut(collected)` and `final <- analyze_cut("final")`. The example
keeps one active retry selection in the study directory.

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

## Offline verification

The existing source-checkout driver uses the installed pairwiseLLM package
and the [JudgmentLLM #251 fixture and wheel](https://github.com/shmercer/judgmentllm/pull/251).
The wheel SHA-256 is
`d9aec65f7d3e94e5549fb7de2709fc3ba4481c16ccd032823748e0f805a62454`.

```sh
mkdir -p /path/to/scratch/r-library /path/to/scratch/runs
R CMD INSTALL --install-tests --library=/path/to/scratch/r-library .
/path/to/verified-j251/bin/python -IB scripts/check-openai-study-example.py \
  /path/to/j251/scripts/openai_batch_fixture.py \
  /path/to/scratch/r-library /path/to/scratch/runs
```

The driver blocks IP sockets, uses synthetic credentials, and starts a fresh
R process for each step. Its test fixture reduces the partition limit to two
members to create two original jobs. It interrupts collection after the
synthetic wrapper starts and before the transport is reached, then reopens
the partial cut. For the fixture, the command-line `inspect` step also saves
the first dispatch-ready ID for the subsequent retry step. Its `final` step
checks that all originals have been accepted before the bounded resume and
collection pass. The one-job fixture
requires one upload and create and has no retry cut. The interruption check
covers the pre-transport collection boundary. See the
[separate retry and recovery evidence][openai-setup] for acceptance and retry
boundaries.

[openai-setup]: https://github.com/shmercer/pairwiseLLM/blob/master/dev/migration/p4-openai-ordinary-batch.md
[data-guide]: https://github.com/shmercer/pairwiseLLM/blob/master/vignettes/data-and-prompts.Rmd
[study-handoff]: https://github.com/shmercer/pairwiseLLM/tree/master/inst/examples/study-handoff
