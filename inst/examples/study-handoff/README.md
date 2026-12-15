# Gemini Batch comparative judgment with a saved R reference

Preview a comparison of two invented essays, prepare a job locally, and
follow the same job through submission, collection and analysis. Preview and
preparation run offline. The submission and collection sections are for a
researcher with separate approval to use the Gemini Developer API.

## Find the installed backend

Use a pairwiseLLM installation with the streamed Gemini Batch workflow
introduced in [#419]. Install the reviewed JudgmentLLM backend with its Gemini
dependencies and put its console on your `PATH` before starting R, or select
its path with `PAIRWISELLM_BACKEND`. The [installation and compatibility notes]
give the exact build. The same backend supports the Gemini Batch workflow
in rubricLLM [#139].

```r
library(pairwiseLLM)
check_setup(provider = "gemini", details = TRUE, quiet = FALSE)
```

Look for a verified build with the `gemini_comparative_batch_stream` role.
The credential check reports local presence. Provider authentication and
route access are checked only when you use the service.

## Author, preview and prepare offline

Find the example directory with
`system.file("examples", "study-handoff", package = "pairwiseLLM")`.
Copy its two R scripts and three synthetic input files to a private working
directory. Edit the two invented texts in `essays-synthetic.csv`, the
criterion name and description in `criteria-synthetic.yaml`, and the task
in `prompt-synthetic.txt`. Keep the template placeholders and pass the YAML
criterion's `trait_id` in the command. The script uses the CSV order for the
first presentation and keeps essay IDs as character strings.

```sh
Rscript --vanilla prepare-comparative.R essays-synthetic.csv criteria-synthetic.yaml prompt-synthetic.txt support_for_claim example-run
```

Open `example-run/preview-reversed.txt` to review the rendered criterion and
the reversed essay order. To inspect the exact request and its schema, use
`readRDS("example-run/preview.rds")$data$requests[[1L]]` in R. In the
reversed presentation, `essay_01` refers to the second CSV row. The schedule
presents one pair three times in the original order, its reversal, and a
repeat of the original order. Preview and preparation leave zero
accepted jobs. If you revise inputs after previewing, prepare a new directory.

This example uses Flash-Lite, independent winner-only native JSON Schema,
full capture, cache off, and a 2,048-token output cap. Ties and explanations
are disabled, and thinking and sampling overrides are omitted. The streamed
route supports one job with up to 16 comparisons, 16 MiB of input, and a
result File up to 8 MiB with at most 512 KiB per JSONL frame. Keep the entire
`example-run/` directory at its original path, including its staged sources,
store and `preparation.rds` with the reference and schedule.

## Submit only when you intend to start the job

With data and cost approval, configure the Gemini Developer key in your R
session using `GOOGLE_API_KEY` or `GEMINI_API_KEY`. Google takes precedence if
both are set. Use the same variable and value across submission and
collection, including after restarting R.

Run this block once for this preparation. It uploads the prepared inputs
and requests a billable job.

```r
library(pairwiseLLM)
saved <- readRDS("example-run/preparation.rds")
submitted <- submit_pairwise_batch(saved$reference, pairs = saved$schedule)
```

If R exits during submission, go to collection using the same saved
preparation. The collector can recover a retained create acknowledgment.
If acceptance is uncertain and no acknowledgment was retained, the run
stays unresolved for diagnosis.

## Wait, collect and resume from the saved reference

Run this block in the original R session or in a fresh session from the same
workspace. Collection reads the original job, polls within the time you
allow, and imports ready results into the local store. `progress = TRUE`
requests progress on the supported Linux console.

```r
library(pairwiseLLM)
saved <- readRDS("example-run/preparation.rds")
collected <- collect_pairwise_batch(
  saved$reference, pairs = saved$schedule, credential = "ordinary",
  wait_seconds = 60, progress = TRUE
)
collected$data$batch
collected$data$collection$codes
```

If the wait ends with work pending or R reports a lost collection response,
run the collection block again on the saved preparation. If
`collected$data$collection$codes` contains
`"collection_retry_download_required"`, use the block below instead. It
authorizes one bounded download pass against the original accepted job.
This is the same recovery after restarting R. A resumed download may need
to reread the File to verify previously collected rows.

```r
library(pairwiseLLM)
saved <- readRDS("example-run/preparation.rds")
collected <- collect_pairwise_batch(
  saved$reference, pairs = saved$schedule, credential = "ordinary",
  progress = TRUE, gemini_retry_download = TRUE
)
collected$data$batch
collected$data$collection$codes
```

If that pass reports the same code after another interruption, run the
one-pass block again. Use ordinary collection for other pending work.
Each block uses the original reference without resubmission. Remote
cancellation and retry of individual comparisons are outside this workflow.

## Export and reopen the scientific results offline

From the same workspace, snapshot the run's current locally collected
evidence. This creates a local audit in the original store. Use a separate condition label for each model and settings
combination. The script saves the verified snapshot reference with the
original reference and schedule in `analysis.rds`.

```sh
Rscript --vanilla export-comparative.R example-run/preparation.rds flash-lite example-analysis
```

- `occurrences.csv` preserves all planned presentations, reversal and
  repeat lineage, scientific status, and any admitted winner and position.
  Read IDs as character to preserve leading zeros.
- `coverage-comparisons.csv` and `coverage-essays.csv` count planned and
  admitted comparisons by criterion and presentation order or essay.
  `coverage-gaps.csv` lists excluded occurrences and their scientific status.
- `bradley-terry.csv` contains admitted rows with their selected attempt IDs.
  A `result` of 1 means `object1` won and 0 means `object2` won, in the
  presented order. Check coverage and subset by condition and criterion
  before fitting.
- `request-usage.csv` records physical attempts. The typed usage and summary
  in `analysis.rds` distinguish reported zeros from unavailable token counts.
  Count usage from one snapshot per run, since later snapshots can include
  the same attempts.

A settled collection pass can include failures. Check the occurrence
statuses and coverage before analyzing the results. To reopen the same
snapshot from a fresh R session, read the saved references with the original
store still in place. This read-only import also works after the run advances.

```r
library(pairwiseLLM)
saved <- readRDS("example-analysis/analysis.rds")
results <- import_pairwise_batch_results(
  saved$schedule, reference = saved$reference, result_cut = saved$result_cut
)
results$provenance$scientific_complete
```

The shipped input files are invented. A separate offline execution with
synthetic transport exercises the installed Linux workflow, including
interrupted download recovery. The invented essays and synthetic judgments
serve as handoff examples. Live provider behavior and scientific validity
require separate qualification.

See the [original study notes] for the #39 materials and earlier synthetic
exports. The [Data and Prompts article] covers coverage and modeling in
more detail.

[#419]: https://github.com/shmercer/pairwiseLLM/pull/419
[#139]: https://github.com/shmercer/rubricLLM/pull/139
[installation and compatibility notes]: https://github.com/shmercer/pairwiseLLM/blob/02432f772688bfa36ab59c95998b9a4a1f09ed47/dev/migration/p4-gemini-native-preparation.md#configured-streamed-result-files
[original study notes]: study-notes.md
[Data and Prompts article]: https://shmercer.github.io/pairwiseLLM/articles/data-and-prompts.html
