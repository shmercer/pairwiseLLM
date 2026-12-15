# Comparative judgment for the study

Prepare a local Gemini Developer Batch job with two invented essays, then
export results from a separate, previously collected synthetic job. Both
scripts use installed public R functions and run without provider credentials.

## Set up

Use installed [pairwiseLLM from merged #409][pairwise] and [JudgmentLLM from
merged #244][backend]. Use the `gemini_comparative_batch_ordinary` entry in
the [compatibility manifest][manifest] to check the wheel SHA-256 before
installing it with its Gemini dependencies. Put that installation's console
on `PATH` before starting R. The same JudgmentLLM installation supports the
ordinary Gemini Batch role in rubricLLM #129. Follow
`?pairwiseLLM::pairwisellm_backend` for discovery and run
`pairwiseLLM::check_setup(provider = "gemini", details = TRUE)`. Confirm the
expected role and payload
`0e52a4fee086a03a09e0cf7540124725cb0405d5280ab897a9f36206c483520b`.

Copy the three walkthrough files (`prepare-comparative.R`,
`export-comparative.R` and `essays-synthetic.csv`) from this folder to a
private workspace, or use the synthetic ZIP. With an installed copy of
the handoff, locate them with
`system.file("examples", "study-handoff", package = "pairwiseLLM")`.
Run the commands from your workspace with a temporary directory outside
all original stores. Use invented text and keep the sources and previews private.

## 1. Preview and prepare locally

Use the [original #39 study materials][materials] from the exact JudgmentLLM
source. The synthetic walkthrough ZIP also includes the two required files
under `study-native/`.

```sh
Rscript --vanilla prepare-comparative.R essays-synthetic.csv /path/to/examples/study-native synthetic-prepared
```

The script reads `essay_id` and `essay` as character, retains the leading
zeros and maps them with `write_pairwise_responses()`. The schedule uses
Overall Writing Quality from the unchanged file of 13 independent criteria
and the original forced-choice prompt. It demonstrates one criterion and
leaves study allocation to the study team.

| Occurrence `pair_uid` | Presented first, second | Source `pair_uid` | Repetition |
| --- | --- | --- | --- |
| `001` | `001`, `002` | | 0 |
| `002` | `002`, `001` | `001` | 0 |
| `003` | `001`, `002` | `001` | 1 |

All three occurrences have the same original left/right IDs and `pair_id`.
The native winner aliases `essay_01` and `essay_02` follow presentation
order. On the reversal, `essay_01` therefore maps to sample `002`.
Occurrence `003` is a deliberately scheduled repeat.

The route uses Flash-Lite on `models.generate_content`, native JSON Schema,
cache off, 2,048 output tokens, independent choices, output together, and
no ties or explanations. Explicit thinking and sampling overrides are
omitted. The ordinary role must be supplied explicitly to
`prepare_pairwise_batch()` for this Gemini route. The current route supports
one job with up to 16 members and a 64 KiB aggregate result File.

Expect three planned comparisons, one local job, zero accepted jobs and zero
unresolved operations. Inspect `preview-reversed.txt` and the request and
schema in `preview.rds`. In R,
`readRDS("synthetic-prepared/preview.rds")$data$requests[[1L]]` gives the
reversed request. The preview has its own request identity. Keep the
original source files, `batch-store/` and `preparation.rds` at their original
paths. The RDS holds the schedule and preparation reference for fresh R
sessions. The script ends after local status on the new preparation.

## 2. Export an existing verified synthetic cut

The synthetic ZIP includes ready-to-inspect CSVs for two named cuts of an
earlier synthetic run. One cut has three planned and zero admitted
comparisons. The later cut has three planned and three admitted. Replaying
either export requires that run's original store at its original location,
its original R schedule and preparation reference saved as in step 1,
and the exact V4 audit bundle ID. See the ZIP's verification note for the
retained fixture and both IDs.

```sh
Rscript --vanilla export-comparative.R /path/to/original-preparation.rds EXACT_BUNDLE_ID synthetic-flash-lite synthetic-export
```

Give each model/settings combination its own condition label. The export
verifies the named cut and imports it with the original schedule and
preparation reference. The original store is read-only during both operations.
The new output folder belongs outside the store.

- `coverage-comparisons.csv` and `coverage-essays.csv` count planned and
  admitted occurrences by criterion and presentation order or essay.
  `coverage-gaps.csv` gives the scientific status of each excluded occurrence.
  Coverage gaps carry no information about retry eligibility.
- `occurrences.csv` keeps every planned `pair_uid`, original and presented
  order, reversal and repeat lineage, and any admitted winner and position.
  Read IDs as character to retain leading zeros. Winner-only results leave
  probability and confidence values missing.
- `bradley-terry.csv` keeps admitted rows and their occurrence, criterion
  and selected attempt IDs. `result` is 1 for a win by `object1` and 0 for
  `object2`, in presented order. Review coverage and subset by condition
  and criterion before fitting. The demonstration's two essays and three
  synthetic outcomes are for checking the handoff.
- `analysis.rds` retains the typed tables, both references and physical
  usage. Keep the bundle ID with the export. Use a single cut per run when
  counting physical usage, since later cuts may include earlier receipts.

## Continue an authorized run

The two scripts end offline. For separate data and cost approval, use
`?pairwiseLLM::submit_pairwise_batch` and
`?pairwiseLLM::collect_pairwise_batch` with the same verified #244 console,
the original `preparation.rds` reference and schedule, and the original
sources and store. Configure the approved Gemini credential for the submit
and collect sessions using the same variable and value. The supported
variables are `GOOGLE_API_KEY` and `GEMINI_API_KEY`, with Google taking
precedence.

For the first submission only, pass `saved$reference` and
`pairs = saved$schedule` to `submit_pairwise_batch()`, where `saved` is
`readRDS()` of the original `preparation.rds`. Keep the returned receipt.
For collection use `collect_pairwise_batch()` with the same reference
and schedule, `credential = "ordinary"` and a bounded wait such as
`wait_seconds = 60`. After a pending pass or interruption, continue
collection on that same reference. The collector can recover a retained
create acknowledgment for the original job. If acceptance is uncertain
and there is no retained receipt, leave it unresolved for diagnosis.

After collection on that run, obtain a named snapshot using the coordinate
form of `import_pairwise_batch_results()` with the original schedule,
`run_id`, `store` and `source_manifest_sha256` from its preparation reference.
This publishes a local audit in the run store. Record
`imported$provenance$manifest$bundle_id` from that import and supply that ID
to the read-only export above. Gemini V4 records a named snapshot, which can
include pending or failed comparisons. See [Data and Prompts][guide] for
the general coverage and analysis workflow and [#396][researcher] and
[#222][handoff] for the remaining researcher handoff.

[pairwise]: https://github.com/shmercer/pairwiseLLM/pull/409
[backend]: https://github.com/shmercer/judgmentllm/pull/244
[manifest]: https://github.com/shmercer/pairwiseLLM/blob/82337c80953571e1142a931e9eb19ca9dc68c1ed/inst/judgmentllm-compatibility.json
[materials]: https://github.com/shmercer/judgmentllm/tree/4721f7fa66a84308546ccc6cb7918c714c1ce2a1/examples/study-native/sources/cj
[guide]: https://shmercer.github.io/pairwiseLLM/articles/data-and-prompts.html
[researcher]: https://github.com/shmercer/pairwiseLLM/issues/396
[handoff]: https://github.com/shmercer/judgmentllm/issues/222

For a separate synthetic OpenAI example using the same saved reference across
original waves and a verified retry, see the [OpenAI Batch walkthrough](../openai-wave-study/README.md).
