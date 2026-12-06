# P2 sealed comparative Batch import

This first [#350](https://github.com/shmercer/pairwiseLLM/issues/350) slice
starts at pairwiseLLM `02cae1cd42f9dc5e47a0726f16ac12f608cb1fc5` and uses the
merged [JudgmentLLM #138](https://github.com/shmercer/judgmentLLM/pull/138)
commit `4274d13e58586c4a2d1962b0a4adf2bffb192cc2`. The locked build uses
uv 0.13.6 and CPython 3.11.18. The [package pin](../../inst/judgmentllm-compatibility.json)
records the lockfile and wheel SHA-256. The locally rebuilt wheel matched
`d4a96cda6b6219081badddb472889133347dd9c8678f86808e65cfe7a00e8ded`,
the digest recorded at the merged commit. The installed version is
`0.1.0a3`. Earlier source commits produced that same version string, so
installation provenance depends on the wheel digest.

## Import contract

Call `import_pairwise_batch_results(pairs, run_id, store, source_manifest_sha256)`
with the exact table supplied to `write_pairwise_pairs()`. Record the SHA-256
of the public preparation manifest when assigning the backend run to that
schedule, and keep it with the original R intent. The importer checks the
retained manifest against the recorded seal and compares its raw pair-source
SHA-256 to the same JSONL bytes the R writer would produce. This verifies row
order, both item orders and every repetition and reversal field, including at
zero results and after the original JSONL has been removed. The supported
executable Batch manifests are 12–16.

The importer invokes `results provenance` to publish a local immutable cut
and then reads `batch crosswalk` version 1. It checks the run and preparation
seal, every scheduled occurrence and both item orders, and the attempt,
request, task, shard and member identities. It verifies the byte length,
SHA-256 and row count of the canonical results, members, jobs and controls JSONL
companions. A retry committed after the export is outside that cut, even
when it appears in the later crosswalk. Results require an attempt in the
cut and must independently agree on run, manifest, request, task, source
pair, criterion, lineage and original and presented item orders. Joins use
IDs throughout. The supported public manifest formats are Batch audit 1–4
with normalized result schema 1. This implementation keeps the inspected
cut in memory and uses a bounded CLI response. Hosted large-cut scaling
and cross-platform qualification are separate work.

The return value carries `mapping_version = 1L`, the expected installation
pin and observed version, the store, run, sealed manifest and schedule digests, bundle ID,
run status, high-water marks and file commitments, including for zero
results. Audit rows retain the original normalized record and the disposition
of each result. Member and job evidence retains public request and physical
identities, prompt and payload commitments, and reported or estimated usage
and cost where available. The member receipt is the unit of usage attribution.

The scientific table has one row per scheduled occurrence, in schedule
order. Every attempt's declared result count must match the number of
verified rows for that attempt. A pending attempt may declare zero results.
A single verified complete outcome can be selected after earlier failures
once those failures reconcile. A recorded member conflict joins through the
cut's member key and leaves that occurrence unresolved, even with a successful
retry. Duplicate attempt rows and multiple complete attempts also leave
the affected occurrence unresolved. Missing and unsuccessful outcomes stay
visible. A verified tie stays out of the binary model rows. Unknown,
malformed and mismatched rows remain auditable. Explicit winners, independent
confidence, original left/right probabilities and presented first/second
probabilities retain their original values. Missing observations remain
missing. The model rows use the presented IDs and explicit winner with
`build_bt_data()` and trace back to the selected occurrence and attempt.
Reinspection may produce a later audit cut as the backend records
publication events. Unchanged results and members produce the same
scientific and binary evidence.

## Research export and offline replay

Set `research_dir` during the sealed import to publish a version-1 research
export. Keep the returned manifest SHA-256 in the study record, separately
from the files. It identifies this export even if the directory moves.

```r
imported <- import_pairwise_batch_results(
  pairs, run_id, store, source_manifest_sha256, research_dir = "study-cut"
)
export_seal <- imported$research_export$manifest_sha256
replayed <- replay_pairwise_batch_results("study-cut", export_seal)
```

The export follows the Batch audit convention of publishing verified
companions before a manifest. It copies the exact `results.jsonl`,
`members.jsonl`, `jobs.jsonl` and `controls.jsonl` bytes used for the import.
`manifest.json` records the public run and bundle IDs, schedule and preparation
digests, cut counters and original artifact commitments, along with the
research schema, mapping version and R snapshot commitment. `scientific.rds`
holds the verified crosswalk, result dispositions, scientific table, model
trace and the exact `build_bt_data()` rows in order. The crosswalk and model
trace retain character IDs and both orientations. Use the model table to index
the corresponding `bt_data` rows by criterion and selected attempt.

Replay checks the saved manifest against the digest recorded at import and
checks each included file against its committed bytes. The R snapshot supplies
the original selections and binary inputs. Replay reads only the export.
Source files, store paths and private backend objects stay outside the export.
The public audit manifest can also identify other backend companions that this
research format does not carry. Exports use a new directory on a local
filesystem supporting hard links. Each saved companion and the snapshot are
bounded to 64 MiB, with an 8 MiB manifest limit. A directory missing its final
manifest is incomplete. Replay expects the originally recorded digest.

## Reproducible fixture and verification

The [fixture directory](../../tests/testthat/fixtures/compare-batch-350)
copies the exact criterion YAML and forced-choice template from the merged
backend's [#39 comparative sources](https://github.com/shmercer/judgmentLLM/tree/4274d13e58586c4a2d1962b0a4adf2bffb192cc2/examples/study-native/sources/cj).
The tests assert both file digests. The installed OpenAI Responses V3
fixture prepares 39 members with minimal capture and zero accepted jobs. The
two input texts are “First synthetic essay café.” and “Second synthetic essay.”
For each of the 13 criteria it schedules original order (`001`, `002`),
reversal (`002`, `001`), and a deliberate repeat in original order. It
deletes the temporary source and config inputs before reading the public
crosswalk and zero-result cut.

The installed V2 mock Batch fixture uses the same template, the
`overall_writing_quality` criterion and four occurrences. In schedule
order it chooses the first presented item, the second presented item,
the second presented item on an intentional repeat, and returns an
invalid result on a second repeat. The mock delivers rows in reverse order
and commits a successful retry for the fourth occurrence. The first two successful
outcomes report original probabilities `0.75` and `0.25`; reversed
presentation swaps the displayed probabilities. Mock confidence is null.
Synthetic R tests independently set confidence to `0.83` and original
probabilities to `0.49` and `0.51` for selected `001` in both orientations.
They check that the explicit generative winner survives the disagreement.
Further cases cover unknown attempts, declared results that are missing or
unverifiable alongside a successful retry, genuinely pending attempts, recorded
member conflicts, duplicate and conflicting attempts, a verified tie, mismatched
identities, changed lineage at zero results and altered artifact bytes.

The scientific oracle is the tagged pairwiseLLM `v1.6.0`
(`3d31c270fa9757ec12557a50ca24f50b72d8ad93`) binary input. With presented
IDs (`001`, `002`), (`002`, `001`), and (`001`, `002`) and explicit
winners `001`, `001`, `002`, the tagged normalizer and input builder return
numeric `1, 0, 0` in schedule order from shuffled legacy rows. The installed
and R-only tests require exact equality to those three rows. All fixture
outcomes are deterministic.

Use the [installed check](p1-installed-check.md#local-linux-replay) for
the seven focused files in `^005[0-6]-`. It replays the V3 preparation cut and
the V2 mock results before and after the retry with the backend store removed.
Ordinary package tests exercise the import mapping, moved and incomplete cuts,
tampering with every saved file and exact frozen binary rows with R dependencies
alone.

## V3 comparative live import gate

The `4274d13e58586c4a2d1962b0a4adf2bffb192cc2` wheel leaves both ordinary live
and managed bulk-live import deferred. The installed probe uses V3 independent
OpenAI Responses text mode, two synthetic inputs, one criterion and seven
scheduled occurrences. The schedule includes a reversal and five same-order
repeats. The public preparation manifest returned by `run` commits the exact
`write_pairwise_pairs()` JSONL SHA-256
`a1ae8d4de7453bb94c9c960e88fab6a6273eaf8c5bed2c22eec553a20758e0fe`.
This binds the schedule bytes to the run. The V3 preview identifies an
occurrence and its orders without exposing its committed task or request ID.

Both routes publish five normalized result rows for the first seven physical
attempts. The first three scheduled occurrences have explicit winners `001`,
`001`, `002` with presentations (`001`, `002`), (`002`, `001`), (`001`, `002`).
These are the IDs and winners in the frozen v1.6.0 binary input `1, 0, 0`
documented above. In this winner-only fixture `p_left`, `p_right` and
`confidence` are null. Occurrence `004` has an invalid result, `005` and `006`
have synthetic timeouts with unknown acceptance, and `007` completes.
An explicit retry adds a second attempt for `004` with the same task and
request IDs, a new attempt ID and winner `001`. The original invalid row
remains in the six-row export. Selecting the earlier result high-water mark
reproduces the five original rows after the probe removes the sample, schedule
and configuration files.

| Mode | Public partial-cut evidence and gap |
| --- | --- |
| `live` | `runs status` reports eight attempts and six results. `results provenance` exits 2 with `validation` and publishes no provenance cut. The result export supplies identities for its six rows. It exposes neither the two result-less attempts nor their physical usage. |
| `bulk_live` | `results provenance` publishes eight `physical.jsonl` records at the six-result cut. Six members link to normalized records by run, request, attempt and task IDs. Their physical records carry the reported 20 input and 10 output tokens. Two physical attempts are `uncertain` with `certainty: unknown`. Each has one opaque `task_id`, null `result_seq` and null `result_sha256`. Those task IDs appear in no normalized row. Both absent occurrences have identical original and presented orders, and the public cut cannot assign either uncertain attempt to its exact occurrence. |

`batch crosswalk` exits 2 in both modes with `crosswalk requires a sealed
pairwise Batch run`. The independent V3 configuration yields one member per
physical attempt. The physical record carries usage once and links to its
member.

Extend the [sealed Batch crosswalk introduced in JudgmentLLM #138][live-crosswalk]
and the [managed bulk-live provenance from #69][bulk-provenance] with a
versioned, digest-bound occurrence companion for both generative live modes.
Bind the exact preparation seal and result cut. Include every planned
`pair_uid`, pair and criterion IDs, original and presented orders, stable task
and request IDs, and committed attempt membership and dispositions, including
attempts with zero results and any retries. Expose physical usage once per
receipt with explicit member links, including ordinary live. Qualify the
companion at zero and partial results after removing the original inputs.

Run the [installed gap probe](../../scripts/probe-p2-v3-live-cut.py) with the
Python from the verified Linux wheel environment described in the
[installed check](p1-installed-check.md#local-linux-replay).

```sh
/path/to/verified/backend/bin/python -IB scripts/probe-p2-v3-live-cut.py
```

The probe blocks network sockets before launching the console and uses an
in-process SDK transport fixture with no credential lookup. Its assertions
record the behavior at the current pin. Reassess the gate when the backend
artifact changes.

[live-crosswalk]: https://github.com/shmercer/judgmentLLM/pull/138
[bulk-provenance]: https://github.com/shmercer/judgmentLLM/pull/69

## Remaining P2 work

- After [JudgmentLLM #143](https://github.com/shmercer/judgmentLLM/issues/143),
  verify V4 Decisions end to end against the public physical/question
  provenance and the [frozen Decisions contrast](compatibility.md#frozen-decisions-contrast).
  Compare the v1.6.0 mismatch rule in both orientations, its probability
  tolerance boundary and missing confidence before applying legacy-compatible
  scientific admission. The generative discrepancy in this slice exercises
  preservation of the supplied winner.
- Reverify the [V3 comparative live import gate](#v3-comparative-live-import-gate)
  after the public live and bulk-live occurrence companion is available.
  Qualify normalized imports for additional Batch audit routes using their
  own offline evidence.
- Explicit resolution of multiple successful attempts and compatibility
  checks for affected downstream analyses as those views expand remain
  separate reviewable increments.
