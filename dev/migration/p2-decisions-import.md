# P2 OpenAI Decisions scientific import

This [#350 slice](https://github.com/shmercer/pairwiseLLM/issues/350) starts at
pairwiseLLM `15fdfd146c9f6b8ec6295ce65e7872d71d8e4f4e` and uses the Choice
evidence published by [JudgmentLLM #146](https://github.com/shmercer/judgmentLLM/pull/146).
It combines with the V3 routes at pairwiseLLM `eda2a8854eeb39cb3eea377edc3dcd07e136b6e8`
and uses their [verified package pin](../../inst/judgmentllm-compatibility.json).
The console version is shared by earlier builds, so verify the wheel digest
at installation.

## Import contract

```r
cut <- import_pairwise_decisions_results(pairs, run_id, store, source_manifest_sha256)
criterion <- cut$model[cut$model$trait_id == "overall_writing_quality", ]
bt <- build_bt_data(criterion)
```

Record the executable manifest's SHA-256 when associating the backend run with
the original scientific schedule. For V4 `pairs`, pass the exact table submitted
to `write_pairwise_pairs()`. Its byte digest must match the manifest's source
commitment, even when the result cut is empty or the original inputs have been
removed. The importer rejects V4 `pair_presentations` runs. The executable
manifest seals the presentation source, and observed questions identify
backend members. The complete expanded schedule, including its R occurrence
IDs and unseen rows, has no run-bound commitment. The legacy R Decisions
journal binds its own workset and execution events and has no association
with this JudgmentLLM run.

Grouped import requires a separately accepted run-lifecycle slice. That
slice must persist the complete expanded R schedule or its versioned
commitment before dispatch, including every occurrence ID, source presentation
and member, repetition, reversal, criterion and presentation order. It must
durably associate that record with the store, run ID and original executable
manifest seal, then verify the entire schedule from that record on import,
including rows beyond the result cut.

The importer uses local `results provenance` and `results export` from the
installed console. It reads executable manifest 9, production provenance
report/manifest 2, question rows 1, physical rows 2 and normalized result 1.
The provenance cut selects the canonical export's result high-water mark.
The importer verifies JSONL byte counts, digests and record counts, then
matches each normalized result's semantic digest to the question. Joins
check the run, source comparison, original and presented order, task and
question keys, physical attempt/request/submission and observation. Physical
audit retains usage and cost once per submission. A retry can add an attempt
and can resolve a failed occurrence when its lineage reconciles. Duplicate
or conflicting attempts and incomplete evidence stay visible.

`provenance$run_status` and the original CLI
`provenance$canonical_export$incomplete_source` describe the run at export
time. `provenance$cut_complete` describes the frozen evidence. It requires
verified terminal coverage of every scheduled occurrence and reconciliation
of the retained physical attempts, questions, canonical results and retry
lineage. A terminal invalid result can satisfy coverage even when it yields
no model row. A `transport_not_submitted` result without an observation
requires the matched physical row to be `confirmed_not_submitted` with known
invocation evidence. Its selected usage revision must identify the same run,
request, attempt and submission and carry a definitive invocation failure ID
with a null observation. Missing or inconsistent proof leaves the occurrence
unresolved. A run can finish between the two CLI reads while the frozen cut
still lacks results.

Scientific admission calls the legacy validation used by
[v1.6.0](https://github.com/shmercer/pairwiseLLM/tree/v1.6.0). The explicit
winner must identify a presented item. Both probabilities and independent
confidence must be valid, and the alternative may exceed the chosen item's
probability by at most `1e-8`. Equal probabilities with a supplied choice
still produce a binary outcome. The audit preserves the supplied winner and
both probability orientations even when the legacy rule excludes it.
Missing-confidence evidence in question `answer.choice_evidence` version 1
retains omitted and explicit null separately, with `NA_real_` in the R audit.
These rows stay canonical `invalid`/`invalid_output` and are excluded from
scientific admission. Use the selected attempt and question IDs in model
rows to recover their audit records.

## Offline evidence and scope

The installed fixture uses the [original #39 criterion source](https://github.com/shmercer/judgmentLLM/issues/39)
with 12 individual criteria and the holistic deep-structure-first criterion.
The independent condition sends one forced Choice per request with positional
essay aliases, without explanations or ties, in both orientations and with an
intentional repeat. It exercises an explicit single-question retry and
physical usage attribution. A grouped fixture verifies that the importer
rejects the expanded schedule, swapped occurrence IDs and a grouped run
presented as independent input. A separate installed fixture captures
provenance during a two-request run and exports at that saved mark after
the run finishes. The installed CLI also records a synthetic HTTP rejection
with a matching failure reference, exports a prepared attempt before invocation,
and retains an uncertain timeout without a definitive failure reference.

The [frozen contrast](compatibility.md#frozen-decisions-contrast) uses a supplied
winner of `001` and explicit confidence `0.83` in both orientations. The
tagged parser, normalizer and BT builder admit the agreeing choice, the
explicit choice at equal probabilities and the difference below `1e-8`.
They retain the supplied winner and probabilities in the failed audit for
the larger discrepancies and for omitted and null confidence. The binary
inputs are exactly `1` in original orientation and `0` in reverse. The
installed fixture also verifies that the four missing-confidence canonical
rows stay invalid with null winner, probabilities and confidence.

Run the [installed check](p1-installed-check.md#local-linux-replay) for the
versioned CLI path and R-only failure tests. The fixture intercepts the
installed SDK with an in-memory transport. This slice covers OpenAI V4 live
scientific import for `pairs` input from a local store. It reads the bounded
cut into memory.
A portable Decisions research archive, other Decisions routes and vendor
qualification remain outside this slice.
