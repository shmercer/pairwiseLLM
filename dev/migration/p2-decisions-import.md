# P2 comparative Decisions scientific import

This [#350 slice](https://github.com/shmercer/pairwiseLLM/issues/350) starts at
pairwiseLLM `15fdfd146c9f6b8ec6295ce65e7872d71d8e4f4e` and uses the Choice
evidence published by [JudgmentLLM #146](https://github.com/shmercer/judgmentLLM/pull/146).
The [single import in #363](https://github.com/shmercer/pairwiseLLM/pull/363)
combines with the V3 routes at pairwiseLLM `eda2a8854eeb39cb3eea377edc3dcd07e136b6e8`.
Grouped input builds on `244b71a48248f62e8c90d0ae1a3d7e4cbaab81bb`
and consumes the [public occurrence export](https://github.com/shmercer/judgmentLLM/blob/967caa7602bd1c8bb1f4e5bc8c4489a5b8914f9a/docs/data-contracts.md#grouped-decisions-occurrence-crosswalk)
accepted in JudgmentLLM [#152](https://github.com/shmercer/judgmentLLM/issues/152)
and [#153](https://github.com/shmercer/judgmentLLM/pull/153).
The [pin](../../inst/judgmentllm-compatibility.json) is for the exact protected
main commit `967caa7602bd1c8bb1f4e5bc8c4489a5b8914f9a`, tree
`f360d52aea8f016e6b78272afde0a4b04b64f1e0`. Two offline Python 3.11.18,
uv 0.13.6 locked builds from its Git archive produced wheel SHA-256
`497f194685ce34325e94f0d5361d25504a26152091e6cea6c796ef4626598abb`.
Verify the wheel digest at installation because earlier wheels share the
same console version.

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
removed.

For V4 `pair_presentations`, save the expanded R schedule before dispatch.
`expanded_pairs` has a distinct original R `pair_uid` for every occurrence,
including repeated orders. Keep source presentation order, zero-based
repetition order, base then reversal, and declared criterion member order.
Each row includes both item IDs, presentation order, `source_presentation_id`,
`source_pair_uid`, `trait_id`, `repetition_index` and `is_reversal`.

~~~r
saved <- write_pairwise_decisions_schedule(
  expanded_pairs, "presentations.jsonl", store, "scientific-schedule.json"
)
spec <- pairwise_spec("openai", "decisions", "gpt-6-luna", "responses.jsonl",
  "criteria.yaml", schema_version = 4L, pair_presentations = saved$pair_presentations)
# Use this input location when preparing the JudgmentLLM run.
# Record the returned run ID and SHA-256 of its executable manifest.
cut <- import_pairwise_decisions_results(expanded_pairs, run_id, store,
  source_manifest_sha256, schedule_file = saved$schedule_file)
~~~

The schedule records the store and presentation source byte identity. Its
SHA-256 is in the filename of the exact presentation input copy. The backend
seals that location and the source digest in the executable manifest. Import
requires the saved schedule bytes, the original R rows, the exact store,
run ID and seal. The public `results provenance --include-occurrences` command
verifies the backend's original schedule and exports it in provenance V5,
including at a zero-result cut. Import compares every ordered row against
the saved design before mapping outcomes. `audit$occurrences` retains both
original R IDs and the backend's occurrence, task, question, presentation
and physical identities. Grouped imports use mapping version 2. Ordinary
single imports use version 1 and their original provenance command.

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

The single installed fixture uses the [original #39 criterion source](https://github.com/shmercer/judgmentLLM/issues/39)
with 12 individual criteria and the holistic deep-structure-first criterion.
The independent condition sends one forced Choice per request with positional
essay aliases, without explanations or ties, in both orientations and with an
intentional repeat. The merged pin rejects an explicit single-question live
retry with `retry_account_unverified`. The test verifies that the saved
scientific and attempt evidence survives that rejection. The R-only tests
exercise import of already saved retry lineage. An unbound grouped fixture
checks rejection of expanded schedules and grouped input presented as
independent rows. A separate installed fixture captures
provenance during a two-request run and exports at that saved mark after
the run finishes. The installed CLI also records a synthetic HTTP rejection
with a matching failure reference, exports a prepared attempt before invocation,
and retains an uncertain timeout without a definitive failure reference.

The grouped installed fixture uses the exact synthetic
[SCHED1 input](https://github.com/shmercer/judgmentLLM/blob/967caa7602bd1c8bb1f4e5bc8c4489a5b8914f9a/tests/fixtures/decisions/sched1.json)
with three criteria, two repetitions and both orientations. A maximum of
two questions yields eight original physical requests for twelve scientific
occurrences. The fixture reads zero, partial and finished cuts, including
after removal of the input files. It verifies the exact BT rows, preserved
Choice fields, and usage once per physical request. Negative cases cover
swapped R IDs on unseen same-order occurrences, dropped and reordered rows,
wrong run, seal and result cut, altered schedule bytes, an incorrect but
sealed orientation, and a tampered occurrence companion.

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
installed SDK with an in-memory transport. This slice supports ordinary
OpenAI V4 live scientific import for both input types from the original local
store and reads the bounded cut into memory. A portable Decisions research
archive, managed bulk-live Decisions and vendor qualification remain outside
this slice.

## Independent TypeSafe Jev Choice audit

The independent V4 `pairs` import also reads sealed, local TypeSafe System One
runs for `jev-1.14.0` with execution mode `live` and one Choice per request.
Pass the original ordered `pairs` and its recorded run ID and manifest SHA-256
to `import_pairwise_decisions_results()`. This route uses executable manifest
10, provenance report and manifest 3, physical rows 3, and the shared question
and normalized result schema 1. The supported Jev source is `pairs`.

[JudgmentLLM #175][jev-evidence] supplies version-1 `answer.choice_evidence` for
otherwise attributable Choices with omitted or null confidence. The question
audit keeps the exact occurrence and attempt, the supplied winner, both
presented and original probability orderings, and the confidence state with
`NA_real_`. The linked canonical row stays `invalid`/`invalid_output` with null
winner, probabilities and confidence. Scientific admission still requires
independent confidence. An invalid result without attributable Choice evidence
retains its disposition and the available question and physical provenance.

The disposable #350 branch is based on independently reviewed
`941cfb0135a537d1eeae89b9f967ebc7c36779f8`, pending the final #375 source.
It uses the existing [bundled pin][jev-pin] at
`59c59af275d3cb640170f955e964de6ba11d3de2` and wheel SHA-256
`10027f04bd6213d90d89839a9ed7d1a78f808fb3dee7feae9202b7f032dfb759`.
The branch stays local until #375 is accepted.

[jev-evidence]: https://github.com/shmercer/judgmentLLM/blob/59c59af275d3cb640170f955e964de6ba11d3de2/docs/typesafe-decisions.md#native-typesafe-jev-decisions
[jev-pin]: ../../inst/judgmentllm-compatibility.json

## Gemini Developer comparative Decisions

The importer reopens already published grouped V4 `gemini/decisions` cuts for
`gemini-decision-1` in `live` or `bulk_live`. Keep the original run ID,
store, executable manifest seal, expanded R schedule, and
`data.handoff_sha256` from a trusted comparative V2 publication by the
verified [JudgmentLLM #204 build][gemini-choice]. V2 receipts commit to the
cut. The caller records the publisher separately and supplies the trusted
digest from that publication.

```r
cut <- import_pairwise_decisions_results(
  expanded_pairs, run_id, store, source_manifest_sha256,
  executable = gemini_console,
  schedule_file = saved$schedule_file,
  handoff_sha256 = published_digest
)
```

On supported Linux filesystems with procfs, R checks the sealed route, reads
the schedule through the same bounded regular-file reader used for saved
OpenAI cuts, and checks the installed payload against
`gemini_comparative_decisions` in the
[compatibility record](../../inst/judgmentllm-compatibility.json).
`results open-decisions` verifies the original store, the receipt and the
frozen evidence without opening SQLite, looking up credentials or writing
to the store. R binds the V5 occurrence companion to the original schedule
and admits the selected canonical results. The digest selects the same cut
after the run advances. `provenance$run_status` is `NULL` for the frozen cut.
[Public manifest layout][manifest-layout] · [Comparative handoff contract][gemini-handoff]

A missing or unverifiable cut stops import. First publication to a separate
caller-selected destination requires a shared JudgmentLLM capability.
The existing publication command writes derived artifacts to the original
store.

Independent Gemini `pairs` currently fail before the console opens the store.
The public ordinary `results provenance` route can reuse V4 companions from a
previous build without checking the rejection-to-result links added in #204.
The missing shared contract is a public verified export for independent V4
Gemini comparisons that checks those links and validates cached companions at
the selected result, event and usage cut before returning them. A verified
independent handoff or a strengthened ordinary provenance command could supply
that guarantee.

The [Google Choice contract][google-choice] orders option keys by UTF-8 bytes
and chooses the first key on an exact provider tie. JudgmentLLM maps
`essay_01` and `essay_02` to the first and second presented essays and
[accepts either supplied choice on equal wire probabilities][gemini-choice]
because rounding can hide a provider-side difference. R retains the supplied
winner, both probabilities in original and presented order, and the reported
confidence. The synthetic reversal fixture covers both an exact tie selecting
the first alias and equal wire probabilities selecting the second. It also
retains a Gemini-accepted near tie with a smaller selected probability in the
R audit. The existing `1e-8` rule excludes that judgment from the BT input.
Gemini #204 exports a missing-confidence Choice as invalid without the
otherwise attributable winner and probabilities. R retains the invalid
disposition and its linked audit records.

Original-run dispatch and recovery for Gemini comparative Decisions require
a shared JudgmentLLM contract. The [#204 bound Gemini commands][gemini-bound]
cover rubric runs. To enable comparative dispatch, the backend must admit
the comparative sources to offline bound preparation, verify the original run,
store, settings, source commitments and caller preparation identity, and issue
proof tied to the executable manifest seal before the first send. Sealed start
and recovery must use that same identity and send only eligible original
attempts that never crossed the send boundary, leaving uncertain sends
unresolved. The existing grouped OpenAI R run references and saved-cut
workflow retain their current scope.

[google-choice]: https://aistudio.google.com/docs/decisions-api#choice
[gemini-choice]: https://github.com/shmercer/judgmentLLM/blob/cef14225e0fb8cc5edeb3ad447641cc62907aafa/docs/gemini-decisions.md#scores-and-choices
[gemini-bound]: https://github.com/shmercer/judgmentLLM/blob/cef14225e0fb8cc5edeb3ad447641cc62907aafa/docs/cli-spec.md#gemini-decisions-bound-rubric-start-and-recovery

[manifest-layout]: https://github.com/shmercer/judgmentLLM/blob/cef14225e0fb8cc5edeb3ad447641cc62907aafa/docs/persistence-contracts.md#artifacts-and-hashing
[gemini-handoff]: https://github.com/shmercer/judgmentLLM/blob/cef14225e0fb8cc5edeb3ad447641cc62907aafa/docs/data-contracts.md#comparative-decisions-result-handoff-v2
