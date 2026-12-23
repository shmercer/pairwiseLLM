# P2 sealed comparative Batch import

This first [#350](https://github.com/shmercer/pairwiseLLM/issues/350) slice
starts at pairwiseLLM `02cae1cd42f9dc5e47a0726f16ac12f608cb1fc5` and uses the
merged [JudgmentLLM #138](https://github.com/shmercer/judgmentLLM/pull/138)
commit `4274d13e58586c4a2d1962b0a4adf2bffb192cc2`. The locked build uses
uv 0.13.6 and CPython 3.11.18. The original Batch pin recorded the lockfile and wheel SHA-256.
The locally rebuilt wheel matched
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

For a native preparation, the [read-only reference workflow](p4-openai-ordinary-batch.md#reopen-an-already-published-cut-for-analysis)
uses `verify_pairwise_batch_result_cut()` to save a separate, exact cut
reference. Supply both references with the original schedule to
`import_pairwise_batch_results()`. The reviewed result reader validates the
named cut and its existing crosswalk without writing to the execution store.
Keep both references to reopen the same scientific evidence later.

The coordinate form invokes `results provenance` to publish a local immutable cut
and then selects it with `batch crosswalk --file --bundle-id`. It checks the
run, preparation seal, audit identity and cut against the saved audit manifest.
It verifies the crosswalk path, byte length, SHA-256 and row count before
checking every scheduled occurrence and both item orders, and the attempt,
request, task, shard and member identities. It verifies the byte length,
SHA-256 and row count of the canonical results, members, jobs and controls JSONL
companions. The named crosswalk excludes retries committed after the cut.
Results require an attempt in the
cut and must independently agree on run, manifest, request, task, source
pair, criterion, lineage and original and presented item orders. Joins use
IDs throughout. The supported public manifest formats are Batch audit 1–4
with normalized result schema 1. This implementation keeps the inspected
cut in memory and uses a bounded CLI response.

### File-backed verification (#368)

Preparation and status use `batch crosswalk --file` with the [reviewed wheel
from JudgmentLLM #166](https://github.com/shmercer/judgmentLLM/blob/f86a497fa98721938450bde557329652596f1c08/docs/cli-spec.md#prepared-batch-occurrence-crosswalk).
The CLI sends a descriptor through the existing 8 MiB control channel.
R verifies a private temporary copy in fixed-size byte reads and decodes
the authenticated JSONL in pages. The public return values still materialize
the decoded rows for inspection. Native preparation references retain the V1
digest of the initial membership. The reviewed wheel can reopen references
from the earlier OpenAI, Anthropic and Gemini preparation pins.

The scale fixture in `0062` is opt-in. Install the pinned wheel with its locked
`openai`, `anthropic` and `google` extras, and install pairwiseLLM with tests.
In the isolated offline environment, point `PAIRWISELLM_TEST_JUDGMENTLLM`
at the installed console and `PAIRWISELLM_TEST_GEMINI_FIXTURE` at
`scripts/gemini_batch_fixture.py` from the exact JudgmentLLM source archive.
Run `testthat::test_package("pairwiseLLM", filter = "^0062-")` under the
same socket filter used in the [installed lane](p1-installed-check.md).
The upstream test fixture supplies in-process synthetic responses for a single
shard. Preparation, reopening and the named audit import use the installed
CLI normally, with the original inputs removed before reopening.

The #371 slice covers a crosswalk above 8 MiB and synthetic partial results.
The [research export check](#large-companions-and-snapshots-368) covers a
separate byte boundary. Study-scale and native macOS and Windows qualification
remain separate.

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

Set `research_dir` during the sealed import to publish a sealed research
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
research format does not carry. Exports use a new private directory on a local
filesystem supporting hard links. The final exclusive publication of the
manifest commits the export. A directory missing that manifest is incomplete.
Replay expects the originally recorded digest.

### Large companions and snapshots (#368)

Exports whose four companions and legacy R snapshot are each at most 64 MiB
retain V1. A companion above 64 MiB triggers V2 when the legacy snapshot fits
within 64 MiB. A legacy snapshot above 64 MiB triggers V3. Existing V1 and
V2 exports replay with their original manifest digests, including V2 exports
with a legacy snapshot above 64 MiB. All three formats use the same mapping
version and core paths. During research export and replay, a companion above
64 MiB has an 8 MiB limit on each JSONL line, excluding the LF delimiter.
Import without a research export retains its original companion file ceiling
of fewer than 2,147,483,647 bytes and follows that ceiling for record size.

The reader verifies byte length, SHA-256, LF framing and committed JSONL row
counts using 256 KiB byte reads and a private verified copy. The digests
commit the exact file sequence. The pinned public normalized Batch result
schema omits `result_seq`. The scientific mapper reconciles member result
declarations by attempt identity and count across the entire cut. It verifies
declarations against the cut high-water mark and retains conflicts and
unresolved outcomes. V2 and V3 replay check the saved schedule commitment,
global crosswalk identities, cut membership and controls. They check the
frozen result disposition order, scientific views and BT rows against the
same mapping used at import before returning any of them.

The V2 and V3 snapshot descriptors commit the file length, SHA-256 and row
counts of `crosswalk`, `result_audit`, `scientific`, `model` and `bt_data`.
V3 stores those sections in that order in `scientific.rds`. Each page starts
with four signed 32-bit big-endian integers for the one-based section,
zero-based row offset, row count and payload byte length. The payload is one
XDR R serialization (version 3) of up to 1,024 rows and 8 MiB. Replay checks
the XDR magic and serialization version before decoding each page. Empty sections
have a single typed zero-row page. Use `replay_pairwise_batch_results()` to
read the framed file. The writer measures the legacy serialization on disk
and reduces a page's row count when its payload exceeds the cap. A single
row above the page limit fails publication. The final manifest is the
commit marker for both the frozen snapshot and the verified companions.

V3 replay authenticates the whole file in a private scratch copy before
decoding it. Writing and rebuilding the schedule pages preserves column
attributes, including names and labels on valid `I()` columns. The first
pass verifies every frame and recovers the crosswalk and schedule. After
checking global identities and reconciling the Batch cut, the second pass
compares each frozen page with the corresponding recomputed rows. This
keeps decoding allocations for the saved derived views bounded by page size
and catches semantic discrepancies even in the last page.

V3 requires the pinned CLI's verified named-cut crosswalk descriptor
in `snapshot.named_crosswalk` and the exact content-addressed bytes in
`crosswalk.jsonl`. The descriptor identifies the source preparation seal,
audit bundle, audit manifest digest and cut. Import verifies the digest of
the original audit manifest in the store. Offline replay checks the bundle
and cut against the archived public provenance, verifies the crosswalk file
against the retained length, hash and row count, then compares the retry
ordinals by attempt ID before mapping scientific evidence. The pinned audit
member preparation has member, request and attempt IDs and a shard-local
position. The ordinal comes from the named-cut crosswalk. A missing
descriptor stops V3 replay before scientific mapping.
See the [pinned file-backed crosswalk contract](https://github.com/shmercer/judgmentLLM/blob/f86a497fa98721938450bde557329652596f1c08/docs/data-contracts.md#file-backed-batch-occurrence-crosswalk).

`include_audit = FALSE` on import and replay omits the audit view. On import
and V2 or V3 replay, each audit row is decoded and projected to the fields needed for
verification and scientific admission. The export always contains the exact
unprojected companion bytes. The ingestion buffer and maximum line size are
bounded. Scratch disk grows with the input file size. Materialized schedule,
crosswalk, audit identity data and scientific views grow with the row count,
and the default full audit view also retains decoded public record content.
V1 and V2 decode their complete saved R object. V3 uses scratch disk for the
authenticated copy and export staging, and its returned views and
reconciliation still require R row indices and objects that fit in memory.
The snapshot and research companion byte counts must fit exactly in an R
double below 2^53. Page offsets and supported row counts are bounded by
R's integer limit. The public control envelope and manifest reads remain
limited to 8 MiB. The installed backend's own export resource use and the
maximum practical run size remain separate from the R snapshot format.

Install pairwiseLLM with tests and run the separate synthetic byte-boundary
check with `PAIRWISELLM_TEST_LARGE_RESEARCH=true` and
`testthat::test_package("pairwiseLLM", filter = "^0063-")`. It uses 66 padded
control records to cross 64 MiB, retains the frozen repeat, reversal and
retry cases, and replays in a fresh R process after moving the export and
deleting the store. A change near the end of the large companion must fail.
Set `PAIRWISELLM_TEST_LARGE_SNAPSHOT=true` for the V3 case in the same file.
It extends the frozen repeat, reversal and retry cut with 3,500 synthetic
pending occurrences and long schedule IDs to put just the snapshot over
64 MiB. It checks the descriptor and exact scientific and binary views,
relocates the export, deletes the store, then verifies replay and late
snapshot corruption in a fresh R process. The fixture reports import and
replay elapsed time and Linux process peak RSS where available. The large
byte fixtures use synthetic public files and exercise the R import and
replay boundary. Expected production row cardinality and resource use
remain unqualified.

In the socket-blocked Linux check with R 4.6.2, the V3 snapshot was
72,328,261 bytes. After the final review fixes, compact import and export took
9.07 s with a process peak RSS of 306,048 kB. Fresh relocated replay took 8.71 s
with a process peak RSS of 216,604 kB. The companion-only V2 fixture replayed
69,219,207 control bytes. All six files, including the manifests and their seals, matched
the exact base `9444c084dccc3e7f7718b15b1e2c55d0105b9397` byte for byte in
separate V1 and companion-only V2 compatibility checks.
The ordinary V3 tests round-trip a labeled, named `I()` column across pages
and reject resealed final pages encoded with R serialization V2, ASCII or
native binary. They reject a missing descriptor even when the archived
crosswalk file is intact, and reject a retry ordinal changed from 2 to 99
while the named-cut crosswalk stays fixed.
The installed-wheel retry case in `0055` also exercises V3 with small
forced pages and verifies the named audit cut and exact replayed rows
after removing the store.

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

The Batch cases in the [installed check](p1-installed-check.md#local-linux-replay)
replay the V3 preparation cut and
the V2 mock results before and after the retry with the backend store removed.
Ordinary package tests exercise the import mapping, moved and incomplete cuts,
tampering with every saved file and exact frozen binary rows with R dependencies
alone.

## V3 comparative live import

[JudgmentLLM #148](https://github.com/shmercer/judgmentLLM/pull/148)
publishes the sealed [comparative occurrence crosswalk][live-contract]
for independent ordinary live and managed bulk-live. The
[package pin](../../inst/judgmentllm-compatibility.json) uses the merged
commit `c1aeba5305e6baf0ee46d2eea49d8038b5fb442f`, wheel
`judgmentllm-0.1.0a3-py3-none-any.whl`, SHA-256
`2c6ae049be7e534f92ca87d8e278cd091d446b32c27d4b92740d33c812050333`.
The installed Linux check also reruns the sealed Batch cases on this pin.

Call `import_pairwise_live_results(pairs, run_id, store, source_manifest_sha256)`
with the exact schedule supplied to `write_pairwise_pairs()`. Record the
preparation seal when assigning the run. The importer checks the seal and
the exact schedule bytes, including lineage and both orders. It requires
a sealed V3 executable manifest (versions 3–7) with the initial transport
commitment. The original sample, schedule and configuration files can be
removed once the run has finished or stopped.

For original-only saved runs, call `read_pairwise_live_run(reference, pairs)`
in a fresh R session. Use `include_audit = FALSE` to keep the full scientific
and model tables while trimming the physical records and omitting raw
normalized audit records. Pass the result to `pairwise_coverage(pairs, cut)`,
`pairwise_request_usage(cut)` and `pairwise_request_usage_summary(usage)`.
The usage table retains the original preparation and cut identities, physical
and scientific identities, invocation disposition and available usage
counters. A missing counter and a reported zero have different meanings.

```r
cut <- read_pairwise_live_run(reference, pairs, include_audit = FALSE)
usage <- pairwise_request_usage(cut)
saveRDS(list(scientific = cut$scientific, model = cut$model,
             coverage = pairwise_coverage(pairs, cut), usage = usage,
             usage_summary = pairwise_request_usage_summary(usage),
             provenance = cut$provenance), "comparison-analysis.rds")
```

Use a page handler when you want to write out results without retaining the
full scientific data frame in memory.

```r
dir.create("comparison-analysis")
page_number <- 0L
provenance <- read_pairwise_live_run(reference, pairs, chunk_size = 1024L,
  on_chunk = function(page) {
    page_number <<- page_number + 1L
    saveRDS(page, file.path("comparison-analysis", sprintf("page-%06d.rds", page_number)))
  })
saveRDS(provenance, file.path("comparison-analysis", "provenance.rds"))
```

Each page contains `scientific`, `model` and `usage`. Comparison rows follow
the authored schedule. Attempts for the same comparison stay together.
The importer checks all artifact lengths, digests and result links before
calling the page handler. It uses temporary disk space for one verified
companion at a time and stages verified result records for page reads.
It accepts JSONL records up to 8 MiB. The verified indices, schedule and
compact physical evidence remain in memory. Holding a full
data frame or retaining callback pages uses additional memory. The saved
pages are portable analysis files that can be opened with `readRDS()` without
credentials or the backend. Keep the reference and original run directory
when you need to continue execution.

The opt-in scale check uses the [synthetic cut generator](../../tests/testthat/fixtures/generative-live/probe-large-live-cut.py).
Generate the cut into a new local directory and set `PAIRWISELLM_TEST_LARGE_LIVE`
to its path in a fresh installed R test session. Run test `0093` for paging and
set `PAIRWISELLM_TEST_LARGE_LIVE_MODE=frame` to repeat with a full scientific
data frame and compact audit. The test reports artifact bytes, row counts,
elapsed time and peak R memory on Linux. The cut includes scientific results,
a refusal and an unresolved attempt over 100,000 occurrences.

The importer checks one published provenance manifest and its version-1
`occurrences.jsonl` and `physical.jsonl` companions. It verifies their
digests, lengths and row counts and reads canonical results at that
manifest's result high-water mark. It joins by exact run, occurrence,
request, task and attempt identities. It also verifies each normalized
result against the physical member's canonical result digest. Result
sequences are cursors and may have gaps. The return value records the
bundle, manifest digest, cut counters, artifact commitments and result
export metadata. `incomplete_source` also reflects unresolved scientific
occurrences, even if the backend reports completion by the time the
bounded result export is read.

Before scientific mapping, each linked normalized result must match one
of the pinned live outcome tuples below. The selected usage must identify
the same run, request, attempt and submission. An observation must have
the same non-null ID in the physical row and selected usage.

| Result status | Result `error_kind` | Physical attempt | Submission state and certainty | Selected evidence |
| --- | --- | --- | --- | --- |
| `complete` | null | `normalized` | `resolved`, `accepted` | `response` observation |
| `invalid` | `invalid_output` | `normalized` | `resolved`, `accepted` | `response` observation |
| `refused` | `provider_refusal` | `normalized` | `resolved`, `accepted` | `refusal` observation |
| `errored` | `provider_error` | `normalized` | `resolved`, `accepted` | `provider_error` observation, including a provider-reported incomplete response |
| `cancelled` | `confirmed_cancellation` | `normalized` | `resolved`, `accepted` | `confirmed_cancellation` observation |
| `errored` | `transport_not_submitted` | `not_submitted` | `confirmed_not_submitted`, `not_submitted` | `invocation` usage with a definitive failure ID and null observation IDs |

An unverified tuple stops import. The physical row exposes an observation
ID, and only selected usage exposes its kind. A cut without that usage
cannot establish what the observation showed. The pinned bundle has no
separate submission-failure kind or result-to-failure link. Its
nonacceptance tuple requires the definitive invocation failure reference;
the artifacts cannot verify cancellation recorded solely as a submission
failure. An unresolved invocation or pre-submission stop has no verified
normalized result.

The audit retains every physical attempt, its public disposition, retry
authorization, usage or reservation where available, and its member
linkage, including null result links. The result audit retains normalized
records and their dispositions. The scientific table has one row per
scheduled occurrence. The model view admits one verified binary winner
per occurrence with a trace to its selected attempt. Every result-less
attempt leaves its occurrence unresolved, including a result-less
predecessor with a terminal physical state or a saved observation.
A verified failure can precede a selected retry. Multiple successful attempts
leave the occurrence in conflict, and verified ties stay outside binary model input. The
explicit generative winner, independent confidence and both probability
orientations are preserved where available.

The [installed fixture probe](../../scripts/probe-p2-v3-live-cut.py)
runs OpenAI Responses V3 in a socket-blocked environment with a synthetic
transport. Each route exercises a zero-result cut and a seven-occurrence
schedule with both orientations and intentional repeats. At the later cut
it verifies eight physical attempts and six results, including the invalid
first attempt and its successful retry for `004`. The two result-less
attempts map explicitly to `005` and `006`. The R tests reimport that cut
after the source inputs have been removed, retain usage once per physical
attempt and compare the admitted occurrences `001`, `002`, `003`, `004`
and `007` to the tagged generative BT input. The first three binary rows
match the frozen `1, 0, 0` above. R-only cases shuffle the companions and
check missing or contradicted memberships and altered results. Both routes
exercise digest-matched contradictions, verified retries, and incomplete
cuts with result-less predecessors.

[live-contract]: https://github.com/shmercer/judgmentLLM/blob/c1aeba5305e6baf0ee46d2eea49d8038b5fb442f/docs/data-contracts.md#comparative-live-occurrence-crosswalk

## Remaining P2 work

- See [OpenAI Decisions scientific import](p2-decisions-import.md) for the
  V4 `pairs` route and its legacy-compatible admission checks.
- Qualify normalized imports for additional Batch audit routes using their
  own offline evidence.
- Explicit resolution of multiple successful attempts and compatibility
  checks for affected downstream analyses as those views expand remain
  separate reviewable increments.
