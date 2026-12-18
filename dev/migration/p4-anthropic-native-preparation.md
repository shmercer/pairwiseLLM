# P4 Anthropic Messages comparative Batch

## Ordinary submit, recover and collect

The `anthropic_comparative_lifecycle` pin records the exact merged
[JudgmentLLM #219](https://github.com/shmercer/judgmentLLM/pull/219) archive,
wheel and installed payload shared with [rubricLLM #111](https://github.com/shmercer/rubricLLM/pull/111).
Verify the wheel digest at installation. Select the console once with the
`pairwisellm.backend` option, `PAIRWISELLM_BACKEND`, or `PATH`. The package
uses its normal discovery order and verifies the installed fingerprint for
preparation, submit, local status, receipt recovery, collection and named cuts.

The ordinary route accepts one original shard with 1–27 comparisons and
at most 100,000 request bytes. Supply a criteria document and custom
template, independent forced choices, cache off and an explicit output cap of
1–2,048 tokens. Keep the output together. Omit sampling, tier and account
scope. Omit reasoning or supply a supported effort and adaptive mode
through `pairwise_generation()`. Keep the original store and leave the
criteria and template unchanged at their original paths for submission and
collection. Local status, Anthropic receipt recovery and compatible named-cut
import instead use sealed evidence and can work without the original source files.
A first send also requires the original configuration.

```r
prepared <- prepare_pairwise_batch(
  spec, pairs, "study-001", "private-store"
)
original <- list(reference = prepared$reference, pairs = pairs)
saveRDS(original, "study-001.rds")

# With the original workspace-scoped ANTHROPIC_API_KEY configured in R
submission <- submit_pairwise_batch(
  original$reference, pairs = original$pairs
)
if (!is.null(submission$data$create_proof)) {
  original$create_proof <- submission$data$create_proof
  saveRDS(original, "study-001.rds")
}
```

After a lost submit reply, reopen the original reference in a fresh R process.
Recovery uses the same installed console, the saved reference and the original store. A committed
acknowledgment can be recovered before local status shows an accepted job.
Unresolved, contradictory or missing evidence raises an error. Save the
complete accepted proof outside the store.

```r
original <- readRDS("study-001.rds")
original$create_proof <- recover_pairwise_batch_receipt(original$reference)
saveRDS(original, "study-001.rds")
```

Collect separately with the original schedule, proof and credential.
JudgmentLLM reopens and verifies the original criteria and template before
admitting ready results, even when full capture is used.

```r
collection <- collect_pairwise_batch(
  original$reference, credential = "ordinary",
  pairs = original$pairs, create_proof = original$create_proof, wait_seconds = 60
)
```

Collection verifies the schedule, exact saved receipt and proof using the
read-only CLI before R looks up the key. The collection child verifies the
same proof for the job it will read before resolving credentials. It uses
the original key and reads the original job. The per-pass limits are 30
seconds and 128 rows, with the shared 86,400-second overall wait bound.
Exit 3 can leave a partial cut. A partial response without a proof digest
does not establish attribution to the saved receipt. Keep using the same
proof for later calls.

## Publish and reopen a named cut

After collection, explicitly publish an audit cut and its crosswalk with
coordinate import. Save the verified result-cut reference separately from
the preparation reference and create proof.

```r
ref <- original$reference
published <- import_pairwise_batch_results(
  original$pairs, ref$run_id, ref$store, ref$source_manifest_sha256
)
cut_ref <- verify_pairwise_batch_result_cut(
  ref, published$provenance$manifest$bundle_id
)
saveRDS(cut_ref, "study-001-cut.rds")

cut <- import_pairwise_batch_results(
  original$pairs, reference = ref, result_cut = readRDS("study-001-cut.rds")
)
```

The named import is read-only and works in a fresh R session without a key.
An earlier partial cut retains the same results as the run advances. Model
rows follow the original, reversed and repeated schedule occurrences, with
the supplied winner and its position in the presentation. The native
winner schema leaves probabilities and confidence missing. Usage is recorded
once per physical member receipt.

## Retry verified expirations

Prepare with `backend_pin = "anthropic_comparative_partitioned_retry"` and
the installed JudgmentLLM #264 wheel. Use full capture. Save the reference and
schedule. Use `collect_pairwise_batch(ref, pairs = pairs, advance_waves = TRUE)`
to settle partitioned originals before publishing and verifying the original
named cut as above.

```r
eligibility <- retry_pairwise_batch(ref, cut_ref, inspect = TRUE)
eligible <- eligibility$pair_uid[eligibility$dispatch_ready]

# Use all eligible occurrences or choose a subset.
selected <- eligible
# Configure the original workspace-scoped ANTHROPIC_API_KEY before dispatch.
retry <- retry_pairwise_batch(ref, cut_ref, pair_uids = selected)
retry$next_action
collect_pairwise_batch(ref, pairs = pairs, wait_seconds = 60)
```

Omit `pair_uids` to authorize every eligible expiration. The backend splits
the saved selection under the sealed request and encoded byte limits.
Keep the original cut and the same occurrence selection across R sessions.
Collect each accepted job through verified result completion, then explicitly
repeat the retry call for the next job. Collection can recover a retained
receipt and read accepted results. An unresolved create holds later jobs.
The earlier [JudgmentLLM #262](https://github.com/shmercer/judgmentLLM/pull/262)
wheel remains supported with `anthropic_comparative_expiration_retry` for
a selection that fits in one follow-up job.

Single-job pilot runs keep the original proof from submission or local
recovery. Pass it as `create_proof` for single-job collection and optionally
for retry. The earlier [JudgmentLLM #255](https://github.com/shmercer/judgmentLLM/pull/255)
wheel remains supported for single-job retry.

After collection, publish and verify a new named cut. Save it alongside the
original cut. Reopen the combined cut for `build_bt_data(cut$model)`, coverage
and `pairwise_request_usage(cut)`. Coverage counts each scheduled occurrence.
Usage counts each physical attempt separately, including original expirations
with missing counters.

## Earlier consoles and installed checks

The `anthropic_comparative_ordinary` preparation and coordinate import selector
continues to accept the exact [#210 console](https://github.com/shmercer/judgmentLLM/pull/210).
It also accepts #219 for eligible preparations and records the installed pin.
The [#216 console](https://github.com/shmercer/judgmentLLM/pull/216) remains
eligible for local recovery and proof-bound collection on earlier references.
Reopen a saved result cut with the exact reader identity stored in that cut.
To select a new reader for the same published cut, verify its bundle ID again
with that reviewed console and save the returned reference separately.

Run installed test 0075 with the socket isolation described in the
[installed verification procedure](p1-installed-check.md). Set
`PAIRWISELLM_TEST_ANTHROPIC_ORDINARY` to the verified #210 console,
`PAIRWISELLM_TEST_ANTHROPIC_SOURCE` to its verified extracted archive and
`PAIRWISELLM_TEST_JUDGMENTLLM` to the main offline preparation console.
The tests use synthetic responses and fault injection inside the installed
backend fixture for both models.

For installed test 0076, also set `PAIRWISELLM_TEST_ANTHROPIC_RECOVERY` to the
verified #216 console and `PAIRWISELLM_TEST_ANTHROPIC_RECOVERY_SOURCE` to
its extracted merged archive. The test uses the #210 console for the
original synthetic submit and the #216 console for local recovery and
proof-bound collection. Set `PAIRWISELLM_TEST_ANTHROPIC_LIFECYCLE` and
`PAIRWISELLM_TEST_ANTHROPIC_LIFECYCLE_SOURCE` to the verified #219 console
and its extracted archive to exercise preparation, recovery, collection and
read-only scientific import with a single discovered console.

For installed test 0084, set `PAIRWISELLM_TEST_ANTHROPIC_WAVE_RETRY` and
`PAIRWISELLM_TEST_ANTHROPIC_WAVE_RETRY_SOURCE` to the verified #262 console
and its extracted archive. The fixture uses three original jobs, one bounded
retry selection, and fresh R sessions under the same offline socket filter.

For installed test 0085, set `PAIRWISELLM_TEST_ANTHROPIC_PARTITIONED_RETRY`
and `PAIRWISELLM_TEST_ANTHROPIC_PARTITIONED_RETRY_SOURCE` to the verified #264
console and merged source archive. The same socket filter isolates the
synthetic provider while fresh R sessions exercise three original jobs and
three follow-up partitions.

On Pop!_OS, set `PAIRWISELLM_TEST_ANTHROPIC_RETRY_WAIT` and
`PAIRWISELLM_TEST_ANTHROPIC_RETRY_WAIT_SOURCE` to the installed #273 console
and its exact extracted merge source to run the timed cases in test 0085.
Supply the #264 inputs too to check the earlier untimed workflow.

## Offline preparation

[pairwiseLLM #352](https://github.com/shmercer/pairwiseLLM/issues/352) uses
the [JudgmentLLM #160 public contract](https://github.com/shmercer/judgmentLLM/blob/daba1e5b0921e6bec377392594f3e963ee67a49e/docs/native-batch.md#anthropic-messages-native-comparative-preparation)
for local preparation and status. The [original #39 comparative sources](https://github.com/shmercer/judgmentLLM/tree/daba1e5b0921e6bec377392594f3e963ee67a49e/examples/study-native/sources/cj)
provide the same prompt and 13 independent criteria as the
[OpenAI Responses slice](p4-openai-native-preparation.md).

```r
spec <- pairwise_spec(
  "anthropic", "messages", "claude-haiku-5-5",
  responses_file, criteria_file, pairs_file,
  prompt = pairwise_prompt(
    file = template_file, structured_output = "native",
    native_mechanism = "anthropic.messages.output_config.format",
    output_order = "together"
  ),
  generation = pairwise_generation(max_output_tokens = 2048L),
  execution = pairwise_execution(mode = "batch_native", cache_policy = "off"),
  capture = "full", allow_ties = FALSE
)
prepared <- prepare_pairwise_batch(
  spec, pairs, "study-001", "private-store", backend_pin = "default"
)
saveRDS(list(pairs = pairs, reference = prepared$reference), "study-001.rds")

# In a fresh R session
original <- readRDS("study-001.rds")
ref <- original$reference
status <- pairwise_batch_status(ref)
cut <- import_pairwise_batch_results(
  original$pairs, ref$run_id, ref$store, ref$source_manifest_sha256
)
```

For Sonnet, use `claude-sonnet-5-5` and a separate new store and run ID.
Leave account scope, tier, sampling and explicit reasoning unset. Omit
`strict_capabilities` or set it to `FALSE`. The sealed
Messages body uses `service_tier = "standard_only"` and `stream = FALSE`.
The `output_config.format` schema is a closed JSON object with the single
required string `winner_id` and aliases `essay_01` and `essay_02`.
JudgmentLLM's preview identifies this projection as a local
`qualification_probe` with unknown serving support.

Preparation verifies the V14 native comparative seal and V1 occurrence
crosswalk before writing the store receipt. Keep the original R reference
and schedule together outside the store. The seal and crosswalk commitments
bind original and presented order, including reversals and intentional
repeats. Plain status reopens the original store after removal of the
source and config files. For both providers, the status response must carry
the exact saved preparation seal in `data.source_manifest_sha256`. The CLI
reports the seal and status from the same local read.
[JudgmentLLM #165 status contract](https://github.com/shmercer/judgmentLLM/blob/b8ba0997b3e404c36ce9e85ba3a9cc72e5c208cd/docs/native-batch.md#public-controls-and-audit-files)

The initial `submitted` status has zero accepted jobs, all comparisons are
missing in the sealed result cut, and the model input is empty.

## Offline evidence

The [package pin](../../inst/judgmentllm-compatibility.json) identifies merged
JudgmentLLM commit `b8ba0997b3e404c36ce9e85ba3a9cc72e5c208cd` ([#165](https://github.com/shmercer/judgmentLLM/pull/165)),
tree `75da9d2ffa79d7b4079d4088d9eb0ff1d4e31a03`. Two separate Git archives
built byte-identical wheels with the locked build constraints. The pin also
records the original OpenAI and [#160 Anthropic](https://github.com/shmercer/judgmentLLM/pull/160)
preparation artifacts for compatible saved receipts.

Installed test 0061 uses synthetic essays to check every retained Messages
request for both models against the #39 criterion, presentation, default
controls and winner-only schema. It joins each request by its committed
member key, compares preview text and format for both orders, and verifies
fresh-session status, same-path replacement rejection and the empty
scientific cut. Synthetic CLI responses check that missing, malformed and
different status seals are rejected before reading the run artifacts or
crosswalk. The same test file exercises Luna and Terra with their
original Responses payload and verification assertions. Use the
[installed verification procedure](p1-installed-check.md).

The earlier [OpenAI preparation evidence](p4-openai-native-preparation.md#offline-evidence),
[P2 scientific import and replay evidence](p2-batch-import.md) and
[P3 recovery evidence](p3-decisions-recovery.md) continue to apply to
their recorded scopes. Carry forward the 86,400-second overall wait bound,
30-second per-pass limit, configurable cadence and original accepted-job
scope from [JudgmentLLM #139](https://github.com/shmercer/judgmentLLM/issues/139)
and rubricLLM [#62](https://github.com/shmercer/rubricLLM/issues/62) and
[#64](https://github.com/shmercer/rubricLLM/issues/64).

## Original Messages Batch waves

For [JudgmentLLM #280](https://github.com/shmercer/judgmentLLM/pull/280),
install the wheel recorded under `anthropic_comparative_original_waves_640`.
Preparation recognizes its installed identity or accepts this pin explicitly.
Full-capture original jobs partition in sealed order at 640 physical requests
or 32 MiB of encoded create input per job. The result source can reach 40 MiB
with 64 KiB framed records. Plain collection reads accepted jobs. Use explicit
wave advancement or resume to start eligible original jobs. Reopen named
original cuts with the saved reference, schedule and pinned wheel.
Use the earlier pins for saved 512-request runs and expiration retry. Retry
pins still cap both original and follow-up jobs at 512 requests.

For [JudgmentLLM #276](https://github.com/shmercer/judgmentLLM/pull/276),
install the wheel recorded under `anthropic_comparative_large_input_waves`.
Preparation recognizes the installed identity or accepts the role explicitly.
Each original job has a 32 MiB encoded create-input ceiling and the existing
512-request ceiling. Original receipt recovery and named V3 result cuts use
the same wheel. In a fresh R session, reopen either a partial or settled cut
with the saved reference and schedule. Use `pairwise_batch_coverage()` and
`pairwise_request_usage()` on the verified import. The #276 role is scoped to
original waves and original cuts.

For explicit untimed retry with the #276 wheel, prepare with
`backend_pin = "anthropic_comparative_large_input_retry"`. Once all the
original waves settle, publish the original cut and verify it with
`verify_pairwise_batch_result_cut()`. Retain that reference and the
occurrence IDs selected from `retry_pairwise_batch(inspect = TRUE)`.
Dispatch with `retry_pairwise_batch(pair_uids = selected)`, using the
original Anthropic credential. If retry is interrupted, use the same
original reference, cut and selection. Collection recovers accepted work.

After collection, publish the current cut using
`import_pairwise_batch_results(pairs, reference = ref)` and pass its bundle
ID to `verify_pairwise_batch_result_cut(ref, bundle_id, include_retries = TRUE)`.
The two saved cut references reopen independently with the original schedule.
Each import has its own scientific and physical usage coverage.

Pass the saved preparation reference to publish the current original cut
with `import_pairwise_batch_results()`. R verifies the sealed preparation,
then checks local original-job status and the crosswalk before asking
`results provenance` to publish the current audit. The backend command
does not submit or collect. R checks the returned V3 audit's original job
and member counts before requesting its cut crosswalk. It verifies the
original attempts in that crosswalk before admitting results. The status
and publication calls do not form a single atomic operation.

For a research export, first verify the named cut and then import with both
`reference` and `result_cut`. R checks the public audit manifest's original
job and member counts before launching `batch result-cut` with its digest.
The pinned console authenticates that manifest and its existing crosswalk
offline. A bundle ID alone carries no scope information, and local audit
metadata cannot establish registration. The backend has no public
original-only publication switch for comparative cuts.

For the earlier 4 MiB envelope, use the installed shared JudgmentLLM [#259](https://github.com/shmercer/judgmentLLM/pull/259)
wheel identified by `anthropic_comparative_expanded_waves` in the compatibility
record. Use full capture on the same independent native forced-choice Haiku
or Sonnet route. JudgmentLLM partitions the original schedule in order at
512 comparisons or 4 MiB of encoded POST bytes per job. A run can contain up
to 32 original jobs, with one outstanding job at a time regardless of account
tier. Expanded partitions use wave receipts even when the run fits in one job.
They accept 64 KiB per result record and up to 32 MiB per job's result source.
Omitting the collection row limit lets JudgmentLLM select the limits for
the expanded seal.

Saved #258 references keep the `anthropic_comparative_original_waves` pin,
the 27-comparison and 100,000-byte per-job bounds, and the 1,769,472-byte
result-source limit. On either build, a run within the pilot envelope can keep
its single-job proof. Missing or inconsistent terminal evidence and uncertain
create acceptance hold capacity.

Save the original reference and schedule together before submitting. With
the original configured Anthropic credential, use the same calls for every
job in the run.

```r
prepared <- prepare_pairwise_batch(spec, pairs, run_id = "synthetic-01", store = store)
ref <- prepared$reference
saveRDS(list(ref = ref, pairs = pairs), "original.rds")
submit_pairwise_batch(ref, pairs = pairs)
collect_pairwise_batch(ref, pairs = pairs, wait_seconds = 30)
partial <- import_pairwise_batch_results(pairs, reference = ref)
```

After an interruption in a fresh R session, read `original.rds`.
`pairwise_batch_status(ref)` and `recover_pairwise_batch_receipt(ref)` use
local evidence and need no API key. In status, inspect `data$original_jobs`
in sealed order. An accepted receipt can be visible before the local
accepted-job count advances. Recovery returns the verified proofs for
accepted jobs, including a retained receipt from a lost submit response.

Plain collection, including a bounded wait, reads accepted jobs. When you
want to start further originals, use `resume_pairwise_batch(ref, pairs = pairs)`
for one eligible start or `collect_pairwise_batch(ref, pairs = pairs,
wait_seconds = 600, advance_waves = TRUE)` to advance within the wait.
Both use the original credential and require verified release of the prior
job before starting the next. An exit of 3 leaves available partial evidence
and preserves the same reference for another pass. Inspect
`scientific$status` for terminal failures and unresolved comparisons, and
use `pairwise_request_usage()` for usage once per observed physical request.
To reopen an exact earlier cut, save the result of
`verify_pairwise_batch_result_cut(ref, partial$provenance$manifest$bundle_id)`
and pass it as `result_cut` to import alongside `reference`.
