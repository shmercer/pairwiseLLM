# P4 Anthropic Messages comparative Batch

## Ordinary submit, recover and collect

The `anthropic_comparative_ordinary` pin records the exact merged
[JudgmentLLM #210](https://github.com/shmercer/judgmentLLM/pull/210) archive,
wheel and installed payload. Verify the wheel digest when installing it.
Use that console throughout the ordinary workflow. The R package checks
the installed payload identity for preparation, submission, collection and
named cut verification.

The ordinary route accepts one original shard with 1–27 comparisons and
at most 100,000 request bytes. Use the original #39 criterion and prompt
files, independent forced choices, cache off and an explicit output cap of
1–2,048 tokens. Keep the output together. Omit sampling, tier and account
scope. Omit reasoning or supply a supported effort and adaptive mode
through `pairwise_generation()`. Keep the original inputs and store for
the initial send. An earlier offline preparation reference remains usable
for local status and compatible named cuts. A first send requires its
original configuration and sealed sources.

```r
prepared <- prepare_pairwise_batch(
  spec, pairs, "study-001", "private-store",
  executable = ordinary_console, backend_pin = "anthropic_comparative_ordinary"
)
original <- list(reference = prepared$reference, pairs = pairs)
saveRDS(original, "study-001.rds")

# With the original workspace-scoped ANTHROPIC_API_KEY configured in R
submission <- submit_pairwise_batch(
  original$reference, executable = ordinary_console, pairs = original$pairs
)
if (!is.null(submission$data$create_proof)) {
  original$create_proof <- submission$data$create_proof
  saveRDS(original, "study-001.rds")
}
```

For recovery after an interrupted submit, reopen the saved reference and
schedule in a fresh R process with `ANTHROPIC_API_KEY` unset. Call
`submit_pairwise_batch()` with those original inputs and the #210 console.
It can recover the original proof from a committed acknowledgment before
plain status shows an accepted job. Save the returned proof outside the
store. If the create was consumed without a verified acknowledgment,
exit 3 preserves the unresolved operation and subsequent calls leave that
create unresolved. Plain `pairwise_batch_status()` stays offline.

```r
original <- readRDS("study-001.rds")
collection <- collect_pairwise_batch(
  original$reference, executable = ordinary_console, credential = "ordinary",
  pairs = original$pairs, create_proof = original$create_proof, wait_seconds = 60
)
```

Collection verifies the schedule, exact saved receipt and proof using the
read-only CLI before R looks up the key. The collection child verifies the
same proof for the job it will read before resolving credentials. It uses
the original key and reads the original job. The per-pass limits are 30
seconds and 128 rows, with the shared 86,400-second overall wait bound.
Exit 3 can leave a partial cut. Keep using the same proof for later calls.

## Publish and reopen a named cut

The coordinate import below publishes a cut and its crosswalk. For a run
prepared with an earlier compatible pin, set the ordinary Anthropic pin
explicitly as shown. Save each chosen result-cut reference separately from
the preparation and create proof.

```r
ref <- original$reference
published <- import_pairwise_batch_results(
  original$pairs, ref$run_id, ref$store, ref$source_manifest_sha256,
  executable = ordinary_console, backend_pin = "anthropic_comparative_ordinary"
)
cut_ref <- verify_pairwise_batch_result_cut(
  ref, published$provenance$manifest$bundle_id, executable = ordinary_console
)
saveRDS(cut_ref, "study-001-cut.rds")

cut <- import_pairwise_batch_results(
  original$pairs, reference = ref, result_cut = readRDS("study-001-cut.rds"),
  executable = ordinary_console
)
```

The named import is read-only and works in a fresh R session without a key.
An earlier partial cut retains the same results as the run advances. Model
rows follow the original, reversed and repeated schedule occurrences, with
the supplied winner and its position in the presentation. The native
winner schema leaves probabilities and confidence missing. Usage is recorded
once per physical member receipt.

Run installed test 0075 with the socket isolation described in the
[installed verification procedure](p1-installed-check.md). Set
`PAIRWISELLM_TEST_ANTHROPIC_ORDINARY` to the verified #210 console,
`PAIRWISELLM_TEST_ANTHROPIC_SOURCE` to its verified extracted archive and
`PAIRWISELLM_TEST_JUDGMENTLLM` to the main offline preparation console.
The tests use synthetic responses and fault injection inside the installed
backend fixture for both models.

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
prepared <- prepare_pairwise_batch(spec, pairs, "study-001", "private-store")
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
