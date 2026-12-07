# P4 offline Anthropic Messages comparative Batch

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
source and config files. The initial `submitted` status has zero accepted
jobs, all comparisons are missing in the sealed result cut, and the model
input is empty. The public route covers offline preparation and inspection.

## Offline evidence

The [package pin](../../inst/judgmentllm-compatibility.json) identifies merged
JudgmentLLM commit `daba1e5b0921e6bec377392594f3e963ee67a49e` ([#160](https://github.com/shmercer/judgmentLLM/pull/160)),
tree `6ae0fe0771d895f1bdaef05ef4c77e9256ed4fac`. Two separate Git archives
built byte-identical wheels with the locked build constraints. The OpenAI
and grouped Decisions receipt readers also recognize the previous pin.

Installed test 0061 uses synthetic essays to check every retained Messages
request for both models against the #39 criterion, presentation, default
controls and winner-only schema. It joins each request by its committed
member key, compares preview text and format for both orders, and verifies
fresh-session status, same-path replacement rejection and the empty
scientific cut. The same test still exercises Luna and Terra with their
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
