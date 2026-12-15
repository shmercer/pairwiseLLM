# P4 offline Gemini Developer comparative Batch

[pairwiseLLM #352](https://github.com/shmercer/pairwiseLLM/issues/352) uses the
[JudgmentLLM #162 public comparative contract](https://github.com/shmercer/judgmentLLM/blob/b8ba0997b3e404c36ce9e85ba3a9cc72e5c208cd/docs/native-batch.md#native-comparative-preparation)
for the original #39 prompt and 13 independent criteria.

## Configured comparative study controls

Install the reviewed shared JudgmentLLM build at
`d4384b488010295452b4d872d2d2c8d458d1d2c8` and verify its wheel hash in
`gemini_comparative_batch_study_controls`. Earlier wheels have the same
filename and version. `check_setup(provider = "gemini", details = TRUE)`
reports the installed role. [Package compatibility record](../../inst/judgmentllm-compatibility.json)

Select `prepare_pairwise_batch(..., backend_pin = "gemini_comparative_batch_ordinary")`
for one configured job with 1 to 16 comparisons on Linux. Use independent
winner-only native JSON Schema output, cache off and the 2,048-token cap.
Set `pairwise_generation(effort = ...)` to request a thinking level. Flash-Lite
supports `minimal`, `low`, `medium` and `high`. Flash supports `low`,
`medium` and `high`. Use `minimal` on Flash-Lite or `medium` on Flash to
send the reported defaults explicitly. Omit `effort` to leave thinking unset.

Use the original store, staged configuration, sources and schedule for
`submit_pairwise_batch()`. The installed backend verifies the exact preparation
without credentials before R creates the permanent submission claim. A file
edited in place can require a new preparation even after its bytes are restored.
For collection use `credential = "ordinary"` and the original credential.
After an interruption, collect the original run. A create with uncertain
acceptance stays locked. Earlier #244 preparations keep their original references
and their named V4 cuts can be verified with the reviewed study console.
[JudgmentLLM configured Batch and pre-claim proof](https://github.com/shmercer/judgmentllm/blob/d4384b488010295452b4d872d2d2c8d458d1d2c8/docs/cli-spec.md#verify-the-original-gemini-preparation-before-a-submit-claim)

## Earlier offline preparation

The earlier offline route used JudgmentLLM commit
`b8ba0997b3e404c36ce9e85ba3a9cc72e5c208cd`.

```r
spec <- pairwise_spec(
  "gemini", "models.generate_content", "gemini-3.5-flash-lite",
  responses_file, criteria_file, pairs_file,
  prompt = pairwise_prompt(
    file = template_file, structured_output = "native",
    native_mechanism = "gemini.generate_content.response_json_schema",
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

Use a new store and run ID for `gemini-3.8-flash`. Keep the original schedule
and returned reference together outside the store. Use default concurrency and
leave account scope, tier, sampling and reasoning unset. Omit
`strict_capabilities` or set it to `FALSE`.

R uses the CLI's offline `batch prepare --enable-remote` selector for the V16
manifest and its local V4 provenance export. The default V15 format provides
local status and crosswalk. Its `results provenance` returns
`unsupported_capability`. The V16 manifest
seals `native_comparative: true`, which disables keyring approval and remote
controls for these runs. The initial `submitted` status records a local seal
with zero accepted jobs. The initial import has one missing row per occurrence
and empty model input. [Public V16 controls](https://github.com/shmercer/judgmentLLM/blob/b8ba0997b3e404c36ce9e85ba3a9cc72e5c208cd/docs/cli-spec.md#gemini-developer-batch-execution-intent)

Installed test 0061 reuses the synthetic essays and original study files.
For each model it joins 39 prepared members across three shards by member key,
verifies the shard input digests and checks each request's criterion and essay
order. Every request uses `application/json` and a closed `responseJsonSchema`
with one required `winner_id` from `essay_01` and `essay_02`. The original
schedule retains the scientific IDs and repeat lineage. The tests verify
fresh-session status after source removal, reject replacement stores and
edited lineage, and check that remote operations leave the store unchanged.
The evidence covers local preparation and reopening. Provider serving and
result collection are outside this slice. Use the
[installed verification procedure](p1-installed-check.md).
