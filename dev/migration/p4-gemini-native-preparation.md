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

## Configured streamed result Files

Install the shared JudgmentLLM [#256 build](https://github.com/shmercer/judgmentLLM/pull/256)
with google-genai 3.5.0 and HTTPX2 2.16.0. Verify the wheel SHA-256 against
`gemini_comparative_batch_stream` in the
[compatibility record](../../inst/judgmentllm-compatibility.json).
`check_setup(provider = "gemini", details = TRUE)` shows the installed build
and role via the usual console discovery. The installed route verifies the
payload fingerprint and named V4 audit capability.

Use the same researcher-authored criteria and template, independent
winner-only native JSON Schema, 2,048-token cap and original schedule as
for the configured V16 route. For a new V19 run, explicitly select
`backend_pin = "gemini_comparative_batch_stream"`. The sealed result
File can be up to 8 MiB with 512 KiB per JSONL frame. The original limits
of one job, 16 members and 16 MiB of input still apply. Earlier V16
references retain their 64 KiB aggregate result File limit.

```r
prepared <- prepare_pairwise_batch(
  spec, pairs, "study-001", "private-store",
  backend_pin = "gemini_comparative_batch_stream"
)
ref <- prepared$reference
saveRDS(list(pairs = pairs, reference = ref), "study-001.rds")
submitted <- submit_pairwise_batch(ref, pairs = pairs)
collected <- collect_pairwise_batch(
  ref, credential = "ordinary", pairs = pairs, wait_seconds = 30
)
```

Submission requires the offline proof of the original preparation before
R creates the permanent local claim. Keep the original store, staged
configuration and source files in place. Use the same Gemini credential
source and value for collection. An accepted upload and create belong to
the original run, including when a submit response is interrupted. Use a
bounded wait to poll accepted jobs and collect ready results. A single
pass with the default wait setting reads ready sources.

If `collected$data$collection$codes` includes
`"collection_retry_download_required"`, authorize one bounded download
in a new collection invocation. This works in a fresh R session with the
saved reference and pairs.

```r
original <- readRDS("study-001.rds")
ref <- original$reference
collected <- collect_pairwise_batch(
  ref, credential = "ordinary", pairs = original$pairs,
  gemini_retry_download = TRUE
)
```

The CLI uses the original accepted receipt, account and output File
metadata, with the same per-pass deadline and local stop. The command
performs collection only and takes no provider IDs. If interrupted again,
use another explicit invocation when the backend reports the same code.
Ordinary collection resumes its automatic allowance once the backend
verifies EOF or another member checkpoint. Give a pass enough time for
the download, confirmation and result import.

Publish a named audit at any point, including after complete collection.
Keep both the early and settled references if you need to revisit them.
The early cut continues to show the original pending members after the run
advances.

```r
current <- import_pairwise_batch_results(
  original$pairs, ref$run_id, ref$store, ref$source_manifest_sha256
)
cut <- verify_pairwise_batch_result_cut(ref, current$provenance$manifest$bundle_id)
# Save cut alongside the original reference and schedule for exact reopening.
reopened <- import_pairwise_batch_results(original$pairs, reference = ref, result_cut = cut)
usage <- pairwise_request_usage_summary(pairwise_request_usage(reopened))
```

For the settled cut, check zero pending sources in the collection reply
and use `scientific$status` or `provenance$scientific_complete` on
reopen to check admitted judgments. Named V4 audits preserve the admitted
winner, presentation order, original occurrence and physical usage. A
reported zero and a missing token count have separate coverage in the
usage summary.

The installed Linux witness uses full capture and synthetic transport for
both study models. It exercises alternate authored criteria, interrupted
downloads across R sessions, one original create, and exact named-cut
reopening. Live Gemini service behavior, minimal capture and other
platforms are outside the verification scope. See
`scripts/check-gemini-comparative-batch.py --help` for the offline driver.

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
