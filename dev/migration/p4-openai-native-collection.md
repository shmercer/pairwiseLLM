# P4 OpenAI Responses comparative Batch collection

The [#352 collection slice](https://github.com/shmercer/pairwiseLLM/issues/352)
starts from pairwiseLLM `6a46a7ae73bb95c1284c367acac5300b24b5620f`.
It uses the public CLI from
[JudgmentLLM #181](https://github.com/shmercer/judgmentllm/pull/181), merged at
`399353f0a58e3f8369e161b0bdfaa342db313af6`.
The [compatibility record](../../inst/judgmentllm-compatibility.json) pins the
collection wheel separately from the existing preparation and import backend.
Both report version `0.1.0a3`. Verify the wheel digest when installing.
Two separate Git archives of #181 built byte-identical wheels under the locked
constraints with uv 0.13.6 and CPython 3.11.18.

## Reopen the original job

Keep the original store and the preparation reference saved with the
[original R schedule](p4-openai-native-preparation.md). Keep the original
response, criterion, template and pair-source files at their sealed locations
for collection. New OpenAI preparations retain the sealed RunSpec as
`pairwise-batch-config.json` in the private store. Earlier preparations
need their original RunSpec at the location in the seal for JudgmentLLM
to admit collection. For an already admitted Luna or Terra job, run in the
original Linux Secret Service session. Local status and scientific import
can reopen the store after source removal.

```r
original <- readRDS("study-001.rds")
ref <- original$reference
collection <- collect_pairwise_batch(
  ref, executable = collection_console, wait_seconds = 60,
  poll_interval_seconds = 31, deadline_seconds = 30
)
cut <- import_pairwise_batch_results(
  original$pairs, ref$run_id, ref$store, ref$source_manifest_sha256,
  executable = import_console
)
```

The collector verifies the local preparation and file-backed crosswalk,
then calls `batch collect` once with the original run, store and keyring seal.
The installed CLI verifies the original approval, sender, upload and
accepted-create receipts before provider reads. It can project a create
receipt retained before a lost reply. The R launcher delegates Secret Service
discovery through the session bus address for this command.
Plain `pairwise_batch_status()` and the [P2 importer](p2-batch-import.md) are local.
The importer verifies schedule order and lineage against the original seal
and retains the explicit winner and missing probabilities and confidence.

With `wait_seconds = NULL`, the CLI performs one ready-source pass.
A positive wait polls the original scope for up to 86,400 seconds, with
a maximum 30 seconds per pass and a cadence at least 30 seconds.
Exit 3 returns `status = "partial"` and the same reference. Import the
available cut, or repeat collection using the saved reference. Exit 0
means the pass settled. Scientific admission is still decided per occurrence.
An interruption or refusal leaves the original reference available for local
status and import.
[Upstream receipt and wait contract](https://github.com/shmercer/judgmentllm/blob/399353f0a58e3f8369e161b0bdfaa342db313af6/docs/cli-spec.md#openai-responses-comparative-collection)

## Offline qualification and remaining gate

Install pairwiseLLM with tests. Point `PAIRWISELLM_TEST_JUDGMENTLLM` to the
existing main pin's console and `PAIRWISELLM_TEST_OPENAI_COLLECTION` to the
separately pinned #181 console with the locked `openai` and
`gemini-batch-keyring` extras. Point `PAIRWISELLM_TEST_OPENAI_FIXTURE` to
`scripts/openai_batch_fixture.py` from the exact #181 source archive.
Under the [Linux socket filter](p1-installed-check.md), run
`testthat::test_package("pairwiseLLM", filter = "^0065-")`.
The fixture alone creates a synthetic original acceptance, disables its
admission override, and simulates a lost create reply. Fresh R processes
exercise pending, partial and settled cuts, check the immutable receipts
and remote job ID, and verify the repeat and reversal in the frozen binary rows.

Public comparative approval and submission are still gated upstream.
Production use requires a reviewed admission path that produces the original
approval, sender and upload/create receipts, plus authorized live qualification
for this exact route and model. The fixture establishes the offline collection
contract for existing receipts.
