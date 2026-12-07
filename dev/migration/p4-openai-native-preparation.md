# P4 offline OpenAI Responses comparative Batch

[pairwiseLLM #352](https://github.com/shmercer/pairwiseLLM/issues/352) wraps
the local preparation and status contract merged in
[JudgmentLLM #158](https://github.com/shmercer/judgmentLLM/pull/158). It uses
the original [#39 comparative sources](https://github.com/shmercer/judgmentLLM/tree/19a396b1fae974e4bdade73ab303688d5d2cbcbf/examples/study-native/sources/cj)
for the 13 independent criteria. The R API accepts OpenAI Responses with
`gpt-6-luna` or `gpt-6.1-terra`, RunSpec V3 `batch_native` and the explicit
`openai.responses.text.format` mechanism. The #39 prompt and criterion files
are checked by SHA-256. The request uses cache OFF and the archived cap of
2,048 output tokens, with ties and explanations disabled and reasoning,
sampling and service tier omitted in the spec. The adapter encodes the
default tier in the sealed request.

## Save a preparation and reopen it

Use `write_pairwise_responses()` and `write_pairwise_pairs()` to save the inputs.
Each position, reversal and intentional repeat has its own occurrence ID.
Keep the original R schedule in its original row order.

```r
spec <- pairwise_spec(
  "openai", "responses", "gpt-6-luna", responses_file, criteria_file, pairs_file,
  prompt = pairwise_prompt(
    file = template_file,
    structured_output = "native",
    native_mechanism = "openai.responses.text.format"
  ),
  generation = pairwise_generation(max_output_tokens = 2048L),
  execution = pairwise_execution(mode = "batch_native", cache_policy = "off"),
  capture = "full",
  allow_ties = FALSE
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

Preparation claims a new store, calls `batch prepare` once and verifies the
V13 native comparative seal and the V1 crosswalk. The manifest commits the
entire JSONL schedule, including lineage and row order. Each crosswalk row
joins by occurrence ID, with the original and presented item orders
verified against the schedule. The mapping identifies separate tasks,
requests, attempts and Batch members. The reference seals this mapping by
occurrence ID and keeps the original run and store. It is written exclusively
after verification. If interrupted before reference publication, keep that
store and use plain `batch status` with the supplied run ID to inspect it.

Keep the R schedule and returned reference together outside the store.
Fresh-session inspection uses that reference to verify the store receipt and
sealed manifest for the original run. A replacement store with the same
schedule fails verification if its preparation seal differs. Status reads
`batch status` and `batch crosswalk` in the original store. The source files
and temporary RunSpec may be removed. The backend's `submitted` state at
this cut represents a local seal with zero
accepted jobs. Import uses the [P2 sealed result cut](p2-batch-import.md)
and requires the original P4 reference and verified crosswalk for this native
route before mapping scientific results. The initial cut gives a missing
state for every scheduled occurrence and an empty model table.

The R entry points are limited to local preparation and inspection.
Unsupported providers, endpoints, models, execution modes and output modes
fail explicitly. The installed CLI rejects remote controls for this seal.
A later lifecycle slice must qualify the receipt, approval and route
requirements for submission and recovery. Carry forward the overall wait
bound of 86,400 seconds, the 30-second per-pass limit, configurable polling
cadence and original accepted job scope from
[JudgmentLLM #139](https://github.com/shmercer/judgmentLLM/issues/139)
and the rubricLLM [#62 wait](https://github.com/shmercer/rubricLLM/issues/62)
and [#64 cadence](https://github.com/shmercer/rubricLLM/issues/64) evidence.

## Offline evidence

The wheel comes from the protected branch's merged commit
`19a396b1fae974e4bdade73ab303688d5d2cbcbf`, tree
`51be83343abdf5406c312119bded470e64229e00`. Two separate Git archives produced
the same `judgmentllm-0.1.0a3-py3-none-any.whl` with the locked build
constraints. The [package pin](../../inst/judgmentllm-compatibility.json)
records the wheel and lockfile digests. Version `0.1.0a3` is shared by the
previous pin. Verify the artifact digest when provisioning the environment.

The original #352 text-mode control established that the public status and
crosswalk could reopen the same run after removal of the source files and
that the sealed import caught edited repeat lineage. The existing 0055
installed control retains that coverage. Test 0061 verifies the native
route on both models, with 39 independently scheduled occurrences per
model using synthetic essays. It verifies every retained request's strict
winner-only Responses schema, resolved criterion, presentation and default
generation settings using the input artifact published in the public audit
jobs companion. The rendered previews for both orders match the sealed
prompt and format on each model. The CLI labels these previews as
`qualification_probe` with unknown serving support. Test 0061 also checks
fresh-session status, absence of accepted jobs, rejection of same-path
replacement stores and altered seals, crosswalk and lineage, and the empty
scientific cut. Use the [installed verification procedure](p1-installed-check.md).
