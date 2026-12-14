# P1-B pairwise configuration and offline preview

This increment extends the [installed launcher](p1-installed-launcher.md) from
pairwiseLLM [#349](https://github.com/shmercer/pairwiseLLM/issues/349). It uses
the reviewed JudgmentLLM 0.1.0a3 wheel from
[`2e1073becde390151d30232e93cce74d58a67822`](https://github.com/shmercer/judgmentLLM/commit/2e1073becde390151d30232e93cce74d58a67822).
The [P1 compatibility record](https://github.com/shmercer/pairwiseLLM/blob/02cae1cd42f9dc5e47a0726f16ac12f608cb1fc5/inst/judgmentllm-compatibility.json)
records that wheel digest. The [P2 slice](p2-batch-import.md) records its
subsequent pin. The exact prepared V4 Decisions preview used JudgmentLLM
[#149](https://github.com/shmercer/judgmentLLM/pull/149) at
[`6565fcb68140da16508becb24691a26999a83929`](https://github.com/shmercer/judgmentLLM/commit/6565fcb68140da16508becb24691a26999a83929)
before the [P4 pin](p4-openai-native-preparation.md) added the offline OpenAI
Responses native comparative Batch projection.

## Configuration and authoring

`pairwise_spec()` accepts V3 generative and V4 Decisions configurations.
Use character IDs in response, criterion and pair tables. Schedule occurrence IDs
and both presentation orders in R before supplying existing pairs. The JSONL
writers keep each row and its original and presented order, including distinct
reverse and repeat IDs. Paths can also refer to existing public backend inputs,
including V4 explicit presentation sources. V4 explicit sources own their
schedules and can group questions within a presentation. Existing scheduled
criterion rows remain singletons. Relative paths use `base_dir` at construction.
JSON export resolves them to absolute paths so the CLI can read the spec from
another directory. Exported configurations refer to the original input/criteria
files. Keep those files available when moving work between sessions.

```r
write_pairwise_responses(data.frame(
  item_id = c("001", "002"), text = c("The first sample.", "The second sample.")
), "responses.jsonl")
write_pairwise_pairs(data.frame(
  pair_id = "01", pair_uid = c("01-forward", "01-reverse"),
  left_item_id = "001", right_item_id = "002", trait_id = "01",
  presented_order = I(list(c("001", "002"), c("002", "001"))),
  is_reversal = c(FALSE, TRUE), source_pair_uid = c(NA_character_, "01-forward")
), "pairs.jsonl")

spec <- pairwise_spec(
  "openai", "responses", "gpt-6-luna",
  input = "responses.jsonl", pairs = "pairs.jsonl",
  criteria = data.frame(trait_id = "01", name = "Clarity",
                        description = "Choose the clearer sample."),
  prompt = pairwise_prompt(structured_output = "text"),
  execution = pairwise_execution(mode = "batch_native"),
  capture = "minimal"
)

validate_pairwise(spec)
forward <- preview_pairwise(spec, "01-forward")
reverse <- preview_pairwise(spec, "01-reverse")
cat(forward$data$text)
forward$data$output_schema
```

The code uses a local installed console with the pinned OpenAI dependency.
Run it in a writable project directory with new destination filenames.
Files publish exclusively via a local filesystem that supports hard links.
Leave sampling and reasoning unset for provider defaults. Explicit zero,
`FALSE`, and a requested effort such as `"none"` enter the JSON as supplied.
The backend checks exact route/model capability. An explicit native-output
request cannot fall back to text. A caller-selected `auto` policy can resolve
to text under the backend contract.

Use `list_pairwise_presets()` and `copy_pairwise_preset()` for the installed V3
pairwise preset. Edit the copy or supply `pairwise_template()` inline.
`read_pairwise_template()` and `write_pairwise_template()` operate on explicit
UTF-8 files with LF line endings. For a standalone JSON config, persist an
inline template and then use `pairwise_prompt(file = ...)`. V3 position
placeholders follow the presented order. V4 question templates have their own
context and leave the essays in shared input. The backend enforces simple and
sandboxed advanced syntax, protected blocks, and renderer limits. Its only
plain-text instruction override is V4 `output_instructions`.

The offline operations stage private configuration and template files and
reuse the P1-A credential-free environment. Validation returns sanitized issue
codes where the backend provides them. Use the explicit preview to see source-bearing
content. The R-side configuration and template hashes identify the requested
configuration and custom template bytes. Backend preparation commits source
contents separately. Never put credentials in any of these objects or files.

The R preview captures up to 8 MiB of stdout for the serialized JSON envelope.
The limit counts bytes on the wire, including JSON escaping, metadata, and V4
shared input repeated in `shared_input` and `text`. Preview stderr and each
validation stream retain their 1 MiB limits. Exceeding either stream's limit
raises `pairwisellm_backend_output_limit` with the affected stream and no partial
output. The envelope limit is independent of backend rendering safeguards and
also applies to the prepared preview.

## Exact prepared V4 Decisions preview

Use `preview_pairwise(spec, pair_uid, prepared = TRUE)` for an initial
comparative request on OpenAI Decisions, Gemini Decisions or TypeSafe Jev in
supported live or bulk-live configurations. Supply the exact presented
occurrence ID. Selecting one member of a grouped presentation returns the
whole temporary request containing that member. The public
[`templates preview --prepared` command](https://github.com/shmercer/judgmentLLM/blob/6565fcb68140da16508becb24691a26999a83929/docs/cli-spec.md#offline-prepared-request-preview)
prepares locally in a disposable store without credential lookup or provider
operations.

For `data$availability == "exact"`, each request retains `payload_text`
as returned by the CLI. R checks the SHA-256 and byte length of the decoded
UTF-8 string before parsing it as `body`. R verifies the shared input and
question text against the preview commitments. The ordered
`decisions$questions` array gives the question names and committed order.
OpenAI uses a named question array in the body. Jev and Gemini use keyed
question objects. `choice_alias_map[[question_name]]` is a named character
vector that maps `essay_01` and `essay_02` to the exact item IDs in presented
order, including leading zeroes. Keep `payload_text` for exact byte comparison.
See the [versioned data contract](https://github.com/shmercer/judgmentLLM/blob/6565fcb68140da16508becb24691a26999a83929/docs/data-contracts.md#prepared-request-preview-v1).

The `minimal_capture` and `withheld` statuses return empty request arrays
and null route and preparation metadata. The backend withholds selections
when its output screen recognizes a credential form or private path. Treat
exact previews as private source-bearing content. Unsupported routes return
the `unsupported_capability` category.

The prepared body describes the initial request in the temporary
`preview` preparation. Saved run membership, retries and live provider
qualification require separate evidence. The prepared preview can be
verified independently of JudgmentLLM [#152](https://github.com/shmercer/judgmentLLM/pull/152)
and the grouped P2 import.

## Exact prepared V3 Gemini Developer Batch preview

Use `preview_pairwise(spec, pair_uid, prepared = TRUE)` with the JudgmentLLM
[#240 build](https://github.com/shmercer/judgmentLLM/blob/88042de0efe8ca3e32b32662cd8b57e9fdff4293/docs/cli-spec.md#offline-prepared-request-preview)
for native forced-choice comparisons on `gemini-3.5-flash-lite` or
`gemini-3.8-flash`. Supply the exact scheduled occurrence ID, including the
distinct ID for a reversed occurrence. The CLI compiles the request in memory
using its offline Batch preparer. The `gemini_comparative_batch_preview`
compatibility record identifies the reviewed build in `check_setup(details = TRUE)`.

The exact result preserves `prompt_text` and `payload_text` with verified
UTF-8 byte commitments. Inspect the winner schema in
`body$generationConfig$responseJsonSchema`, the original and presented order
in `batch_choice`, and the keyed JSONL row commitment in `batch_member`.
`choice_alias_map[["winner_id"]]` maps each alias to the presented item ID.
Generation settings follow the backend's offline preparation contract. Older
backends lacking this capability return `unsupported_capability`. The
comparative Gemini Batch live route remains gated.

## Installed acceptance and remaining public contracts

| Area | Evidence and dependency |
| --- | --- |
| V3 text Batch | OpenAI Responses and Anthropic Messages expose rendered text, schema, occurrence IDs, and order commitments through preview. Installed tests verify each preview's IDs and order, then compare exact prompt text and user-message roles across the digest-verified full-capture Batch artifacts, including the count of identical forward and same-order repeat payloads. The prepared comparison establishes payload parity only. Tests stop at offline preparation and assert zero accepted jobs. See the [P2 crosswalk dependency](#v3-prepared-occurrence-crosswalk-for-p2). |
| V4 Decisions | One installed synthetic fixture calls `preview_pairwise()` on OpenAI, Gemini and TypeSafe Decisions for both orientations. It verifies the exact decoded payload digest, Unicode shared input, both named questions in committed order, leading-zero IDs, the Choice alias map and the typed privacy and unsupported outcomes. Separate synthetic `results provenance` coverage matches ordinary preview commitments by occurrence and question/task ID and verifies question renderer 2 in that manifest. |
| Gemini Developer native Batch | Use the #240 build for the exact prepared preview. R's ordinary rendered preview continues to return an explicit unavailable error. |
| Native CJ study output | At the original P1 pin, the OpenAI Responses, Anthropic Messages and Gemini Developer Batch fixtures rejected explicit native comparative output. See the [Gemini native preparation workflow](p4-gemini-native-preparation.md) for the separate study preparation contract. |
| Template inspection and scheduled selectors | Preset listing is a human CLI table and source inspection uses an explicit copy. A versioned preset registry with source digest, a scheduled-presentation/criterion crosswalk before execution for V4 sources, and route-scoped preview support would remove the need for those indirect lookups. For some invalid V4 templates the CLI returns a generic `execution` error during validation. The R caller preserves the category and fails closed. |
| Capabilities and controls | A versioned, exhaustive public route/model/control inventory is still needed. The installed validator admits some exact control combinations, such as Responses GPT-6 Luna with temperature zero and explicit reasoning effort `none`. That combination has offline fixture scope. Scoped explicit cache diagnostics use a preview without a pair selector and production token-rate limits lack a verified bound. Track explicit cache in [#57](https://github.com/shmercer/judgmentLLM/issues/57). |
| Credentials and remote recovery | These entry points need no credential settings or provider calls. Gemini V16 remote keyring admission remains outside this wheel because the public wheel excludes `judgmentllm.keyring`. Remote execution and handoff belong to the execution increments. |

The integration follows the offline template and protected-block semantics from
rubricLLM [#27](https://github.com/shmercer/rubricLLM/issues/27) and
[#28](https://github.com/shmercer/rubricLLM/issues/28), and the credential-free
child boundary from [#35](https://github.com/shmercer/rubricLLM/issues/35).
Both packages use the same reviewed wheel and retain independent installation
and authoring. Share upstream preview, capability and preset-registry gaps
before either package relies on a new or expanded contract.

### V3 prepared occurrence crosswalk for P2

This section records the gap at the original P1 pin. The
[P2 Batch import](p2-batch-import.md) consumes the subsequently merged
public crosswalk and verifies the occurrence-to-member association.

At this pin, `plan --json` reports aggregate counts and the public Batch
`results provenance` companion `members.jsonl` reports prepared `request_uid`,
`attempt_id`, `member_key` and payload commitments. The audit lacks a link from
the source `pair_uid` to those prepared IDs, including at a cut with zero result
rows. P1-B leaves that join unverified. R owns the scientific schedule and
matches results using verified IDs and committed orientation. Identical prompt
text can belong to multiple intentional occurrences. See the [pinned Batch
audit contract](https://github.com/shmercer/judgmentLLM/blob/2e1073becde390151d30232e93cce74d58a67822/docs/native-batch.md#public-controls-and-audit-files)
and the [scientific identity contract](specification.md#scientific-identity-and-result-import).

P2 needs a shared, public, versioned JudgmentLLM preparation crosswalk, for
example a digest-verified `results provenance` companion bound to the same
sealed run and audit cut. It must be readable offline before submission, with
zero results and under minimal capture. For each source occurrence it must bind
the exact `pair_uid`, pair and criterion IDs, and original and presented item
orders to the prepared task, request and attempt IDs and, for Batch, the member
key. The same occurrence link must be available for later attempts so P2 can
distinguish a retry from a separately scheduled repeat. Qualify the crosswalk
with forward, reversed and same-order repeated occurrences and shuffled audit
rows in [pairwiseLLM P2](https://github.com/shmercer/pairwiseLLM/issues/350).

## Running the focused tests

Use the [P1-A local installed-check recipe](p1-installed-launcher.md#focused-offline-check)
with an empty test home. For P1-B, use the filter `^005[0-3]-` and set
`PAIRWISELLM_TEST_PAIRWISE_BATCH=true` when the reviewed
`openai==3.42.1`, `anthropic==2.3.0` and `httpx2==2.16.0` dependencies are
available. The core wheel is sufficient for the Decisions tests. The V4
synthetic test permits a bounded stop after preparation and verifies the local
provenance in a fresh CLI process. Ordinary package tests omit the opt-in
console variable and run with R package dependencies alone.

For the Gemini prepared preview checks, use the filter `^0053-` and set
`PAIRWISELLM_TEST_GEMINI_BATCH_PREVIEW` to the #240 console with the locked
Google SDK installed. Set `PAIRWISELLM_TEST_GEMINI_BATCH_PREVIEW_OLDER` to an
older console to exercise the unsupported-capability response. The Linux
installed advisory check uses its existing base console for this negative
control and a separate #240 console for the positive case.
