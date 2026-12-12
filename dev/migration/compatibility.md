# Scientific compatibility baseline

Freeze package semantics at [v1.6.0](stable-release.md) and reuse the
tagged fixtures, saved artifacts and scientific checks. The named checks below
form a focused migration baseline. They cover different risks from the
ordinary package checks and the backend's provider qualifications.
P0 documents the future comparisons and leaves their implementation to the
responsible issue.

## Golden evidence and required comparisons

| Contract | Existing evidence to reuse | Future migration check |
| --- | --- | --- |
| Pair and presentation identity | `test-0010-normalize-results.R`, `test-0011-alternate-pair-order.R`, `test-0013-pairing.R`, `test-0017-reverse-consistency.R`, `fixtures/decision-333/` | Shuffle backend result order. Include leading-zero IDs, both orientations, intentional repeated pairs, retries and conflicting successful attempts. The crosswalk keeps each scheduled occurrence distinct and admits at most one result to science. |
| Prompt and controls | `test-0002-traits-template.R`, `test-0047-decision-responses.R`, `test-0049-decision-integrity.R`, `inst/templates/`, `fixtures/decision-333/`, and the original JudgmentLLM #39 CJ content | Compare exact offline preview versus prepared execution for relevant template variants, both samples and orientations, roles, output instructions and schema. Check unsupported combinations and omission of provider-default study controls. Record differences requiring review. |
| Result import and model inputs | `test-0048-decision-normalization.R`, `test-0024-btl-fit-contracts-and-adaptive-mcmc-helpers.R`, and the public JudgmentLLM R-compatible exports | Keep observed winner, orientation, probabilities, confidence and provenance. Feed unchanged binary evidence into the same models. Verify malformed, refused, ambiguous, duplicate and missing rows remain auditable. Keep valid portions of incomplete exports. |
| Estimation, reliability and calibration | `test-0035-bt-reliability.R`, `test-0042-bt-lapse-estimation.R`, `test-5113-bt-bootstrap-schedules.R`, `test-9004-linking-e2e-golden.R`, `test-9203-rubric-statistical-recovery.R` and `fixtures/linking-e2e-golden.rds` | On frozen accepted judgments, compare model inputs exactly. Verify relative scores, uncertainty, reliability, calibration, linking and held-out diagnostics with the existing oracle criteria, seeds, engines and tolerances. |
| Adaptive round and stop behavior | `test-5011-run-one-step-transactional.R`, `test-5014-stop-metrics-and-should-stop.R`, `test-5017-resume-continues-run-live.R`, `test-5104-frozen-directed-replay.R`, `test-5108-replay-reservoir-selection.R`, `test-5120-bt-schedule-exact.R`, `fixtures/selector-296/` | Replay the same accepted outcomes and RNG seed. Match selections, orientations, exposure, refit/stop decisions and accepted scientific logs. Inject stops before launch, after launch before saving the run ID, after export, and around scientific commit. Resume without accidental reissue or double acceptance. |
| Saved artifacts and integrity | `test-3103-adaptive-session-migration.R`, `test-5016-persist-save-load.R`, `test-5086-link-session.R`, `test-3100-warm-start-model-io.R`, and `fixtures/link-hash-compatibility/` | Load supported R scientific artifacts in a fresh R session without JudgmentLLM or credentials. Compare state, immutable evidence and model outputs after save/load. Keep corruption detection and existing legacy exclusions. |
| Execution recovery | `test-3070-batch-retrieval-retries.R`, `test-3071-decision-checkpoints.R`, `test-3072-decision-recovery.R`, `test-3073-decision-locks.R`, and JudgmentLLM's public lifecycle fixtures | Exercise installed CLI in fresh processes. Cover local status, unknown submissions, reordered and partial collections, durable export references, bounded wait, credential-free inspection and route-specific support. Preserve original evidence and reject unsupported recovery. |

The tagged tree also contains `inst/extdata/warm-start-example.rds`,
preserved warm-start feature and model fixtures, and the legacy
`fixtures/warm-start-legacy/baseline-1.5.1.rds`. Add small v1.6.0-generated
snapshots only for affected paths that existing evidence cannot establish.
Record originating source/dependencies, seed, schema and input hash. Keep any
synthetic evidence reproducible from the tag and separate from private data.

## Researcher output by route

The tagged R workflows expose visible output, structured judgements, and
provider payloads through different fields. `pairwise_request_usage()` uses
physical audit records from an existing JudgmentLLM Batch or Decisions import.
Count or sum these rows before joining to scientific evidence. Join on
`attempt_id` within the cut. The new table uses `input_tokens` and
`output_tokens` for the backend's reported counters. Depending on the route,
cache and reasoning tokens can already be included in a parent counter.

| v1.6.0 route | Visible output or judgement | Provider payload and usage |
| --- | --- | --- |
| [OpenAI Chat Completions and Responses live][legacy-oai-live] | `content` is visible assistant text. `thoughts` holds available reasoning summaries separately. | `include_raw` adds the parsed `raw_response`. Usage is exposed as `prompt_tokens`, `completion_tokens` and `total_tokens`. |
| [Anthropic Messages live][legacy-ant-live] and [Batch][legacy-ant-batch] | `content` and `thoughts` are separate. | Live can return parsed `raw_response`. Batch returns `batch_output_path` separately from `results`. Legacy `total_tokens` falls back to input plus output. The new view leaves an unreported total missing. |
| [OpenAI Batch][legacy-oai-batch] | Parsed `content` and `thoughts` are separate. | The pipeline returns the downloaded `batch_output_path` separately from `results`. Parsed rows include the main counters and reported cache and reasoning details. |
| [Gemini Developer live][legacy-gem-live] and [Batch][legacy-gem-batch] | `content` and `thoughts` are separate. Batch can also expose thought metadata. | Live can return parsed `raw_response`. Batch returns `batch_output_path` separately from `results`. Usage comes from Gemini `usageMetadata`. |
| [OpenAI Decisions and TypeSafe Jev][legacy-decisions] | Structured choice, both probabilities and independent `decision_confidence` are separate fields. | Successful `raw_response` capture is optional and failures are retained in memory. [Bulk journals][legacy-bulk] persist raw responses only with opt-in. Usage and attempt diagnostics are separate from scientific probabilities. |
| [Together.ai][legacy-together] and [Ollama][legacy-ollama] live | `content` carries visible text. | `include_raw` adds parsed `raw_response`. Together reads provider usage. Ollama exposes prompt and generation counts and derives their total. |

In native comparative Batch, the audit can identify an existing screened
member record or an exact retained payload. Grouped Decisions can identify a
filtered replay or verify that the retained response is the original. A
hash-only commitment establishes identity alone. The usage view leaves the
standalone visible-output flag false and returns no response content, even
when a retained artifact is available. Pricing estimates and reported charges
have separate fields. Native winner-only imports supply the recorded winner
and orientation, with unavailable probabilities and confidence left missing.

[legacy-oai-live]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/openai_live.R#L82-L104
[legacy-ant-live]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/anthropic_live.R#L545-L577
[legacy-ant-batch]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/anthropic_batch_api.R#L1126-L1166
[legacy-oai-batch]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/openai_batch_api.R#L652-L668
[legacy-gem-live]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/gemini_live.R#L501-L525
[legacy-gem-batch]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/gemini_batch_api.R#L1492-L1512
[legacy-decisions]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/decision_results.R#L93-L148
[legacy-bulk]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/decision_bulk.R#L127-L155
[legacy-together]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/together_live.R#L350-L370
[legacy-ollama]: https://github.com/shmercer/pairwiseLLM/blob/v1.6.0/R/ollama_live.R#L315-L355

## Frozen Decisions contrast

Carry the [static finding](inventory.md#frozen-decisions-contrast) into P2.
Construct a two-presentation synthetic case with distinct original IDs, e.g.
`001` and `002`. Keep the supplied selection tied to the same item as the
presented option changes on reversal. Use probabilities `0.49` for the selected
item and `0.51` for the other, and an independent confidence such as `0.83`.
Run the legacy parser and the verified installed backend against synthetic
fixtures suited to each public shape.

| Presentation | Legacy option / backend alias for selected `001` | Presented probabilities | Binary mapping if admitted |
| --- | --- | --- | --- |
| `001`, `002` | `SAMPLE_1` / `essay_01` | `0.49`, `0.51` | `1` |
| `002`, `001` | `SAMPLE_2` / `essay_02` | `0.51`, `0.49` | `0` |

Assert the legacy mismatch category for both orientations and verify whether
the installed backend preserves the supplied winner, both original- and
presentation-ordered probabilities and explicit confidence in its export.
Include an agreeing choice, exact tie of probabilities with explicit choice,
and a below/above `1e-8` difference. Require unchanged probability values,
explicit missing confidence where applicable, and complete audit trace.
Verify scientific admission separately. Pending maintainer approval, the
proposed compatible behavior is to retain the v1.6.0 admission rule where
that legacy contract is promised, keep discrepant records auditable, and
exclude them from the legacy-compatible model view. Any different admission
rule requires separate scientific approval. Audit never substitutes the
higher-probability option for an explicit supplied selection. The proposed
test uses synthetic inputs. Provider behavior requires separate evidence.

## Historical evidence and in-flight work

- **Scientific R artifacts.** Preserve observed comparison tables,
  identities and ordering, supported adaptive RDS sessions, allowed link
  sessions, warm-start models, calibration objects and research exports.
  Verify eligibility of old formats at load time. Existing exclusions for
  unsupported Phase B sessions and existing integrity assertions still apply.
- **Completed legacy executions.** Use existing v1.6.0 extraction or
  inspected offline imports for supported CSV, RDS and JSONL evidence. Carry
  original rows, available provenance and explicitly unknown fields forward
  without editing historic fingerprints or materializing missing values.
- **Legacy executions in flight.** Inspect the original v1.6.0 Batch registry
  and provider job identity or the Decisions journal and workset fingerprint
  under v1.6.0. Complete them under that release when its recovery contract
  and authorization permit. Any migration procedure requires explicit format
  and state verification. Preserve ambiguity and never translate either
  format into a JudgmentLLM run store or automatically resubmit it.
- **New backend-assisted scientific sessions.** Keep R checkpoints and
  public backend store/run/export references. The backend owns transport
  and recovery. A scientific checkpoint must remain loadable for offline
  analysis, including when the external execution store is unavailable.

## Verification gates

Use mock or synthetic tasks with the exact installed backend where its
interface is the subject of the check. Ordinary package tests and examples
must run without the CLI and provider credentials. Run argument and path
fixtures with Unicode, spaces and leading zeros, malformed envelopes,
timeouts and cleanup assertions. Verify Linux first and Linux/macOS/Windows
before claiming supported cross-platform behavior, including status from a
fresh R process. Keep the existing required checks and independent review.
A focused installed-backend CI lane is a P1 proposal, with separate review
from P0. Reuse prior provider qualification only for a matching route, model,
mode, request, relevant artifact and scope. Report any remaining evidence gap
precisely and seek separate live approval if synthetic or retained evidence
cannot establish it.
