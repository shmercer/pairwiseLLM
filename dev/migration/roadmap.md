# Implementation roadmap and issue proposals

## Public execution acceptance

Verify supported generative live, managed bulk-live, Batch and Decisions using the installed public R interface. Keep a private candidate's functional evidence separate from accepted study qualification and development-agent expenditure approval. [JudgmentLLM public execution contract](https://github.com/shmercer/judgmentLLM/blob/main/docs/public-execution.md)

Parent issue [pairwiseLLM #348](https://github.com/shmercer/pairwiseLLM/issues/348).
The milestone headings link to the filed issues. Reuse upstream issues for
shared contracts. P0 approval gates P1 and all implementation. Scope each PR
to one reviewable contract or lifecycle step, especially for native Batch and
adaptive recovery.

```text
P0 → P1 → P2 → P3 live/Decisions + P4 native Batch
                → P6 current nonadaptive study (individual cells as ready)
                → P5 adaptive migration → remaining parity / P7
```

P3 and P4 can overlap where their contracts permit. The current study is
nonadaptive: qualify individual P6 conditions as they become ready, using
representative separately authorized live tests and complementary offline
checks. The existing bounded import, estimation, research export and replay
evidence in [#368](https://github.com/shmercer/pairwiseLLM/issues/368) is
sufficient for the current study. Preserve those implementations and tests;
defer further workload-specific scale qualification, maximum-capacity
benchmarking and optimization unless ordinary execution reveals a concrete
limitation. Determine actual workloads, account quotas, Batch submission waves
and costs during study preparation, not as software-readiness gates. Defer
substantive P5 until current study-facing functionality and qualification are
complete. P5 still gates broader adaptive parity and 2.0, not nonadaptive
study readiness. Preserve existing adaptive behavior.

## [P1](https://github.com/shmercer/pairwiseLLM/issues/349)

**Pin the installed JudgmentLLM CLI and support typed CJ configuration and previews.**

See the [P1-A launcher and offline check](p1-installed-launcher.md) and
the [P1-B configuration and preview contract](p1-typed-config.md). The
[advisory installed check](p1-installed-check.md) exercises both increments
against the reviewed wheel on Linux.

- **Scope.** Discovery and diagnosis, safe platform launcher, sanitized
  credential handoff, supported V3/V4 pairwise configuration and path/JSONL
  input, template authoring and exact offline preview. Provider submission
  and statistical behavior are outside this increment. Review launcher/pin
  and authoring/preview in separate PRs if needed.
- **Dependencies.** P0 approval and a verified merged backend artifact.
  Coordinate with rubricLLM [launcher #4](https://github.com/shmercer/rubricLLM/issues/4),
  [installed check #8](https://github.com/shmercer/rubricLLM/issues/8),
  [templates #27](https://github.com/shmercer/rubricLLM/issues/27),
  [previews #28](https://github.com/shmercer/rubricLLM/issues/28),
  [typed controls #29](https://github.com/shmercer/rubricLLM/issues/29)
  and [credentials #35](https://github.com/shmercer/rubricLLM/issues/35).
- **Acceptance.** Against the exact installed wheel, exercise discovery,
  version/schema rejection, direct invocation, bounded output, timeout and
  sanitized errors using synthetic fixtures. Check empty/missing controls
  and explicit values, unsupported combinations, both presentation orders,
  exact preview/preparation parity, sentinel isolation and offline package
  loading. Record required public gaps and review a focused installed CI
  lane independently of the current CI requirements.

## [P2](https://github.com/shmercer/pairwiseLLM/issues/350)

**Map backend results to scientific comparisons and model inputs.**

The [sealed Batch contract](p2-batch-import.md) covers verified import and
offline research replay. The [V3 live contract](p2-batch-import.md#v3-comparative-live-import)
covers ordinary and managed bulk-live import. The [OpenAI Decisions
contract](p2-decisions-import.md) covers V4 `pairs` and frozen scientific admission.

- **Scope.** Versioned import and original/presented IDs, crosswalk,
  attempt/occurrence selection, audit and completeness, validated scientific
  evidence, binary model input and research export. Excludes provider
  execution, new tie rules and estimator changes.
- **Dependencies.** [P1](#p1) wire contract and compatible public normalized
  exports. V3 needs the [public prepared occurrence crosswalk](p1-typed-config.md#v3-prepared-occurrence-crosswalk-for-p2)
  to reconcile scheduled occurrences with backend members and attempts.
  Use the upstream [positional rendering contract #38](https://github.com/shmercer/judgmentLLM/issues/38)
  and [original CJ fixtures #39](https://github.com/shmercer/judgmentLLM/issues/39).
- **Acceptance.** Verify frozen binary inputs exactly, with both orientations,
  shuffled outputs, retries, repeated judgments, unknown IDs and partial
  results. Preserve probabilities, independent confidence and audit history.
  Verify legacy Decisions mismatch via both orientations and route any
  admission-policy change to separate scientific review. Compare supported
  offline analyses with the [baseline](compatibility.md).

## [P3](https://github.com/shmercer/pairwiseLLM/issues/351)

**Route live single and managed bulk judgments through JudgmentLLM.**

The [grouped OpenAI Decisions slice](p3-decisions-recovery.md) covers bound
preparation, explicit start, and fresh-session recovery of the original run
and schedule. The [research export](p3-decisions-recovery.md#publish-a-separate-research-cut)
covers separate publication and exact saved-cut reopen for grouped OpenAI and
Gemini comparisons.

- **Scope.** High-level live adapters, backend-managed bulk and Decisions
  modes, durable run references, local status, supported cancellation,
  import and same-store recovery. Excludes native Batch and adaptive
  checkpoint commits.
- **Dependencies.** [P1](#p1), [P2](#p2), [JudgmentLLM Decisions #113](https://github.com/shmercer/judgmentLLM/issues/113)
  for exact study-route qualification. Reuse rubricLLM's installed live
  contract and credential lifecycle where applicable.
- **Acceptance.** Exercise synthetic single and grouped/bulk outcomes with
  the installed backend. Include partial, interrupted and unknown-ID states,
  process cleanup, fresh-session status and safe recovery. Preserve original
  comparison identities, settings and audit evidence. Verify available
  Decisions routes, with unsupported behavior explicit and legacy execution
  outside any automatic fallback.

## [P4](https://github.com/shmercer/pairwiseLLM/issues/352)

**Submit and reconcile native asynchronous Batch comparisons.**

The [OpenAI Responses preparation slice](p4-openai-native-preparation.md)
covers the #39 Luna and Terra local preparation and fresh-session status.
The [OpenAI Responses collection slice](p4-openai-native-collection.md)
covers the bounded wait and scientific import for an already admitted job.
The [ordinary OpenAI Responses slice](p4-openai-ordinary-batch.md) covers
single-shard Linux Luna and Terra submit at the 2,048-token cap, local receipt
recovery and collection with the original configured credential.
The [Anthropic Messages preparation slice](p4-anthropic-native-preparation.md)
uses the same R workflow for #39 Haiku and Sonnet. The
[ordinary Anthropic Messages slice](p4-anthropic-native-preparation.md#ordinary-submit-recover-and-collect)
covers bounded submission, read-only receipt verification, proof-bound
collection and named scientific cuts for both models.
The [Gemini Developer preparation slice](p4-gemini-native-preparation.md)
adds the two exact #39 Flash models and verifies members across sealed shards.

- **Scope.** Prepare, submit, inspect, collect/wait and recover native jobs
  through public contracts. Use supports for cache and native output only
  within verified routes and settings. Document legacy jobs and distinguish
  local status from authenticated refresh. Excludes Decisions Batch,
  silent live fallback and automatic retry of ambiguous submissions.
- **Dependencies.** [P1](#p1) and [P2](#p2). Reuse JudgmentLLM
  [native Batch #114](https://github.com/shmercer/judgmentLLM/issues/114),
  [partial collection #103](https://github.com/shmercer/judgmentLLM/issues/103),
  [Gemini admission #129](https://github.com/shmercer/judgmentLLM/issues/129)
  and [cache #57](https://github.com/shmercer/judgmentLLM/issues/57).
  Request exact CJ native projection/admission coverage within #114 or
  a linked upstream issue if its scope excludes CJ.
- **Acceptance.** Offline installed-CLI preparation and synthetic lifecycle
  verify committed membership and exact native output on supported routes,
  out-of-order and partial collection, bounded waits, fresh process recovery
  and original-run reconciliation after ambiguity. Negative checks cover
  unsupported submission/cancel/retry and a credential-free plain status.
  Verify each provider separately as its contract becomes available.

## [P5](https://github.com/shmercer/pairwiseLLM/issues/353)

**Preserve adaptive scientific state across backend execution and recovery.**

- **Scope.** R-managed round formation and reconciliation, durable round/run
  crosswalks, scientific commits, consistent checkpoints, replay and
  supported legacy R session loading. Excludes selection and stopping
  redesign and migration of legacy transport journals.
- **Dependencies.** [P2](#p2), [P3](#p3) and [P4](#p4) for any
  adaptive workflow that adopts native Batch.
- **Acceptance.** Inject interruption around intent, backend reference,
  partial result publication and scientific commit. Recover original
  occurrences at most once without resubmission ambiguity. Compare seeded
  selection, orientation, exposure, reliability, refit schedules, stopping
  and checkpoint integrity against v1.6.0. Verify offline replay and
  analysis in a fresh R session without the backend store available.

## [P6](https://github.com/shmercer/pairwiseLLM/issues/354)

**Qualify the comparative-judgment study matrix and track broader parity.**

- **Scope.** Use the exact CJ templates, criterion sets, original/reversed
  fixtures and accepted conditions from [JudgmentLLM #39](https://github.com/shmercer/judgmentLLM/issues/39)
  and its [CJ fixture package](https://github.com/shmercer/judgmentLLM/tree/4ee52b406b318e38cc9b5e0d60af3fb2bb2fe139/examples/study-native/sources/cj).
  Carry forward the 13 independent forced-choice criteria (12 traits plus
  holistic writing quality), with no explanation or ties. The archived
  fixtures use text mode and establish content and presentation evidence.
  Qualify their native Batch counterparts separately. Reuse matching
  evidence and gate definitions from the pinned [rubric study qualification](https://github.com/shmercer/judgmentLLM/blob/4ee52b406b318e38cc9b5e0d60af3fb2bb2fe139/docs/study-qualification.md),
  whose scope excludes CJ qualification. Direct scoring stays with rubricLLM.
  Broader parity includes cross-platform installed acceptance, applicable
  non-default controls and supported routes outside the study.
- **Dependencies.** [P3](#p3), [P4](#p4) and [P5](#p5) for adaptive
  cells. Reuse upstream [study handoff #112](https://github.com/shmercer/judgmentLLM/issues/112),
  [Decisions #113](https://github.com/shmercer/judgmentLLM/issues/113),
  [Batch #114](https://github.com/shmercer/judgmentLLM/issues/114) and
  relevant evidence from rubricLLM [study integration #17](https://github.com/shmercer/rubricLLM/issues/17)
  and [feature parity #31](https://github.com/shmercer/rubricLLM/issues/31).
- **Acceptance.** Track each condition by artifact hash, exact model,
  endpoint, mode, native schema, requested/observed settings, cache
  disposition and evidence scope. Test both orientations with R-generated
  specs and verify ingestion, audit and appropriate recovery. Leave
  reasoning, temperature and top-p at provider defaults for actual study
  conditions as specified. Verify support for every applicable provider-specific
  reasoning effort in native structured Batch, keeping omission distinct from
  an explicitly requested default. Assess supported cache benefit with
  evidence or record an explicit off disposition. Compare the precise scope of prior provider evidence before
  reuse. Record unresolved scope and unavailable parity, including
  Together.ai and Ollama, in the study and general release decisions.
  Require ordinary public R execution, compatible backend discovery, configured
  credentials, progress, original-run recovery, and verified scientific result
  and physical usage retrieval. Reuse applicable evidence rather than require
  exhaustive paid factorial qualification. No additional scale gate applies
  to current-study P6. Any new live evidence requires separate authorization.
  Production student data still requires the separate explicit maintainer
  go/no-go recorded in [JudgmentLLM #112](https://github.com/shmercer/judgmentLLM/issues/112).

| Accepted study route | Exact models | Execution |
| --- | --- | --- |
| OpenAI Responses | `gpt-6-luna`, `gpt-6.1-terra` | Native asynchronous Batch, Responses `text.format` |
| Anthropic Messages | `claude-haiku-5-5`, `claude-sonnet-5-5` | Native asynchronous Batch, `output_config.format` |
| Gemini Developer GenerateContent | `gemini-3.5-flash-lite`, `gemini-3.8-flash` | Native asynchronous Batch, `response_json_schema` |
| OpenAI Decisions | `gpt-6-luna` | Native Decisions live or managed bulk-live |
| Gemini Developer Decisions | `gemini-decision-1` | Native Decisions live or managed bulk-live |
| TypeSafe System One | `jev-1.14.0` | Native Decisions live or managed bulk-live |

## [P7](https://github.com/shmercer/pairwiseLLM/issues/355)

**Retire superseded transports and prepare pairwiseLLM 2.0 for review.**

- **Scope.** Remove replaced provider-specific transports, finish API
  transitions, historical workflow guidance, dependency and documentation
  consistency, release and pkgdown candidate checks. Publication, Pages
  redeployment and CRAN submission require separate approval.
- **Dependencies.** [P5](#p5), [P6](#p6), maintainer decisions on
  unavailable parity and any transitional wrappers or retirement dates.
- **Acceptance.** Verify migration and historical analysis examples offline,
  document the supported API and errors, confirm the supported provider
  path uses JudgmentLLM exclusively, and run proportionate CI and scientific
  release verification. Present both a release candidate and a reviewed
  documentation candidate for separate go/no-go.
