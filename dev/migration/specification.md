# pairwiseLLM migration specification

## Ordinary execution

Explicit invocation of a supported public R launch, submission or eligible continuation expresses researcher intent with normal provider credentials. Capability support is reusable across valid comparative criteria and presented pairs. Preview, local status and result reopening remain offline. The backend owns scientific admission and original-run recovery. [JudgmentLLM public execution contract](https://github.com/shmercer/judgmentLLM/blob/main/docs/public-execution.md)

This specification governs the migration proposed in [pairwiseLLM #348](https://github.com/shmercer/pairwiseLLM/issues/348).
P0 establishes the design and frozen v1.6.0 reference. Implementation is gated
on maintainer approval. Use the [inventory](inventory.md) to locate existing
contracts, the [compatibility baseline](compatibility.md) to qualify changes,
the [roadmap](roadmap.md) to order implementation, and the
[release record](stable-release.md) to verify the published baseline and build
development documentation.

## Ownership and installed boundary

| Owner | Responsibilities |
| --- | --- |
| JudgmentLLM | Provider adapters, authentication and runtime credential resolution, model and capability validation, canonical rendering and output instructions, request construction, generation and native output controls, caching, live/concurrent/managed bulk-live, native asynchronous Batch, native Decisions, error classification/retries, attempt identity, durable execution/recovery/reconciliation, normalized results, usage/cost provenance and provider qualification. |
| pairwiseLLM | Pair construction, presentation and scientific identity. Random, adaptive and replay-based pairing, TrueSkill and predictive selection, warm starts, constraints, exposure and stopping, frequentist/Bayesian Bradley–Terry (including positional-bias and lapse models), Elo, SSR/EAP reliability, bias correction and bootstrap, linking, comparative rubric calibration, simulation and held-out evaluation, scientific state and checkpoints, models, and research diagnostics and exports. |
| R integration | Convenient entry points for configuration, authoring, exact preview, execution, recovery and import. Scientific analysis, supported artifact loading and replay work offline without JudgmentLLM or credentials. The existing optional warm-start feature extractor serves a separate scientific purpose. |

Call a verified installed JudgmentLLM executable using its public CLI and
versioned file contracts. Use JSON for typed specification and envelopes, and
JSONL or documented R-compatible CSV for large inputs and exports where the
pin supports them. Process incrementally where possible. Use backend-managed
scheduling at run or scientific-round granularity. Private Python imports,
mutable source checkouts, direct SQLite reads, parallel provider adapters and
R renderers are outside the integration contract. Embedding Python, routing
through an HTTP service or introducing a shared R package would require a
separate design decision. Build or obtain a verified artifact from a merged
JudgmentLLM commit for development. A public PyPI release is optional for
integration milestones.

## Launcher, credentials and controls

- Offer explicit executable/environment configuration, predictable discovery,
  version and capability reporting, and actionable missing/incompatible
  installation diagnostics. Follow rubricLLM's discovery order of explicit
  executable, R option, environment variable and PATH. Report invalid explicit
  configuration at its source. Record the source commit, artifact digest,
  distribution/version and relevant public schema versions. Use `--version`
  for compatibility and the artifact digest for installation provenance.
  Test actual installed console entry points when changing the pin.
- Follow rubricLLM's accepted process design where applicable. Resolve a
  trusted executable, pass argument vectors without a shell, bound output
  and time, keep stdout, stderr and exit status distinct, handle cancellation
  and cleanup on each supported OS, and surface sanitized diagnostics. A
  local timeout, interruption or process-tree cleanup leaves remote outcomes
  unknown until reconciled through the backend.
- Keep R credential setup familiar with user-managed environment variables
  and existing backend keyring or cloud identity. An optional explicit key
  requires a supported, route-scoped child-only environment override and
  checks for higher-precedence aliases. R may report offline presence and
  delegate status to `auth status --json`. Keep configured presence separate
  from verification and entitlement. The backend decides credential sources,
  precedence, ADC and account/project recovery scope on each authorized
  operation. Keep secrets out of arguments, specs, startup-file automation,
  temporary files, logs, errors, saved objects, hashes and research exports.
  Preview, validation, builds, and ordinary tests are credential-free.
- Map typed controls to the pinned public specification. Cover provider/model,
  endpoint/mode, reasoning controls, temperature, top-p, token limits, native
  output, caching, service tiers, concurrency and limits, retries/recovery,
  capture/privacy, Batch waiting and other applicable public capabilities.
  Preserve omitted fields and distinctions among null, zero and false where
  meaningful. Report requested and observed settings separately. Reject
  unsupported combinations before execution and keep explicit mode, model and
  native-output requests intact. Study defaults come from the accepted study
  configuration and provider defaults.
- Parse the versioned control result and available public artifacts. Exit 0
  means a command succeeded, including a successful query of an incomplete
  run. Exit 3 can carry partial results and a durable run reference. Exit 130
  can report handled interruption. Hard termination can leave no envelope.
  Preserve known store/run references, use local status or listing, and
  resume the original run only under the backend recovery contract using
  its unchanged configuration where required.

## Templates and exact offline previews

List and inspect installed presets. Support inline or file-based custom
templates, editable copies of built-ins, and explicit project-local saving
and reuse. Use public placeholder, renderer, instruction and schema contracts
of the pinned backend. Preserve scientifically relevant variants, exact
guidance and sample orientation, and diagnose unsupported legacy templates
or explicit output controls. Propose missing rendering or inspection
capabilities in JudgmentLLM.

Use the installed `templates preview` on a specific scheduled occurrence
and criterion when applicable. Show both presented samples, applicable
system/user roles and instructions, exact rendered text and output
instructions, and the structured schema and relevant sanitized request
metadata where public. For Decisions, show ordered shared input and named
questions. Test the displayed content against the offline preparation
commitment for both orientations. Record source version or content digest,
renderer version and configuration identity. Preview is an explicit offline
operation and routine diagnostics keep sample text private.

## Scientific identity and result import

1. Schedule a stable character occurrence ID before execution. Record the
   pair and item IDs, original and presented orders, trait/configuration,
   repetition and reversal relationships, scientific session and round.
   Persist a crosswalk to backend pair/presentation/task IDs and run/store
   references. Retain backend request, job, attempt and export identities
   as returned. Match by verified IDs and committed orientation. Keep
   joins independent of row order, answer order, sample text and file offsets.
2. Version the import mapping. Preserve selected winner, both original- and
   presentation-oriented probabilities where available, independent
   confidence, model/endpoint/mode, prompt/configuration/rendering identity,
   usage and cost, status and relevant errors. Unknown fields remain missing.
   Attribute usage to the appropriate physical request/receipt to avoid
   double counting grouped judgments.
3. Retain three views. The audit view preserves executions, all attempts and
   failures. The scientific view contains scheduled occurrences, their
   accepted results and explicit unresolved/invalid states. The model view
   takes only scientifically valid evidence and preserves established
   binary encoding and estimator-specific admission. Keep the selected
   attempt and source trace for model rows. Document tie policy per consumer
   and keep probability weighting outside the migration.
4. Enforce idempotent acceptance. A retry can add audit records for an
   occurrence but cannot add another scientific judgment. Intentionally
   repeated and reversed presentations have distinct IDs. Keep valid partial
   results and list missing, duplicated, refused, inconsistent, malformed
   and unresolved results. Conflicting successful attempts require a recorded
   choice or an explicit resolution. Preserve export completeness and
   integrity metadata, including when no result rows exist.

## Execution modes

- **Live and managed bulk-live.** Preserve convenient high-level R workflows
  and delegate concurrency, retries, validation and recovery. Keep the original
  store and versioned handle for local status, result export and supported
  same-run resume. Local stop and remote cancellation have different evidence
  and route-specific support.
- **Native asynchronous Batch.** Separate preparation, submission, local
  status, supported remote refresh, collection with bounded wait, and
  reconciliation. Keep durable job and run references, scientific membership,
  partial results and available provider metadata. An uncertain submission or
  poll timeout requires reconciliation on the original run. Use public
  cancellation or retry only where supported. An unavailable native route
  fails explicitly.
- **Native Decisions.** Use applicable RunSpec V4 live or managed bulk-live
  routes. Preserve the supplied selected winner, both probabilities,
  independently reported confidence and physical/question provenance in the
  audit view. Scientific admission follows the compatibility decision in
  [the baseline](compatibility.md#frozen-decisions-contrast). Decisions Batch
  and generative controls are outside these route contracts.

## Adaptive commit and persistence

R owns scientific round selection, constraints, orientations, RNG state,
adaptive budgets, TrueSkill/BT updates, reliability, refit and stopping rules.
JudgmentLLM owns the execution of selected comparisons. Use a durable R
round intent recording occurrence IDs, input/configuration commitments and
the dedicated execution store before launch. Attach the discovered run ID
and immutable result/export reference as available. Inspect that same store
after an interruption, including an interruption before a run ID is saved.
Ambiguous submissions remain unresolved pending authoritative evidence.

Validate fetched observations against the original intent and existing
scientific acceptance rules. Commit accepted IDs, model/state changes,
logs, budgets and the checkpoint under one consistent scientific commit
boundary with recoverable ordering. Recovery from a missing or incomplete
commit reuses verified results for those IDs and never advances a judgment
twice. The scientific state advances according to existing rules, including
exposure definitions and stopping semantics, independently of backend run
success. Replay frozen outcomes offline.

Keep scientific R sessions, models, linking and calibration objects,
simulation outputs and scientific provenance under R ownership. Backend
stores own provider jobs, attempts, execution recovery and normalized
artifacts. Store compact public references and any needed research exports
in R. Preserve existing integrity checks and historical records. Legacy
provider journals and registries require the documented v1.6.0 recovery path
or a separately validated migration procedure.

## Public transition and readiness

Preserve high-level scientific entry points and meaningful arguments. Keep
compatibility wrappers where they have a clear documented mapping. List
transitional routes, unsupported controls and replacements, and surface
unavailable or failed backend execution explicitly. Deprecate and remove
superseded provider-specific transport by 2.0 after the supported workflows
and historical guidance are verified.

Qualify the comparative judgment conditions from [JudgmentLLM #39](https://github.com/shmercer/judgmentLLM/issues/39)
and the [study handoff](https://github.com/shmercer/judgmentLLM/blob/4ee52b406b318e38cc9b5e0d60af3fb2bb2fe139/docs/rubricllm-study-handoff.md).
Prioritize the six exact generative native Batch conditions, three Decisions
live/bulk-live routes, native structured outputs, provider-default study
controls and beneficial supported caching. Reuse applicable backend evidence
and add R-specific verification of requests, orientation, ingestion and
workflow recovery. Direct rubric scoring is rubricLLM's qualification.
Assess broader feature parity separately, including Together.ai and Ollama.
Study-ready and release-ready are separate approvals. P0 authorizes offline
synthetic verification and independent review.
