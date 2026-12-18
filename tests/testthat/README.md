# Test Suite Conventions

## Naming & Block Ranges

Test files must follow the numeric prefix convention below to keep the suite
organized and execution order predictable.

New major subsystems should reserve a contiguous numeric block before tests
are added.

Rubric calibration reserves 0200–0299 for core/statistical-contract tests and
9200–9299 for workflow/integration tests. These blocks were verified unused
before Task 01 of the v1.5.0 series; do not renumber unrelated tests.

- 0000–0999: Core utilities, helpers, and pure functions
  - 0034: MCMC resource allocation and scheduling contracts
- 2000–2999: Live / interactive backends (e.g., human, API-based)
- 3000–3999: Batch workflows, resume logic, persistence
  - 3070: Shared batch retrieval retry and cross-provider recovery regressions
- 4000–4999: OpenAI parameter and endpoint compatibility regressions
- 5000–5999: Adaptive pairing and ranking
  - State objects and invariants
  - Candidate generation and utility computation
  - Batch selection (exploration / exploitation / duplicates)
  - Stopping criteria and diagnostics
  - Output schemas (round logs, item summaries)
- 6000–6999: Bayesian sampler and fit integration contracts
- 9000–9999: End-to-end and integration tests

Issue #306 reserves 9005 for the executable integrated CJ documentation workflow
(verified unused on 2026-10-02). Tests use the actual vignette chunks, synthetic
outcomes, local seeds, optional-engine guards, and no Bayesian sampling or providers.

Notes specific to adaptive pairing tests:
- Prefer small synthetic problems (typically N ≤ 12) unless explicitly testing
  performance or scaling behavior.
- Snapshot tests are encouraged for adaptive output schemas, configuration
  objects, and state structure.
- Adaptive tests should validate invariants (degree counts, duplicate limits,
  ordering reversals, hard caps), not just nominal outputs.

Link estimator foundations reserve 5070–5074 for input/evidence contracts,
reduced coordinates, results, prediction, and continuation (#275). These prefixes
were verified unused on 2026-09-22.
E1 fixed-shape linking reserves 5075–5077 for quadrature/oracle inference,
prediction/continuation, and numerical failures (#276); verified unused on 2026-09-22.
E2 Gaussian bridge linking reserves 5078–5081 for bridges/artifacts,
inference/oracles, prediction/continuation, and numerical failures (#277);
verified unused on 2026-09-22.

E3 joint-offset linking reserves 5082–5085 for inference/evidence, invariance and
prediction, failures, and MCMC contracts; 6021 contains opt-in real synthetic Stan
parity tests (#278). Prefixes verified unused on 2026-09-22. Run 6021 with
`PAIRWISELLM_TEST_E3_STAN=true`; ordinary tests never compile or sample implicitly.

Issue #307 reserves 0036 for Firth BT numerical, uncertainty, prediction, and
compatibility contracts (verified unused on 2026-10-01).

Issue #324 reserves 0044 for prepared frequentist BT refit equivalence. The
six files in `fixtures/bt-refits-324/` are unchanged source from
`5a3fc17a77e31a88edacd58207537adc430a0f9a`. Small full-fit oracles and large
design/count oracles run routinely. Set `PAIRWISELLM_TEST_BT_REFITS_LARGE=true`
to also fit all graph families at N=57/91/229 (several minutes). Scores and
solver iterations must be exact; algebraically reordered information and
covariance use an elementwise bound of `1e-10 * (1 + abs(reference))`, fixed
before evaluating results. No timing assertions. Offline profiling, fit timing,
and fresh-process worker/RSS scripts are `scripts/*bt-refits*`.

Issue #303 reserves 0037 for alpha-adjusted BT objectives, numerical derivatives,
conditional uncertainty, diagnostic failures and compatibility (verified unused
on 2026-10-01).

## Determinism Rules

### Supported dependency versions

`DESCRIPTION` is the source of truth for supported minimum versions. Tests and
development checks require `rlang >= 1.3.0` and `withr >= 3.0.3`; older versions
are unsupported even when a test happens to pass. rlang 1.3.0 fixes object-hash
stability and changes its hash algorithm. withr 3.0.3 fixes `local_seed()` cleanup;
each test must establish its own seed instead of inheriting one from another test.
`withr` and fitting engines remain optional package dependencies. No new glmnet
minimum is required: oldrel qualification includes glmnet 4.1-10.

CI resolves dependencies from `DESCRIPTION` on release and oldrel R; devel is
best effort. The native macOS fallback installs direct Suggests and required
transitive dependencies and allows updates instead of retaining stale versions.
Adding a dependency floor requires a demonstrated API or correctness need,
focused regression evidence, and checks of optionality and persisted artifacts.
Newer dependency versions are allowed, but future hash-algorithm changes are not
guaranteed to preserve persisted identities. Legacy hash fixtures are generated
in isolated libraries; routine tests read them offline and never rewrite them.

Issue #325 reserves 0045 for external bootstrap execution and 5120 for exact
bounded schedule execution. `fixtures/bt-schedule-325/` contains unchanged
source from post-#328 `7999c15c6c50b0d8de670ff49702648630d8235b`.
Scientific state, RNG, scores, posterior-contract fixtures and failures require
exact equality. Real four-chain native qualification and bounded process-tree
benchmarks run explicitly through `scripts/benchmark-bt-schedule.py`, never CI.

Issue #333 reserves 0046–0048 for frozen decision prompts/request provenance,
provider-specific response contracts, and decision normalization/BT regressions.
Prefixes were verified unused on 2026-10-15. Fixtures are synthetic and offline;
the tests never submit provider requests or read study data.

Issue #334 reserves 0049 for shared scientific request-body integrity and 2001
for OpenAI Decisions live transport, raw-payload capture, retries and dispatch.
Prefixes were verified unused before implementation. All fixtures are synthetic;
transport mocks return responses without network or real credentials.

Issue #335 reserves 2002 for TypeSafe Jev live transport, raw-payload capture,
model/credential validation, retries, and dispatch. Shared integrity tests remain
in 0049. Fixtures are synthetic; all provider operations are mocked offline.

Issue #305 reserves 0041–0043 for lapse likelihood/derivative contracts,
estimation/recovery, and boundary/failure handling (verified unused on 2026-10-02).
The frozen synthetic qualification matrix is in `scripts/validate-bt-lapse.R`;
successful failure-handling tests do not establish production qualification.

Issue #304 reserves 0038–0040 for bootstrap contracts, numerical oracles, and
execution/failure handling; 5113–5115 for schedule replay, reservoirs, and
bootstrap boundary coverage (verified unused on 2026-10-02).

Issue #302 reserves 0035 for frequentist SSR, estimator provenance, connectivity,
and independent sirt agreement (verified unused on 2026-10-01).

- No randomness without explicit local seeding.
- Use `withr::local_seed()` whenever a test needs random numbers.
- Avoid relying on system time, implicit ordering, or global RNG state.

## Mocking Rules

- All mocks must be created **inside** `test_that()` blocks.
- Use `with_mocked_bindings()` or `local_mocked_bindings()` to avoid leakage.
- Always restore options, environment variables, and working directories via
  `withr::local_*()` helpers.
- Avoid mocking adaptive core helpers in coverage tests (leakage risk under
  `pkgload::load_all()`): `.adaptive_get_refit_fit()`, `sample_exploration_pairs()`,
  `compute_stop_metrics()`, `should_stop()`, `compute_pair_utility()`,
  `apply_degree_penalty()`, `generate_candidates()`.
- Prefer constructing small deterministic `state`, `fit`, and `candidates` data
  to reach the branch instead of mocking; this keeps full-suite behavior stable.
- Do not override base generics or assign methods in `.GlobalEnv` (e.g., `sum`,
  `Ops.*`); these can leak across tests even when scoped.

## Function Availability (namespaces)

- The full test suite may run in contexts where `pairwiseLLM` is not attached. `tests/testthat/setup.R` ensures `pairwiseLLM` functions are available for tests (exported + internal) to prevent order-dependent "could not find function" errors.
- Prefer explicit `pairwiseLLM::` / `pairwiseLLM:::` qualification (or a per-file alias at the top of the file) for clarity and to keep tests robust if the setup behavior changes.
- When mocking:
  - mock internal functions with `testthat::with_mocked_bindings(..., .package = "pairwiseLLM")`
  - do not pass the package namespace as `.env`: it controls cleanup lifetime, not the
    target package, and leaks mocks into later tests
  - mock imported functions with `testthat::with_mocked_bindings(..., .package = "<pkg>")` (e.g., `"httr2"`)

## Temp Files & Directories

- Use `withr::local_tempdir()` for temporary directories.
- Create temporary files under that directory to prevent cross-test collisions.
- Clean up only if needed; `withr` will handle most cleanup automatically.

## Network & API Keys

- Tests must never make network calls.
- Do not depend on API keys or real credentials.
- Use deterministic fixtures and mocked responses instead.

## Warm-start reservations and numbering audit

Every `test-*.R` file has a unique four-digit prefix. Helpers and setup files do not.
Warm-start blocks are 0100–0199 (schema, extraction, model and prior contracts),
3100–3199 (artifact storage and registry), 5100–5199 (adaptive integration),
6100–6199 (sampler prior integration), and 9100–9199 (end-to-end/maintainer workflows).
The 0100 block includes optional extraction/training boundaries alongside pure contracts.
Sparse replay reserves 5107–5108 for reservoir contracts/selection and 9103 for
reservoir workflow integration; these prefixes were verified unused for issue 257.
Issue 259 reserves 0113–0119 for legacy regression, shared CV, v2 features,
PLS, RBF-SVR, algorithm ensembles, and engine-boundary coverage, respectively;
3107–3109 for new artifact/registry contracts; and 9104–9106 for shared-plan,
algorithm-ensemble, and deployment workflows. All were verified unused on
2026-09-19. Existing 3103–3106 belong to adaptive persistence; do not reuse them.
Phase 2 uses 0114 for CV-plan/format-3 core contracts, 3107 for format-3 artifact
interoperability, and 9104 for shared-plan deployment workflows.
Phase 3 uses 0115 for v2 schema, extraction, missingness and format-3 interoperability.
Phase 4 uses 0116 for PLS components, fitting and audit contracts, and extends
3107/9104 for PLS artifacts, shared partitions and deployment.
Phase 5 uses 0117 for RBF-SVR fitting, tuning and audit contracts, and extends
3107/9104 for portable kernel artifacts, shared plans and deployment.
Phase 6 uses 0118 for same-task algorithm ensembles, 3108 for their full/reduced
artifacts and registry/bundles, and 9105 for prior/adaptive deployment.
Phase 7 uses 9106 for the packaged offline vignette data, real optional extraction,
and the executable documentation workflow through all predictive modes.
Keep 0025, 5025, 5027 and 6020 before 6100 when running mock-restoration regressions.
Existing 4000-series tests retain their compatibility grouping; 6020 is a sampler test.
Issue #318 reserves 4005 for model-aware OpenAI Batch caching, JSONL forwarding,
retry/resume, cache usage and offline cost examples.

Task 09 renamed the following files; earlier completion reports retain historical names.

| Previous filename | Current filename |
| --- | --- |
| `test-0015-adaptive-schemas.R` | `test-0028-adaptive-schemas.R` |
| `test-0016-adaptive-state.R` | `test-0029-adaptive-state.R` |
| `test-0018-btl-mcmc-theta-summary-stubs.R` | `test-0030-btl-mcmc-theta-summary-stubs.R` |
| `test-5016-reversal-on-repeat-invariant.R` | `test-5059-reversal-on-repeat-invariant.R` |
| `test-5055-targeted-coverage-regressions.R` | `test-5060-targeted-coverage-regressions.R` |
| `test-warm-start-feature-schema.R` | `test-0100-warm-start-feature-schema.R` |
| `test-warm-start-python.R` | `test-0101-warm-start-python.R` |
| `test-warm-start-features.R` | `test-0102-warm-start-features.R` |
| `test-warm-start-preprocess.R` | `test-0103-warm-start-preprocess.R` |
| `test-warm-start-model-core.R` | `test-0104-warm-start-model-core.R` |
| `test-warm-start-tuning.R` | `test-0105-warm-start-tuning.R` |
| `test-warm-start-calibration.R` | `test-0106-warm-start-calibration.R` |
| `test-warm-start-validation.R` | `test-0107-warm-start-validation.R` |
| `test-warm-start-cv.R` | `test-0108-warm-start-cv.R` |
| `test-warm-start-ensemble.R` | `test-0109-warm-start-ensemble.R` |
| `test-warm-start-prior.R` | `test-0110-warm-start-prior.R` |
| `test-warm-start-model-io.R` | `test-3100-warm-start-model-io.R` |
| `test-warm-start-model-registry.R` | `test-3101-warm-start-model-registry.R` |
| `test-warm-start-bundled-models.R` | `test-3102-warm-start-bundled-models.R` |
| `test-warm-start-adaptive.R` | `test-5100-warm-start-adaptive.R` |
| `test-btl-warm-start.R` | `test-6100-btl-warm-start.R` |
| `test-warm-start-bundle-workflow.R` | `test-9100-warm-start-bundle-workflow.R` |

Issue #279 reserves 5086--5089 for linking session identity/resume, common
reporting, Phase A imports, and rubric interoperability; verified unused on
2026-09-22. Tests remain deterministic and provider-free.

Issue #280 reserves 5090–5091 for estimator-neutral orchestration and selector
gates (verified unused on 2026-09-22). Tests remain provider-free; E3-MCMC
orchestration uses the synthetic sampler fixture, never real sampling.

Issue #274 reserves 5092 for legacy Phase B rejection, explicit estimator selection,
compatible Phase A reuse and removal of executable legacy branches (verified unused
on 2026-09-22). Test 5050 now exercises E1--E3 refits instead of skipped legacy modes.

Issue #281 reserves 5093–5095 for the shared release invariant matrix,
evidence single-use regressions, and deterministic known-offset simulations.
The real E3-MCMC release gate remains opt-in in 6021; synthetic sampler fixtures
validate plumbing only and are not numerical evidence for MCMC correctness.

Issue #281 coverage follow-up reserves 5096–5099 for release helper boundaries,
refit diagnostics, candidate handling, and recovery regressions. Tests keep all
Phase B selector gates intact; synthetic capacity snapshots test allocation
arithmetic only and do not establish selector validity.

Issue #290 reserves 0208 for verified standalone rubric-reference identities and
9205 for provider-free standalone-reference transport and serialization. Sampler
fixtures test interface contracts, not numerical MCMC correctness.

Issue #292 extends 0021, 0022 and 9205 with optional `posterior` draws-matrix
regressions that require no live sampler. From the package root, run the separate
synthetic CmdStan reference/CSV-recovery smoke explicitly with
`PAIRWISELLM_TEST_STANDALONE_STAN=true Rscript scripts/standalone-rubric-reference-stan-smoke.R`.

Issue #294 reserves 5110 for shared E2/E3 Gaussian prediction refinement, D020
scalar references, and old serialized E1/E2/E3 prediction compatibility.

Issue #296 reserves 5111 for terminal hybrid-selector recovery, exact successful
selection baselines and pre-fix saved-session compatibility. All fixtures are synthetic.

Issue #298 reserves 5112 for terminal hybrid starvation evidence, scoped capacity
bounds, unchanged selection, and saved-session reporting. Fixtures are synthetic
and provider-free; no sampler or study artifacts are required.

Issue #314 reserves 5116 for opt-in predictive TrueSkill distribution mapping,
metadata integrity, and fresh-process resume. All fixtures are synthetic and offline.

Issue #315 reserves 5117 for the frozen predictive spanning tree, exposure-cap
relaxation, outcome blindness, deterministic ordering, and operation bounds.
The bounded provider-free benchmark is `scripts/benchmark-predictive-tree.R`.

Issue #316 reserves 5118 for predictive bootstrap API integration, five-arm
contracts, queue integrity, transaction retries, and fresh-process resume.
Fixtures are synthetic and offline; no provider calls or real sampler runs.

Issue #317 reserves 9107 for independent five-arm synthetic qualification:
exposure budgets, leakage boundaries, scalar Pollitt oracles, matched contrasts,
and fresh-process continuation across all arms. B denotes mean exposures per
item: floor(B * N / 2) total committed pairs, without adding bootstrap evidence.
The benchmark in `scripts/benchmark-predictive-tree.R` reports unprofiled build
time, fresh-process peak RSS, and separately profiled cumulative allocations.

Issue #326 reserves 5119 for exact direct p50/Pollitt vectorization equivalence.
The two files in `fixtures/direct-trueskill-326/` are unmodified source from
`589cf73e073bcd9017ca14e5b3f8ceed62fce022`; preserve them as independent scalar
references. Tests compare full selection records, trajectories, and RNG state.
`scripts/benchmark-direct-trueskill.R` separately measures scoring, complete
selection, and synthetic trajectories at N=57/91/229, with no timing assertions.

Issue #336 reserves 2003 for bounded live decision scheduling and 3071–3073 for
lossless persistence, interruption recovery and exclusive writer locks. These
prefixes were verified unused before implementation. All provider activity is
mocked; subprocess tests only coordinate local files/locks in temporary folders.

Issue #337 reserves 9006 for provider-free end-to-end decision release
qualification (verified unused on 2026-10-16). It extends bulk tamper/wire,
binary-ingest and privacy boundaries; existing 0046–0049, 2001–2003 and
3071–3073 cover the underlying contracts and recovery machinery.

Issue #349 reserves 0050 for the backend pin and protocol checks and 0051 for
the [opt-in installed JudgmentLLM lane](../../dev/migration/p1-installed-launcher.md).
Both run offline.

Issue #349 P1-B reserves 0052 for pairwise configuration, wire input and
offline response checks, and 0053 for installed template and
[preview/preparation parity](../../dev/migration/p1-typed-config.md).
The fixtures use synthetic text and no provider calls.

Issue #350 reserves 0054 and 0055 for [sealed Batch CJ import](../../dev/migration/p2-batch-import.md).
0054 runs with R dependencies alone. 0055 verifies the `#39` study criteria,
the prepared crosswalk and synthetic result import against the installed wheel
without contacting providers.

Issue #350 also reserves 0056 for R-only sealed Batch research export and replay.
It covers the frozen v1.6.0 binary inputs, incomplete evidence, moved files and
altered manifests and companions. 0055 replays exports of the installed cuts.

Issue #350 reserves 0057 for R-only sealed V3 comparative live import and 0058
for installed ordinary and managed bulk-live cuts. The offline probe exercises
zero results, both orders, repetition, reversal, uncertain physical attempts,
retry lineage and the frozen generative BT rows.

Issue #350 reserves 0059 and 0060 for OpenAI V4 Decisions scientific import.
0059 checks joins, failed attempts, artifact commitments and cut completeness
with R alone. 0060 uses synthetic Choices through the pinned installed CLI
to check the 13 original CJ criteria, both orientations, rejection of an
unverified live retry, and a run finishing between CLI reads. The installed
SCHED1 cases verify the entire V5 occurrence crosswalk at zero, partial and
finished result cuts, grouped usage, and rejection of unbound or altered
schedules and evidence. The
[Decisions import record](../../dev/migration/p2-decisions-import.md)
describes the frozen v1.6.0 admission cases.

Issue #350 also reserves 0064 for the independent Jev Choice exporter regression.
Set `PAIRWISELLM_TEST_JEV_JUDGMENTLLM` to the pinned installed console with the
locked `typesafe` extra. One synthetic run covers both foreign-key positions
and the stricter R probability-sum admission for reported and missing confidence.

Issue #351 reserves 0068 for grouped comparative Decisions saved-cut import.
Set `PAIRWISELLM_TEST_DECISIONS_RESULT_READER` to the exact #202 console.
The installed test publishes zero, in-flight partial and terminal SCHED1 cuts,
then reopens them through public R in a fresh process after the run advances.
It checks the SQLite-free read, original store hashes, fit-ready orientation,
usage, supplied confidence and rejection of stale or altered evidence.

Issues #350 and #351 reserve 0070 for reopening published Gemini comparative
Decisions cuts. Set `PAIRWISELLM_TEST_GEMINI_DECISIONS` to the verified #204
console with its locked `google` extra. The synthetic producer publishes the
fixture cuts explicitly. Import reopens their digests on read-only stores
with unreadable registries, including a partial cut after the run advances.
Set `PAIRWISELLM_TEST_GEMINI_DECISIONS_PREDECESSOR` to the same-version #203
console to verify refusal before any store command. The R-only test checks
that independent input stops before launching the console.

Issue #352 reserves 0061 for local preparation and status of native OpenAI
Responses, Anthropic Messages and Gemini Developer Batch through the pinned
installed CLI. It checks both #39 study models per provider, all 13 independent
criteria, both presentations and intentional repeats, and the strict
winner-only payload from the public audit artifacts.
The synthetic cases exercise fresh R sessions, immutable mapping before
import, and the remote-control rejections. See the
[OpenAI](../../dev/migration/p4-openai-native-preparation.md),
[Anthropic](../../dev/migration/p4-anthropic-native-preparation.md) and
[Gemini](../../dev/migration/p4-gemini-native-preparation.md) preparation records.

Issue #352 reserves 0065 for [receipt-backed OpenAI Responses collection](../../dev/migration/p4-openai-native-collection.md).
Its opt-in installed case uses the pinned upstream private fixture for the
synthetic accepted job and checks partial import and recovery in fresh R processes.
The [ordinary #193 case](../../dev/migration/p4-openai-ordinary-batch.md)
reuses that fixture with an explicit 2,048-token cap for Linux Luna and
Terra. Both verify one upload and create, the strict winner-only request,
child-only credentials, recovery before local projection, and refusal
of a replacement key before reads. Luna also checks unresolved original
acceptance. Terra negatives cover unsupported routes, caps and shard count.
Set `PAIRWISELLM_TEST_BATCH_RESULT_READER` to the verified #198 console to
exercise the saved partial and settled cuts, a fresh-process import and replay,
explicit independent crosswalk export, and store invariance on success and
refusal. The same setting extends 0067 to verify an older preparation using
the exact reader and reject the earlier same-version console for cut import.
Issues #352 and #354 reserve 0066 for POSIX collection progress. It exercises
the installed R launcher with bounded synthetic stderr and, when configured,
the verified ordinary console with an original synthetic job. See
the [POSIX progress guide](../../dev/migration/p4-openai-batch-progress.md).
Issues #352 and #354 use 0067 for the installed #193 identity check, including a
same-version alternate build and an earlier #191 reference. One synthetic
create covers receipt recovery, the provider ledger, and exact scientific,
attempt and usage evidence across the two readers.

Issue #368 extends 0056 and 0061 with ordinary file-backed crosswalk checks.
0062 is the [opt-in scale fixture](../../dev/migration/p2-batch-import.md#file-backed-verification-368)
for reopening and importing a native Batch run whose crosswalk exceeds 8 MiB.
0056 also checks V1 through V3 research export and relocated replay with small
fixtures and forced chunk boundaries. 0063 contains
[opt-in research fixtures](../../dev/migration/p2-batch-import.md#large-companions-and-snapshots-368)
for a synthetic audit companion and for a paged R snapshot, each above 64 MiB.

Issue #351 uses 0071 for the separate comparative Decisions cut. Set
`PAIRWISELLM_TEST_DECISIONS_EXTERNAL_CUT` to the installed #206 console
recorded in `inst/judgmentllm-compatibility.json` and run as a non-root Linux
user. The synthetic producer has a blocked network. The test checkpoints a
disposable SQLite copy to construct the publication source and uses a Python
audit hook to reject SQLite opens in fresh-session import.


For the #351 review, 0072 exercises the production mountinfo parser against
synthetic backing paths and checks the four request-level Gemini input,
output and total token records on external reopen. With the #206 console also
configured, 0068 verifies refusal of digestless recovery after a substitution
using genuine cuts from the same run at different watermarks. The mountinfo fixture requires a C compiler and makes no mounts.
The 0071 publication round trip requires the actual #206 trusted-ancestor
conditions. In an environment with remapped ancestor owners, 0072 can still
verify the pinned external reader and reject digestless recovery.

Issue #351 reserves 0074 for the installed Gemini Developer ordinary live
route. Set `PAIRWISELLM_TEST_GEMINI_DECISIONS_LIVE` to the exact #209 console
with its locked `google` extra. The synthetic SDK fixture blocks networking
and covers a normal grouped run with minimal capture. With full capture it
exits after the preparation seal, a forward without an acknowledgment, and
a retained response receipt. It
checks the original attempt identities and forwards, unchanged source
hashes, and read-only scientific import through #388. Set
`PAIRWISELLM_TEST_DECISIONS_EXTERNAL_CUT` to the #206 console for the
same-version refusal checks.
The preparation binding case checks that a valid OpenAI config and a config
changed before prepare leave the run ID reusable. A change during source
freezing retains the unsealed reservation.

Issue #352 reserves 0075 for the installed ordinary Anthropic comparative
Batch workflow on the exact #210 wheel. The fixture covers both study
models, receipt and schedule verification, uncertain create recovery, and
read-only reopening of partial and settled named cuts. All transport is synthetic.

Issue #352 reserves 0076 for the public local receipt recovery entry point.
Run the installed test with the same socket filter as 0075 and its #210
console and fixture settings. Set `PAIRWISELLM_TEST_ANTHROPIC_RECOVERY` and
`PAIRWISELLM_TEST_ANTHROPIC_RECOVERY_SOURCE` to the installed recovery console
and its matching fixture source. The recovery role in the installed package's
compatibility record must match that console. The test loses the original
submit reply, recovers in a fresh R process, verifies the receipt and digest,
and attributes a synthetic collection to the original job. It checks store
bytes and the service ledger across recovery and refusals.

Issue #352 reserves 0082 for the installed #255 ordinary Anthropic expiration
retry. Set `PAIRWISELLM_TEST_ANTHROPIC_RETRY` to the verified installed console
and `PAIRWISELLM_TEST_ANTHROPIC_RETRY_SOURCE` to the matching source archive.
Use the same socket filter as 0075. Three synthetic cases verify all eligible
expirations, selected occurrences, and uncertain acceptance. Fresh R processes
use the saved preparation, receipt and named cuts to check model rows, physical
usage and the number of creates.

## One real-path #206 recovery witness

On Pop!_OS or another ordinary non-root Linux host, run the following from
the review checkout. Point `console` at the installed wheel pinned under
`comparative_decisions_external_cut`. This runs 0073 only, with a fresh
scratch library and an allowlisted environment. It fails if the witness is
skipped.

```sh
console=/absolute/path/to/verified-206/bin/judgmentllm
scratch=$(mktemp -d /tmp/p351-recovery.XXXXXXXX)
trap 'rm -rf -- "$scratch"' EXIT
mkdir -m 700 "$scratch/home" "$scratch/library"
r_libs=$(Rscript --vanilla -e 'cat(paste(.libPaths(), collapse = .Platform$path.sep))')
env -i PATH="$PATH" LANG=C.UTF-8 HOME="$scratch/home" TMPDIR="$scratch" \
  R_LIBS="$scratch/library:$r_libs" R CMD INSTALL --clean --library="$scratch/library" .
env -i PATH="$PATH" LANG=C.UTF-8 HOME="$scratch/home" TMPDIR="$scratch" \
  R_LIBS="$scratch/library:$r_libs" PAIRWISELLM_TEST_DECISIONS_EXTERNAL_CUT="$console" \
  PAIRWISELLM_TEST_DECISIONS_WITNESS_ROOT="$scratch" Rscript --vanilla -e '
    library(pairwiseLLM)
    r <- as.data.frame(testthat::test_dir("tests/testthat", filter = "^0073-", stop_on_failure = TRUE))
    stopifnot(nrow(r) == 1L, !any(r$skipped))
  '
```

The witness checks ancestry by inspecting Linux directory ownership and mode
bits independently of recovery. It discards a successful publication reply,
recovers the exact digest, and checks all three watermarks on fresh-session
reopen. Offline cancellation advances the event watermark for the later cut.
After the same reserved parent becomes writable by others, the test
substitutes the later cut and verifies digestless refusal. All permission
changes affect the disposable fixture. When ancestor ownership is remapped,
the independent check and the pinned backend refusal identify the affected
ancestor and no positive witness is recorded.

Issue #351 reserves 0081 for grouped Jev live and independent managed bulk-live
through the exact #250 installed console. Set `PAIRWISELLM_TEST_JEV_BOUND` to the
verified wheel's console and `PAIRWISELLM_TEST_JEV_BOUND_FIXTURE` to
`tests/fixtures/typesafe_decisions` from that exact JudgmentLLM source. Run in an
offline Linux lane with the optional R and Python dependencies installed.
The case interrupts settlement after results commit, recovers in fresh R, and
checks saved-cut integrity, presentation order, native Choice evidence and
usage per physical request. The grouped bulk-live refusal also runs without a
console.

Issue #352 reserves 0083 for ordinary Anthropic original waves. Set
`PAIRWISELLM_TEST_ANTHROPIC_WAVES` to the verified shared #258 console and
`PAIRWISELLM_TEST_ANTHROPIC_WAVES_SOURCE` to its matching fixture source.
Run with the 0075 socket filter and installed pairwiseLLM. The synthetic
transport lowers only the fixture's per-job count for the two-wave cases
and also checks an unmodified partition at 28 comparisons. Fresh R sessions
verify original proofs, partial and named cuts, and scientific and usage
attribution. Separate cases exercise wait advancement and uncertain creates.

The expanded comparative case also takes `PAIRWISELLM_TEST_ANTHROPIC_EXPANDED`
and `PAIRWISELLM_TEST_ANTHROPIC_EXPANDED_SOURCE` from the verified #259 build
and matching source. The same 130 occurrences split under #258 and fit one
expanded job under #259. The test checks omitted collection limits, the
original create receipt, named reopen in fresh R without a key, and one
usage record per physical request.

The #280 case in 0083 uses `PAIRWISELLM_TEST_ANTHROPIC_ORIGINAL_640`
and `PAIRWISELLM_TEST_ANTHROPIC_ORIGINAL_640_SOURCE` for the installed wheel
and matching fixture source. It exercises the default 640+1 partition, lost
submit and collection replies, original-only named cuts and physical usage.
Set `PAIRWISELLM_TEST_ANTHROPIC_LARGE_INPUT` for the earlier same-version
console identity check.

Issue #352 reserves 0087 for verified original-wave wait on JudgmentLLM #266.
Set `PAIRWISELLM_TEST_ANTHROPIC_VERIFIED_WAIT` to the installed console and
`PAIRWISELLM_TEST_ANTHROPIC_VERIFIED_WAIT_SOURCE` to its matching fixture source.
Run with the 0075 network isolation and installed pairwiseLLM. Fresh R sessions
exercise collect-only, opt-in advancement, retained and uncertain creates,
missing release evidence, named cut reopen, and explicit portable retry.
