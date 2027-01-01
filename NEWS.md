# pairwiseLLM 1.6.0.9001

- Report when JudgmentLLM cannot verify a saved Batch run's original storage or
  executor lock, with guidance to keep and reopen the existing run.

- Managed OpenAI, Anthropic and Gemini Batch submissions accept a local
  `deadline_seconds` budget.

- Managed OpenAI and Gemini Batch collection and resumption now accept `original_only = TRUE`. A held create stays unresolved while identified originals are collected.

## Install and reopen runs

- Repeated discovery on Linux avoids a recursive dependency scan that could
  terminate the R session.

- The POSIX installer creates its private backend folders under a trusted
  data location. If a directory in the selected path is unsafe, setup names
  it and explains how to select a fresh user data location.

- Run `install_backend()` after updating to get the shared launcher that
  keeps the installation verified when you switch between the CLI and R.
  Your earlier installations and saved runs stay in place.
  Use `check_setup()$backend$kit` to confirm the current launcher before
  starting a new managed run. An earlier verified launcher can still read
  the original study.

- In a new run, use an ordinary writable project location with a compatible
  backend. The project holds a reference and the backend keeps the original
  record in private local storage. Earlier direct stores remain available.
- Open a saved comparison from its project path using its original compatible
  JudgmentLLM executable. The current installation can resolve the project
  reference while the original installation verifies the saved run.
- Earlier direct Batch stores with their original receipt remain readable
  when private project storage is unavailable.

- Keep package-owned backend files private during installation on Linux and macOS.
- Install and discover the shared JudgmentLLM backend with `install_backend()`.
- Install JudgmentLLM 0.1.0a4 for new work. Saved runs can still reopen with
  their verified 0.1.0a3 producer.
- Find original fixed-comparison runs in a fresh session and reopen exact cuts
  through their saved references. The researcher comparison guide uses a
  named native Choice original and checks the full planned roster before fitting.
  Batch exports show verified execution outcomes alongside scientific judgments.
- Use `import_pairwise_batch_results(publish_current = TRUE)` to save an exact
  cut of local evidence after a terminal Batch job error.
- Saved managed Batch previews report progress while verifying larger runs and
  honor an optional elapsed time limit across backend discovery and verification.
- Explicit Batch caching uses the capability reported by a verified managed
  backend, preserving preparation on compatible earlier study builds.
- Verify the Windows launch chain when private Python directories carry an
  Owner Rights rule. Shorter new backend paths leave room for dependency files.


- Managed OpenAI Luna Choice supports independent live and independent bulk-live. Add saved-run stop for managed generative live and native Batch, and explicit provider cancellation for verified OpenAI Responses and Anthropic Messages jobs.

* Inspect saved native Decisions eligibility and reopen retry outcomes offline.
  Added managed synthetic retry for complete groups. Production retry remains closed.

- Add managed generative live retry through `retry_pairwise_live()`, with local inspection, saved-operation recovery and opt-in automatic pacing retry.

* Retry verified failed members of saved ordinary managed native Batch runs
  through the public R workflow. Automatic retries are off by default.
  Explicit and automatic retries share one extra physical attempt, and
  inspection and outcome retrieval work offline.

- Prepare ordinary provider-backed Decisions from data-frame responses and
  `make_pairwise_decisions_design()`. Keep the saved run reference for explicit
  execution, continuation and verified, credential-free result reopening.
- Use the reviewed backend's capability contract for ordinary provider controls
  and managed runtime compatibility. Report supported Batch, Decisions and live
  workflow phases while work is in progress.

* `import_pairwise_batch_results()` shows local cut verification and R
  assembly progress in interactive R. Use `progress = TRUE` in scripts
  or `FALSE` for quiet reads. Retry diagnostics remain a separate inspection.

* Preserve the backend's local storage advice when managed preparation
  rejects a run directory. The Batch guide shows how to advance an eligible
  original Responses job after a first submission failure.

* Managed study preparation reports advisory storage estimates. A forecast
  shortage leaves the ordinary workflow available. Storage write failures
  direct the researcher to the affected volume and original saved run.
  Storage messages use GB or MB when applicable. For a plan or preview
  without a configured output path, check the estimate from saved preparation
  for the chosen study store.

* Managed Batch collection reports durable physical results, local throughput,
  result-source acquisition and verification in interactive R on Linux, macOS
  and Windows. Use `progress = TRUE` in scripts or `progress = FALSE` for quiet
  collection.

* Reduce idle CPU use while waiting for JudgmentLLM to return results or report
  progress.

* Use normal provider credentials with supported public launch, submission
  and eligible continuation calls. Prepare native forced-choice requests on
  fixed presentations for Luna Responses, Haiku Messages and Gemini Flash-Lite
  GenerateContent in live and bulk-live modes using a compatible backend.

* Prepare, launch and resume saved original V3 comparative live and managed
  bulk-live runs. Inspect progress and reopen scientific judgments, coverage
  and physical usage with the original fixed presentation schedule.

* Clarify how to advance queued original jobs for managed native Batch with
  timed collection. Plain resume reconciles and collects existing managed work.

* Allow an optional provider queue allowance when preparing managed native
  Batch for a fixed comparison schedule.

* Inspect exact Responses and Messages Batch requests. Prepare applicable
  explicit cache settings locally. Distinguish a Gemini terminal job without
  a result File from a verified member failure, and use the original
  compatible backend to recover earlier saved runs.

* Document the shared RStudio setup and separate original-run continuation,
  collect-only Batch reads and detached result recovery. Hosted installed
  tests cover these paths with synthetic Decisions and Messages Batch.

* Use the shared managed JudgmentLLM installation for new study Decisions and
  ordinary comparative Batch stores. Verify the installation with
  `pairwisellm_backend(managed = TRUE)`. A managed Decisions reference supports
  local stop, original-run continuation and verified portable result cuts.

* Use the shared JudgmentLLM study Batch wheel for ordinary OpenAI Responses,
  Anthropic Messages and Gemini Developer comparative jobs from one saved
  reference. JudgmentLLM handles job limits, waves and bounded waits. Save
  named partial, original and cumulative results for offline reopening.
  OpenAI and Anthropic support explicit eligible retry. Gemini Developer
  supports retry inspection while production dispatch awaits qualification
  (#352, #397).

* Support explicit untimed expiration retry on larger Anthropic Messages
  comparative Batch runs using the reviewed JudgmentLLM #276 wheel and the
  opt-in `anthropic_comparative_large_input_retry` pin. Save and reopen the
  original and cumulative cuts separately.

* An explicit collect-only wait above 60 seconds can recover slow output from
  accepted original OpenAI Responses V2 multi-job comparisons using the
  reviewed JudgmentLLM #278 console (#397, #352).

* On Pop!_OS, `retry_pairwise_batch(wait_seconds = ...)` can collect and
  advance a registered multi-job Anthropic Messages retry with the reviewed
  JudgmentLLM #273 wheel. The Anthropic study guide shows how to reopen the
  same saved selection and verify the combined results (#352, #396).

* On Linux, `retry_pairwise_batch(wait_seconds = ...)` can collect and
  advance an already registered multi-job OpenAI Responses retry prepared
  with the reviewed JudgmentLLM #272 wheel (#352).

* On Pop!_OS, the shared JudgmentLLM #271 wheel can verify and reopen named V3
  Sonnet comparative Messages Batch cuts from partitioned #264 runs (#397).
  Verify the named bundle with #271 to save its reader reference. Retry still
  uses the original execution console.

* `retry_pairwise_batch()` can submit one bounded selection of verified
  expirations across settled Anthropic Messages original jobs with the
  reviewed JudgmentLLM #262 wheel (#352, JudgmentLLM #134). The existing
  selector and single-job receipt workflow are available for saved #255 runs.

* Use the reviewed JudgmentLLM #259 build for expanded Anthropic Messages
  comparative Batch, with up to 512 comparisons or 4 MiB of encoded input
  per original job and collection defaults from the seal. Saved #258 runs
  use their original build and limits (#352, JudgmentLLM #222).

* Use `retry_pairwise_batch()` with the reviewed JudgmentLLM #251 wheel to
  inspect verified expirations in named OpenAI Responses wave cuts offline
  and explicitly retry eligible occurrences after the original waves settle
  (#352, JudgmentLLM #134 and #221).
* Configured Gemini Developer comparative Batch supports optional thinking
  on Flash-Lite and Flash. The reviewed shared JudgmentLLM build verifies
  the original sealed preparation offline before R claims submission
  (#352, #349).
* On Pop!_OS, use the shared JudgmentLLM #239 wheel to verify or import a
  saved V3 Haiku comparative Messages Batch audit from a run prepared with
  the #219 wheel (#397).
* Use `pairwise_request_usage()` on an existing Batch or Decisions import to
  retrieve physical attempt IDs, reported usage, and response availability
  without reopening the cut (#352, #354).
* Import a published grouped OpenAI Decisions cut in a fresh R session from
  one saved result reference. Save that reference to a separate file when
  importing from the original run reference and handoff digest. Zero, partial
  and complete cuts reopen read-only with the same scientific admission (#351).
* Show native OpenAI comparative Batch collection progress by default in
  interactive POSIX R sessions with the reviewed console for the route.
  Set `progress = TRUE` in scripts or `progress = FALSE` for quiet collection (#352, #354).
* Use one reviewed JudgmentLLM #193 install for ordinary single-shard #39
  Luna and Terra Responses Batch on Linux with the 2,048-token cap. Verify
  the build fingerprint during ordinary preparation, submission, recovery,
  collection and scientific import. Earlier supported references and receipts
  can be reopened (#352, #354).
* Collect an already admitted #39 OpenAI Responses native comparative Batch
  from its original receipt with the separately pinned JudgmentLLM CLI.
  Bounded waits return partial status for import against the saved schedule (#352).
* Verify native Batch crosswalks from the installed CLI's public JSONL file
  during preparation, reopening and partial import (#368).
* Inspect the exact initial Gemini Developer native Batch forced-choice
  request with `preview_pairwise(prepared = TRUE)` and the JudgmentLLM #240
  build. The prepared preview runs offline (#349).
* Prepare and reopen the #39 Gemini Developer native comparative Batch for
  `gemini-3.5-flash-lite` and `gemini-3.8-flash` with winner-only structured
  output and sealed occurrence reconciliation (#352).
* Prepare the #39 OpenAI Responses native Batch comparisons for Luna and
  Terra locally and verify the sealed schedule and crosswalk in a fresh R
  session.
* Save grouped OpenAI Decisions run references and verify the original local
  status and pre-dispatch schedule from a fresh R session (#351).
* Prepare the migration of provider execution to JudgmentLLM. This foundation
  documents the integration contract and scientific compatibility baseline.
* GitHub Pages continues to serve the verified v1.6.0 documentation. Use the
  v1.6.0 release for stable workflows during the migration.

# pairwiseLLM 1.6.0

## Linking across sets

* Linking requires you to choose `fixed_shape_offset` (E1),
  `gaussian_posterior_bridge` (E2), or `joint_offset` (E3). Method selection for
  the downstream study remains subject to its frozen selection rule (#273).
  Adaptive Phase B D-optimal selection, including legacy aliases, is disabled
  pending separate validation. Explicit-evidence fitting and append-only
  continuation are available, as are ordinary within-set adaptive ranking and
  Phase A preparation (#280, #274, #281).
* The anchored-joint estimator and its priors, initialization and selectors
  were removed. To replace a saved anchored-joint Phase B session, start a new
  session from compatible original Phase A artifacts and intentionally supplied
  cross-set judgments. Legacy Phase B posteriors cannot be resumed, reported,
  used for rubric scoring, or automatically migrated (#274).
* `prepare_link_input()`, `fit_link()` and `predict_link()` separate estimation
  from pair selection. Inputs identify the hub and spoke, compatible Phase A
  evidence, ordered cross-set judgments and shared judge settings. All three
  estimators use an explicit offset, enforce single-use evidence, and retain the
  offset prior at zero cross-set evidence, when the link is unidentified.
  Numerical failures and unavailable uncertainty are reported explicitly.
* E1 estimates only the offset using adaptive one-dimensional quadrature and
  integrates predictions over its posterior. It accepts Phase A point scores
  or compatible artifacts. Its intervals are conditional on fixed Phase A scores
  and cannot satisfy a full-uncertainty reliability criterion (#276).
* E2 builds full-covariance Gaussian bridges from saved joint posterior draws
  and uses only cross-set judgments in the new likelihood. Its MAP/Laplace fit
  propagates approximate shape and offset uncertainty, with bounded, recorded
  covariance jitter. Marginal standard errors alone cannot replace joint draws
  (#277).
* E3 jointly fits the original raw within-set and cross-set judgments, each once,
  under compatible original model and prior assumptions. Its MAP/Laplace fit
  uses deterministic optimization and observed-Hessian checks. The optional
  `engine = "mcmc"` runs a matching Stan model and retains sampler diagnostics and
  serializable draws. Estimator or engine failures never trigger a fallback
  (#278).
* `start_link_session()`, `resume_link_session()`, `save_link_session()` and
  `load_link_session()` support exact persistence and append-only continuation.
  Resuming unchanged evidence reuses the saved fit. Multiple spokes retain
  separate hub/spoke fits. Version 1 input, result and session schemas use
  estimator-neutral logs and summaries that record uncertainty scope, fit
  diagnostics, evidence counts and hashes, and retain missing provenance as
  missing. `theta_link_eap` aliases `theta_link_mean`, which gives posterior
  averages for E1 and E3-MCMC and MAP locations for E2 and E3 Laplace (#279).
* Linked rubric scoring reuses the original hub calibration. Phase A inputs must
  retain the selected method's required point scores, joint draws or raw
  observations. `prepare_linked_rubric_reference()` also verifies completed
  standalone Bayesian rankings, including pooled historical comparisons, for
  reuse by all three methods. Older standalone fits without fit-time evidence
  identity must be refitted from the original comparisons for this new use.
  Existing same-set and adaptive Phase A reference use is preserved (#290).
* Probe and stopping adapters preserve presentation order and keep held-out
  judgments out of fitting. Session statuses describe workflow progress.
  Adaptive Phase B selection and stopping remain outside the adapters' validation.
  See the linking usage and design guides, `inst/linking-contract.md`, and the
  synthetic `scripts/linking-release-smoke.R` runner for exact revision pinning.
  Provider-free invariance and known-offset simulations and optional real E3-MCMC
  audits cover the estimators without selecting a default (#281).
* E2/E3 Gaussian prediction now uses deterministic, error-budgeted refinement
  for valid saved fits that exceeded the global quadrature tolerance. The
  prediction target and requested tolerances are preserved, and affected fits
  can be used without refitting or changing their hashes (#294). Sampler draws in
  standalone BTL fit contracts are stored as plain numeric matrices, preserving
  values and item alignment for linked-reference verification (#292).
* The package requires `rlang >= 1.3.0` for stable linking hashes, and workflows
  that use `withr` require `withr >= 3.0.3` for local RNG restoration. A failed
  hash check with recorded pre-1.3.0 provenance raises
  `pairwiseLLM_link_hash_incompatibility` with versions and recovery guidance.
  Keep original files and rebuild from verified original inputs in a compatible
  environment as directed. New standalone references record hash-engine
  provenance. Existing hashes are never rewritten, and failures without
  corroborating version evidence remain integrity errors. `glmnet` remains
  optional with no new version floor (#330).

## Decision-model comparisons and provider recovery

* Opt in to OpenAI `endpoint = "decisions"` with `gpt-6-luna`, or
  `backend = "typesafe"` / `typesafe_compare_pair_live()` with Jev. TypeSafe
  defaults to the versioned `jev-1.13.0` and uses `TYPESAFE_API_KEY`.
  Explicit versions and documented moving aliases are accepted without fallback
  or availability guarantees. These endpoints use the shared frozen
  `decision_cj_v1` instructions and retain the selected winner, both
  probabilities, independent confidence, usage and sample-free request
  provenance. BT and adaptive models still use the binary winner, without
  probability weighting. Invalid, refused or inconsistent decisions are
  excluded. Existing generative defaults are preserved (#333–#335).
* Use `submit_llm_pairs()` or the provider live wrappers for bounded collection.
  Shared validation checks scientific requests and final serialized bytes before
  each send, including retries. Optional `promises` and `later` enable concurrent
  execution. Saved runs require `filelock` and use locked, atomic RDS journals
  with rebuildable CSV exports. Valid results and retry budgets survive
  restarts. At most one automatic reissue per ambiguous pair is permitted across
  restarts, and it can be disabled. This offers no exactly-once guarantee.
  Managed Batch is unavailable for these endpoints. See `?decision_bulk`
  for recovery and privacy details (#336).
* Default checkpoints and ordinary exports omit raw provider responses.
  In-memory failures can still contain sensitive provider content and source
  text if callers serialize the complete result. The October 16, 2026 synthetic
  pilot observed compatibility for `gpt-6-luna`/`decisions` and
  `jev-1.13.0`/`systemone` with different reversal consistency. It did not
  establish probability calibration, educational validity or present provider
  availability. See the model compatibility and provider recovery guides (#337).
* OpenAI Batch disables implicit prompt caching by default for verified GPT-5.6
  and later model IDs. Use `prompt_caching = "implicit"` to restore provider
  caching or to submit unknown IDs. Recognized earlier models keep provider
  defaults and do not support explicitly disabling caching. Segments and retries
  preserve the validated setting. Parsed usage includes `prompt_cache_write_tokens`
  and cached reads, with `NA` for missing usage. Savings depend on observed
  usage. See the advanced batch guide for cache rates and Batch pricing (#318).

## Frequentist Bradley–Terry estimation and reliability

* `fit_bt_model()` reports scale-separation reliability (SSR), variance
  components and estimator provenance. Use `scale_separation_reliability()`
  directly or `sirt_eps` to specify sirt's epsilon adjustment. Disconnected
  comparisons and invalid or missing reliability inputs fail explicitly.
  Explicit engines never fall back. Negative SSR remains visible, and a high
  SSR alone does not establish ranking accuracy (#302, #306).
* Optional `engine = "brglm2"` gives Firth mean bias reduction for random or
  nonadaptive comparisons, including connected separated data. Equal-strength
  fits retain predictions and uncertainty while reporting SSR as unavailable
  (#307). `engine = "alpha"` adds Hamilton-style alpha adjustment for adaptive
  schedules with an explicit penalty. Its model-based standard errors are
  conditional on the realized graph (#303). Both expose centered covariance,
  standard errors, diagnostics and pairwise prediction.
* Experimental `engine = "lapse"` fits centered strengths, position bias and
  lapse probability using the Bayesian `btl_e_b` likelihood without a penalty.
  Valid zero-lapse boundary fits retain point estimates and predictions, with
  nonregular uncertainty flagged and ordinary joint SEs and covariance
  unavailable. Valid interior fits retain joint uncertainty. Conventional SSR
  and simple-BT bootstrap integration are unavailable for this engine. The frozen
  synthetic qualification recovered 352 interior and 98 boundary fits with no
  numerical or recovery failures. This is prototype evidence (#305).
* `bootstrap_bt_model()` adds provider-free parametric bias correction.
  Fixed replicates retain outcome-independent scheduled pairs. Adaptive
  replicates replay selection, state updates and scheduled refits from the
  frozen initialization. The result includes centered corrections, Monte Carlo
  summaries, failed-replicate diagnostics, reproducible seeds, optional parallel
  execution and optional artifact retention. Refits reuse pair designs, and
  adaptive execution reuses setup and accepts caller-owned worker pools through
  `executor`. Frozen
  oracles check numerical and reproducibility contracts for the optimizations
  (#304, #324, #325). See the bootstrap guide and the integrated CJ guide for
  offline examples and interpretation of reliability and held-out evaluation.

## Adaptive pairing and warm starts

* `warm_start_trueskill = "predictive_distribution"` initializes item-specific
  TrueSkill uncertainty from predictive prior SDs. Model input requires explicit
  SDs, and prebuilt priors retain their stored SDs. Versioned mapping and SD
  provenance survive validated resume (#314).
* `bootstrap_policy = "predictive_connected"` builds an outcome-blind spanning
  tree from permitted pairs and frozen predictions near one third and two
  thirds. Degree caps start at two and relax when stalled. Exact ties use a seed,
  and saved diagnostics retain orientations and exposure. This policy requires
  a selectable replay reservoir, coherent predictive TrueSkill uncertainty
  and Pollitt subsequent pairing. Existing initialization and bootstrap defaults
  are preserved (#315, #316).
* The warm-start guide runs five synthetic arms. For B mean exposures per item
  and N items, the budget is `floor(B * N / 2)` committed pairs, including
  bootstrap. Qualification checks matched initialization, outcome leakage,
  budgets and continuation. Timing and memory benchmarks document engineering
  performance. The synthetic trajectories do not estimate study effects (#317).
* Hybrid pairing recovers eligible pairs missed by exploration and uses the
  usual exploitation rule if the fallback pools still leave viable pairs.
  `summarize_adaptive(state, include_starvation = TRUE)` distinguishes unused
  arithmetic capacity from restrictions in attempted pools. A fixed budget
  can end early under repeat rules (#296, #298).
* Direct `trueskill_p50` and `trueskill_pollitt` scoring aligns and validates the
  TrueSkill state once per candidate vector. Frozen scalar oracles verify exact
  probabilities, selection, orientation, diagnostics and RNG behavior (#326).
* Warm-start glmnet tuning excludes only verified nonconvergent inner-fold
  lambda tails and requires complete converged evidence across all folds for
  selection. Reference-path and selected-lambda refit failures remain fatal.
  Audits retain convergence and candidate eligibility. The internal iteration
  ceiling is now 10,000,000, with the 1e-12 threshold and exact lambda paths
  preserved (#268, #271).

## Other fixes

* Keep each item in exactly one adaptive ranking band even when the top band
  covers the whole set (#281).
* Verify rubric Phase A evidence hashes against the original stored table before
  normalization, so compatible serialized table attributes are accepted while
  tampered evidence still fails verification (#281).

# pairwiseLLM 1.5.2

## Warm-start prediction

- Added `ensemble_warm_start_algorithms()` for equal-weight same-task predictions
  with honest aligned outer-CV validation. Full/reduced portable artifacts work
  with storage, registries, bundles and BTL/TrueSkill warm starts. Component
  disagreement remains diagnostic; cross-task ensemble semantics are unchanged
  (#259).

- Added optional RBF-SVR warm starts with the fixed epsilon/grid conventions,
  split-specific gamma, weighted nested-CV tuning and deterministic 1-SE selection.
  Complete format-3 audits and portable numeric support vectors support full/reduced
  deployment without `e1071`; nonlinear coefficient requests fail explicitly
  (#259).

- Added optional PLS warm-start models using explicit kernel PLS, legal common
  component grids, weighted nested-CV tuning and fewer-component 1-SE selection.
  Full format-3 audits retain candidate OOF evidence; portable full/reduced
  models predict and supply warm priors without `pls` (#259).

- Added explicit `writing_features_v2` extraction with 46 source-audited features,
  schema-specific hashes/decoding, and pinned readability/missingness behavior.
  The default 20-feature v1 schema and Python environment remain unchanged
  (#259).

- Added reusable task/outcome-bound warm-start CV plans and portable format-3
  glmnet models, including full/reduced storage, registries, bundles, and warm
  priors. Legacy formats 1/2 and frozen v1/glmnet numerical behavior remain
  supported (#259).

## Documentation

- Added a complete offline v2 workflow using fabricated texts and outcomes,
  shared validation splits, three algorithms, and BTL/TrueSkill initialization.
  Updated warm-start and adaptive-pairing guidance for non-technical readers,
  distinguishing cross-task and same-task ensembles and user-chosen prior SD.
- Corrected model, reduction, and Python audit documentation; synchronized
  current package version references. R >= 4.4 and optional fitting dependencies
  are unchanged.

# pairwiseLLM 1.5.1

## Improvements

- Added sparse adaptive replay reservoirs with one frozen observation per
  unordered edge. All four within-set pairing strategies respect unused allowed
  edges and recorded presentation orientation. Reservoir runs use a common
  seeded spanning-tree bootstrap, validate identity on resume, and distinguish
  exhaustion from a temporarily unavailable preferred candidate (#257).

- MCMC scheduling now respects available CPU allocations through the suggested
  `parallelly` package, required when sampling. Automatic concurrency retains
  the two-slot ceiling and `core_fraction` headroom. Explicit parallel-chain
  requests remain supported, with joint chain/thread budget validation and
  clear errors for excessive requests. Fits and logs record requested and
  effective resource settings without changing total chains or sampling
  settings (#255).

## Documentation

- Reworked the README and Getting Started around a runnable offline example,
  score interpretation, and a sequential path to collecting new comparisons.
- Added practical reading guidance, prerequisites, output explanations, and
  recovery advice across the vignettes, while retaining formal statistical
  design content. Corrected pair-count, example-order, and CmdStan setup guidance.
- Organized pkgdown navigation and function reference by user task, separated
  practical guides from statistical design articles, and clarified introductory
  function help. Existing article URLs and package interfaces are preserved.

## Bug fixes

- Batch polling and result downloads now retry transient HTTP and network
  failures consistently across OpenAI, Anthropic, and Gemini, honoring
  `Retry-After`. Multi-batch resume defers exhausted transient retrievals while
  surfacing permanent errors immediately. Retrieval retries reuse existing
  batch IDs without adding scientific attempts; polling timeouts remain checked
  between status requests. Requires httr2 >= 1.1.0 (#251).

- OpenAI Batch requests now accept `store` on both endpoints and
  `max_output_tokens` on Responses, including through the batch wrappers.
  Explicit storage values are preserved and omitted controls remain absent.
  The new `openai_download_batch_errors()` helper downloads request failures
  separately from successful output for ID-based reconciliation (#249).

- Both OpenAI live endpoints now preserve explicit `service_tier` requests
  across model families. `"standard"` and `"default"` send `"default"`;
  `"auto"`, `"flex"`, and `"priority"` are forwarded unchanged. Omitted or
  `NULL` tiers leave the field absent, preserving OpenAI's project-configured
  auto behavior (#247).

- OpenAI live comparisons now validate and forward explicit `store = TRUE` and
  `store = FALSE` for both Responses and Chat Completions, including row-wise
  wrappers (#245).
- Gemini Developer API live and batch comparisons now validate and forward
  `store` to control request logging. Omitted or `NULL` values preserve provider
  defaults (and Gemini project settings). These controls do not imply a general
  data-retention guarantee.

# pairwiseLLM 1.5.0

## Rubric calibration

* Added `fit_rubric_calibration()`, S3 `predict()`, and
  `evaluate_rubric_predictions()` for completed Bayesian comparative judgments.
  All four variants (`btl`, `btl_e`, `btl_b`, `btl_e_b`) and completed fixed or
  adaptive results share the downstream interface. Fixed live/batch collection
  remains provenance only.
* Added `percentile` scoring with type-8 quantiles, preserved ties, and requested
  versus achieved proportions. These are norm-referenced, distribution-matched
  performance levels; human rubric labels are not fitted.
* Added default `ordinal_linear` proportional-odds calibration and explicit
  `ordinal_monotone` calibration with a nondecreasing penalized spline. Ordinal
  predictions retain full probabilities, median-category scores by default,
  optional modal scores, expected internal level, and extrapolation flags.
* Both ordinal methods support a labeled subset within one CJ fit (`same_set`)
  and a reusable Phase A rubric reference (`linked_anchors`). Linked target
  prediction requires completed existing Phase B outputs and reuses the stored
  reference transformation after identity and fit-contract checks. Phase B
  estimation, selection, probes, and stopping are unchanged.
* Added normalized ranked probability score, log loss, cumulative calibration
  summaries, hard-score metrics, and optional training-model diagnostics.
  Internal label-only cross-validation retains completed CJ evidence and fits
  scaling and calibration from training labels alone. No automatic method
  selection is provided.
* Each analytic trait requires its own CJ analysis and calibration. Missing
  intended calibration categories fail explicitly; orientation is never silently
  reversed. All methods condition on accepted CJ point locations: CJ uncertainty
  is retained where available but is not propagated. Joint CJ/rubric likelihood
  estimation is not implemented.

## Requirements and documentation

* Raised the minimum supported R version to 4.4.
* Linear fitting uses optional `ordinal`; monotone fitting and prediction use
  optional `mgcv (>= 1.9-4)`, with optional `withr` for reproducible fitting.
  Missing backends give installation guidance without substituting methods.
* Added a practical rubric-calibration guide and integrated reference help,
  README, and website navigation, including same-set validation and historical
  reference reuse through Phase B.

# pairwiseLLM 1.4.0

## Adaptive ranking

* Added predictive warm-start modes `cold`, `btl_only`, `trueskill_only`, and
  `both`. Omitted mode preserves historical behavior: `cold` without predictive
  input and `btl_only` with it. Request `both` explicitly to initialize both models.
* TrueSkill-warm modes initialize item locations as `25 + (25/3) * prior_mean`,
  with fixed scale 1 and unchanged sigma. Every mode retains the same seeded
  shuffled connected bootstrap of `N - 1` valid comparisons.
* Added post-bootstrap `random`, `trueskill_p50`, and `trueskill_pollitt` strategies
  through `adaptive_config$pairing_strategy`; `hybrid` remains the default.
  Direct strategies use a minimum-degree focal item and currently support only
  within-set runs. Pollitt-inspired targets use TrueSkill probabilities.
* Within-set and Phase-A hybrid rolling anchors and the long-link probability
  gate now use TrueSkill throughout. Bayesian BTL still supplies item estimates,
  uncertainty, reliability, diagnostics, stopping, and the `global_identified`
  signal that can affect later hybrid routing. Phase B linking is unchanged.
* Sessions persist effective mode, strategy, predictive provenance, and current
  TrueSkill state. Legacy sessions migrate to `cold` or historical `btl_only`
  and `hybrid`, preserving saved bootstrap and round progress. Phase-A artifact
  identity distinguishes generation settings while preserving explicit imports.
* Added `validate_adaptive_replay()` and `make_adaptive_judge_replay()` for offline
  replay of exact directed judgments, with strict reuse protection. Replay users
  can set `adaptive_config$dup_max_obs_relaxed = 2L`; the general hybrid default
  retains its conditional third observation.

## Fixes and documentation

* Within-set continuation retains saved BTL settings when no override is supplied;
  round recovery uses the exact saved round field.
* Updated adaptive help, guides, design documentation, and replay examples to
  distinguish predictive initialization, connected bootstrap, and pairing strategy.
* Strengthened adaptive-session validation and resume handling, including preservation
  of named Phase-A evidence hashes, legacy pair-resume behavior, and improved detection
  of Ollama results.
* Made stratified cost estimation robust to singleton strata and expanded boundary
  validation for adaptive state, warm-start models, provider responses, batch payloads,
  optional dependencies, and sampler interfaces.
* Simplified linking internals around the anchored-joint refit path by removing obsolete
  transform-refit Stan support and unreachable legacy Phase-B branches, while preserving
  legacy state normalization, audit fields, persistence compatibility, and current
  linking behavior.
* Added regression coverage for fresh-process resume, refit diagnostics, selection and
  information updates, state reporting, schema validation, and runtime boundary behavior.

# pairwiseLLM 1.3.2

## New Features

### Adaptive pairing warm start
* Added warm start model development workflow: task-specific  
  elastic-net training with nested cross-validation and out-of-fold
  calibration, and portable model storage. 
* Added user model registration, equal-weight task-model ensembles, and
  centered predictive priors for standalone and adaptive Bayesian BTL
  estimation. Adaptive sessions retain numeric priors for resume
  without the original model or Python.
* Added the adaptive warm start help family and a practical workflow guide.
  Python is optional for extraction; precomputed prediction needs
  neither Python nor glmnet. Real bundled predictors remain deferred;
  no default model ships.
* Added `warm_start_coefficients()` for inspecting calibrated standardized
  elastic-net coefficients from individual models and ensemble components,
  preserving the distinction between preprocessing removal and shrinkage to zero.

# pairwiseLLM 1.3.1

## New Features

### Adaptive linking
* Added cross-set adaptive linking through `adaptive_rank()`, with one-spoke and
  multi-spoke hub-and-spoke run modes for placing separately ranked sets on a
  shared scale.
* Phase A can run canonical within-set ranking, import saved Phase A artifacts,
  or combine imported and newly run sets. Phase B uses anchored-joint
  estimation with hard-locked hub parameters, globally shared judge parameters,
  and concurrent spoke processing.
* Added D-optimal cross-set candidate selection, spoke-aware comparison budgets,
  and fixed per-refit held-out probes with explicit coverage, calibration, and
  stopping gates.
* Added persistent Phase A manifests and linking sessions, resume support,
  `link_stage_log`, and explicit blocker and invalid-judgment reporting for
  auditable long-running workflows.

### Model support & live API improvements
* Added a separate Vertex AI Gemini live backend via `backend = "vertex"` with
  `VERTEX_API_KEY`.
  - Vertex remains live-only in this series; generic batch wrappers reject
    `backend = "vertex"` explicitly rather than routing it through Gemini
    batch helpers.
* Clarified provider-specific `service_tier` behavior for Gemini Developer API
  and Vertex AI Gemini API in the package docs, README, and vignettes.
* Added request-shape handling for the OpenAI GPT-5.x and GPT-5.6 model
  families.

### Bayesian BTL usability
* Added exported `build_btl_results_data()` to convert conventional
  `ID1`/`ID2`/`better_id` outcomes into the canonical input required by
  `fit_bayes_btl_mcmc()`.
* Standalone Bayesian BTL fits now report reliability and sampler diagnostics
  through the same result and log surfaces used by adaptive workflows.

## Improvements
* Reduced adaptive-linking refit, candidate-generation, logging, and checkpoint
  overhead for large runs, including bounded candidate construction and
  analytic anchored-joint derivatives.
* Hardened adaptive-linking resume behavior, Phase A stopping scope, spoke
  routing, probe scheduling, and Phase B pair accounting.

## Documentation
* Updated the backend support matrix to distinguish Gemini Developer API from
  Vertex AI Gemini API and to document the live-only Vertex scope.
* Replaced the undated supported-model list with a dated, machine-readable
  compatibility registry that separates backend implementation, live/batch
  testing, and current provider availability.
* Corrected stale provider identifiers, API-key and CmdStan setup guidance,
  OpenAI Flex wording, cost-estimator summaries, and broken public examples.

## Bug fixes
* Fixed Anthropic extended-thinking live requests when users explicitly set
  the required `temperature = 1`.
* OpenAI Responses live requests now forward and enforce an explicitly supplied
  `max_output_tokens` limit.
* Changed omitted `temperature` and `top_p` controls to use model/provider
  defaults instead of injecting deterministic sampling values. Provider-required
  reasoning constraints are still enforced.
* Provider smoke runs now exit unsuccessfully when a selected API key is absent,
  unless missing-key skips were explicitly allowed.

# pairwiseLLM 1.3.0

## New Features

### Adaptive pairing & ranking framework

* Introduced an adaptive pairing / adaptive ranking framework designed to
  reduce unnecessary comparisons through uncertainty-aware pair selection and
  Bayesian inference.

* Added `adaptive_rank()`, the primary user-facing wrapper that runs the complete adaptive workflow end-to-end, including warm start, adaptive pairing rounds, Bayesian BTL refits, diagnostics, and stopping.

* Advanced control is available via:
  - `adaptive_rank_start()` — initialize an adaptive run and state
  - `adaptive_rank_run_live()` — execute live adaptive comparisons
  - `adaptive_rank_resume()` — resume interrupted or long-running runs  
  These functions are intended for custom orchestration and fault-tolerant execution.

* Adaptive pairing is organized into rounds that balance global scale identification and local refinement using a mixture of anchor, long-range, mid-range, and local comparisons.

* The adaptive controller tracks a global identifiability state based on Bayesian diagnostics and agreement between online (TrueSkill) and global (BTL) rankings. Once the global scale is identified:
  - long-range comparisons are automatically tapered,
  - comparison budget is reallocated toward local and boundary-refining pairs,
  - exploration rates are reduced to focus on decision-relevant uncertainty.

* Long-range comparisons are additionally posterior-gated in later stages, preventing wasted comparisons on pairs that are already decisively ordered.

* Late-stage local pairing prioritizes near-tie pairs, with limited, auditable overrides to degree caps when especially informative comparisons are blocked.

* Adaptive runs produce fully auditable step-, round-, and refit-level logs, recording candidate generation, fallbacks, gating decisions, quota reallocations, and stopping criteria.

* All adaptive workflows use standardized configuration, state, and logging contracts to ensure reproducibility and future extensibility.

### Bayesian Bradley–Terry–Luce (BTL) modeling
* Added a fully Bayesian Bradley–Terry–Luce (BTL) model implemented via CmdStan, providing posterior uncertainty estimates for item skill parameters.
* New entrypoint `fit_bayes_btl_mcmc()` enables direct posterior inference from pairwise comparison data, independent of or integrated with adaptive workflows.
* Supports multiple model variants (including error and positional bias extensions) and optional refitting on increasing subsets of comparisons.
* Bayesian BTL outputs integrate seamlessly with adaptive ranking utilities (`summarize_items()`, `summarize_refits()`), serving as the statistical backbone for adaptive pairing decisions.

### Model support & live API improvements
* Added support for the Gemini Flash model `gemini-3-flash-preview` for live pairwise comparisons.
* Added support for OpenAI service tiers / priority routing via `service_tier` for applicable live models.
  - Enables tiers such as `"flex"` and `"priority"` when supported by the selected model.
  - Integrated into the live submission path without requiring changes to calling code.

## Documentation
* Expanded and clarified documentation for adaptive ranking, Bayesian BTL, and live model configuration.
* Updated examples to reflect new adaptive and Bayesian APIs.

# pairwiseLLM 1.2.0

## New Features
*   Parallel Processing: 
    - `submit_llm_pairs()` and backend-specific live functions (OpenAI, Anthropic, Gemini, Together, Ollama) now support parallel execution via `parallel = TRUE` and `workers = n` (requires the `{future}` package).
*   Incremental Saving & Resume: 
    - Added `save_path` argument to live submission functions. Results are saved to CSV incrementally, allowing interrupted jobs to resume automatically by skipping previously processed pairs.
*   Robust Error Handling: 
    - Failed API calls no longer stop the entire process. Failures are captured and returned separately, allowing for easier inspection and re-submission.
*   Added `estimate_llm_pairs_cost()` to estimate costs in live and batch mode.
*   Introduced `llm_submit_pairs_multi_batch()` and `llm_resume_multi_batches()` to split large comparison sets across multiple batches and resume polling later.
    These helpers support writing per‑batch and combined results, along with an optional jobs registry.

## Bug fixes
*   The prompt format for anthropic batch comparisons now match the anthropic live format.
*   Reverse consistency functions can now handle duplicate pairs.

## Breaking Changes
*   `submit_llm_pairs()` and its backend-specific counterparts now return a **list** containing two elements: `$results` (a tibble of successful comparisons) and `$failed_pairs` (a tibble of inputs that failed). Previous versions returned a single tibble.

# pairwiseLLM 1.1.0

## Models
* Added GPT-5.2
* Ensured models can be called with date format, e.g. `gpt-5.2-2025-12-11`
* Default temperature setting is set to 0 for non-reasoning models, provider 
  default for reasoning models (typically 1)

## Tests
* Tests added to improve coverage

## Documentation
* Changed pkgdown site layout
* Added codemeta.json
* Added repo logo
* Updated function examples
* Add references to Description

## Miscellaneous
* No longer set global variables, now done in individual functions
* Added `verbose` option in `fit_bt_model()` and `summarize_bt_fit()`
* Moved null coalescing helper to separate R file
* Changed validation of API keys in multiple functions

# pairwiseLLM 1.0.0

* Initial release.
* Unified live and batch LLM comparison framework (OpenAI / Anthropic / Gemini).
* Live support for Together.ai and local Ollama backends.
* Tools for Bradley–Terry and Elo models, positional bias checks
