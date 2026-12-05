## GitHub release preparation for pairwiseLLM 1.6.0 (#346)

The pre-migration release candidate is one documentation and release-records
commit on `release/prepare-v1.6.0`, based on
`3cf49a9a2559f341e30f2e77e8df2ad4883ab7f5`. `DESCRIPTION` is already at 1.6.0.
The last published GitHub release is `v1.3.1`. The 1.6.0 GitHub tag and release
are pending maintainer approval. Publish the 1.6.0 section of `NEWS.md` as the
release notes when the gates below are met.

`CRAN-SUBMISSION` is the September 6, 2026 record for 1.3.1. The 1.5.2, 1.5.1
and 1.5.0 preparation notes below are historical, including their "current"
headings, coverage figures and pending checks. They record work on those
candidates. This entry records GitHub preparation only.

### Local candidate evidence

- On Pop!_OS 24.04 x86-64 with R 4.6.2, one `R CMD build --no-manual`
  rebuilt all 16 vignettes and produced `pairwiseLLM_1.6.0.tar.gz`. The archive
  SHA-256 is `1064a5470225c5ca3ccfe5295508ed3fba0f295d27d23a3395259aad837ae6bf`.
  The archive predates final NEWS wording edits from local review.
  The executable package, rendered README and vignette source match the final
  candidate, and the stable site includes the final NEWS wording.
- `R CMD check --no-manual` on that archive finished `Status: OK`, with
  39,386 passing installed-package expectations, 74 skips, and zero failures
  or test warnings. It checked examples and rebuilt the vignettes. The skips
  covered local socket availability (16), checkout-only material, and opt-in
  Stan and Python integration. The dependency check completed using installed
  packages after the offline CRAN index lookup failed. The PDF manual was
  outside this check.
- The focused checkout decision-lock tests (3073) passed all 19 expectations
  with local PSOCK enabled. They exercised contention, termination of a
  test-owned child, and restart under the same retry budget using mocked provider
  transport. The other socket-dependent skips retain the prior platform evidence.
- Regenerated `README.md` with `pkgload::load_all()` and
  `rmarkdown::render("README.Rmd", output_options = list(html_preview = FALSE),
  quiet = TRUE)`. The checkout documentation tests passed 579 expectations,
  with one skip for the absent historical Task 07 export audit. The NEWS file
  has one 1.6.0 section, and its sections from 1.5.2 onward are byte-identical
  to the base.
- The stable pkgdown 2.2.1 build rendered all 16 articles, reference pages,
  and the final changelog. A local link audit checked 183 HTML files with no
  missing targets or anchors. The offline build reused cached JavaScript, used
  a local CRAN sidebar link and omitted the remote CRAN date lookup. Builds
  remained outside the checkout.
- The existing opt-in E3 Stan audit (6021) passed all 56 expectations on R
  4.6.2, cmdstanr 0.9.0 and CmdStan 2.38.0. It used the installed candidate
  package, synthetic evidence, a cached executable matched to the shipped Stan
  source, and at most two single-threaded chains at once. The test harness
  warned that the installed package was outside the checkout containing the
  tests. This run exercises real sampling with the local toolchain. Compiling
  from scratch and testing other platforms remain separate evidence.
- An independent local review checked the release claims against merged source,
  the historical NEWS boundary and the CI triggers. The review clarified the
  per-pair retry limit, fixed-schedule inference, explicit-engine fallback,
  and site snapshot verification. Maintainer PR review remains pending.

### Citation and checklist follow-up

- The installed 1.6.0 software citation now matches the README's GitHub
  citation. The repository's machine-readable software citation points to
  the same source. The CRAN listing is for 1.3.1, and the GitHub citation
  uses the repository URL while the 1.6.0 tag is pending.
- On R 4.6.2, built a source archive with `R CMD build --no-build-vignettes
  --no-manual` and installed it into a temporary library with `R CMD INSTALL`.
  The source, archive and installed `CITATION` files matched byte for byte.
  Installed `utils::citation("pairwiseLLM")` matched the README's formatted
  citation, and its BibTeX entry reported version 1.6.0 and the GitHub URL.
  This targeted check supplements the original candidate evidence above.
- Verified both dispatch paths from the checked-in workflows. Preparation
  site rendering is local because a manual pkgdown run can deploy its selected
  ref to `gh-pages`. The separate R-CMD-check dispatch can run Extended before
  tagging. Neither workflow was dispatched for this follow-up.

### Prior evidence and remaining platform risk

- Both hosted Linux and macOS release jobs for #345 finished `Status: OK` on
  R 4.6.1. They checked merge-test SHA
  `ae4ce1c2247473c51712fe0a1904e1a9cbf70f52`, whose patch matches the approved
  base's patch from the same parent. The base also has a successful pkgdown
  deploy run.
  The unpublished candidate needs its own review-ready PR checks.
  [Hosted check](https://github.com/shmercer/pairwiseLLM/actions/runs/39309184224),
  [base site build](https://github.com/shmercer/pairwiseLLM/actions/runs/39309468929).
- The five-lane local #344 qualification on
  `da60ae3cab3b3e57c73f55c4f9e9f8d179a620ba` reported clean Linux release
  (R 4.6.1), Linux oldrel (4.5.3), advisory R-devel (`r90668`), Windows
  Server 2022 UCRT (4.6.1) and experimental macOS x86_64 (4.6.1) checks.
  The two subsequent changes in `R/` remove Roxygen comments. The earlier run
  remains applicable to the executable source. Windows remains relevant for
  locks, subprocesses, atomic checkpoint replacement and compiled dependencies.
  The release matrix's `oldrel-1` moves over time and the 4.5.3 evidence does
  not exercise the declared R 4.4 floor. The #330 dependency-floor qualification
  also used R 4.5.3 (rlang 1.3.0, withr 3.0.3, glmnet 4.1-10).
  [Five-lane results](https://github.com/shmercer/pairwiseLLM/pull/344),
  [dependency qualification](https://github.com/shmercer/pairwiseLLM/pull/330).
- Optional fitting engines and compatible artifact loading depend on the
  installed packages and numerical environment. Routine checks exercise the
  installed frequentist, rubric and warm-start engines. Real E3-MCMC parity
  is opt-in (`PAIRWISELLM_TEST_E3_STAN=true`, test 6021) and depends on CmdStan
  and a C++17 toolchain. Keep the earlier #289 real Stan parity evidence with
  its tested SHA `32b0fab35c2554c63a45dbba79bf242f1f275a21`. The Stan program,
  sampler implementation and parity tests are unchanged. Shared linking code
  has changed since then, so the prior audit supports the sampler and model
  without freshly qualifying the full optional path. Synthetic sampler fixtures
  cover interfaces and persistence only. Optional Python extraction needs its
  own pinned environment. Portable prediction has a separate contract.
  [Linking qualification](https://github.com/shmercer/pairwiseLLM/pull/289).
- Keep the October 16, 2026 synthetic OpenAI Decisions and TypeSafe Jev pilot
  with its exact models, endpoints and tested SHA
  `8a220cb2a6ebdf55faed4d1712ce4e23c2b2dd79`. Offline contracts cover validation
  of transmitted requests, probability retention, binary ingest, retries,
  checkpoints and privacy behavior. The pilot cannot establish current service
  availability, probability calibration or educational validity. September 5
  generative-provider smoke evidence belongs to 1.3.1. A new live call is
  unnecessary for this documentation candidate.
  [Decision qualification](https://github.com/shmercer/pairwiseLLM/pull/344).

### Before tagging

1. Open a review-ready PR against protected `master`. Have an independent
   reviewer check the NEWS and compatibility claims, install paths and local
   evidence. Require green `ubuntu-latest (release)` and `macOS-latest (release)`
   checks for the final PR head and verify the checkout used by those jobs.
2. Verify the protected merge commit and reviewed tree, `DESCRIPTION` 1.6.0,
   and the absence of a `v1.6.0` tag and release. Resolve any significant
   package or documentation failure before tagging. Run a targeted offline
   R 4.4 compatibility check on that tree with compatible dependencies and
   record dependency resolution, install/load and a synthetic modeling example.
   Carry the prior Windows/oldrel and real Stan evidence when the relevant
   executable code and contracts still match. If they change, refresh the
   affected evidence on the intended tag commit. The separate manual
   `R-CMD-check.yaml` dispatch can run the five-lane Extended matrix on a
   selected ref before tagging when the earlier evidence is insufficient.
   Record the checkout SHA for that run.
3. Render the preparation site locally. Keep `pkgdown.yaml` dispatch off the
   preparation branch. Its deployment step can write the selected ref's site
   to `gh-pages` on a manual run.
4. With maintainer approval, create and push the annotated `v1.6.0` tag at the
   recorded `master` commit. This starts the existing five-lane Extended check.

### Before publishing the GitHub Release

1. Confirm that the tag resolves to the approved merge SHA. Inspect the tag's
   Extended workflow jobs for macOS release, Windows release, Ubuntu release
   and Ubuntu `oldrel-1`. Require clean blocking lanes and inspect Ubuntu
   R-devel separately because the workflow tolerates its failure. Record the
   tested R versions, SHA, results and any advisory findings. A latest workflow
   badge or a prior run cannot substitute for the tag run.
2. In an isolated library, use `pak::pak("shmercer/pairwiseLLM@v1.6.0")`, check
   the resolved SHA and version, and run the bundled Getting Started synthetic
   BT example. Verify the stable site home, guide, reference and changelog, and
   confirm the draft release notes match the 1.6.0 NEWS. Publish the GitHub
   Release only after maintainer approval. CRAN submission is a separate process.

### Preserve the site before migration

Use the successful `master` pkgdown deployment of the release tree as the
snapshot. Record its source SHA, workflow run and `gh-pages` commit. Save a copy
of the built site so the same pages can be restored. At migration cutover, pause
automatic pkgdown updates from `master` and keep serving the existing
`gh-pages` branch at its current URL. Verify that it serves the recorded release
snapshot and restore that snapshot if a later deployment replaced it. Verify
that the home, articles, reference and changelog still resolve. The current
trigger and deployment are in `.github/workflows/pkgdown.yaml`.

## Release preparation: pairwiseLLM 1.5.2

This release completes issue #259: the additive 46-feature writing_features_v2,
shared nested-CV plans, optional PLS/RBF-SVR engines, and a distinct equal-weight
same-task algorithm ensemble. Full/reduced portable artifacts support prediction,
registries and BTL/TrueSkill initialization without fitting backends. Existing
v1/glmnet behavior, legacy formats 1/2, cross-task ensembles and prior SD authority
are preserved. R >= 4.4 remains required; optional engines remain in Suggests.

The warm-start guide now follows a complete offline example with fabricated texts,
actual precomputed v2 features, and invented outcomes. Extraction can be repeated
with the existing pinned environment. No production models are fitted or bundled.

### Current Phase 7 evidence

On local R 4.6.1, the final full source suite passed 20,667 expectations with
zero failures/errors, one in-test historical audit skip, three top-level legacy
mode skips, and 31 serialization warnings reproduced on unchanged reviewed master.
The full CRAN-style check reported zero errors/warnings and one environmental NOTE
(missing HTML Tidy and V8); installed-package tests passed 19,672 expectations with
49 documented skips. A final archive refresh with --no-tests repeated examples,
package and vignette checks with the same result while the full source suite ran.

Current whole-package covr line coverage is 97.26398%; all 27 warm-start R files
meet the >=95% target (minimum 95.23810%). Package lint, Roxygen/Rd validation,
README and guide renders, full pkgdown build, local links, actual pinned Python
extraction and fresh-process backend-free deployment checks passed. Runtime R
expressions are unchanged by this documentation phase. The Phase 7 validation
report and ledgers record exact candidate SHAs, source/archive identity, dependency
versions, skips, remaining uncovered lines and the recovered coverage-reporting
error. Earlier records below are historical and do not validate this candidate.

### Pending release review

Final candidate CI and maintainer review remain pending user-supplied results.
No merge, tag, CRAN submission, publication or downstream study fitting/replay is
part of this phase. A later merge SHA is a distinct downstream D042 pin requiring
identification and revalidation. The existing regular macOS CI fix is retained;
local Linux checks do not establish cross-platform Python compatibility.

## Historical 1.5.1 preparation

## Release preparation: pairwiseLLM 1.5.1

This patch fixes ignored `store` values for both OpenAI live endpoints and
Gemini Developer API live and batch requests (#245). Explicit logical values
are validated and forwarded; omission or NULL preserves provider/project
settings. Public signatures, output schemas, R >= 4.4, and dependencies remain
unchanged. These provider-specific controls are not general retention guarantees.

## Current local evidence (2026-09-15)

On local R 4.6.1:

- Nine focused test files: 1,335 passed expectations, zero failures, errors, or
  warnings. Four existing tests skipped (three require PSOCK sockets and one
  requires an unavailable historical audit file); two existing top-level socket
  guards also produced skip notices. New storage regressions all executed.
- Scoped covr evidence from the focused tests: openai_live.R 95.37%,
  gemini_live.R 98.62%, gemini_batch_api.R 96.35%. This is file coverage, not a
  package-wide coverage result.
- Roxygen and README regeneration, metadata/hash checks, and nine targeted
  pkgdown reference pages passed. Reference examples were disabled; tests use
  mocked transport and no provider credentials.
- Package lint returned zero findings; git diff --check and numeric-prefix
  uniqueness checks passed.

## Validation still pending

Full tests, devtools::check(), package-wide coverage, current-state platform CI,
minimum-R execution, and maintainer release review remain pending. No package
build, CRAN submission, tag, publication, or provider smoke call was performed.
The 1.5.0 record below is historical and is not current patch validation.

## Historical 1.5.0 preparation

### Release preparation: pairwiseLLM 1.5.0

This preparation adds downstream rubric calibration of completed Bayesian CJ
results and raises the minimum R version to 4.4. Ordinal modeling backends remain
optional in Suggests: ordinal, and mgcv >= 1.9-4 (with withr for monotone fitting).
Existing Phase B linking algorithms are unchanged.

### Current local evidence (2026-09-12)

On local R 4.6.1, with ordinal 2026.7.26 and mgcv 1.9-4:

- Focused documentation tests: 499 expectations passed; one pre-existing
  historical export-audit test skipped because its optional evidence file is
  absent. Current rubric navigation is independently tested.
- Rubric documentation/example tests: 44 expectations passed, including actual
  deterministic accepted Phase B results. No failures or warnings.
- Roxygen generation, three changed vignette renders, README regeneration,
  targeted pkgdown pages, and package lint passed.
- A source archive built with `R CMD build --no-build-vignettes --no-manual`.
  Its metadata and contents were reviewed; this is not a submission-ready build
  with all vignettes rebuilt and is not evidence of `R CMD check` success.

### Validation still pending

Full tests, `devtools::check()`, `covr::package_coverage()`, final website/manual
review, and current-state platform CI remain for the maintainer. Local execution
on the minimum R 4.4 version was not performed. No current-state Winbuilder,
R-hub, reverse-dependency, or CRAN acceptance claim is made. Earlier-version
check results are not evidence for this release preparation.

### Examples, optional software, and storage

New documentation snippets begin with completed CJ inputs; collection and
sampling are not performed by rubric scoring. Dependent vignette examples are
unevaluated in ordinary builds, with downstream code checked using deterministic
offline fixtures. Tests require no provider credentials. Optional modeling
packages are checked at use; no installations or backend substitutions occur.

Rubric runtime introduces no file writes or downloads. Test serialization uses
temporary directories. CmdStan and its C++17 toolchain remain optional upstream
requirements for Bayesian CJ fitting; Python remains optional for warm-start
feature extraction. Website asset downloads during the local pkgdown build were
separate from package examples/tests. Source-archive review found no compiled
executables, credentials, planning files, or caches.
