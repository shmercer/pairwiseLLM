# pairwiseLLM repository guidance

- Use an isolated checkout for migration work. Preserve the primary working
  copy and unrelated work. Base scientific compatibility on the published
  `v1.6.0` tag and submit changes for review against protected `master`.
- Follow the [migration specification](dev/migration/specification.md), the
  [source inventory](dev/migration/inventory.md), the
  [compatibility baseline](dev/migration/compatibility.md), and the
  [implementation roadmap](dev/migration/roadmap.md). P0 ends at review.
  Implementation starts after maintainer approval.
- Keep comparative judgment methodology, scientific identities and sessions,
  estimators, diagnostics, linking, calibration, warm starts and replay in R.
  Route supported provider execution through the installed JudgmentLLM public CLI
  and versioned file contracts. Coordinate shared launcher and credential
  behavior with rubricLLM while keeping both R packages independently usable.
- Keep regular package checks and scientific tooling offline. Use synthetic
  fixtures and existing qualified evidence. Development agents need separate
  authorization for paid tests and credential access. Preserve scientific tolerances and artifact
  integrity assertions. Follow [test guidance](tests/testthat/README.md).
- Edit `README.Rmd` and regenerate `README.md` together. The source hash is
  checked in `tests/testthat/test-0026-documentation-contracts.R`. Build
  development pkgdown locally. See the [stable documentation record](dev/migration/stable-release.md)
  for the release, local build commands and Pages freeze.

- Adopt [JudgmentLLM's public execution contract](https://github.com/shmercer/judgmentLLM/blob/main/docs/public-execution.md).
  Explicit calls to supported public launch, submit and eligible continuation
  functions express researcher intent using normal provider credentials.
  Reuse backend capabilities across valid scientific configurations. Keep
  study qualification and agent expenditure approval separate from public
  runtime. Complete each supported workflow in public R and use installed
  public R calls for researcher-facing live acceptance. Preserve offline
  inspection, presentation identity, scientific validation, optional enforced
  limits and safe original-run recovery. Expose admitted experimental features
  through ordinary public configuration.
  Pass optional native Batch queue capacity to the backend. Keep collect-only
  controls separate from operations that can submit more original jobs.

- Use backend capability contracts for ordinary execution. A compatible new
  model identifier needs no R-side whitelist entry or study qualification.
  Distinguish unsupported projection, provider entitlement, and study evidence.
  Preserve requested models, settings, mechanisms, and scientific admission.
- Discover trusted compatible managed installations through the versioned
  backend contract. Preserve the exact qualified fallback and the original
  run, store, credential, and publication guarantees. Keep runtime profile
  details and qualification artifacts out of the ordinary researcher workflow.
- Treat operations that can take about 15 seconds as materially long. Use
  `progress = NULL` for interactive defaults, `TRUE` for scripted display, and
  `FALSE` for quiet progress. Report major phases promptly, followed by counts
  or heartbeats about every 15 seconds. Verify console output before return.
  Keep liveness, timeouts and recovery independent of progress visibility.
  Separate provider timeouts, poll windows and caller deadlines from local
  work. Keep ordinary managed execution uncapped when the caller omits an
  overall deadline. Apply explicitly selected elapsed limits across phases.
  Report uncertain operations with their saved recovery information.

## Verified native Batch retry

Adopt JudgmentLLM’s #134/#221 verified terminal new-attempt, managed authority
and public execution contracts. Use the installed CLI for eligibility,
complete-group selections by stable research IDs, saved-operation recovery,
optional automatic policy, immutable result cuts and attempt/resource
accounting. Keep routine inspection offline and collect-only non-dispatching.
Preserve historical pins and never infer eligibility or grant authority for
unsupported live or Decisions retry.
