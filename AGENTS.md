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
  Route future provider execution through the installed JudgmentLLM public CLI
  and versioned file contracts. Coordinate shared launcher and credential
  behavior with rubricLLM while keeping both R packages independently usable.
- Keep regular package checks and scientific tooling offline. Use synthetic
  fixtures and existing qualified evidence. Provider access and credential use
  require separate authorization. Preserve scientific tolerances and artifact
  integrity assertions. Follow [test guidance](tests/testthat/README.md).
- Edit `README.Rmd` and regenerate `README.md` together. The source hash is
  checked in `tests/testthat/test-0026-documentation-contracts.R`. Build
  development pkgdown locally. See the [stable documentation record](dev/migration/stable-release.md)
  for the release, local build commands and Pages freeze.
