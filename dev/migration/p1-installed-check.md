# P1 installed verification

**Linux installed backend (advisory)** is a separate GitHub Actions job for
ready-for-review pull requests to `master` and manual dispatch. Keep it
outside branch protection and required rulesets. For a PR, the job checks out
the exact PR head and logs the event's base SHA separately. For a manual run,
the job tests the selected commit. Read the tested SHA in the log when citing
evidence. This slice starts from the [merged P1-B commit][p1b]
`04cb09eefe201b5850539b9118b7c1b453434799`.

The job adopts [rubricLLM #8's locked wheel build][rubric-ci]. It checks out
the JudgmentLLM `backend`, `gemini_comparative_batch_preview` and
`comparative_study_batch` commits from
the [compatibility record][pin], builds each with the upstream lockfile's
hashed build constraints and verifies each wheel's SHA-256 before installation.
The base console retains the locked OpenAI and Anthropic extras for the existing
tests and provides the older Gemini preview negative control. The separate #240
console uses the locked Google extra for the Gemini prepared-preview checks.
Provisioning may fetch public build inputs and R dependencies. The workflow uses
read-only repository access, non-persisted checkout credentials and no shared
dependency cache.

The [P2 update](p2-batch-import.md) builds from a Git archive of the exact
backend commit and also checks the pinned lockfile digest before dependency
resolution. Both the P1 and P2 tests run against the current wheel.

The check installs the committed pairwiseLLM source into a fresh R library.
It runs `^(005[0-9]|006[01])-` concurrently under `C` and `C.UTF-8`. Each
locale generates its own synthetic
[V3 comparative live cuts](p2-batch-import.md#v3-comparative-live-import)
with the verified installed console so audit writes use independent stores.
Each R test process loads the installed namespace and exercises all twelve
files with zero skips, warnings or failures. Each starts with a cleared
environment and its own temporary home. Linux socket isolation applies to
the package install, R tests and their subprocesses. The existing tests
exercise the installed launcher, synthetic credential sentinels, both
presentation orders, and offline preview and preparation, including
[native Anthropic comparative Batch](p4-anthropic-native-preparation.md).
The same job runs the installed `0092` Decisions lifecycle tests under
`C.UTF-8` with the current `comparative_study_batch` pin. The historical-wheel
test runs separately when the previous reviewed console is available.
See the recorded
[P1-B evidence and public contract gaps](p1-typed-config.md#installed-acceptance-and-remaining-public-contracts).

## Local Linux replay

Use x86-64 Linux with `libseccomp.so.2`, `C.UTF-8`, the R C toolchain,
R 4.6.2 with the package imports and `filelock` (>= 1.0.2), `fs`, `processx`, `testthat` and
`withr`, plus Bash, jq, and uv 0.13.6. Use clean JudgmentLLM checkouts at
the three recorded commits and a credential-free account. With Python 3.11.18
and the locked build and runtime wheels in uv's local cache, run the command
below from the committed pairwiseLLM candidate.

```sh
UV_OFFLINE=1 bash .github/scripts/check-installed-backend.sh \
  /path/to/pinned/judgmentllm /path/to/pinned/judgmentllm-preview /path/to/pinned/judgmentllm-study
```

Provide any separate R dependency library through `R_LIBS_USER`,
`R_LIBS_SITE` or `R_LIBS`. The script makes its own temporary work,
installation and test directories. The hosted job resolves R dependencies
from `DESCRIPTION` with the five focused test dependencies above.

The hosted lane targets GitHub's Ubuntu 24.04 x86-64 runner. The socket filter
and descendant-cleanup assertion use Linux facilities. Installed macOS,
Windows and ARM64 qualification remains separate.
The [P1-A recipe](p1-installed-launcher.md#focused-offline-check) describes
the native macOS digest check and Windows executable layout. A future hosted
lane needs an equivalent offline boundary and native launcher evidence for
each additional platform.

[p1b]: https://github.com/shmercer/pairwiseLLM/commit/04cb09eefe201b5850539b9118b7c1b453434799
[rubric-ci]: https://github.com/shmercer/rubricLLM/blob/4f7664e/.github/workflows/installed-backend.yaml
[pin]: ../../inst/judgmentllm-compatibility.json
