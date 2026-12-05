# P1-A installed JudgmentLLM launcher

Use `pairwisellm_backend()` to check an installed JudgmentLLM console. The
function accepts an explicit path, the R option `pairwisellm.backend`,
the environment variable `PAIRWISELLM_BACKEND`, or a console on `PATH`, in
that order. The console and the R packages fs and processx are optional
for scientific workflows. The Unix source build compiles a small launch
helper with R's C toolchain.

The reviewed pin is the wheel built from JudgmentLLM
[`2e1073becde390151d30232e93cce74d58a67822`](https://github.com/shmercer/judgmentLLM/commit/2e1073becde390151d30232e93cce74d58a67822).
The installed [compatibility record](../../inst/judgmentllm-compatibility.json)
contains the distribution, version, wheel SHA-256 and public CLI schema
versions. Verify the digest at installation. The local version command checks
the protocol version string.

The launcher follows rubricLLM's reviewed
[process contract](https://github.com/shmercer/rubricLLM/blob/5e67e9b34f92d2a887a42945da981ccfd33cfae7/docs/backend-contract.md).
It executes the absolute path with a literal argument vector. On Unix, the
installed helper uses `execv()` and reports launch failure on a separate
channel. Windows launches the selected `.exe` directly. The child has an
allowlisted environment. Internal callers receive the exit status and the two
bounded UTF-8 streams separately. A transport, version or incompatible control
schema error reports a package diagnostic with subprocess output kept private.
Callers should keep raw output private and interpret command-specific data under
its public contract.

Timeout, interruption and output failure trigger best-effort process-tree
cleanup. Cleanup may take longer than the process deadline. A local stop
leaves any remote outcome unknown. Use stable, trusted R and backend
installations.

## Focused offline check

From the package root, use an R library with package and test dependencies,
Python 3.11 or later, and a local uv cache containing the wheel's core runtime
dependencies. The example creates a new library and venv for each run.

```sh
set -eu
wheel=/absolute/path/to/judgmentllm-0.1.0a3-py3-none-any.whl
expected=$(Rscript --vanilla -e 'cat(jsonlite::read_json("inst/judgmentllm-compatibility.json")$backend$wheel_sha256)')
printf '%s  %s\n' "$expected" "$wheel" | sha256sum --check --strict
lane=$(mktemp -d)
mkdir "$lane/R-library"
uv venv --offline "$lane/backend space ; literal"
uv pip install --offline --python "$lane/backend space ; literal/bin/python" "$wheel"
R CMD INSTALL --install-tests -l "$lane/R-library" .
R_LIBS="$lane/R-library" Rscript --vanilla -e '
  testthat::test_package("pairwiseLLM", filter = "^0050-judgmentllm-contract$",
                         stop_on_failure = TRUE, stop_on_warning = TRUE)
'
R_LIBS="$lane/R-library" \
PAIRWISELLM_TEST_JUDGMENTLLM="$lane/backend space ; literal/bin/judgmentllm" \
  Rscript --vanilla -e '
    testthat::test_package("pairwiseLLM", filter = "^0051-judgmentllm-installed$",
                           stop_on_failure = TRUE, stop_on_warning = TRUE)
  '
```

On macOS use `shasum -a 256 -c` for the digest. On Windows, select the
venv's `Scripts/judgmentllm.exe` and use `Get-FileHash -Algorithm SHA256`.
Run with an empty test home and no provider configuration. The real installed
tests call only the version check and offline run-store queries. Synthetic
subprocesses exercise literal arguments, stream boundaries, timeout and
private diagnostics.

For separate CI review, run these files against an installed R package and a
verified offline wheel in a focused lane. Keep the current required R checks
independent of the wheel. Qualify Windows and macOS in that lane before making
platform claims based on the Linux run.

The pin exposes command-scoped capability data through planning. A standalone
machine-readable capability inventory and structured preset listing remain
public gaps for the P1-B interface. Typed CJ controls, credential handoff,
template authoring and preview are covered by [#349](https://github.com/shmercer/pairwiseLLM/issues/349).
