#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 1 ]]; then
  echo "Usage: bash .github/scripts/check-installed-backend.sh PINNED_JUDGMENTLLM_CHECKOUT" >&2
  exit 2
fi
backend_source=$(realpath -- "$1")
cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.."
if ! git diff --quiet HEAD --; then
  echo "Commit the pairwiseLLM candidate before running the installed check." >&2
  exit 1
fi

lane=$(mktemp -d "${RUNNER_TEMP:-${TMPDIR:-/tmp}}/pairwise-installed.XXXXXXXX")
trap 'rm -rf -- "$lane"' EXIT
mkdir "$lane/source" "$lane/backend-source" "$lane/home" "$lane/r-library"
candidate=$(git rev-parse HEAD)
printf 'Installing pairwiseLLM from %s\n' "$candidate"
git archive "$candidate" | tar -xf - -C "$lane/source"

pin="$lane/source/inst/judgmentllm-compatibility.json"
commit=$(jq -er '.backend.commit | select(test("^[0-9a-f]{40}$"))' "$pin")
wheel=$(jq -er '.backend.wheel | select(test("^judgmentllm-[0-9a-z.]+-py3-none-any\\.whl$"))' "$pin")
digest=$(jq -er '.backend.wheel_sha256 | select(test("^[0-9a-f]{64}$"))' "$pin")
lock_digest=$(jq -er '.backend.uv_lock_sha256 | select(test("^[0-9a-f]{64}$"))' "$pin")
if [[ "$(git -C "$backend_source" rev-parse HEAD)" != "$commit" ]]; then
  echo "JudgmentLLM checkout does not match the reviewed commit $commit." >&2
  exit 1
fi
if ! git -C "$backend_source" diff --quiet HEAD --; then
  echo "The reviewed JudgmentLLM checkout has tracked changes." >&2
  exit 1
fi
printf 'Rebuilding JudgmentLLM at %s\n' "$commit"
git -C "$backend_source" archive "$commit" | tar -xf - -C "$lane/backend-source"

# Follow rubricLLM #8's locked build and install recipe. The path exercises
# literal invocation through the uv launcher and the R POSIX helper.
export UV_PYTHON=3.11.18 UV_MANAGED_PYTHON=true
export UV_PROJECT_ENVIRONMENT="$lane/backend café space ; literal"
(
  cd -- "$lane/backend-source"
  printf '%s  %s\n' "$lock_digest" uv.lock | sha256sum --check --strict
  uv python install --no-bin "$UV_PYTHON"
  uv export --locked --only-group dev --no-emit-project -o "$lane/build-requirements.txt" >/dev/null
  uv build --wheel --force-pep517 --build-constraints "$lane/build-requirements.txt" \
    --require-hashes --out-dir "$lane/wheel"
  printf '%s  %s\n' "$digest" "$lane/wheel/$wheel" | sha256sum --check --strict
  uv sync --locked --no-default-groups --no-install-project --no-build --extra openai --extra anthropic
  uv pip install --offline --no-index --no-deps --python "$UV_PROJECT_ENVIRONMENT/bin/python" "$lane/wheel/$wheel"
  uv pip check --python "$UV_PROJECT_ENVIRONMENT/bin/python"
)

env -i HOME="$lane/home" TMPDIR="$lane/home" PATH="$PATH" LC_ALL=C.UTF-8 \
  R_LIBS="$lane/r-library${R_LIBS:+:$R_LIBS}" R_LIBS_USER="${R_LIBS_USER-}" R_LIBS_SITE="${R_LIBS_SITE-}" \
  "$UV_PROJECT_ENVIRONMENT/bin/python" -IB "$lane/source/.github/scripts/check-installed-backend.py" "$lane"
