#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 3 ]]; then
  echo "Usage: bash .github/scripts/check-installed-backend.sh JUDGMENTLLM_CHECKOUT GEMINI_PREVIEW_CHECKOUT STUDY_CHECKOUT" >&2
  exit 2
fi
backend_source=$(realpath -- "$1")
preview_source=$(realpath -- "$2")
study_source=$(realpath -- "$3")
cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.."
if ! git diff --quiet HEAD --; then
  echo "Commit the pairwiseLLM candidate before running the installed check." >&2
  exit 1
fi

lane=$(mktemp -d "${RUNNER_TEMP:-${TMPDIR:-/tmp}}/pairwise-installed.XXXXXXXX")
trap 'rm -rf -- "$lane"' EXIT
mkdir "$lane/source" "$lane/home" "$lane/r-library"
candidate=$(git rev-parse HEAD)
printf 'Installing pairwiseLLM from %s\n' "$candidate"
git archive "$candidate" | tar -xf - -C "$lane/source"

pin="$lane/source/inst/judgmentllm-compatibility.json"

# Follow rubricLLM #8's locked build and install recipe for each reviewed role.
export UV_PYTHON=3.11.18 UV_MANAGED_PYTHON=true
build_backend() (
  local role=$1 checkout=$2 environment=$3
  shift 3
  local commit wheel digest lock_digest
  commit=$(jq -er --arg role "$role" '.[$role].commit | select(test("^[0-9a-f]{40}$"))' "$pin")
  wheel=$(jq -er --arg role "$role" '.[$role].wheel | select(test("^judgmentllm-[0-9a-z.]+-py3-none-any\\.whl$"))' "$pin")
  digest=$(jq -er --arg role "$role" '.[$role].wheel_sha256 | select(test("^[0-9a-f]{64}$"))' "$pin")
  lock_digest=$(jq -er --arg role "$role" '.[$role].uv_lock_sha256 | select(test("^[0-9a-f]{64}$"))' "$pin")
  if [[ "$(git -C "$checkout" rev-parse HEAD)" != "$commit" ]]; then
    echo "JudgmentLLM checkout for $role does not match the reviewed commit $commit." >&2
    exit 1
  fi
  if ! git -C "$checkout" diff --quiet HEAD --; then
    echo "The reviewed JudgmentLLM checkout for $role has tracked changes." >&2
    exit 1
  fi
  printf 'Rebuilding JudgmentLLM %s at %s\n' "$role" "$commit"
  mkdir "$lane/$role-source"
  git -C "$checkout" archive "$commit" | tar -xf - -C "$lane/$role-source"
  cd -- "$lane/$role-source"
  export UV_PROJECT_ENVIRONMENT="$environment"
  printf '%s  %s\n' "$lock_digest" uv.lock | sha256sum --check --strict
  uv python install --no-bin "$UV_PYTHON"
  uv export --locked --only-group dev --no-emit-project -o "$lane/$role-build-requirements.txt" >/dev/null
  uv build --wheel --force-pep517 --build-constraints "$lane/$role-build-requirements.txt" \
    --require-hashes --out-dir "$lane/$role-wheel"
  printf '%s  %s\n' "$digest" "$lane/$role-wheel/$wheel" | sha256sum --check --strict
  uv sync --locked --no-default-groups --no-install-project --no-build "$@"
  uv pip install --offline --no-index --no-deps --python "$UV_PROJECT_ENVIRONMENT/bin/python" "$lane/$role-wheel/$wheel"
  uv pip check --python "$UV_PROJECT_ENVIRONMENT/bin/python"
)

# Exercise literal paths through the uv launcher and the R POSIX helper.
backend_env="$lane/backend café space ; literal"
preview_env="$lane/gemini-preview"
study_env="$lane/study"
build_backend backend "$backend_source" "$backend_env" --extra openai --extra anthropic
build_backend gemini_comparative_batch_preview "$preview_source" "$preview_env" --extra google
study_epoch=$(jq -er '.wheel_build_source_date_epochs[.comparative_study_batch.commit] | select(type == "number")' "$pin")
SOURCE_DATE_EPOCH="$study_epoch" \
  build_backend comparative_study_batch "$study_source" "$study_env"

env -i HOME="$lane/home" TMPDIR="$lane/home" PATH="$PATH" LC_ALL=C.UTF-8 \
  R_LIBS="$lane/r-library${R_LIBS:+:$R_LIBS}" R_LIBS_USER="${R_LIBS_USER-}" R_LIBS_SITE="${R_LIBS_SITE-}" \
  "$backend_env/bin/python" -IB "$lane/source/.github/scripts/check-installed-backend.py" \
    "$lane" "$preview_env/bin/judgmentllm" "$study_env/bin/judgmentllm"
