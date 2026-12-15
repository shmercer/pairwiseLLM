import argparse
import base64
import hashlib
import json
import os
import runpy
import shlex
import subprocess
import sys
import tempfile
from pathlib import Path

# Installed synthetic runner; its backend fixture blocks network access.
parser = argparse.ArgumentParser(description=__doc__)
for name in ("backend", "console", "r_library", "scratch"):
    parser.add_argument(name, type=lambda value: Path(value).resolve())
parser.add_argument("mode", nargs="?", default="interrupted", choices=("interrupted", "normal", "lost"))
parser.add_argument("--model", default="gemini-3.5-flash-lite",
                    choices=("gemini-3.5-flash-lite", "gemini-3.8-flash"))
parser.add_argument("--effort", default="", choices=("", "minimal", "low", "medium", "high"))
parser.add_argument("--other-console", type=lambda value: Path(value).resolve(),
                    help="Check refusal with an older console, or use the newer console for historical recovery.")
parser.add_argument("--historical-r-library", type=lambda value: Path(value).resolve(),
                    help="Use the protected R build with the #244 console for the interrupted first send.")
parser.add_argument("--capture", default="full", choices=("full", "minimal"))
parser.add_argument("--stream", action="store_true", help="Exercise the new configured V19 route.")
parser.add_argument("--local-stop", action="store_true", help="Stop the paused V19 run locally.")
parser.add_argument("--legacy-size", action="store_true", help="Probe the V16 File ceiling.")
settings = parser.parse_args()
if settings.local_stop and not settings.stream or settings.legacy_size and settings.stream:
    parser.error("Use --local-stop with V19 and --legacy-size with V16.")
backend, console, r_library, scratch = (settings.backend, settings.console, settings.r_library, settings.scratch)
mode = settings.mode
if settings.historical_r_library and (mode != "interrupted" or not settings.other_console):
    parser.error("Historical recovery requires interrupted mode and the newer --other-console.")
base = Path(__file__).resolve().parent
source = base.parent
runpy.run_path(str(source / ".github/scripts/check-installed-backend.py"))["block_sockets"]()
sys.path.insert(0, str(backend))
from scripts.gemini_batch_fixture import Service

root = Path(tempfile.mkdtemp(prefix='pairwise-gemini-', dir=scratch))
service = Service(root)
service.set('model', f'models/{settings.model}')
if mode == 'interrupted':
    service.set('configured_cut', 'create')
elif mode == 'lost':
    service.set('configured_cut', 'lost_create')
shim = root / 'fixture.py'
shim.write_text('''
import contextlib
import io
import json
import os
import sys
from pathlib import Path

sys.path.insert(0, sys.argv.pop(1))
from scripts import gemini_batch_fixture as f

old = f.Service.request

async def request(self, request):
    response = await old(self, request)
    if self.get("force_pending") and str(request.url).endswith("/" + f.JOB):
        body = {"name": f.JOB, "done": False, "metadata": {
            "model": self.get("model"), "state": "BATCH_STATE_PENDING",
            "inputConfig": {"fileName": f.INPUT},
            "batchStats": {"requestCount": str(len(self.get("keys")))},
        }}
        return f.Response(200, stream=f.Parts(json.dumps(body).encode()))
    return response

f.Service.request = request
root = Path(sys.argv[2])
service = f.Service(root)
command = tuple(sys.argv[4:6])
proof = command == ("batch", "verify-gemini-preparation")
if proof:
    assert "GOOGLE_API_KEY" not in os.environ and "GEMINI_API_KEY" not in os.environ
    service.set("proof_invocations", (service.get("proof_invocations") or 0) + 1)
if command == ("batch", "submit"):
    service.set("submit_invocations", (service.get("submit_invocations") or 0) + 1)
buffer = io.StringIO()

try:
    with contextlib.redirect_stdout(buffer):
        f.main()
finally:
    output = buffer.getvalue()
    try:
        report = json.loads(output)
    except (ValueError, AttributeError):
        report = None
    if isinstance(report, dict):
        if report.get("error"):
            (root / "last-error.json").write_text(json.dumps(report["error"]))
        if proof and report["status"] == "ok":
            fault = service.get("proof_fault")
            if fault:
                if fault == "run_id":
                    report[fault] = "wrong-run"
                elif fault == "source_manifest_sha256":
                    report["data"][fault] = "0" * 64
                else:
                    report["data"][fault] = str(root / "wrong-path")
                output = json.dumps(report)
            else:
                service.set("verified_preparation", report["data"])
    sys.stdout.write(output)
    sys.stdout.flush()
''', encoding="utf-8")


def wrap(name, executable):
    wrapper = root / name
    wrapper.write_text('#!/bin/sh\nexec ' + shlex.join([
        str(executable.with_name("python")), "-IB", str(shim), str(backend),
        "configured-cli", str(root), str(executable),
    ]) + ' "$@"\n', encoding="utf-8")
    wrapper.chmod(0o755)
    return wrapper

wrapper = wrap("console", console)
other = wrap("other", settings.other_console) if settings.other_console else None
collector = other if settings.historical_r_library else wrapper
origin_library = settings.historical_r_library or r_library
env = {'PATH':'/usr/bin:/bin', 'HOME':str(root), 'R_ENVIRON':'/dev/null', 'R_ENVIRON_USER':'/dev/null', 'R_PROFILE':'/dev/null', 'R_PROFILE_USER':'/dev/null', 'LANG':'C.UTF-8'}

def run(script, phase='', selected=wrapper, case=root, library=r_library):
    libraries = os.pathsep.join((str(library), os.environ.get('R_LIBS_USER', '')))
    p = subprocess.run([
        '/usr/bin/Rscript', '--vanilla', str(base / script), str(case), str(selected),
        str(source), mode, phase, settings.model, settings.effort, settings.capture,
        "stream" if settings.stream else "ordinary",
    ], env={**env, "R_LIBS_USER": libraries}, text=True, capture_output=True, timeout=120)
    print(script, phase, p.returncode, p.stdout, p.stderr, flush=True)
    if p.returncode:
        raise SystemExit(p.returncode)

def unchanged(phase):
    before = service.calls()
    dispatches = service.get('configured_dispatches')
    diagnostic = root / 'last-error.json'
    diagnostic.unlink(missing_ok=True)
    run('check-gemini-comparative-phase.R', phase, selected=collector)
    if phase != 'duplicate':
        assert diagnostic.exists(), phase
        detail = json.loads(diagnostic.read_text())
        expected = ('Configured Gemini credential differs from the original submission'
                    if phase in ('changed-key', 'changed-source', 'both-keys')
                    else 'durable run integrity or storage operation failed')
        category = 'validation' if phase in ('changed-key', 'changed-source', 'both-keys') else 'execution'
        assert detail == {'category': category, 'message': expected, 'retryable': False}, (phase, detail)
        print('BACKEND_DIAGNOSTIC', phase, detail, flush=True)
    assert service.calls() == before, (phase, before, service.calls())
    assert service.get('configured_dispatches') == dispatches, phase
    print('LEDGER_UNCHANGED', phase, before, flush=True)

def snapshot(store):
    return {path.relative_to(store): hashlib.sha256(path.read_bytes()).hexdigest()
            if path.is_file() else None for path in store.rglob("*")}


def check_upload():
    (run,) = (root / "store/runs").iterdir()
    manifest = json.loads((run / "manifest.json").read_bytes())
    generation = {"max_output_tokens": 2048}
    if settings.effort:
        generation["reasoning"] = {"effort": settings.effort}
    assert manifest["generation"]["settings"] == generation
    assert manifest["schema_version"] == (19 if settings.stream else 16)
    if settings.stream:
        assert manifest["max_result_file_bytes"] == 8 * 1024**2
    records = {}
    for path in (run / "objects").glob("*/*"):
        raw = path.read_bytes()
        if not raw.startswith(b'{"key":'):
            continue
        for row in raw.splitlines(keepends=True):
            value = json.loads(row)
            if set(value) == {"key", "request"} and value["key"] in service.get("keys"):
                records[value["key"]] = row
    rows = [records[key] for key in service.get("keys")]
    assert len(rows) == 3 and len(set(rows)) == 3
    for index, row in enumerate(rows):
        request = json.loads(row)["request"]
        assert set(request) == {"contents", "generationConfig"}
        (message,) = request["contents"]
        assert message["role"] == "user"
        (part,) = message["parts"]
        first, second = ("First", "Second") if index != 1 else ("Second", "First")
        assert part["text"].index(f"{first} invented essay.") < part["text"].index(f"{second} invented essay.")
        if settings.stream:
            assert "opening supports a proposal to reduce food waste" in part["text"]
        expected = {
            "candidateCount": 1,
            "maxOutputTokens": 2048,
            "responseMimeType": "application/json",
            "responseJsonSchema": {
                "type": "object", "properties": {"winner_id": {"type": "string",
                                                                  "enum": ["essay_01", "essay_02"]}},
                "required": ["winner_id"], "propertyOrdering": ["winner_id"],
                "additionalProperties": False,
            },
        }
        if settings.effort:
            expected["thinkingConfig"] = {"thinkingLevel": settings.effort.upper()}
        assert request["generationConfig"] == expected
    digest = hashlib.sha256(b"".join(rows)).hexdigest()
    assert base64.b64decode(service.get("digest")).decode() == digest
    print("EXACT_UPLOAD_SHA256", settings.model, settings.effort or "omitted", digest, flush=True)


run('check-gemini-comparative-start.R', library=origin_library)
assert service.calls() == [] and service.get('configured_dispatches') is None
store = root / "store"
before = snapshot(store)
if settings.stream or (settings.effort and other and not settings.historical_r_library):
    if other:
        run('check-gemini-comparative-phase.R', 'incompatible-build', selected=other)
    run('check-gemini-comparative-phase.R', 'replaced-criteria')
    if settings.capture == "full":
        run('check-gemini-comparative-phase.R', 'altered-sealed-criteria')
    for field in ("run_id", "store", "config", "source_manifest_sha256"):
        service.set("proof_fault", field)
        run('check-gemini-comparative-phase.R', 'bad-proof')
    service.set("proof_fault", None)
    probe = root / "refusal-probe"
    probe.mkdir()
    run('check-gemini-comparative-start.R', case=probe)
    probe_bytes = snapshot(probe / "store")
    run('check-gemini-comparative-phase.R', 'altered-configuration', case=probe)
    assert snapshot(probe / "store") == probe_bytes
assert snapshot(store) == before
assert service.calls() == [] and service.get('configured_dispatches') is None
assert service.get('submit_invocations') is None
run('check-gemini-comparative-phase.R', 'submit', library=origin_library)
service.set('configured_cut', None)
assert service.calls() == ['start','finalize','input','create']
assert service.get('submit_invocations') == 1
if not settings.historical_r_library:
    (manifest,) = store.glob("runs/*/manifest.json")
    assert service.get("verified_preparation") == {
        "preparation_proof_version": 1,
        "store": str(store),
        "config": str(store / "pairwise-batch-config.json"),
        "source_manifest_sha256": hashlib.sha256(manifest.read_bytes()).hexdigest(),
    }
if settings.capture == "full":
    check_upload()
if mode == 'lost':
    unchanged('duplicate')
    run('check-gemini-comparative-phase.R', 'unresolved', selected=collector)
    assert service.calls() == ['start','finalize','input','create']
    assert service.get('configured_dispatches') == 4
    assert service.get('submit_invocations') == 1
    raise SystemExit(0)
operations = list(store.glob('runs/*/batch/operations/*.json'))
(receipt,) = (path for path in operations
              if json.loads(path.read_bytes()).get('remote_id') == 'batches/Synthetic_Job')
original_receipt = receipt.read_bytes()
guard_ledger = service.calls()
run("check-gemini-comparative-phase.R", "guards", selected=collector)
assert service.calls() == guard_ledger
for phase in ('duplicate','changed-key','changed-source','both-keys'):
    unchanged(phase)
if not settings.stream and not settings.legacy_size:
    service.set('force_pending', True)
    before = service.calls()
    dispatches = service.get('configured_dispatches')
    run('check-gemini-comparative-phase.R', 'pending', selected=collector)
    after = service.calls()
    assert after[:len(before)] == before and after[len(before):] and set(after[len(before):]) == {'job'}
    assert after.count('create') == 1
    assert service.get('configured_dispatches') == dispatches + len(after) - len(before)
    print('PENDING_ORIGINAL_JOB_POLLS', after[len(before):], flush=True)
    service.set('force_pending', False)
keys = service.get('keys'); rows = []
usage = {"promptTokenCount": 7, "candidatesTokenCount": 3, "totalTokenCount": 10}
if settings.effort:
    usage.update(thoughtsTokenCount=2, totalTokenCount=12)
for index, key in enumerate(keys):
    row_usage = dict(usage)
    if settings.stream and index != 1:
        row_usage["cachedContentTokenCount"] = 0
    rows.append({"key": key, "response": {
        "candidates": [{"finishReason": "STOP", "content": {"role": "model",
                        "parts": [{"text": json.dumps({"winner_id": "essay_01"})}]}}],
        "modelVersion": settings.model, "usageMetadata": row_usage,
    }})
def result_file(frame_width):
    return "".join(json.dumps(row).ljust(frame_width) + "\n" for row in reversed(rows))

if settings.legacy_size:
    service.set("result", result_file(26_000))
    run("check-gemini-comparative-phase.R", "legacy-size", selected=collector)
    assert "file" in service.calls() and "media" not in service.calls()
    assert service.calls().count("create") == 1
    print("V16_REFUSED_FILE_ABOVE_64_KIB_BEFORE_MEDIA", flush=True)
    raise SystemExit(0)

result = result_file(185_000 if settings.stream else 0)
service.set("result", result)
if settings.stream:
    assert 128 * 1024 < len(result.encode()) < 8 * 1024**2
    service.set("result_checksum", "body")
    service.set("configured_media_chunks", True)
    service.set("configured_media_cut_bytes", 196_608)
    service.set("configured_cut", "media")
    for phase in ("initial", "automatic", "automatic"):
        run("check-gemini-comparative-phase.R", phase, selected=collector)
    paused = service.calls()
    assert paused.count("media") == 3, paused
    run("check-gemini-comparative-phase.R", "original-cut", selected=collector)
    run("check-gemini-comparative-phase.R", "paused", selected=collector)
    assert service.calls() == paused
    if settings.local_stop:
        subprocess.run([console, "runs", "cancel", "--run", "001", "--store", store, "--json"],
                       cwd=root, env=env, check=True, capture_output=True, timeout=30)
        run("check-gemini-comparative-phase.R", "local-stop", selected=collector)
        assert service.calls() == paused and receipt.read_bytes() == original_receipt
        print("LOCAL_STOP_NO_PROVIDER_READS", flush=True)
        raise SystemExit(0)
    run("check-gemini-comparative-phase.R", "budget", selected=collector)
    assert service.calls().count("media") == 3
    run("check-gemini-comparative-phase.R", "explicit", selected=collector)
    assert service.calls().count("media") == 4
    paused_again = service.calls()
    run("check-gemini-comparative-phase.R", "paused", selected=collector)
    assert service.calls() == paused_again
    service.set("configured_cut", None)
run('check-gemini-comparative-finish.R', selected=collector)
if settings.stream:
    assert service.calls().count("media") == 5
    print(f"V19 {settings.model}: {len(result.encode())} bytes, four interruptions, five downloads", flush=True)
before = service.calls()
cut_bytes = snapshot(store)
run('check-gemini-comparative-reopen.R', selected=collector)
if collector != wrapper:
    run('check-gemini-comparative-reopen.R', selected=wrapper)
assert snapshot(store) == cut_bytes
assert service.calls() == before and before.count('create') == 1
assert receipt.read_bytes() == original_receipt
try:
    value = json.loads(original_receipt); value['remote_id'] = 'batches/Synthetic_Mismatch'
    receipt.write_text(json.dumps(value))
    unchanged('receipt-mismatch')
finally:
    receipt.write_bytes(original_receipt)
run('check-gemini-comparative-reopen.R', selected=collector)
assert service.calls() == before
unchanged('altered-source')
run('check-gemini-comparative-reopen.R', selected=collector)
assert service.calls() == before
assert service.get('submit_invocations') == 1
print('FINAL_LEDGER', service.calls(), flush=True)
