"""Reproduce the #350 live import gaps against the verified installed wheel."""

import hashlib
import json
import os
from pathlib import Path
import runpy
import subprocess
import sys
import tempfile


REPO = Path(__file__).resolve().parents[1]
TRAIT = "overall_writing_quality"
ORIGINAL = ["001", "002"]


def install_transport():
    """Replace only the credential resolver and SDK transport in fixture children."""
    from types import SimpleNamespace

    import httpx2
    from judgmentllm.providers import openai

    def fixture_identity(provider):
        assert provider == "openai"
        return SimpleNamespace(_api_key=lambda: "inert-offline-placeholder")

    def respond(request):
        assert request.method == "POST" and request.url.path == "/v1/responses"
        counter = Path("fixture-calls.txt")
        call = int(counter.read_text()) + 1 if counter.exists() else 1
        counter.write_text(str(call))
        if call in (5, 6):
            raise httpx2.ReadTimeout("Synthetic response unavailable", request=request)
        winner = {2: "essay_02", 3: "essay_02", 4: "invalid"}.get(call, "essay_01")
        return httpx2.Response(200, request=request, json={
            "id": f"resp-synthetic-{call}", "object": "response", "created_at": 1,
            "status": "completed", "model": "gpt-6-luna",
            "output": [{
                "id": f"msg-synthetic-{call}", "type": "message", "role": "assistant",
                "status": "completed", "content": [{
                    "type": "output_text", "text": json.dumps({"winner_id": winner}),
                    "annotations": [],
                }],
            }],
            "usage": {"input_tokens": 20, "output_tokens": 10, "total_tokens": 30},
        })

    openai._resolve_credentials = fixture_identity
    httpx2.AsyncHTTPTransport = lambda **kwargs: httpx2.MockTransport(respond)


def json_line(record):
    return (json.dumps(record, ensure_ascii=False, separators=(",", ":")) + "\n").encode()


def sha256(data):
    return hashlib.sha256(data).hexdigest()


def verified_lines(path, commitment, count):
    data = path.read_bytes()
    assert len(data) == commitment["byte_length"] and sha256(data) == commitment["sha256"]
    lines = data.splitlines()
    assert len(lines) == count
    return lines


def probe(console, root, mode, env):
    root.mkdir()
    store = root / "store"
    fixtures = REPO / "tests/testthat/fixtures/compare-batch-350"
    samples = root / "items.jsonl"
    samples.write_bytes(json_line(dict(schema_version=1, item_id="001", text="Synthetic A café."))
                        + json_line(dict(schema_version=1, item_id="002", text="Synthetic B.")))
    schedule = {}
    for i in range(1, 8):
        occurrence = f"{i:03}"
        row = dict(schema_version=1, pair_id="01", pair_uid=occurrence,
                   left_item_id="001", right_item_id="002", trait_id=TRAIT,
                   original_order=ORIGINAL, presented_order=ORIGINAL[::-1] if i == 2 else ORIGINAL)
        if i > 1:
            row["source_pair_uid"] = "001"
        schedule[occurrence] = dict(row, repetition_index=max(i - 2, 0), is_reversal=i == 2)
    pairs = root / "pairs.jsonl"
    pairs.write_bytes(b"".join(map(json_line, schedule.values())))
    schedule_sha = sha256(pairs.read_bytes())
    assert schedule_sha == "a1ae8d4de7453bb94c9c960e88fab6a6273eaf8c5bed2c22eec553a20758e0fe"
    config = root / "config.json"
    config.write_bytes(json_line(dict(
        schema_version=3, task_kind="pairwise", provider="openai", endpoint="responses",
        model="gpt-6-luna", capture="minimal", input=str(samples), pairs=str(pairs),
        criteria=str(fixtures / "criteria_13_traits.yaml"),
        prompt=dict(file=str(fixtures / "cj_13_independent_score_only.txt"), structured_output="text"),
        execution=dict(mode=mode, grouping="independent", concurrency=1, cache_policy="off"),
    )))

    def cli(*args, exit_code=0, execution=False, use_store=True):
        child_env = dict(env)
        if execution:
            child_env["PYTHONPATH"] = str(root.parent / "transport")
        store_args = ("--store", store) if use_store else ()
        process = subprocess.run(
            [console, *args, *store_args, "--json"], cwd=root, env=child_env,
            capture_output=True, timeout=30, check=False,
        )
        assert process.returncode == exit_code, (args, process.stdout, process.stderr)
        document = json.loads(process.stdout)
        assert document["schema_version"] == 1
        return document

    run = cli("run", "--config", config, exit_code=3, execution=True)
    assert run["run_status"] == "partial"
    ref = ("--run", run["run_id"])
    source = Path(run["artifacts"]["manifest"]).read_bytes()
    seal = sha256(source)
    manifest = json.loads(source)
    assert manifest["schema_version"] == 4 and manifest["execution"]["mode"] == mode
    pair_source, = (entry for entry in manifest["sources"] if entry["role"] == "pair")
    assert pair_source["raw_sha256"] == schedule_sha and pair_source["record_count"] == 7
    preview = cli("templates", "preview", "--config", config, "--pair-uid", "005", use_store=False)
    commitment = preview["data"]["output_commitment"]
    assert commitment["contract"]["pair"]["pair_uid"] == "005"
    assert {"task_id", "request_uid", "attempt_id"}.isdisjoint(
        commitment.keys() | commitment["contract"]["pair"].keys()
    )

    def canonical_export(*option):
        export = cli("results", "export", *ref, *option)
        data = export["data"]
        assert export["run_id"] == run["run_id"] and data["incomplete_source"]
        file, = data["files"]
        lines = verified_lines(Path(export["artifacts"]["export"]), file, data["row_count"])
        return data["result_high_water_mark"], {sha256(line): json.loads(line) for line in lines}

    before_high, before = canonical_export()
    by_occurrence = {row["pair_uid"]: row for row in before.values()}
    assert before_high == len(before) == 5
    assert set(by_occurrence) == {"001", "002", "003", "004", "007"}
    for occurrence, winner in zip(("001", "002", "003", "004", "007"),
                                  ("001", "001", "002", None, "001"), strict=True):
        row = by_occurrence[occurrence]
        assert row["schema_version"] == 1 and row["manifest_sha256"] == seal
        assert row["run_id"] == run["run_id"] and row["mode"] == mode
        assert row["pair_id"] == "01" and row["trait_id"] == TRAIT
        assert row["original_order"] == ORIGINAL
        assert row["presented_order"] == schedule[occurrence]["presented_order"]
        assert row["winner_id"] == winner and row["status"] == ("complete" if winner else "invalid")
        assert row["p_left"] is row["p_right"] is row["confidence"] is None
    assert len({row["task_id"] for row in before.values()}) == 5

    invalid = by_occurrence["004"]
    retried = cli("resume", *ref, "--config", config, "--retry-task", invalid["task_id"],
                  "--retry-id", "p2-offline-retry", exit_code=3, execution=True)
    assert retried["run_id"] == run["run_id"] and retried["run_status"] == "partial"
    assert (root / "fixture-calls.txt").read_text() == "8"
    for path in (samples, pairs, config):
        path.unlink()

    after_high, after = canonical_export()
    assert after_high == len(after) == 6 and before.keys() < after.keys()
    assert canonical_export("--high-water-mark", str(before_high)) == (before_high, before)
    new_key, = after.keys() - before.keys()
    retry = after[new_key]
    for key in ("pair_uid", "task_id", "request_uid", "manifest_sha256", "original_order", "presented_order"):
        assert retry[key] == invalid[key]
    assert retry["attempt_id"] != invalid["attempt_id"]
    assert retry["status"] == "complete" and retry["winner_id"] == "001"

    crosswalk = cli("batch", "crosswalk", *ref, exit_code=2)
    assert crosswalk["error"]["message"] == "crosswalk requires a sealed pairwise Batch run"
    status = cli("runs", "status", *ref)
    assert status["data"]["attempts"] == 8 and status["data"]["results"] == 6
    assert status["data"]["unresolved_submissions"] == 2
    if mode == "live":
        provenance = cli("results", "provenance", *ref, exit_code=2)
        assert provenance["error"]["category"] == "validation"
        assert "bundle_id" not in provenance["data"] and provenance["artifacts"].get("export") is None
        print("live: eight attempts, six normalized rows, no public physical or membership cut")
        return

    provenance = cli("results", "provenance", *ref)["data"]["manifest"]
    assert provenance["schema_version"] == provenance["normalized_result_schema"] == 1
    assert provenance["kind"] == "generative_bulk_live" and provenance["run_id"] == run["run_id"]
    assert provenance["source_manifest_sha256"] == seal and provenance["result_high_water_mark"] == after_high
    physical, = (entry for entry in provenance["files"] if entry["name"] == "physical.jsonl")
    artifact = physical["artifact"]
    path = Path(run["artifacts"]["run_directory"]) / artifact["relative_path"]
    attempts = list(map(json.loads, verified_lines(path, artifact, physical["rows"])))
    assert len({record["attempt_id"] for record in attempts}) == len(attempts) == 8
    assert provenance["usage_high_water_mark"] == 8
    unknown_tasks = set()
    remaining_results = {
        (row["attempt_id"], row["request_uid"], row["task_id"]): row for row in after.values()
    }
    for attempt in attempts:
        member, = attempt["members"]
        assert attempt["run_id"] == run["run_id"]
        assert attempt["selected_usage"]["invocation_kind"] == "managed_bulk_live"
        assert attempt["selected_usage"]["attempt_id"] == attempt["attempt_id"]
        assert attempt["selected_usage"]["request_uid"] == attempt["request_uid"]
        digest = member["result_sha256"]
        if digest is None:
            assert attempt["attempt_state"] == "uncertain" and attempt["certainty"] == "unknown"
            assert "pair_uid" not in attempt
            assert member["result_seq"] is None
            assert set(member) == {"schema_version", "task_id", "result_seq", "result_sha256"}
            assert attempt["selected_usage"]["input_tokens"] is None
            unknown_tasks.add(member["task_id"])
            continue
        key = (attempt["attempt_id"], attempt["request_uid"], member["task_id"])
        row = remaining_results.pop(key)
        assert member["result_seq"] is not None and len(digest) == 64
        assert attempt["attempt_number"] == (2 if row == retry else 1)
        assert attempt["selected_usage"]["input_tokens"] == 20
        assert attempt["selected_usage"]["output_tokens"] == 10
    assert not remaining_results and len(unknown_tasks) == 2
    assert unknown_tasks.isdisjoint(row["task_id"] for row in after.values())
    print("bulk_live: eight physical attempts, six linked results, two uncertain task IDs without occurrence IDs")


def main():
    if not __debug__:
        raise SystemExit("Run the audit with Python assertions enabled.")
    console = Path(sys.executable).with_name("judgmentllm")
    if not console.is_file():
        raise SystemExit("Run with the Python interpreter from the verified JudgmentLLM installation.")
    runpy.run_path(str(REPO / ".github/scripts/check-installed-backend.py"))["block_sockets"]()
    with tempfile.TemporaryDirectory(prefix="pairwise-p2-v3-live-") as tmp:
        root = Path(tmp)
        transport = root / "transport"
        transport.mkdir()
        (transport / "sitecustomize.py").write_text(
            f"import runpy\nrunpy.run_path({str(Path(__file__).resolve())!r})['install_transport']()\n",
            encoding="utf-8",
        )
        home = root / "home"
        home.mkdir()
        env = dict(HOME=str(home), PATH=os.defpath, LC_ALL="C.UTF-8", PYTHONDONTWRITEBYTECODE="1")
        pin = json.loads((REPO / "inst/judgmentllm-compatibility.json").read_bytes())["backend"]
        version = subprocess.check_output([console, "--version"], cwd=root, env=env, text=True).strip()
        assert version == f"judgmentllm {pin['version']}"
        print(version, flush=True)
        for mode in ("live", "bulk_live"):
            probe(console, root / mode, mode, env)


if __name__ == "__main__":
    main()
