"""Produce offline #350 fixtures using the verified installed console."""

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
    import asyncio
    from types import SimpleNamespace

    import httpx2
    from judgmentllm.providers import openai

    class FixtureLoopPolicy(asyncio.DefaultEventLoopPolicy):
        def new_event_loop(self):
            loop = super().new_event_loop()

            def tick():
                loop.call_later(.03, tick)

            # Keep mocked completions moving if sandbox wakeups are delayed.
            tick()
            return loop

    def fixture_identity(provider):
        assert provider == "openai"
        return SimpleNamespace(_api_key=lambda: "inert-offline-placeholder")

    def respond(request):
        assert request.method == "POST" and request.url.path == "/v1/responses"
        counter = Path("fixture-calls.txt")
        call = int(counter.read_text()) + 1 if counter.exists() else 1
        counter.write_text(str(call))
        if Path("zero-results").exists() or call in (5, 6):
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

    asyncio.set_event_loop_policy(FixtureLoopPolicy())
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


def probe(console, root, mode, env, zero=False):
    root.mkdir()
    store = root / "store"
    fixtures = REPO / "tests/testthat/fixtures/compare-batch-350"
    samples = root / "items.jsonl"
    samples.write_bytes(json_line(dict(schema_version=1, item_id="001", text="Synthetic A café."))
                        + json_line(dict(schema_version=1, item_id="002", text="Synthetic B.")))
    schedule = {}
    for i in range(1, 2 if zero else 8):
        occurrence = f"{i:03}"
        row = dict(schema_version=1, pair_id="01", pair_uid=occurrence,
                   left_item_id="001", right_item_id="002", trait_id=TRAIT,
                   original_order=ORIGINAL, presented_order=ORIGINAL[::-1] if i == 2 else ORIGINAL)
        if i > 1:
            row["source_pair_uid"] = "001"
        schedule[occurrence] = dict(row, reversal_group="008", repetition_index=max(i - 2, 0),
                                    is_reversal=i == 2)
    pairs = root / "pairs.jsonl"
    pairs.write_bytes(b"".join(map(json_line, schedule.values())))
    schedule_sha = sha256(pairs.read_bytes())

    config = root / "config.json"
    config.write_bytes(json_line(dict(
        schema_version=3, task_kind="pairwise", provider="openai", endpoint="responses",
        model="gpt-6-luna", capture="minimal", input=str(samples), pairs=str(pairs),
        criteria=str(fixtures / "criteria_13_traits.yaml"),
        prompt=dict(file=str(fixtures / "cj_13_independent_score_only.txt"), structured_output="text"),
        execution=dict(mode=mode, grouping="independent", concurrency=1, cache_policy="off"),
    )))

    def cli(*args, exit_code=0, execution=False):
        child_env = dict(env)
        if execution:
            child_env["PYTHONPATH"] = str(root.parent / "transport")
        process = subprocess.run(
            [console, *args, "--store", store, "--json"], cwd=root, env=child_env,
            capture_output=True, timeout=120, check=False,
        )
        assert process.returncode == exit_code, (args, process.stdout, process.stderr)
        document = json.loads(process.stdout)
        assert document["schema_version"] == 1
        return document

    if zero:
        (root / "zero-results").touch()
    run = cli("run", "--config", config, exit_code=3, execution=True)
    assert run["run_status"] == "partial"
    ref = ("--run", run["run_id"])
    run_directory = Path(run["artifacts"]["run_directory"])
    source = Path(run["artifacts"]["manifest"]).read_bytes()
    seal = sha256(source)
    manifest = json.loads(source)
    assert manifest["schema_version"] == 4 and manifest["execution"]["mode"] == mode
    pair_source, = (entry for entry in manifest["sources"] if entry["role"] == "pair")
    assert pair_source["raw_sha256"] == schedule_sha
    assert pair_source["record_count"] == len(schedule)

    def cut():
        data = cli("results", "provenance", *ref)["data"]
        manifest = data["manifest"]
        assert manifest == json.loads(Path(data["manifest_path"]).read_bytes())
        assert manifest["source_manifest_sha256"] == seal
        assert manifest["kind"] == f"generative_{mode}"
        files = {}
        for entry in manifest["files"]:
            if entry["name"] in ("occurrences.jsonl", "physical.jsonl"):
                artifact = entry["artifact"]
                lines = verified_lines(run_directory / artifact["relative_path"], artifact, entry["rows"])
                files[entry["name"]] = list(map(json.loads, lines))
        return manifest, files

    def canonical_export(*option):
        export = cli("results", "export", *ref, *option)
        data = export["data"]
        assert export["run_id"] == run["run_id"] and data["incomplete_source"]
        file, = data["files"]
        lines = verified_lines(Path(export["artifacts"]["export"]), file, data["row_count"])
        return data["result_high_water_mark"], {sha256(line): json.loads(line) for line in lines}

    def fixture_reference():
        (root / "fixture.json").write_bytes(json_line(dict(
            run_id=run["run_id"], seal=seal, schedule_sha256=schedule_sha,
        )))

    if zero:
        for path in (samples, pairs, config):
            path.unlink()
        manifest, files = cut()
        assert manifest["result_high_water_mark"] == 0
        assert canonical_export("--high-water-mark", "0") == (0, {})
        occurrence, = files["occurrences.jsonl"]
        attempt, = files["physical.jsonl"]
        member, = attempt["members"]
        assert occurrence["pair"]["pair_uid"] == "001"
        assert member["task_id"] == occurrence["task_id"]
        assert attempt["request_uid"] == occurrence["request_uid"]
        assert member["result_seq"] is member["result_sha256"] is None
        fixture_reference()
        print(f"{mode}: zero results, one sealed occurrence and one result-less attempt", flush=True)
        return

    initial_manifest, initial_files = cut()
    before_high, before = canonical_export("--high-water-mark", str(initial_manifest["result_high_water_mark"]))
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

    manifest, files = cut()
    assert manifest["result_high_water_mark"] == after_high
    assert manifest["bundle_id"] != initial_manifest["bundle_id"]
    assert manifest["event_high_water_mark"] > initial_manifest["event_high_water_mark"]
    occurrences = files["occurrences.jsonl"]
    assert occurrences == initial_files["occurrences.jsonl"]
    assert len({row["task_id"] for row in occurrences}) == len(schedule)
    assert len({row["request_uid"] for row in occurrences}) == len(schedule)
    for occurrence in occurrences:
        expected = {"source_pair_uid": None} | schedule[occurrence["pair"]["pair_uid"]]
        assert occurrence["pair"] == expected
    by_request = {row["request_uid"]: row for row in occurrences}
    attempts = files["physical.jsonl"]
    assert len({record["attempt_id"] for record in attempts}) == len(attempts) == 8
    assert [row for row in attempts if row["attempt_number"] == 1] == initial_files["physical.jsonl"]
    remaining = {(row["attempt_id"], row["request_uid"], row["task_id"]): row for row in after.values()}
    uncertain = set()
    for attempt in attempts:
        occurrence = by_request[attempt["request_uid"]]
        member, = attempt["members"]
        assert member["task_id"] == occurrence["task_id"]
        assert attempt["run_id"] == run["run_id"]
        usage = attempt["selected_usage"]
        assert usage["attempt_id"] == attempt["attempt_id"] and usage["request_uid"] == attempt["request_uid"]
        assert usage["invocation_kind"] == ("live" if mode == "live" else "managed_bulk_live")
        if member["result_seq"] is None:
            assert member["result_sha256"] is None
            assert attempt["attempt_state"] == "uncertain" and attempt["certainty"] == "unknown"
            assert usage["input_tokens"] is None
            uncertain.add(occurrence["pair"]["pair_uid"])
            continue
        row = remaining.pop((attempt["attempt_id"], attempt["request_uid"], member["task_id"]))
        assert row["pair_uid"] == occurrence["pair"]["pair_uid"]
        record = json.dumps([1, "normalized-result", row], ensure_ascii=False, sort_keys=True,
                            separators=(",", ":")).encode()
        assert member["result_sha256"] == sha256(record)
        assert attempt["attempt_number"] == (2 if row == retry else 1)
        assert attempt["authorization_id"] == ("p2-offline-retry" if row == retry else None)
        assert usage["input_tokens"] == 20 and usage["output_tokens"] == 10
    assert not remaining and uncertain == {"005", "006"}
    fixture_reference()
    print(f"{mode}: seven occurrences, eight attempts, six linked results including the retry", flush=True)


def main():
    if not __debug__:
        raise SystemExit("Run the audit with Python assertions enabled.")
    console = Path(sys.executable).with_name("judgmentllm")
    if not console.is_file():
        raise SystemExit("Run with the Python interpreter from the verified JudgmentLLM installation.")
    runpy.run_path(str(REPO / ".github/scripts/check-installed-backend.py"))["block_sockets"]()
    if len(sys.argv) == 2:
        root = Path(sys.argv[1]).resolve()
        root.mkdir()
        prepare_fixtures(console, root)
    else:
        assert len(sys.argv) == 1
        with tempfile.TemporaryDirectory(prefix="pairwise-p2-v3-live-") as tmp:
            prepare_fixtures(console, Path(tmp))


def prepare_fixtures(console, root):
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
        probe(console, root / f"{mode}-zero", mode, env, zero=True)


if __name__ == "__main__":
    main()
