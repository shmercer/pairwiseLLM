"""Drive the pinned upstream private fixture for the installed R check."""

import json
import os
import subprocess
import sys
from pathlib import Path

action, fixture, directory, *args = sys.argv[1:]
root = Path(directory)
sys.path.insert(0, str(Path(fixture).parent))
from openai_batch_fixture import Service

service = Service(root / "service.sqlite")


def configure(reverse, repeat):
    from judgmentllm.config import load_run_spec

    store = root / "store"
    service.configure(store, load_run_spec(store / "pairwise-batch-config.json"))
    with service.connect() as db:
        db.executemany("UPDATE outputs SET text=? WHERE member=?", [
            ('{"winner_id":"essay_02"}', key) for key in (reverse, repeat)
        ])
    service.set("initial_status", "in_progress")
    return store


if action == "configure-ordinary":
    reverse, repeat, disposition = args
    configure(reverse, repeat)
    service.set("lose_create_ack", disposition == "lose-create-ack")
elif action == "admit":
    console, seal, reverse, repeat = args
    store = configure(reverse, repeat)
    service.set("keyring_case", "original")
    service.set("native_comparative_fixture", True)
    env = {"PATH": os.environ["PATH"], "HOME": str(root), "TMPDIR": str(root),
           "JUDGMENTLLM_TEST_OPENAI_STUDY": "1", "JUDGMENTLLM_TEST_OPENAI_KEYRING": "1"}
    command = [sys.executable, fixture, "cli", str(root), console, "batch"]
    selection = ["--run", "001", "--store", str(store), "--json"]
    try:
        approved = subprocess.run(command + ["approve-openai-submit", *selection,
            "--manifest-sha256", seal, "--credential-selector", "provider=openai",
            "--expires-at", "2500-01-01T00:00:00+00:00", "--max-members", "3",
            "--max-input-bytes", "100000", "--max-output-tokens", "2048"],
            env=env, capture_output=True, text=True, timeout=30)
        assert approved.returncode == 0, approved.stdout + approved.stderr
        assert json.loads(approved.stdout)["status"] == "ok"
        env["JUDGMENTLLM_TEST_OPENAI_CUT"] = "create_receipt"
        accepted = subprocess.run(command + ["submit", *selection, "--openai-keyring-seal", seal],
                                  env=env, capture_output=True, text=True, timeout=30)
        assert accepted.returncode == 77 and not accepted.stdout, accepted.stdout + accepted.stderr
    finally:
        service.set("native_comparative_fixture", False)
        service.set("comparative_read_only", True)
    assert not (root / "forbidden-io").exists()
elif action in {"settle", "settle-with-failure"}:
    with service.connect() as db:
        db.execute("UPDATE jobs SET body=json_set(body,'$.status','completed') WHERE id='batch_1'")
        if action == "settle-with-failure":
            (member,) = args
            ((original,),) = db.execute("SELECT body FROM files WHERE id='file-output_1'").fetchall()
            rows = [json.loads(line) for line in original.splitlines()]
            (row,) = [row for row in rows if row["custom_id"] == member]
            row.update(response=None, error={"code": "request_failed", "message": "synthetic failure"})
            body = "".join(json.dumps(row) + "\n" for row in rows).encode()
            db.execute("UPDATE files SET body=?, declared=? WHERE id='file-output_1'",
                       (body, len(body)))
elif action == "read-only":
    service.set("comparative_read_only", True)
elif action == "ordinary-wire":
    (model,) = args
    with service.connect() as db:
        ((upload,),) = db.execute("SELECT body FROM files WHERE purpose='batch'").fetchall()
        assert db.execute("SELECT id FROM jobs").fetchall() == [("batch_1",)]
    rows = [json.loads(line) for line in upload.splitlines()]
    for row in rows:
        assert row["method"] == "POST" and row["url"] == "/v1/responses"
        body = row["body"]
        assert body["model"] == model
        assert not {"reasoning", "temperature", "top_p"}.intersection(body)
        assert body["service_tier"] == "default"
        assert body["prompt_cache_options"] == {"mode": "explicit"}
        format_ = body["text"]["format"]
        assert format_["type"] == "json_schema" and format_["strict"] is True
        schema = format_["schema"]
        assert schema["type"] == "object" and schema["additionalProperties"] is False
        assert schema["required"] == ["winner_id"]
        assert schema["properties"] == {
            "winner_id": {"type": "string", "enum": ["essay_01", "essay_02"]}
        }
    print(json.dumps({row["custom_id"]: row["body"]["max_output_tokens"] for row in rows}))
elif action == "ordinary-privacy":
    from hashlib import sha256

    for path in (root / "store").rglob("*"):
        if path.is_file():
            content = path.read_bytes()
            for secret in (b"synthetic-batch-key", b"synthetic-replacement-key"):
                assert secret not in content and sha256(secret).hexdigest().encode() not in content
elif action == "events":
    assert not (root / "forbidden-io").exists()
    print(json.dumps([event for event in service.events() if event[0] != "KEYRING"]))
else:
    raise SystemExit("Unsupported fixture operation")
