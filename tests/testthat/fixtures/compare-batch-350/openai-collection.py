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

if action == "admit":
    from judgmentllm.config import load_run_spec

    console, seal, reverse, repeat = args
    store = root / "store"
    service.configure(store, load_run_spec(store / "pairwise-batch-config.json"))
    with service.connect() as db:
        db.executemany("UPDATE outputs SET text=? WHERE member=?", [
            ('{"winner_id":"essay_02"}', key) for key in (reverse, repeat)
        ])
    service.set("initial_status", "in_progress")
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
elif action == "settle":
    with service.connect() as db:
        db.execute("UPDATE jobs SET body=json_set(body,'$.status','completed') WHERE id='batch_1'")
elif action == "events":
    assert not (root / "forbidden-io").exists()
    print(json.dumps([event for event in service.events() if event[0] != "KEYRING"]))
else:
    raise SystemExit("Unsupported fixture operation")
