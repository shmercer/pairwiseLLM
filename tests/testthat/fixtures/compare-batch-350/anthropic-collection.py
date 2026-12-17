"""Drive the verified JudgmentLLM #210 synthetic service from installed R tests."""

import hashlib
import json
import os
import re
import runpy
import sys
from pathlib import Path
from unittest.mock import patch

from judgmentllm.execution import anthropic_batch

action, source, root, *args = sys.argv[1:]
source = Path(source)
os.chdir(root)
fixture = runpy.run_path(str(source / "scripts/anthropic_batch_fixture.py"))
service = fixture["Service"](Path("service.sqlite"))

if action == "events":
    print(json.dumps(service.events()))
elif action == "original-post-summary":
    bodies = [service.body(ordinal) for ordinal in (1, 2)]
    print(json.dumps([
        {"bytes": len(body), "sha256": hashlib.sha256(body).hexdigest(),
         "custom_ids": [request["custom_id"] for request in json.loads(body)["requests"]]}
        for body in bodies
    ]))
elif action == "body" or action.startswith("body-"):
    ordinal = 1 if action == "body" else int(action.removeprefix("body-"))
    print(service.body(ordinal).decode())
elif action in ("retry-settings", "wave-settings"):
    for name, value in json.loads(Path(f"{action}.json").read_text()).items():
        service.set(name, value)
elif action == "retry-body":
    print(service.body(2).decode())
elif action in ("retry-usage", "wave-usage"):
    requests = json.loads(service.body(2))["requests"]
    overrides = {}
    for index, row in enumerate(service.result_rows(2, requests, False)):
        row["result"]["message"]["usage"]["cache_read_input_tokens"] = 0
        overrides[str(index)] = json.dumps(row)
    service.set("wire_overrides", overrides)
elif action == "configure":
    service.set("pairwise", True)
elif action == "settle":
    requests = json.loads(service.body())["requests"]
    repeat, reversal, _ = service.result_rows(1, requests, False)
    for row in (repeat, reversal):
        row["result"]["message"]["content"][0]["text"] = '{"winner_id":"essay_02"}'
    service.set("wire_overrides", {"0": json.dumps(repeat), "1": json.dumps(reversal)})
elif action == "console":
    console, *arguments = args
    command = arguments[:2]
    recovery_only = Path("recovery-only").is_file()
    waves = Path("wave-settings.json").is_file()
    if recovery_only and not (
        arguments == ["--version"]
        or arguments == ["installed-identity", "--json"]
        or command == ["batch", "create-proof"]
    ):
        Path("forbidden-io").touch()
        raise AssertionError("Unexpected command during local receipt recovery")
    retry = command == ["batch", "retry"] and "--inspect" not in arguments
    if retry and Path("omit-retry-selector").is_file():
        assert "--request-uid-file" not in arguments
        assert not any(arg.startswith("--request-uid=") for arg in arguments)
    elif retry and Path("portable-retry").is_file():
        assert arguments.count("--request-uid-file") == 1
        assert not any(arg.startswith("--request-uid=") for arg in arguments)
        selector = Path(arguments[arguments.index("--request-uid-file") + 1])
        assert selector.is_absolute()
        assert selector.stat().st_mode & 0o777 == 0o600
        assert selector.parent.stat().st_mode & 0o777 == 0o700
        assert re.fullmatch(rb"(request-[0-9a-f]{64}\n)+", selector.read_bytes())
    else:
        assert "--request-uid-file" not in arguments
    remote = retry or command in (["batch", "submit"], ["batch", "resume"]) or (
        command == ["batch", "collect"] and "--help" not in arguments
    )
    controls = Path("collect-controls.jsonl")
    if command == ["batch", "collect"] and remote and controls.exists():
        options = [arg.split("=", 1)[0] for arg in arguments]
        limits = [arg for arg in options if arg in ("--max-result-rows", "--max-io-steps")]
        with controls.open("a") as stream:
            stream.write(json.dumps(limits) + "\n")
    key = os.environ.get("ANTHROPIC_API_KEY")
    assert key is None or remote
    assert "OPENAI_API_KEY" not in os.environ
    assert "DBUS_SESSION_BUS_ADDRESS" not in os.environ
    assert not any("synthetic-anthropic" in arg or "--anthropic-study-seal" in arg for arg in arguments)
    if retry or (not waves and (command == ["batch", "retry"] or
                               command == ["batch", "collect"] and remote)):
        assert any(arg.startswith("--expected-create-proof-sha256=") for arg in arguments)
    mode = {
        None: "closed",
        "synthetic-anthropic-carrier-alpha-key": "ordinary",
        "synthetic-anthropic-replaced-key": "ordinary-replaced",
    }[key]
    fault_file = Path("fault")
    fault = fault_file.read_text().strip() if remote and fault_file.exists() else ""
    if recovery_only and command == ["batch", "create-proof"]:
        fault = "forbid_ordinary_auth"
    resolve = anthropic_batch._resolve_credentials

    def record_lookup(*args, **kwargs):
        service.record("LOOKUP", "anthropic")
        return resolve(*args, **kwargs)

    bootstrap = source / "tests/fixtures/anthropic_study_batch_cli.py"
    sys.argv = [str(bootstrap), console, "wheel", mode, fault, *arguments]
    with patch.object(anthropic_batch, "_resolve_credentials", record_lookup):
        runpy.run_path(str(bootstrap), run_name="__main__")
else:
    raise AssertionError("Unknown synthetic Batch fixture action")
