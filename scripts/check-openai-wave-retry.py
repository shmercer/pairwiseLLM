"""Check installed public R wave retry with the exact backend's synthetic transport."""

import argparse
import json
import os
import re
import runpy
import shlex
import subprocess
import sys
import tempfile
from hashlib import sha256
from pathlib import Path

KEY = "synthetic-batch-key"
REPLACEMENT = "synthetic-replacement-key"
POSTS = [("POST", "/v1/files"), ("POST", "/v1/batches")]


def fixture_cli(fixture_path, root, console, args):
    import importlib.util

    if args[:2] == ["batch", "retry"]:
        selected = [arg for arg in args if arg.startswith("--request-uid=")]
        portable = (Path(root) / "portable-retry").exists()
        omitted = os.environ.get("JUDGMENTLLM_TEST_OPENAI_CUT") == "without-retry-selector"
        if portable and "--inspect" not in args and not omitted:
            assert not selected and args.count("--request-uid-file") == 1
            selector = Path(args[args.index("--request-uid-file") + 1])
            assert selector.is_absolute() and " " in str(selector)
            assert selector.stat().st_mode & 0o777 == 0o600
            assert selector.parent.stat().st_mode & 0o777 == 0o700
            assert re.fullmatch(rb"(request-[0-9a-f]{64}\n)+", selector.read_bytes())
        else:
            assert "--request-uid-file" not in args
            if omitted:
                assert not selected

    spec = importlib.util.spec_from_file_location("openai_batch_fixture", fixture_path)
    fixture = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = fixture
    spec.loader.exec_module(fixture)
    original = fixture.Service.request

    def request(self, req):
        if req.method == "POST" and req.url.path == "/v1/batches":
            body, _ = self.file(json.loads(req.content)["input_file_id"])
            with self.connect() as db:
                db.executemany("INSERT OR IGNORE INTO outputs VALUES (?,?)", [
                    (json.loads(row)["custom_id"], '{"winner_id":"essay_01"}')
                    for row in body.splitlines()
                ])
        return original(self, req)

    fixture.Service.request = request
    sys.argv = [fixture_path, "cli", root, console, *args]
    fixture.main()


def set_job_status(service, index, status):
    with service.connect() as db:
        job_id = f"batch_{index}"
        job = json.loads(db.execute("SELECT body FROM jobs WHERE id=?", (job_id,)).fetchone()[0])
        job["status"] = status
        db.execute("UPDATE jobs SET body=? WHERE id=?", (json.dumps(job), job_id))


def expire(service, index, keep):
    body, _ = service.file(f"file-output_{index}")
    rows = {json.loads(line)["custom_id"]: line for line in body.splitlines(keepends=True)}
    assert keep <= rows.keys()
    good = b"".join(rows[key] for key in rows if key in keep)
    failed = rows.keys() - keep
    errors = b"".join(json.dumps({
        "custom_id": key, "response": None,
        "error": {"code": "batch_expired", "message": "Synthetic expiration"},
    }).encode().ljust(256) + b"\n" for key in sorted(failed))
    service.file(f"file-output_{index}", body=good, declared=len(good))
    service.file(f"file-error_{index}", body=errors, declared=len(errors))
    set_job_status(service, index, "expired")
    return failed


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("fixture", "r_library", "scratch"):
        parser.add_argument(name, type=lambda path: Path(path).resolve())
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--partitioned", action="store_true", help="use the verified #263 pin")
    mode.add_argument("--portable", action="store_true", help="use the verified #265 pin")
    mode.add_argument("--timed", action="store_true", help="use the verified #272 retry wait pin")
    options = parser.parse_args()
    script = Path(__file__).resolve()
    console = Path(sys.executable).with_name("judgmentllm")
    assert console.is_file()
    runpy.run_path(str(script.parent.parent / ".github/scripts/check-installed-backend.py"))["block_sockets"]()
    Service = runpy.run_path(str(options.fixture))["Service"]
    root = Path(tempfile.mkdtemp(prefix="verified-retry-", dir=options.scratch))
    home, bin_dir = root / "home", root / "bin"
    home.mkdir()
    bin_dir.mkdir()
    if options.portable or options.timed:
        (root / "portable-retry").touch()
    service = Service(root / "service.sqlite")
    service.set("original_wave_members", 3)
    service.set("initial_status", "in_progress")
    wrapper = bin_dir / "judgmentllm"
    command = shlex.join([sys.executable, "-IB", str(script), "fixture-cli",
                          str(options.fixture), str(root), str(console)])
    wrapper.write_text(
        '#!/bin/sh\n'
        'case "$1 $2" in\n'
        '  "batch submit"|"batch resume"|"batch collect"|"batch retry")\n'
        '    for arg; do\n'
        '      if [ "$arg" = "--inspect" ]; then [ -z "${OPENAI_API_KEY+x}" ] || exit 76; fi\n'
        '    done;;\n'
        '  *) [ -z "${OPENAI_API_KEY+x}" ] || exit 76;;\n'
        'esac\n'
        'export JUDGMENTLLM_TEST_OPENAI_STUDY=1\n'
        'JUDGMENTLLM_TEST_OPENAI_CUT=\n'
        f'if test -f {shlex.quote(str(root / "checkpoint"))}; then\n'
        f'  read -r JUDGMENTLLM_TEST_OPENAI_CUT < {shlex.quote(str(root / "checkpoint"))}\n'
        'fi\n'
        'export JUDGMENTLLM_TEST_OPENAI_CUT\n'
        f'exec {command} "$@"\n',
        encoding="utf-8",
    )
    wrapper.chmod(0o700)

    lane = ("timed" if options.timed else "portable" if options.portable
            else "partitioned" if options.partitioned else "historical")

    def run(phase, key=KEY, checkpoint=None):
        env = {"HOME": str(home), "TMPDIR": str(home), "R_LIBS": str(options.r_library),
               "R_LIBS_USER": os.environ.get("R_LIBS_USER", ""),
               "R_LIBS_SITE": os.environ.get("R_LIBS_SITE", "/usr/local/lib/R/site-library:/usr/lib/R/site-library"),
               "PATH": f"{bin_dir}:/usr/bin:/bin", "LC_ALL": "C.UTF-8"}
        if key is not None:
            env["OPENAI_API_KEY"] = key
        if checkpoint:
            (root / "checkpoint").write_text(checkpoint + "\n", encoding="utf-8")
        result = subprocess.run(
            ["Rscript", "--vanilla", script.with_suffix(".R"), root, phase, lane],
            env=env, cwd=home, text=True, capture_output=True, timeout=120,
        )
        (root / "checkpoint").unlink(missing_ok=True)
        output = result.stdout + result.stderr
        assert KEY not in output and REPLACEMENT not in output
        assert not (root / "forbidden-io").exists()
        if result.returncode:
            raise AssertionError(f"{phase} in {root}\n{output}")
        print(f"PASS {phase}", flush=True)

    def posts(n):
        assert [event for event in service.events() if event[0] == "POST"] == POSTS * n

    def snapshot():
        return {path.relative_to(root): sha256(path.read_bytes()).digest()
                for path in (root / "store").rglob("*") if path.is_file()}

    def local(phase):
        events, store = service.events(), snapshot()
        run(phase, None)
        assert events == service.events() and store == snapshot()

    def uploaded(index):
        return {row["custom_id"]: row for row in map(
            json.loads, service.file(f"file-input_{index}")[0].splitlines()
        )}

    run("prepare", None)
    assert service.events() == []
    keys = json.loads((root / "member-keys.json").read_text(encoding="utf-8"))
    run("submit")
    posts(1)
    assert uploaded(1).keys() == {keys["001"], keys["002"], keys["003"]}
    assert expire(service, 1, {keys["001"]}) == {keys["002"], keys["003"]}
    run("partial-cut")
    posts(1)
    local("partial-inspect")
    run("advance")
    posts(2)
    assert uploaded(2).keys() == {keys["004"], keys["005"], keys["006"]}
    assert expire(service, 2, {keys["006"]}) == {keys["004"], keys["005"]}
    run("original-cut")
    local("settled-inspect")
    events = service.events()
    run("wrong-key", REPLACEMENT)
    assert service.events() == [*events, ("LOOKUP", "openai")]
    run("ineligible")
    if options.partitioned or options.portable or options.timed:
        events = service.events()
        run("wait-unregistered", checkpoint="retry_wait_clock")
        assert service.events() == events
        saved_cut = (root / "original.rds").read_bytes()
        run("partitioned-authorize", checkpoint="after_openai_retry_attempts")
        saved_selection = (root / "selection.rds").read_bytes()
        posts(2)
        if options.timed:
            events = service.events()
            run("wait-replacement", checkpoint="retry_wait_clock")
            run("wait-omitted-selection", checkpoint="without-retry-selector")
            assert service.events() == events
            run("plain-collect")
            posts(2)
            run("wait-first", checkpoint="retry_wait_clock")
        else:
            run("partitioned-first")
        posts(3)
        first = uploaded(3)
        assert len(first) == 3
        run("plain-collect" if options.timed else "partitioned-pending")
        posts(3)
        set_job_status(service, 3, "completed")
        run("partitioned-collect-first")
        posts(3)
        local("partitioned-reopen-partial")
        if options.timed:
            run("plain-collect")
            posts(3)

        service.set("initial_status", "in_progress" if options.timed else "completed")
        service.set("lose_create_ack", True)
        run("wait-uncertain" if options.timed else "partitioned-lost-later",
            checkpoint="retry_wait_clock" if options.timed else None)
        posts(4)
        service.set("lose_create_ack", False)
        service.set("incomplete_batch_listing", True)
        run("wait-uncertain" if options.timed else "partitioned-uncertain-later",
            checkpoint="retry_wait_clock" if options.timed else None)
        posts(4)
        if options.timed:
            events = len(service.events())
            run("wait-wrong-key", REPLACEMENT, checkpoint="retry_wait_clock")
            assert all(method == "LOOKUP" for method, _ in service.events()[events:])
            run("plain-collect")
            posts(4)
        service.set("incomplete_batch_listing", False)
        if options.timed:
            run("wait-all-accepted", checkpoint="retry_wait_clock")
            assert expire(service, 4, set()) == uploaded(4).keys()
            run("wait-settled", checkpoint="retry_wait_clock")
        else:
            run("partitioned-recover-later")
        posts(4)
        run("partitioned-final")
        if options.timed:
            run("wait-settled", checkpoint="retry_wait_clock")
        else:
            run("partitioned-repeat")
        posts(4)
        local("partitioned-reopen-final")
        originals = uploaded(1) | uploaded(2)
        retries = first | uploaded(4)
        assert len(retries) == 4 and not originals.keys() & retries.keys()
        lineage = json.loads((root / "lineage.json").read_text(encoding="utf-8"))
        assert {link["pair_uid"] for link in lineage} == {"002", "003", "004", "005"}
        for link in lineage:
            child = link["retry"]
            parent = keys[link["pair_uid"]]
            assert parent == link["original"]
            assert retries[child] == {**originals[parent], "custom_id": child}
        assert saved_cut == (root / "original.rds").read_bytes()
        assert saved_selection == (root / "selection.rds").read_bytes()
        print("PASS 4 uploads and 4 creates, exact linked payloads, immutable named cuts", flush=True)
        return

    run("oversize")
    posts(2)

    service.set("initial_status", "completed")
    run("interrupted", checkpoint="after_openai_retry_attempts")
    run("pending-collect")
    run("pending-blocks-selection")
    posts(2)
    service.set("lose_create_ack", True)
    run("lost")
    posts(3)
    service.set("lose_create_ack", False)
    service.set("incomplete_batch_listing", True)
    run("uncertain")
    posts(3)
    service.set("incomplete_batch_listing", False)
    run("recover")
    posts(3)

    row = json.loads(service.file("file-output_3")[0])
    row["response"]["body"]["usage"]["input_tokens_details"]["cached_tokens"] = 0
    body = json.dumps(row).encode() + b"\n"
    service.file("file-output_3", body=body, declared=len(body))
    run("selected-cut")
    posts(3)
    run("another-selection")
    posts(4)
    run("all-remaining")
    posts(5)
    run("final-cut")
    run("repeat-dispatch")
    posts(5)
    local("reopen")

    origins = uploaded(1) | uploaded(2)
    retries = {index: uploaded(index) for index in (3, 4, 5)}
    assert [len(wave) for wave in retries.values()] == [1, 1, 2]
    new_keys = set().union(*(wave.keys() for wave in retries.values()))
    assert len(new_keys) == 4 and not set(origins) & new_keys
    lineage = json.loads((root / "lineage.json").read_text(encoding="utf-8"))
    jobs = {"002": 5, "003": 4, "004": 5, "005": 3}
    assert {link["pair_uid"] for link in lineage} == jobs.keys()
    for link in lineage:
        parent, child = link["original"], link["retry"]
        assert keys[link["pair_uid"]] == parent
        assert retries[jobs[link["pair_uid"]]][child] == {
            **origins[parent], "custom_id": child,
        }
    print("PASS 5 uploads and 5 creates, exact linked payloads, immutable named cuts", flush=True)


if __name__ == "__main__":
    if len(sys.argv) > 1 and sys.argv[1] == "fixture-cli":
        fixture_cli(*sys.argv[2:5], sys.argv[5:])
    else:
        main()
