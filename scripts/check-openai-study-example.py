"""Offline synthetic transport for the installed public-R study example."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import runpy
import shlex
import signal
import subprocess
import sys
import tempfile
import time

repo = Path(__file__).resolve().parent.parent
helper = runpy.run_path(str(repo / "scripts/check-openai-wave-retry.py"))


def check_legacy_export_reservation(exporter, preparation, store, scratch, env):
    """Observe whether the exporter launches a backend before reserving output."""
    probe_bin = scratch / "export-probe-bin"
    probe_bin.mkdir()
    trace = scratch / "export-backend-invoked"
    destination = scratch / "reserved-export"
    backend = probe_bin / "judgmentllm"
    backend.write_text(
        '#!/bin/sh\n'
        f'if [ -d {shlex.quote(str(destination))} ]; then echo reserved; else echo missing; fi '
        f'>> {shlex.quote(str(trace))}\n'
        'exit 97\n'
    )
    backend.chmod(0o700)

    def snapshot():
        return {p.relative_to(store): hashlib.sha256(p.read_bytes()).hexdigest()
                for p in store.rglob("*") if p.is_file()}

    def export(destination):
        return subprocess.run(
            ["Rscript", "--vanilla", str(exporter), str(preparation), "luna", str(destination)],
            env=dict(env, PATH=f"{probe_bin}:{env['PATH']}"),
            cwd=scratch, text=True, capture_output=True, timeout=120,
        )

    # On Linux the parent exists and is writable, but the component cannot be created.
    # Even a privileged test runner cannot reserve an overlong filename.
    before = snapshot()
    invalid = export(scratch / ("x" * (os.pathconf(scratch, "PC_NAME_MAX") + 1)))
    assert invalid.returncode and "Choose a new writable export directory" in invalid.stderr, invalid
    assert not trace.exists()
    assert snapshot() == before

    probe = export(destination)
    assert probe.returncode and trace.is_file() and trace.read_text().splitlines() == ["reserved"], probe
    assert not destination.exists()
    assert snapshot() == before
    print("PASS legacy output reserved before backend launch, invalid output leaves audit unchanged",
          flush=True)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    for x in ("fixture", "r_library", "scratch"):
        p.add_argument(x, type=lambda v: Path(v).resolve())
    o = p.parse_args()
    runpy.run_path(str(repo / ".github/scripts/check-installed-backend.py"))["block_sockets"]()
    service_cls = runpy.run_path(str(o.fixture))["Service"]
    root = Path(tempfile.mkdtemp(prefix="study-example-", dir=o.scratch))
    home, bindir = root / "home", root / "bin"
    home.mkdir(); bindir.mkdir()
    service = service_cls(root / "service.sqlite")
    service.set("original_wave_members", 2)
    service.set("initial_status", "in_progress")
    console = Path(sys.executable).with_name("judgmentllm")
    wrapper = bindir / "judgmentllm"
    command = shlex.join([sys.executable, "-IB", str(repo / "scripts/check-openai-wave-retry.py"),
                          "fixture-cli", str(o.fixture), str(root), str(console)])
    marker, hold = root / "collect-entered", root / "hold-collect"
    wrapper.write_text('#!/bin/sh\n'
        f'if [ "$1 $2" = "batch collect" ] && [ -f {shlex.quote(str(hold))} ]; then\n'
        f'  touch {shlex.quote(str(marker))}\n  sleep 60\nfi\n'
        'export JUDGMENTLLM_TEST_OPENAI_STUDY=1\n'
        f'exec {command} "$@"\n')
    wrapper.chmod(0o700)
    env = {"HOME": str(home), "TMPDIR": str(home), "R_LIBS": str(o.r_library),
           "R_LIBS_USER": os.environ.get("R_LIBS_USER", ""),
           "R_LIBS_SITE": os.environ.get("R_LIBS_SITE", "/usr/local/lib/R/site-library:/usr/lib/R/site-library"),
           "PATH": f"{bindir}:/usr/bin:/bin", "LC_ALL": "C.UTF-8"}
    script = o.r_library / "pairwiseLLM/examples/openai-wave-study/walkthrough.R"
    assert script.is_file()
    def call(phase, credential=True):
        e = dict(env)
        if credential: e["OPENAI_API_KEY"] = "synthetic-batch-key"
        result = subprocess.run(["Rscript", "--vanilla", str(script), str(root), phase], env=e,
                                cwd=home, text=True, capture_output=True, timeout=120)
        output = result.stdout + result.stderr
        (root / (phase + ".log")).write_text(output)
        if result.returncode: raise RuntimeError(f"{phase} failed in {root}:\n{output}")
        print("PASS", phase, flush=True)
    def posts(): return [x for x in service.events() if x[0] == "POST"]
    expected = [("POST", "/v1/files"), ("POST", "/v1/batches")]
    call("prepare", False)
    call("submit")
    assert posts() == expected
    rows = [json.loads(x) for x in service.file("file-input_1")[0].splitlines()]
    assert len(rows) == 2
    helper["expire"](service, 1, {rows[0]["custom_id"]})
    call("partial")
    assert posts() == expected
    # Stop a real R process after its collection child enters the synthetic wrapper,
    # before that child reaches the transport. Then reopen the same reference.
    hold.touch()
    e = dict(env, OPENAI_API_KEY="synthetic-batch-key")
    proc = subprocess.Popen(["Rscript", "--vanilla", str(script), str(root), "wait"], env=e,
                            cwd=home, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                            start_new_session=True)
    deadline = time.monotonic() + 60
    while not marker.exists() and proc.poll() is None and time.monotonic() < deadline:
        time.sleep(.1)
    if not marker.exists():
        proc.kill(); proc.wait()
        raise RuntimeError("collection child did not reach interruption boundary")
    os.killpg(proc.pid, signal.SIGTERM)
    proc.wait(timeout=10)
    hold.unlink()
    assert posts() == expected
    print("PASS interrupted R and collection child before synthetic transport", flush=True)
    call("reopen", False)
    assert posts() == expected
    service.set("initial_status", "completed")
    call("advance")
    assert posts() == expected * 2
    call("original")
    call("inspect", False)
    call("retry")
    assert posts() == expected * 3
    row = json.loads(service.file("file-output_3")[0])
    row["response"]["body"]["usage"]["input_tokens_details"]["cached_tokens"] = 0
    body = json.dumps(row).encode() + b"\n"
    service.file("file-output_3", body=body, declared=len(body))
    call("final")
    call("analyze-final", False)
    def verify(phase, expected_attempts, expect_missing):
        expression = (
            'x <- readRDS(commandArgs(TRUE)[1]); '
            'stopifnot(all(x$imported$scientific$status == "accepted"), '
            'nrow(x$imported$model) == 3L, '
            f'nrow(x$usage) == {expected_attempts}L, !anyDuplicated(x$usage$attempt_id), '
            + ('anyNA(x$usage$input_tokens), any(x$usage$cache_read_tokens %in% 0)' if expect_missing
               else '!anyNA(x$usage$input_tokens)') + ')'
        )
        result = subprocess.run(["Rscript", "--vanilla", "-e", expression,
                                 str(root / (phase + ".rds"))], env=env, cwd=home,
                                text=True, capture_output=True, timeout=120)
        if result.returncode: raise RuntimeError("analysis assertions failed: " + result.stderr)
    verify("analyze-final", 4, True)
    print("PASS retry ledger: three uploads and three creates", flush=True)
    print("Retry evidence directory:", root, flush=True)

    # A fresh ordinary one-job run has neither a partial cut nor a retry cut.
    root = Path(tempfile.mkdtemp(prefix="study-single-", dir=o.scratch))
    home, bindir = root / "home", root / "bin"
    home.mkdir(); bindir.mkdir()
    service = service_cls(root / "service.sqlite")
    service.set("original_wave_members", 3)
    service.set("initial_status", "completed")
    wrapper = bindir / "judgmentllm"
    command = shlex.join([sys.executable, "-IB", str(repo / "scripts/check-openai-wave-retry.py"),
                          "fixture-cli", str(o.fixture), str(root), str(console)])
    wrapper.write_text('#!/bin/sh\nexport JUDGMENTLLM_TEST_OPENAI_STUDY=1\n'
                       f'exec {command} "$@"\n')
    wrapper.chmod(0o700)
    env.update(HOME=str(home), TMPDIR=str(home), PATH=f"{bindir}:/usr/bin:/bin")
    call("prepare", False)
    call("submit")
    assert posts() == expected
    call("original")
    assert not (root / "partial-cut.rds").exists()
    assert not (root / "final-cut.rds").exists()
    call("analyze-original", False)
    verify("analyze-original", 3, False)
    assert posts() == expected
    print("PASS one job, no partial or retry cut, one upload and create", flush=True)
    exporter = o.r_library / "pairwiseLLM/examples/study-handoff/export-comparative.R"
    check_legacy_export_reservation(exporter, root / "preparation.rds", root / "store", root, env)
    assert posts() == expected
    print("Single-job evidence directory:", root, flush=True)


if __name__ == "__main__":
    main()
