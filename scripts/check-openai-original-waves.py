"""Run the installed pairwiseLLM and JudgmentLLM OpenAI workflow offline."""

import argparse
import json
import os
import runpy
import shlex
import subprocess
import sys
import tempfile
from hashlib import sha256
from pathlib import Path


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("fixture", type=Path)
    parser.add_argument("batch_cases", type=Path)
    parser.add_argument("r_library", type=Path)
    parser.add_argument("scratch", type=Path)
    parser.add_argument("--wave-wait", action="store_true")
    parser.add_argument("--case", action="append", help="Run only the named case. May be repeated.")
    options = parser.parse_args()
    fixture, shared_inputs, r_library, scratch = (
        path.resolve() for path in (options.fixture, options.batch_cases, options.r_library, options.scratch)
    )
    wait = options.wave_wait
    pin = "openai_comparative_wave_wait" if wait else "openai_comparative_original_waves"
    scripts = Path(__file__).resolve().parent
    console = Path(sys.executable).with_name("judgmentllm")
    assert console.is_file()
    runpy.run_path(str(scripts.parent / ".github/scripts/check-installed-backend.py"))["block_sockets"]()
    service_class = runpy.run_path(str(fixture))["Service"]
    post = [("POST", "/v1/files"), ("POST", "/v1/batches")]

    def exercise(case):
        root = Path(tempfile.mkdtemp(prefix=f"{case}-", dir=scratch))
        home, bin_dir = root / "home", root / "bin"
        home.mkdir()
        bin_dir.mkdir()
        service = service_class(root / "service.sqlite")
        service.set("original_wave_members", 2)
        wrapper = bin_dir / "judgmentllm"
        command = shlex.join([sys.executable, "-IB", str(fixture), "cli", str(root), str(console)])
        single_wave = (
            'if [ "$1 $2" = "batch prepare" ]; then set -- "$@" --max-job-requests 2; fi\n'
            if case == "single-wave" else ""
        )
        wrapper.write_text(
            '#!/bin/sh\n'
            'export JUDGMENTLLM_TEST_OPENAI_STUDY=1\n'
            'JUDGMENTLLM_TEST_OPENAI_CUT=\n'
            f'if test -f {shlex.quote(str(root / "checkpoint"))}; then\n'
            f'  read -r JUDGMENTLLM_TEST_OPENAI_CUT < {shlex.quote(str(root / "checkpoint"))}\n'
            'fi\n'
            'export JUDGMENTLLM_TEST_OPENAI_CUT\n'
            f'{single_wave}'
            f'exec {command} "$@"\n',
            encoding="utf-8",
        )
        wrapper.chmod(0o700)

        def run(phase, *, key=None, checkpoint=None):
            env = {
                "HOME": str(home), "TMPDIR": str(home),
                "PATH": f"{bin_dir}:/usr/bin:/bin", "LC_ALL": "C.UTF-8",
                "R_LIBS": str(r_library),
                "R_LIBS_USER": os.environ.get("R_LIBS_USER", ""),
            }
            if key is not None:
                env["OPENAI_API_KEY"] = key
            if checkpoint is not None:
                (root / "checkpoint").write_text(checkpoint + "\n", encoding="utf-8")
            result = subprocess.run(
                ["Rscript", "--vanilla", scripts / "check-openai-original-waves.R",
                 root, phase, shared_inputs, pin],
                cwd=home, env=env, text=True, capture_output=True, timeout=90,
            )
            (root / "checkpoint").unlink(missing_ok=True)
            assert not (root / "forbidden-io").exists()
            output = result.stdout + result.stderr
            assert "synthetic-batch-key" not in output and "synthetic-replacement-key" not in output
            if result.returncode:
                raise AssertionError(f"{case} {phase} in {root}\n{output}")
            print(f"PASS {case} {phase}", flush=True)

        def posts():
            return [event for event in service.events() if event[0] == "POST"]

        def local(phase):
            before = service.events()
            run(phase)
            assert service.events() == before

        def store_bytes():
            store = root / "store"
            return {path.relative_to(store): sha256(path.read_bytes()).digest()
                    for path in store.rglob("*") if path.is_file()}

        original = "synthetic-batch-key"
        local("prepare-" + case if case in ("single", "single-wave") else "prepare")
        keys = json.loads((root / "member-keys.json").read_text(encoding="utf-8"))
        # Fixture output is keyed by the already verified public R crosswalk.
        with service.connect() as db:
            db.executemany("INSERT INTO outputs VALUES (?,?)",
                           [(key, '{"winner_id":"essay_01"}') for key in keys])
        if case == "single":
            run("submit-single", key=original)
            assert posts() == post
        elif case == "single-wave":
            run("submit-single-wave", key=original)
            assert posts() == post
        elif case == "upload":
            run("upload-interrupt", key=original, checkpoint="after_batch_operation_receipt")
            assert posts() == post[:1]
            local("upload-status")
            run("upload-resume", key=original)
            assert posts() == post
            with service.connect() as db:
                inputs = db.execute("SELECT id FROM files WHERE purpose='batch'").fetchall()
                job = json.loads(db.execute("SELECT body FROM jobs").fetchone()[0])
            assert inputs == [(job["input_file_id"],)]
        else:
            local("advance-before-submit" if wait else "advance-unsupported")
            local("empty-cut")
            if wait:
                before = service.events()
                run("default-before-submit", key=original)
                assert service.events() == before
            run("submit", key=original)
            assert posts() == post
            if case == "hold":
                body, _ = service.file("file-output_1")
                row = body.splitlines(keepends=True)[0]
                service.file("file-output_1", body=row, declared=len(row))
                for _ in range(2):
                    run("incomplete-hold", key=original)
                    assert posts() == post
                return
            run("collect-only", key=original)
            assert posts() == post
            run("partial", key=original)
            assert posts() == post
            if case == "automatic":
                run("insufficient-budget", key=original)
                assert posts() == post
                before = service.events()
                run("replacement-advance", key="synthetic-replacement-key")
                assert service.events() == [*before, ("LOOKUP", "openai")]
                run("advance-finish", key=original)
                assert posts() == post * 2
            elif case in ("lost", "lost-wait"):
                service.set("lose_create_ack", True)
                phase = "uncertain-wait" if case == "lost-wait" else "uncertain"
                run(phase, key=original)
                assert posts() == post * 2
                service.set("lose_create_ack", False)
                run(phase, key=original)
                assert posts() == post * 2
            else:
                advance = case == "interrupted-wait"
                run("interrupt-wait" if advance else "interrupt", key=original,
                    checkpoint="create-receipt")
                assert posts() == post * 2
                local("receipt")
                before = service.events()
                run("replacement", key="synthetic-replacement-key")
                assert service.events() == [*before, ("LOOKUP", "openai")]
                if advance:
                    body, _ = service.file("file-output_2")
                    row = json.loads(body)
                    del row["response"]["body"]["usage"]
                    body = json.dumps(row).encode() + b"\n"
                    service.file("file-output_2", body=body, declared=len(body))
                run("advance-recover" if advance else "finish", key=original)
                assert posts() == post * 2
            if case in ("waves", "automatic", "interrupted-wait"):
                before = store_bytes()
                local("reopen")
                assert store_bytes() == before
                with service.connect() as db:
                    uploaded = db.execute("SELECT body FROM files WHERE purpose='batch' ORDER BY id").fetchall()
                assert [[json.loads(line)["custom_id"] for line in body.splitlines()]
                        for (body,) in uploaded] == [keys[:2], keys[2:]]
        print(f"PASS {case} provider ledger {posts()}", flush=True)

    cases = ("automatic", "interrupted-wait", "hold", "lost-wait", "single-wave",
             "waves", "upload", "single") if wait else ("waves", "lost", "upload", "single")
    if options.case and not set(options.case).issubset(cases):
        parser.error("Available cases are " + ", ".join(cases))
    for case in options.case or cases:
        exercise(case)


if __name__ == "__main__":
    main()
