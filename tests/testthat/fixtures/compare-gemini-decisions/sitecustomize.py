"""Return positional Choice fixtures through the installed Gemini SDK offline."""

import asyncio
import json
import os
import socket
import subprocess
import sys
from pathlib import Path


class FixtureLoopPolicy(asyncio.DefaultEventLoopPolicy):
    """Keep the fake SDK transport responsive when sandbox wakeups are delayed."""

    def new_event_loop(self):
        loop = super().new_event_loop()

        def tick():
            loop.call_later(0.03, tick)

        tick()
        return loop


asyncio.set_event_loop_policy(FixtureLoopPolicy())


def no_network(*args, **kwargs):
    raise AssertionError("Unexpected network access in the Gemini fixture")


socket.getaddrinfo = no_network
socket.create_connection = no_network
connect_socket = socket.socket.connect


def connect(sock, address):
    if sock.family != socket.AF_UNIX:
        no_network()
    return connect_socket(sock, address)


socket.socket.connect = connect

import httpx2  # noqa: E402


def publish_partial_cut(destination):
    # Keep fixture publication outside the R importer and use the public CLI.
    env = {name: os.environ[name] for name in ("PATH", "TMPDIR", "LANG") if name in os.environ}
    store = os.environ["PAIRWISE_GEMINI_STORE"]

    def cli(*args):
        return subprocess.check_output(
            [sys.argv[0], *args, f"--store={store}", "--json"], env=env, timeout=15
        )

    run, = json.loads(cli("runs", "list"))["data"]["runs"]
    Path(destination).write_bytes(cli("results", "publish-decisions", f"--run={run['run_id']}"))


def respond(request):
    assert str(request.url) == "https://generativelanguage.googleapis.com/v1beta/decisions"
    assert request.headers["x-goog-api-key"] == "synthetic-gemini-placeholder"
    body = json.loads(request.content)
    ledger = Path(os.environ["PAIRWISE_GEMINI_LEDGER"])
    previous = ledger.read_text(encoding="utf-8").splitlines() if ledger.exists() else []
    start = sum(map(int, previous))
    partial = os.environ.get("PAIRWISE_GEMINI_PARTIAL_HANDOFF")
    if partial and start == 3:
        publish_partial_cut(partial)
    questions = body["questions"]
    with ledger.open("a", encoding="utf-8") as stream:
        stream.write(f"{len(questions)}\n")
    answers = {}
    for i, (key, question) in enumerate(questions.items(), start=start):
        assert question["type"] == "choice"
        case = i % 3
        first, second, winner, confidence = (
            (0.5, 0.5, "essay_01", 0.5),
            (0.5, 0.5, "essay_02", 0.5000002),
            (0.72, 0.28, "essay_01", 0.7200002),
        )[case]
        if i >= 6 and case == 0:
            first, second, winner, confidence = 0.5000004, 0.4999996, "essay_02", 0.5
        answers[key] = dict(type="choice", choice=winner, confidence=confidence,
                            probabilities={"essay_02": second, "essay_01": first})
        if i >= 6 and case == 2:
            del answers[key]["confidence"]
    return httpx2.Response(200, json={
        "answers": dict(reversed(tuple(answers.items()))),
        "usage": {"total_input_tokens": 120, "total_output_tokens": 0, "total_tokens": 120},
    })


httpx2.AsyncHTTPTransport = lambda **kwargs: httpx2.MockTransport(respond)
