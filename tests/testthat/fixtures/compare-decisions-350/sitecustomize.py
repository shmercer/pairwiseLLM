"""Intercept only the synthetic fixture's installed OpenAI SDK transport."""

import asyncio
import json
import os
import signal
import socket
import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace

import httpx2
from judgmentllm.providers import openai_decisions


class FixtureLoopPolicy(asyncio.DefaultEventLoopPolicy):
    """Keep mock response handoffs responsive when sandbox wakeups are delayed."""

    def new_event_loop(self):
        loop = super().new_event_loop()

        def tick():
            loop.call_later(.03, tick)

        tick()
        return loop


def reject_network(*args, **kwargs):
    raise AssertionError("Network access in Decisions fixture")


def fixture_credentials(provider):
    assert provider == "openai"
    assert "OPENAI_API_KEY" not in os.environ
    return SimpleNamespace(_api_key=lambda: "inert-sdk-placeholder")


def capture_partial_cut(store, output, *options):
    def cli(*args):
        return subprocess.check_output([sys.argv[0], *args, f"--store={store}", "--json"])

    run, = json.loads(cli("runs", "list"))["data"]["runs"]
    Path(output).write_bytes(cli("results", "provenance", f"--run={run['run_id']}", *options))


def respond(request):
    body = json.loads(request.content)
    assert request.url.path == "/v1/decisions"
    aliases = ("essay_01", "essay_02")
    assert body["prompt_cache_options"] == {"mode": "explicit"}
    assert "001" not in body["input"] and "002" not in body["input"]
    winner = 0 if body["input"].startswith("essay_01:\nFirst synthetic") else 1
    other = "Second" if winner == 0 else "First"
    assert f"essay_02:\n{other} synthetic" in body["input"]
    questions = body["questions"]
    mode = os.environ["PAIRWISE_DECISIONS_MODE"]
    receipts = Path(os.environ["PAIRWISE_DECISIONS_RECEIPTS"])
    sched1 = mode in ("sched1", "sched1_partial", "sched1_interrupt")
    if sched1:
        calls = len(receipts.read_text().splitlines()) if receipts.exists() else 0
        assert len(questions) == (2 - calls % 2)
        if mode == "sched1" and calls < 2:
            capture_partial_cut(
                os.environ["PAIRWISE_DECISIONS_CUT_STORE"],
                os.environ["PAIRWISE_DECISIONS_CUT_PATH"] + str(calls),
                "--include-occurrences",
            )
    else:
        assert len(questions) == (13 if mode == "grouped" else 1)
    if mode == "grouped":
        assert "Focus primarily on the text's deep structure:" in questions[-1]["instructions"]
    cases = {
        "There is an introductory sentence": ((.49, .51), .83),
        "There is a clear thesis statement": ((.75, .25), .83),
        "There is a transitional sentence": ((.5, .5), .83),
        "There is a counterargument": ((.4999999975, .5000000025), .83),
        "For every counter-argument": ((.49999999, .50000001), .83),
        "There are at least two pro-arguments": ((.75, .25), "omitted"),
        "There is support for each pro-argument": ((.75, .25), None),
    }
    answers = []
    with receipts.open("a") as handle:
        handle.write(f"{mode} {len(questions)}\n")
    for question in questions:
        assert question["type"] == "choice"
        assert tuple(choice["value"] for choice in question["choices"]) == aliases
        assert "001" not in question["instructions"] and "002" not in question["instructions"]
        p, confidence = (.75, .25), .83
        if sched1 or mode in ("grouped", "independent"):
            for criterion, values in cases.items():
                if criterion in question["instructions"]:
                    p, confidence = values
                    break
        if winner:
            p = p[::-1]
        answer = dict(
            name=question["name"], type="choice", choice=aliases[winner],
            probabilities=[dict(value=alias, probability=prob)
                           for alias, prob in reversed(list(zip(aliases, p, strict=True)))],
        )
        if confidence != "omitted":
            answer["confidence"] = confidence
        answers.append(answer)
    if mode == "sched1_interrupt" and calls == 1:
        Path(os.environ["PAIRWISE_DECISIONS_TEST_PID"]).write_text(str(os.getpid()))
        signal.raise_signal(signal.SIGINT)
        raise asyncio.CancelledError
    if mode == "cut" and winner == 1:
        capture_partial_cut(os.environ["PAIRWISE_DECISIONS_CUT_STORE"],
                            os.environ["PAIRWISE_DECISIONS_CUT_PATH"])
    if mode == "rejection" and winner == 0:
        capture_partial_cut(os.environ["PAIRWISE_DECISIONS_CUT_STORE"],
                            os.environ["PAIRWISE_DECISIONS_CUT_PATH"])
        return httpx2.Response(400, json={"error": {"message": "Synthetic request rejected"}})
    if mode == "timeout" and winner == 0:
        raise httpx2.ReadTimeout("Synthetic response unavailable", request=request)
    return httpx2.Response(200, json=dict(
        model=body["model"], answers=answers,
        usage=dict(input_tokens=120, output_tokens=4, total_tokens=124),
    ))


socket.getaddrinfo = reject_network
socket.create_connection = reject_network
asyncio.set_event_loop_policy(FixtureLoopPolicy())
openai_decisions._resolve_credentials = fixture_credentials
httpx2.AsyncHTTPTransport = lambda **kwargs: httpx2.MockTransport(respond)
