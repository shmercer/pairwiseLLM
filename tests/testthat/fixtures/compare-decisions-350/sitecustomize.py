"""Intercept the installed Decisions SDK transports for synthetic fixtures."""

import asyncio
import json
import os
import signal
import socket
import subprocess
import sys
from pathlib import Path

import httpx2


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


def capture_partial_cut(store, output, *options, operation="provenance", executable=None):
    env = {key: value for key, value in os.environ.items()
           if key not in {"OPENAI_API_KEY", "PYTHONPATH"}}

    def cli(*args):
        return subprocess.check_output(
            [executable or sys.argv[0], *args, f"--store={store}", "--json"], env=env
        )

    run, = json.loads(cli("runs", "list"))["data"]["runs"]
    Path(output).write_bytes(cli("results", operation, f"--run={run['run_id']}", *options))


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
    sched1 = mode in ("sched1", "sched1_partial", "sched1_interrupt", "sched1_lost")
    if sched1:
        calls = len(receipts.read_text().splitlines()) if receipts.exists() else 0
        assert len(questions) == (2 - calls % 2)
        if mode == "sched1" and calls < 2:
            capture_partial_cut(
                os.environ["PAIRWISE_DECISIONS_CUT_STORE"],
                os.environ["PAIRWISE_DECISIONS_CUT_PATH"] + str(calls),
                "--include-occurrences",
            )
        handoff = os.environ.get("PAIRWISE_DECISIONS_PARTIAL_HANDOFF")
        if handoff and calls == 1:
            capture_partial_cut(
                os.environ["PAIRWISE_DECISIONS_CUT_STORE"],
                handoff,
                operation="publish-decisions",
                executable=os.environ["PAIRWISE_DECISIONS_HANDOFF_EXECUTABLE"],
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
    if mode == "sched1_lost":
        os._exit(86)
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


def respond_jev(request):
    assert str(request.url) == "https://api.typesafe.ai/v1/systemone"
    body = json.loads(request.content)
    assert body["model"] == "jev-1.14.0"
    (key, question), = body["questions"].items()
    assert question["type"] == "choice"
    case = question["instructions"].split("Synthetic Jev fixture case: ")[1].split(".")[0]
    assert case in {"before", "after", "omitted", "null", "reported"}
    missing = case in {"omitted", "null"}
    answer = dict(type="choice", choice="essay_02" if missing else "essay_01",
                  probabilities={"essay_02": 0.4 if case in {"before", "after"} else 0.4001,
                                 "essay_01": 0.6})
    if case != "omitted":
        answer["confidence"] = None if case == "null" else 0.7
    answers = {key: answer}
    if case == "before":
        answers = {"foreign-key": answer, **answers}
    elif case == "after":
        answers["foreign-key"] = answer
    return httpx2.Response(200, json=dict(
        model=body["model"], answers=answers, usage={"input_tokens": 120},
    ))


socket.getaddrinfo = reject_network
socket.create_connection = reject_network
asyncio.set_event_loop_policy(FixtureLoopPolicy())
jev_fixture = os.environ.get("PAIRWISE_DECISIONS_MODE") == "jev"
httpx2.AsyncHTTPTransport = lambda **kwargs: httpx2.MockTransport(respond_jev if jev_fixture else respond)

# Old ordinary-run tests use an inert credential supplied only inside the
# synthetic fixture. The bound lane checks the actual launcher environment.
if jev_fixture:
    os.environ["TYPESAFE_API_KEY"] = "synthetic-jev-key"
elif os.environ.get("PAIRWISE_DECISIONS_BOUND") == "1":
    paid = sys.argv[1:3] == ["runs", "start"]
    expected = "inert-bound-sdk-placeholder" if paid else None
    if (os.environ.get("OPENAI_API_KEY") != expected or "ANTHROPIC_API_KEY" in os.environ
            or "OPENAI_BASE_URL" in os.environ):
        os._exit(87)
else:
    os.environ.setdefault("OPENAI_API_KEY", "inert-sdk-placeholder")
