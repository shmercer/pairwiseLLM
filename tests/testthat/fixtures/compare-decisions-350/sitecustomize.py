"""Intercept only the synthetic fixture's installed OpenAI SDK transport."""

import asyncio
import json
import os
import socket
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
    assert len(questions) == (13 if mode == "grouped" else 1)
    cases = [
        (.49, .51), (.75, .25), (.5, .5), (.4999999975, .5000000025),
        (.49999999, .50000001), (.75, .25), (.75, .25),
    ]
    answers = []
    with Path(os.environ["PAIRWISE_DECISIONS_RECEIPTS"]).open("a") as handle:
        handle.write(f"{mode} {len(questions)}\n")
    for i, question in enumerate(questions):
        assert question["type"] == "choice"
        assert tuple(choice["value"] for choice in question["choices"]) == aliases
        assert "001" not in question["instructions"] and "002" not in question["instructions"]
        if mode == "grouped" and i == 12:
            assert "Focus primarily on the text's deep structure:" in question["instructions"]
        p = cases[i] if mode == "grouped" and i < len(cases) else (.75, .25)
        if winner:
            p = p[::-1]
        answer = dict(
            name=question["name"], type="choice", choice=aliases[winner],
            probabilities=[dict(value=alias, probability=prob)
                           for alias, prob in reversed(list(zip(aliases, p, strict=True)))],
        )
        if mode != "grouped" or i != 5:
            answer["confidence"] = None if mode == "grouped" and i == 6 else .83
        answers.append(answer)
    return httpx2.Response(200, json=dict(
        model=body["model"], answers=answers,
        usage=dict(input_tokens=120, output_tokens=4, total_tokens=124),
    ))


socket.getaddrinfo = reject_network
socket.create_connection = reject_network
asyncio.set_event_loop_policy(FixtureLoopPolicy())
openai_decisions._resolve_credentials = fixture_credentials
httpx2.AsyncHTTPTransport = lambda **kwargs: httpx2.MockTransport(respond)
