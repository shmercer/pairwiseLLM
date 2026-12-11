"""Return positional Choice fixtures through the installed Gemini SDK offline."""

import json
import os
import socket
from pathlib import Path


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


def respond(request):
    assert str(request.url) == "https://generativelanguage.googleapis.com/v1beta/decisions"
    assert request.headers["x-goog-api-key"] == "synthetic-gemini-placeholder"
    body = json.loads(request.content)
    ledger = Path(os.environ["PAIRWISE_GEMINI_LEDGER"])
    previous = ledger.read_text(encoding="utf-8").splitlines() if ledger.exists() else []
    start = sum(map(int, previous))
    questions = body["questions"]
    with ledger.open("a", encoding="utf-8") as stream:
        stream.write(f"{len(questions)}\n")
    if start == 11:
        return httpx2.Response(400, json={"error": {
            "code": 400, "status": "INVALID_ARGUMENT",
            "message": "The input token count (262145) exceeds the maximum number of tokens allowed (262144).",
        }})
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
        "usage": {"total_input_tokens": 120, "total_output_tokens": 0},
    })


httpx2.AsyncHTTPTransport = lambda **kwargs: httpx2.MockTransport(respond)
