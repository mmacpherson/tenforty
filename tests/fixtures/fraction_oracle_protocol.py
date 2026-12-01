"""Test-only JSONL bridge to the crate-private exact evaluator."""

import json
import os
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def read_responses(path, request_ids):
    """Enforce one well-formed, uniquely identified response per request."""
    expected = set(request_ids)
    if len(expected) != len(request_ids):
        raise ValueError("duplicate request id")
    responses = {}
    for number, line in enumerate(path.read_text().splitlines(), 1):
        try:
            response = json.loads(line)
        except json.JSONDecodeError as error:
            raise ValueError(f"malformed response at line {number}") from error
        if (
            not isinstance(response, dict)
            or "id" not in response
            or not isinstance(response.get("ok"), bool)
        ):
            raise ValueError(f"invalid response at line {number}")
        ident = response["id"]
        if ident not in expected or ident in responses:
            raise ValueError(f"unexpected or duplicate response id: {ident!r}")
        responses[ident] = response
    if responses.keys() != expected:
        raise ValueError(f"missing response ids: {expected - responses.keys()}")
    return responses


def invoke(requests, tempdir):
    """Run the ignored crate-private Rust test with separate JSONL files."""
    input_path = tempdir / "requests.jsonl"
    output_path = tempdir / "responses.jsonl"
    ids = [request["id"] for request in requests]
    if len(ids) != len(set(ids)):
        raise ValueError("duplicate request id")
    input_path.write_text(
        "".join(
            json.dumps(request, separators=(",", ":")) + "\n" for request in requests
        )
    )
    env = os.environ | {
        "TENFORTY_EXACT_ORACLE_IN": str(input_path),
        "TENFORTY_EXACT_ORACLE_OUT": str(output_path),
    }
    command = [
        "cargo",
        "test",
        "--locked",
        "-p",
        "tenforty-graph",
        "--lib",
        "exact_runtime::oracle::jsonl",
        "--",
        "--ignored",
        "--exact",
    ]
    runtime_root = Path(os.environ.get("TENFORTY_EXACT_ORACLE_ROOT", ROOT))
    try:
        subprocess.run(
            command,
            cwd=runtime_root,
            env=env,
            check=True,
            timeout=300,
            capture_output=True,
            text=True,
        )
    except subprocess.CalledProcessError as error:
        raise RuntimeError(
            f"exact oracle process failed: {error.stdout}\n{error.stderr}"
        ) from error
    if not output_path.is_file():
        raise RuntimeError("exact oracle test did not create a response file")
    return read_responses(output_path, ids)
