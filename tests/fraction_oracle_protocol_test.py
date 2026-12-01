"""Strict JSONL framing for the internal exact-value oracle bridge."""

import pytest

from .fixtures.fraction_oracle_protocol import read_responses


def test_responses_can_arrive_in_any_order(tmp_path):
    """Response IDs, rather than array position, identify each result."""
    path = tmp_path / "results.jsonl"
    path.write_text('{"id":"b","ok":false}\n{"id":"a","ok":true}\n')
    assert set(read_responses(path, ["a", "b"])) == {"a", "b"}


@pytest.mark.parametrize(
    "text",
    [
        '{"id":"a","ok":true}\n{"id":"a","ok":true}\n',
        '{"id":"x","ok":true}\n',
        '{"id":"a"}\n',
        "not-json\n",
        "",
    ],
)
def test_invalid_response_streams_fail_closed(tmp_path, text):
    """Missing, duplicate, unexpected and malformed output is never ignored."""
    path = tmp_path / "results.jsonl"
    path.write_text(text)
    with pytest.raises(ValueError):
        read_responses(path, ["a"])


def test_a_successful_process_without_endpoint_output_is_not_a_pass(
    tmp_path, monkeypatch
):
    """A missing ignored Rust test can return zero and must still fail closed."""
    from .fixtures.fraction_oracle_protocol import invoke

    monkeypatch.setattr("subprocess.run", lambda *args, **kwargs: None)
    with pytest.raises(RuntimeError, match="did not create a response file"):
        invoke(
            [{"id": "probe", "action": "convert_f64", "f64_bits": "0000000000000000"}],
            tmp_path,
        )
