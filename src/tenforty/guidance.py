"""Public wording shared by the installed guides and input diagnostics."""

import re
from contextlib import contextmanager

from pydantic import ValidationError

_TRACKER = re.compile(r"tenforty-[a-z0-9]+(?:[.-][a-z0-9]+)*")


def public_text(text: str) -> str:
    """Keep internal issue references out of explanations copied from manifests."""
    if "tenforty-" not in text:
        return text
    text = (
        _TRACKER.sub("", text)
        .replace(" Tracked in .", "")
        .replace(" while  is open", "")
    )
    text = re.sub(r" *\([, ]*\)", "", text)
    text = re.sub(r", *\)", ")", text)
    return re.sub(r" +([.,;:])", r"\1", text)


def next_call(year=None, state=None) -> str:
    """Give a copyable call without substituting a different return."""
    from .models import OTSState
    from .routing import GRAPH_YEARS, OTS_YEARS, graph_covers, ots_serves

    year = getattr(year, "value", year)
    if type(year) not in (int, float) or year not in (*OTS_YEARS, *GRAPH_YEARS):
        return "tf.guide()"
    if state is not None and not isinstance(state, (str, OTSState)):
        return "tf.guide()"
    try:
        code = OTSState(state) if state else None
    except ValueError:
        return "tf.guide()"
    if code == OTSState.NONE:
        code = None
    if code and not (graph_covers(year, code) or ots_serves(year, code)):
        return "tf.guide()"
    suffix = f', state="{code.value}"' if code else ""
    return f"tf.guide(year={int(year)}{suffix})"


def input_name(message, fields):
    """Recognize a named public parameter in an older free-text diagnostic."""
    return next(
        (word for word in re.findall(r"[a-zA-Z_]\w*", message) if word in fields),
        "return",
    )


def _row_value(value, index):
    if isinstance(value, (tuple, list)):
        return value[index] if index is not None and 0 <= index < len(value) else None
    return value


def explain(error, signature, args, kwargs):
    """Keep the engine's exception and metadata and attach a usable next call."""
    from .errors import GraphRuntimeError
    from .models import (
        BackendUnavailableError,
        OTSError,
        OTSParseError,
        UnsupportedInputError,
        UnsupportedReturnError,
    )

    if getattr(error, "next_call", None):
        return error
    params = signature.parameters
    inputs = {**dict(zip(params, args, strict=False)), **kwargs}
    unknown = next((k for k in kwargs if k not in params), None)
    code = "invalid_input"
    identifier = getattr(error, "identifier", None) or getattr(error, "field", None)
    if isinstance(error, UnsupportedInputError):
        code = "unsupported_input"
    elif isinstance(error, UnsupportedReturnError):
        code = "unsupported_return"
    elif isinstance(error, BackendUnavailableError):
        code = "backend_unavailable"
        identifier = identifier or "backend"
    elif isinstance(error, (OTSError, OTSParseError)):
        code = "ots_process_error" if isinstance(error, OTSError) else "ots_parse_error"
        identifier = "backend"
    elif unknown:
        code = "unknown_argument"
        identifier = unknown
    if isinstance(error, ValidationError):
        loc = error.errors()[0]["loc"]
        identifier = identifier or next((k for k in loc if k in params), None)
    if not identifier:
        identifier = input_name(str(error), params)
    if isinstance(error, GraphRuntimeError):
        error._public_identifier = identifier
    else:
        error.code = getattr(error, "code", None) or code
        error.identifier = identifier
    row = (getattr(error, "details", None) or {}).get(
        "row_index", getattr(error, "row", None)
    )
    year = inputs.get("year", params["year"].default)
    state = inputs.get("state")
    error.next_call = next_call(_row_value(year, row), _row_value(state, row))
    if isinstance(error, ValidationError):
        if hasattr(error, "add_note"):
            error.add_note("Next: " + error.next_call)
    elif (
        not isinstance(error, GraphRuntimeError)
        and len(error.args) == 1
        and isinstance(error.args[0], str)
    ):
        error.args = (public_text(error.args[0]) + " Next: " + error.next_call,)
    return error


@contextmanager
def guidance(signature, args, kwargs):
    """Annotate errors without adding a call frame to warning paths."""
    try:
        yield
    except Exception as error:
        explain(error, signature, args, kwargs)
        raise
