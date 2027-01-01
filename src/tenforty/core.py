"""Functions to prepare and return tax calculations from the OTS cython module."""

import functools
import inspect
import itertools
import logging
import math
import numbers
import os
import pathlib
import re
import warnings
from collections import defaultdict
from collections.abc import Callable, Iterable, Iterator, Mapping, Sequence
from dataclasses import dataclass, replace
from decimal import ROUND_HALF_UP, Decimal
from fractions import Fraction
from typing import Any, Literal, ParamSpec, TypeVar

import dotenv
import polars as pl
from pydantic import TypeAdapter, ValidationError

from . import state_facts as _facts
from ._ots_catalog import ots_catalog
from ._ots_extension import load_otslib
from .errors import GraphInputError
from .graph_scope import graph_state_in_scope
from .guidance import guidance
from .models import (
    DECIMAL_CONTEXT,
    FINITE_FLOAT_COLUMNS,
    LEGACY_ITEMIZED_MESSAGE,
    NUMERIC_OUTPUT_FIELDS,
    OTS_INPUT_CARRIERS,
    OTS_UNREAD_INPUT_KEYS,
    SE_OWNER_INPUTS,
    STATE_TO_FORM,
    TAX_RETURN_FLOAT_FIELDS,
    Assumption,
    BackendUnavailableError,
    FederalItemized,
    InterpretedTaxReturn,
    LegacyItemizedDeductionsWarning,
    MarginalRateResult,
    MarginalRatesResult,
    OTSDeductionType,
    OTSErrorPolicy,
    OTSField,
    OTSFieldKind,
    OTSFieldTerminator,
    OTSFilingStatus,
    OTSForm,
    OTSInputError,
    OTSParseError,
    OTSState,
    OTSYear,
    OutputFieldSpec,
    SolveResult,
    StrEnum,
    SubordinateFormConfig,
    TaxReturnInput,
    UnsupportedInputError,
    UnsupportedReturnError,
    qbi_threshold,
    refuse_aggregate_with_owner_split,
    require_business_type,
    require_modeled_special_rate_gains,
    require_released_amounts,
    validate_on_error,
    with_fields_set,
)
from .ots_state_gaps import require_ots_state_inputs
from .routing import (
    BackendChoice,
    Engine,
    explain_graph_route,
    explain_ots_route,
    graph_covers,
    require_ots_serves,
    require_ots_year,
    select_backend,
)
from .state_facts import (
    SCHEDULE_SE_MINIMUM_NET_EARNINGS,
    SCHEDULE_SE_NET_EARNINGS_RATE,
    StateFacts,
)

dotenv.load_dotenv()

# Logging is off by default; set the env variable FILE_LOG_LEVEL="DEBUG" to get
# detailed logs in the file `tenforty.log`.
FILE_LOG_LEVEL = os.environ.get("FILE_LOG_LEVEL", None)


def get_logger(name: str = "tenforty") -> logging.Logger:
    """Create and configure a logger with given name.

    The logger will log to a file if the LOG_TO_FILE environment variable is set.
    The file's logging level is set to DEBUG.

    Args:
    ----
        name (str, optional): The name of the logger. Defaults to 'tenforty'.

    Returns:
    -------
        logging.Logger: Configured logger object.

    """
    logger = logging.getLogger(name)
    if FILE_LOG_LEVEL is None:
        return logger

    logger.setLevel(FILE_LOG_LEVEL)

    repo_root = pathlib.Path(__file__).parent.parent
    log_file_path = repo_root / "tenforty.log"

    file_handler = logging.FileHandler(log_file_path)
    file_handler.setLevel(FILE_LOG_LEVEL)

    file_formatter = logging.Formatter(
        "%(asctime)s - %(name)s - %(levelname)s - %(message)s"
    )
    file_handler.setFormatter(file_formatter)
    logger.addHandler(file_handler)

    return logger


logger = get_logger(__name__)


def __getattr__(name: str) -> Any:
    """Check for the OTS extensions only when ``core.otslib`` is read."""
    if name == "otslib":
        return load_otslib()
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")


_AMT_PREFIX = "Your Alternative Minimum Tax"
_AMT_RE = re.compile(r"Your Alternative Minimum Tax =\s*(\d+(\.\d+)?)")
_BRACKET_RE = re.compile(r"You are in the (\d+(\.\d+)?)% marginal tax bracket")
_EFFECTIVE_RE = re.compile(r"you are paying an effective (\d+(\.\d+)?)% tax")
# The OTS federal 1040 prints exactly one of these after choosing its deduction
# (every year 2018-2025): "Itemizing." when it used Schedule A line 17.
_DEDUCTION_CHOICE_LINES = {"Itemizing.": 1, "Use standard deduction.": 0}
_ITEMIZING_FIELD = "Itemizing"
FEDERAL_ITEMIZES = "federal_itemizes"
REPORTED_LINES = "reported_lines"
"""Key of evaluate_natural_input_form's internal itemizing flag (not a field)."""
NET_QBI = "net_qbi"
"""Internal batch key: Form 8995's net QBI on a return split by spouse."""


## LEVEL 0: Generate and parse OTS textfile format.
def prefix_keys(m: dict[str, Any], prefix: str) -> dict[str, Any]:
    """Prefix the keys in a dictionary with a given string.

    Args:
    ----
        m: The input dictionary.
        prefix: The prefix to append to each key.

    Returns:
    -------
        A new dictionary with keys prefixed.

    """
    return {f"{prefix}{'_' if prefix else ''}{k}": v for k, v in m.items()}


def terminate(terminator: OTSFieldTerminator) -> str:
    """Get the field terminator string for a given terminator enum.

    Args:
    ----
        terminator: The OTSFieldTerminator enum.

    Returns:
    -------
        The terminator string.

    """
    terminator_map = {
        OTSFieldTerminator.SEMICOLON: ";",
        OTSFieldTerminator.NEWLINE: "",
    }

    return terminator_map[terminator]


def generate_ots_return(form_values: dict[str, Any], form_config: OTSForm) -> str:
    """Generate an OTS form as a string from values and config.

    Args:
    ----
        form_values: A dict of field keys to values.
        form_config: The OTSFormConfig for the form.

    Returns:
    -------
        The form as a string.

    """
    form_lines = []
    for field in form_config.fields:
        value = form_values.get(field.key, field.default)
        form_line = f"{field.key} {value}{terminate(field.terminator)}"
        form_lines.append(form_line)

    return "\n".join(form_lines)


# OTS tokenizes its input file itself (get_word in each year's routines): a word
# ends at an ASCII space, tab, CR, LF or ";", "{" opens a comment that runs to
# "}", '"' opens a quoted word, a "," inside a word is skipped, and this word is
# a pragma. Its number readers (valid_float, valid_int) take ASCII digits only.
_OTS_PRAGMA_WORD = "Round_to_Whole_Dollars"
# A line ending at ";" may run over several lines; any other ends at the newline.
_OTS_ENTRY_BREAKERS = frozenset('{}";')
_OTS_LINE_BREAKERS = _OTS_ENTRY_BREAKERS | frozenset("\n\r")
_OTS_LINE_SEPARATORS = re.compile(r"[ \t]+")
_OTS_ENTRY_SEPARATORS = re.compile(r"[ \t\r\n]+")
# Printable ASCII: what a number, yes/no or word entry may contain.
_OTS_ASCII_WORD_RE = re.compile(r"[\x21-\x7e]+")
# Control characters other than the separators (tab, CR, LF), including NUL.
_OTS_CONTROL_RE = re.compile(r"[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]")
# Below the 1024-byte word buffers the OTS readers copy a value into.
_OTS_VALUE_MAX_BYTES = 500
_OTS_NUMBER_RE = re.compile(
    r"[+-]?(?:[0-9]{1,3}(?:,[0-9]{3})+|[0-9]+)(?:\.[0-9]*)?(?:[eE][+-]?[0-9]+)?"
    r"|[+-]?\.[0-9]+(?:[eE][+-]?[0-9]+)?",
    re.ASCII,
)
_OTS_INTEGER_RE = re.compile(r"[+-]?[0-9]+\.?", re.ASCII)
# Accepted yes/no spellings, any case. They are written as "Y" or "N": the
# 2018-2020 ';' readers (get_parameters, kind 'b') match "Y"/"N" with a
# case-sensitive strcmp, and every reader in every year accepts uppercase.
_OTS_TRUE_WORDS = frozenset({"y", "yes", "true", "1"})
_OTS_FALSE_WORDS = frozenset({"n", "no", "false", "0"})


# Lines whose reader ots/amalgamate.py cannot identify from a literal label, but
# whose schema is known. Every US_1040 and state program reads "Status" as one
# 'l' word and compares it with its status names; tenforty sends these. The
# 2020-2024 US_1040 programs read "A18" as the 'b' alternative of
# get_parameter(infile, 'l', labelx, "A18 or B7a").
_OTS_STATUS_WORDS = frozenset(status.value for status in OTSFilingStatus)
_OTS_DECLARED_KINDS = {("US_1040", "A18"): OTSFieldKind.BOOLEAN}


def _is_finite(value: numbers.Real | str) -> bool:
    try:
        return math.isfinite(float(value))
    except OverflowError:
        return False


def _ots_number_problem(word: str) -> str | None:
    if not _OTS_NUMBER_RE.fullmatch(word):
        return f"expected a number, got {word!r}"
    if not _is_finite(word.replace(",", "")):
        return f"expected a finite number, got {word!r}"
    return None


def ots_canonical_number(value: numbers.Real | str) -> str:
    """Spell a finite number the way every OTS number reader accepts it.

    OTS's ``valid_float`` wants an ASCII digit right after any sign, so it
    rejects ``-.5`` that Python reads. The canonical spelling is fixed-point
    with a leading digit and no exponent (``-0.5``, ``50000.0``,
    ``10000000000000000.0``), from the shortest repr, so it parses back to the
    same double. Any finite double spells in at most ~330 characters, inside
    the 1,024-byte word buffers.
    """
    number = float(str(value).replace(",", ""))
    text = format(Decimal(repr(number)), "f")
    if "." not in text:
        text += ".0"
    return text


def _ots_entry_words(field: OTSField, text: str) -> list[str]:
    separators = (
        _OTS_ENTRY_SEPARATORS
        if field.terminator == OTSFieldTerminator.SEMICOLON
        else _OTS_LINE_SEPARATORS
    )
    return [word for word in separators.split(text) if word]


def _prepare_ots_value(
    form_id: str, field: OTSField, value: Any, *, from_typed_mapping: bool
) -> tuple[str | None, Any]:
    """Return ``(problem, value to write)``; ``problem`` is None when OTS can read it."""
    if value is None:
        return "expected a value, got None", value
    if not isinstance(value, (str, numbers.Real)):
        return f"expected a number or string, got {type(value).__name__}", value
    if isinstance(value, numbers.Real) and not _is_finite(value):
        return f"expected a finite number, got {value!r}", value
    text = str(value)
    if len(text.encode("utf-8")) > _OTS_VALUE_MAX_BYTES:
        return f"value is longer than {_OTS_VALUE_MAX_BYTES} bytes in UTF-8", value
    if _OTS_CONTROL_RE.search(text):
        return f"value contains a control character: {text!r}", value
    if _OTS_PRAGMA_WORD in text:
        return f"value contains the OTS pragma {_OTS_PRAGMA_WORD!r}", value
    if field.terminator == OTSFieldTerminator.SEMICOLON:
        if _OTS_ENTRY_BREAKERS & set(text):
            return f"value may not contain ';', '\"', '{{' or '}}': {text!r}", value
    elif _OTS_LINE_BREAKERS & set(text):
        return (
            f"value may not contain a line break, '\"', '{{' or '}}': {text!r}",
            value,
        )
    if text == str(field.default):
        return None, value
    kind = field.kind or _OTS_DECLARED_KINDS.get((form_id, field.key))
    if kind == OTSFieldKind.TEXT:
        return None, value
    if kind is None and field.key == "Status":
        if text in _OTS_STATUS_WORDS:
            return None, value
        return f"expected one of {sorted(_OTS_STATUS_WORDS)}, got {text!r}", value
    if kind is None and not from_typed_mapping:
        problem = (
            "OTS reads this line with a reader tenforty does not check, so "
            f"evaluate_form accepts only its template default {field.default!r}"
        )
        return problem, value
    words = _ots_entry_words(field, text)
    if not words:
        if field.terminator == OTSFieldTerminator.SEMICOLON:
            return None, value
        return "expected a value, got an empty entry", value
    if not all(_OTS_ASCII_WORD_RE.fullmatch(word) for word in words):
        return f"expected printable ASCII separated by spaces, got {text!r}", value
    several_allowed = field.terminator == OTSFieldTerminator.SEMICOLON and kind in (
        OTSFieldKind.NUMBER,
        None,
    )
    if len(words) != 1 and not several_allowed:
        return f"expected a single value, got {text!r}", value
    if kind == OTSFieldKind.NUMBER:
        if isinstance(value, bool):
            return f"expected a number, got {value!r}", value
        if problem := next(filter(None, map(_ots_number_problem, words)), None):
            return problem, value
        return None, " ".join(map(ots_canonical_number, words))
    if kind == OTSFieldKind.INTEGER:
        if isinstance(value, bool) or not _OTS_INTEGER_RE.fullmatch(words[0]):
            return f"expected a whole number, got {text!r}", value
        return None, value
    if kind == OTSFieldKind.BOOLEAN:
        if isinstance(value, numbers.Real) and value not in (0, 1):
            return f"expected Y or N, got {text!r}", value
        if words[0].lower() in _OTS_TRUE_WORDS:
            return None, "Y"
        if words[0].lower() in _OTS_FALSE_WORDS:
            return None, "N"
        return f"expected Y or N, got {text!r}", value
    return None, value


def prepare_ots_form_values(
    form_values: dict[str, Any],
    form_config: OTSForm,
    *,
    from_typed_mapping: bool = False,
) -> dict[str, Any]:
    """Check raw OTS form values and return them as they are written for OTS.

    OTS reads its input with helpers that call ``exit(1)`` on a value they cannot
    parse, which ends the Python process whatever ``on_error`` says. Each key must
    be a line of the form's template, and each value must be what the OTS program
    reads on that line: a finite ASCII number on an amount line, Y/N (or yes/no,
    true/false, 1/0, any case) on a yes/no line, and a single line of text on a
    text line. The template default is always accepted. Every number on an
    amount line is rewritten in ``ots_canonical_number``'s spelling and every
    yes/no answer as ``Y`` or ``N``, spellings every OTS reader accepts, so the
    accepted grammar never has to match OTS's own.

    A line whose reader ``ots/amalgamate.py`` could not identify (a label the
    program builds at run time, or a special reader such as Schedule D's
    capital-gain entries) fails closed: a raw value must be the template
    default. ``from_typed_mapping`` is for tenforty's own typed mapping, whose
    values for such lines are formatted from validated inputs; they still pass
    the tokenizer checks.

    Raises
    ------
        OTSInputError: Naming the first field whose key or value OTS cannot read.

    """
    fields = {field.key: field for field in form_config.fields}
    prepared: dict[str, Any] = {}
    for key, value in form_values.items():
        field = fields.get(key)
        if field is None:
            raise OTSInputError(
                form_config.year,
                form_config.form_id,
                str(key),
                "not a line of this form's OTS template",
            )
        problem, prepared[key] = _prepare_ots_value(
            form_config.form_id, field, value, from_typed_mapping=from_typed_mapping
        )
        if problem is not None:
            raise OTSInputError(form_config.year, form_config.form_id, key, problem)
    return prepared


def parse_ots_return(
    text: str,
    year: int | None = None,
    form_id: str | None = None,
) -> dict[str, Any]:
    """Parse an OTS return text into a dict of values.

    Args:
    ----
        text: The OTS return text.
        year: Optional tax year for context in error messages.
        form_id: Optional form ID for context in error messages.

    Returns:
    -------
        The parsed tax return values.

    Raises:
    ------
        OTSParseError: If the output is empty or cannot be parsed.

    """
    if not text or not text.strip():
        context = f" for {year}/{form_id}" if year and form_id else ""
        raise OTSParseError(f"OTS output is empty{context}", raw_output=text)

    def parse_value(val: str) -> int | float | str:
        """Parse string value into number if you can."""
        cleaned = val.replace(",", "")
        if "." in cleaned:
            try:
                return float(cleaned)
            except ValueError:
                logger.debug(
                    f"Couldn't parse value as number, leaving as string: [{val}]"
                )
                return val
        try:
            return int(cleaned)
        except ValueError:
            try:
                return float(cleaned)
            except ValueError:
                logger.debug(
                    f"Couldn't parse value as number, leaving as string: [{val}]"
                )
                return val

    fields = {}
    for line in text.split("\n"):
        if not line or line.isspace():
            continue
        if "=" in line:
            if _AMT_PREFIX in line:
                amt_match = _AMT_RE.search(line)
                if amt_match:
                    fields["amt"] = parse_value(amt_match.group(1))
                    continue
            before, _, after = line.partition("=")
            before_stripped = before.strip()
            after_stripped = after.strip()
            if before_stripped and after_stripped:
                identifier = before_stripped.split()[-1]
                rhs = after_stripped.split()[0]
                fields[identifier] = parse_value(rhs)
            else:
                logger.debug(f"Uninterpreted line: [{line}]")
        elif line.strip() in _DEDUCTION_CHOICE_LINES:
            fields[_ITEMIZING_FIELD] = _DEDUCTION_CHOICE_LINES[line.strip()]
        elif bracket_match := _BRACKET_RE.search(line):
            fields["tax_bracket"] = parse_value(bracket_match.group(1))
        elif effective_match := _EFFECTIVE_RE.search(line):
            fields["effective_tax_rate"] = parse_value(effective_match.group(1))
        else:
            logger.debug(f"Uninterpreted line: [{line}]")

    return fields


def validate_parsed_fields(
    fields: dict[str, Any],
    field_specs: list[OutputFieldSpec],
    year: int | None = None,
    form_id: str | None = None,
    strict: bool = False,
) -> list[str]:
    """Validate parsed OTS fields against specifications.

    Args:
    ----
        fields: Parsed fields from OTS output.
        field_specs: List of field specifications to validate against.
        year: Optional tax year for context in error messages.
        form_id: Optional form ID for context in error messages.
        strict: If True, raise OTSParseError on validation failures.

    Returns:
    -------
        List of validation warning messages (empty if all valid).

    Raises:
    ------
        OTSParseError: If strict=True and validation fails.

    """
    warnings_list: list[str] = []
    context = f" for {year}/{form_id}" if year and form_id else ""

    for spec in field_specs:
        value = fields.get(spec.ots_key)

        if value is None:
            if spec.required:
                warnings_list.append(
                    f"Missing required field '{spec.ots_key}'{context}"
                )
            continue

        if not isinstance(value, (int, float)):
            continue

        if spec.min_value is not None and value < spec.min_value:
            warnings_list.append(
                f"Field '{spec.ots_key}' value {value} below minimum {spec.min_value}{context}"
            )

        if spec.max_value is not None and value > spec.max_value:
            warnings_list.append(
                f"Field '{spec.ots_key}' value {value} above maximum {spec.max_value}{context}"
            )

    if strict and warnings_list:
        raise OTSParseError(
            f"Validation failed{context}: {'; '.join(warnings_list)}",
            raw_output=str(fields),
        )

    return warnings_list


def evaluate_form(
    year: int,
    federal_form_id: str = "US_1040",
    state_form_id: str | None = None,
    federal_form_values: dict[str, Any] | None = None,
    state_form_values: dict[str, Any] | None = None,
    on_error: str = "raise",
    fed_import_map: dict[str, str] | None = None,
) -> dict[str, dict[str, Any] | None]:
    """Evaluate an OTS form and return parsed values.

    Handles federal and state forms.

    Args:
    ----
        year: The tax year.
        federal_form_id: The OTS federal form ID.
        state_form_id: The OTS state form ID.
        federal_form_values: Input form values.
        state_form_values: Input form values.
        on_error: Error handling policy ("raise", "warn", or "ignore").
        fed_import_map: Maps federal output keys to state input keys,
            e.g. ``{"L11b": "L1"}`` to inject federal AGI into VA L1.

    Returns:
    -------
        dict of parsed return values.

    Raises:
    ------
        UnsupportedReturnError: Before any native call, when the year is
            graph-only (code "graph_only_year"): OTS runs 2018-2023 only.
        OTSInputError: Before any native call, when a key is not a line of the
            form's template or OTS cannot read its value (see
            ``prepare_ots_form_values``), whatever ``on_error`` says.
        BackendUnavailableError: When the OTS extension is not installed
            (a graph-only install, or Windows), whatever ``on_error`` says.

    """
    return _evaluate_forms(
        year,
        federal_form_id,
        state_form_id,
        federal_form_values,
        state_form_values,
        on_error,
        fed_import_map,
        from_typed_mapping=False,
    )


def _evaluate_form_typed(
    year: int,
    federal_form_id: str,
    state_form_id: str | None,
    federal_form_values: dict[str, Any],
    state_form_values: dict[str, Any] | None,
    on_error: str,
    fed_import_map: dict[str, str] | None,
) -> dict[str, dict[str, Any] | None]:
    """Evaluate the forms tenforty's typed mapping built (see evaluate_form)."""
    return _evaluate_forms(
        year,
        federal_form_id,
        state_form_id,
        federal_form_values,
        state_form_values,
        on_error,
        fed_import_map,
        from_typed_mapping=True,
    )


def _evaluate_forms(
    year: int,
    federal_form_id: str,
    state_form_id: str | None,
    federal_form_values: dict[str, Any] | None,
    state_form_values: dict[str, Any] | None,
    on_error: str,
    fed_import_map: dict[str, str] | None,
    *,
    from_typed_mapping: bool,
) -> dict[str, dict[str, Any] | None]:
    require_ots_year(year)
    load_otslib()
    if federal_form_values is None:
        federal_form_values = {}

    if state_form_values is None:
        state_form_values = {}

    key = (year, federal_form_id)
    federal_form_config = ots_catalog().forms.get(key)
    if federal_form_config is None:
        raise ValueError(f"No form available under key: [{key}]")
    federal_form_values = prepare_ots_form_values(
        federal_form_values,
        federal_form_config,
        from_typed_mapping=from_typed_mapping,
    )

    state_form_config = None
    if state_form_id is not None:
        key = (year, state_form_id)
        state_form_config = ots_catalog().forms.get(key)
        if state_form_config is None:
            raise ValueError(f"No form available under key: [{key}]")
        state_form_values = prepare_ots_form_values(
            state_form_values,
            state_form_config,
            from_typed_mapping=from_typed_mapping,
        )

    form_text = generate_ots_return(federal_form_values, federal_form_config)
    logger.debug(f"Raw Federal OTS Input:\n{form_text}")
    ots_output = load_otslib()._evaluate_form(
        year, federal_form_id, form_text, on_error=on_error
    )
    logger.debug(f"Raw Federal OTS Output:\n{ots_output}")
    federal_return = parse_ots_return(ots_output, year=year, form_id=federal_form_id)
    logger.debug(f"Completed Federal Form Values: {federal_return}")

    # Process state return.
    if state_form_config is None:
        return {"federal": federal_return, "state": None}

    fed_values = {f"_FED_{k}": v for k, v in federal_return.items()}
    if fed_import_map:
        for fed_key, state_key in fed_import_map.items():
            if fed_key in federal_return:
                fed_values[state_key] = federal_return[fed_key]
    state_form_text = generate_ots_return(
        state_form_values | fed_values,
        state_form_config,
    )
    logger.debug(f"Raw State OTS Input:\n{state_form_text}")
    state_output = load_otslib()._evaluate_form(
        year,
        state_form_id,
        state_form_text,
        fed_form_text=ots_output,
        on_error=on_error,
    )
    logger.debug(f"Raw State OTS Output:\n{state_output}")
    state_return = parse_ots_return(state_output, year=year, form_id=state_form_id)
    logger.debug(f"Completed State Form Values:\n{state_return}")

    return {"federal": federal_return, "state": state_return}


_FORM_DISPATCH_ALIASES = {
    "Form_6781": "f6781",
    "Form_8812": "f8812",
    "Form_8995": "f8995",
    "Form_8959": "f8959",
    "Form_8960": "f8960",
}


def _form_8995_input_values(
    year: int,
    federal_return: dict[str, Any],
) -> dict[str, Any]:
    qbi = federal_return.get("S1_3", 0.0) - sum(
        federal_return.get(key, 0.0) for key in ("S1_15", "S1_16", "S1_17")
    )
    if "D15" in federal_return and "D16" in federal_return:
        capital_gain = max(
            0.0,
            min(federal_return["D15"], federal_return["D16"]),
        )
    else:
        gain_key = "L7a" if year >= 2025 else "L7"
        capital_gain = max(0.0, federal_return.get(gain_key, 0.0))
    net_capital_gain = max(
        0.0,
        federal_return.get("L3a", 0.0) + capital_gain,
    )
    return {
        "FileName1040": "__FED_FILENAME__",
        "L1_i_c": qbi,
        "L12": net_capital_gain,
    }


def _form_8995a_deduction(
    year: int,
    filing_status: Any,
    natural_input: dict[str, Any],
    federal_return: dict[str, Any],
    form_8995: dict[str, Any],
) -> float:
    threshold = qbi_threshold(year, filing_status)
    phase_range = (
        100_000.0 if filing_status == OTSFilingStatus.MARRIED_JOINT else 50_000.0
    )
    taxable_income_before_qbi = federal_return.get("L15", 0.0)
    if natural_input.get("qbi_is_sstb") is None:
        require_business_type(
            year, filing_status, taxable_income_before_qbi, form_8995.get("L5", 0.0)
        )
    phase = min(
        1.0,
        max(0.0, (taxable_income_before_qbi - threshold) / phase_range),
    )

    applicable_percentage = 1.0 - phase if natural_input.get("qbi_is_sstb") else 1.0
    qbi_component = form_8995.get("L5", 0.0) * applicable_percentage
    applicable_wages = natural_input["qbi_w2_wages"] * applicable_percentage
    applicable_ubia = natural_input["qbi_ubia"] * applicable_percentage
    wage_property_limit = max(
        0.5 * applicable_wages,
        0.25 * applicable_wages + 0.025 * applicable_ubia,
    )
    reduction = max(0.0, qbi_component - wage_property_limit) * phase
    limited_qbi_component = qbi_component - reduction
    reit_ptp_component = form_8995.get("L9", 0.0)
    taxable_income_limit = form_8995.get("L14", 0.0)
    return min(limited_qbi_component + reit_ptp_component, taxable_income_limit)


def _evaluate_subordinate(
    year: int,
    form_id: str,
    form_values: dict[str, Any],
    on_error: str = "raise",
    fed_form_text: str | None = None,
) -> dict[str, Any]:
    """Evaluate a single subordinate form (Schedule SE, Form 8959, etc.)."""
    key = (year, form_id)
    form_config = ots_catalog().forms.get(key)
    if form_config is None:
        raise ValueError(f"No form available under key: [{key}]")
    form_text = generate_ots_return(form_values, form_config)
    logger.debug(f"Raw {form_id} OTS Input:\n{form_text}")
    dispatch_id = _FORM_DISPATCH_ALIASES.get(form_id, form_id)
    ots_output = load_otslib()._evaluate_form(
        year,
        dispatch_id,
        form_text,
        fed_form_text=fed_form_text,
        on_error=on_error,
    )
    logger.debug(f"Raw {form_id} OTS Output:\n{ots_output}")
    return parse_ots_return(ots_output, year=year, form_id=form_id)


## LEVEL 1: Map from natural description, eg "w2_income", to OTS line-level
##          description, eg "L1a", and back.
def subordinate_form_applies(
    sub_cfg: SubordinateFormConfig, natural_input: dict[str, Any]
) -> bool:
    """Decide whether a subordinate form has any input worth evaluating.

    Judged on the natural inputs the form consumes, not on the formatted OTS
    values. A mapping expressed as a callable returns a preformatted string
    that no numeric test can see: Form 8959 takes self-employment income that
    way, so a filer with SE earnings and no W-2 wages used to look entirely
    empty and the form never ran. Formatting must not decide whether a form
    runs.

    A form can also consume a natural indirectly, receiving it from the
    federal return through `fed_import_map` — Form 8960 takes its net gain
    from Form 1040 line 7 that way. Those naturals never appear in
    `input_map`, so the form declares them in `activation_naturals`.
    """
    consumed = set(sub_cfg.input_map) | set(sub_cfg.activation_naturals)
    return any(
        isinstance(value, (int, float)) and value != 0
        for key, value in natural_input.items()
        if key in consumed
    )


def map_natural_to_ots_input(
    natural_input: dict[str, Any], natural_mapping: dict[str, str]
):
    """Translate human-readable quantity labels to the line-level labels OTS expects."""
    out = {}
    for k, v in natural_input.items():
        if k not in natural_mapping:
            continue
        ots_key = natural_mapping[k]
        match ots_key:
            case str():
                match v:
                    case StrEnum():
                        out[ots_key] = v.value
                    case _:
                        out[ots_key] = v
            case _ if callable(ots_key):
                _ots_key, _ots_value = ots_key(v)
                if _ots_key in out:
                    out[_ots_key] = out[_ots_key] + "\n" + _ots_value
                else:
                    out[_ots_key] = _ots_value
            case _:
                raise ValueError(f"Unexpected OTS key type: [{type(ots_key)}]")

    return out


def map_ots_to_natural_output(
    ots_output: dict[str, Any],
    natural_mapping: dict[str, str],
    retained_keys=frozenset(["tax_bracket", "effective_tax_rate", "amt"]),
    transforms: dict[str, Callable[[float], float]] | None = None,
    line_transforms: dict[str, Callable[[dict[str, Any]], float]] | None = None,
):
    """Translate line-level OTS output labels into human-readable quantity labels."""
    named = {
        natural_mapping[k]: v for k, v in ots_output.items() if k in natural_mapping
    }
    for name, transform in (transforms or {}).items():
        if name in named:
            named[name] = transform(named[name])
    for name, line_transform in (line_transforms or {}).items():
        if name in named:
            named[name] = line_transform(ots_output)
    return {k: v for k, v in ots_output.items() if k in retained_keys} | named


# OTS state programs that build their own itemized deduction from the Schedule A
# lines of the federal return they read. OTS forces the standard deduction only
# by receiving no Schedule A, which would empty theirs too.
_OTS_STATES_READING_FEDERAL_SCHEDULE_A = frozenset(
    {OTSState.AZ, OTSState.CA, OTSState.NY}
)


# Inputs OTS must not drop silently: a nonzero value is refused for any return
# whose OTS programs do not use it, rather than computed without it. Each maps
# to the remedy the refusal offers.
_OTS_REFUSED_WHEN_UNREAD = {
    "dependent_exemptions": (
        "Pass dependent_exemptions=0 if no state exemption amount is intended. "
        "If you meant a number of dependents, pass it as num_dependents; "
        "exemption dollars are not converted to a count. Otherwise use "
        "backend='graph' for a 2024 or later state and year whose graph maps "
        "dependent_exemptions (with allow_unvalidated=True for a state outside "
        "graph scope)."
    ),
    "incentive_stock_option_gains": (
        "No other input carries the Form 6251 incentive stock option "
        "adjustment, and no backend computes this year with it: the graph "
        "covers 2024 and later. Pass incentive_stock_option_gains=0 only if the "
        "return has no such adjustment."
    ),
}


# Inputs tenforty maps, for some years, onto a line that year's OTS template
# lacks, so the value never reached OTS. They are refused only where a map in
# the return does that (``ots_drops_input``); elsewhere they behave as before.
_OTS_REFUSED_WHEN_DROPPED = {
    "state_adjustment": (
        "tenforty maps it to a CA 540 line the 2018 and 2019 OTS templates do "
        "not have, and no other backend computes CA for those "
        "years: the graph covers 2024 and later. Pass state_adjustment=0 only "
        "if the return has no California adjustment."
    ),
}


# Inputs whose OTS return before 2024 is mapped and read but incomplete: the
# program takes Schedule SE tax, its deductible half and the QBI deduction as
# inputs and nothing orchestrates Schedule SE or Form 8995 for those years, so
# the return would omit them. Maps a name to the years OTS
# cannot compute it for and the remedy the refusal offers.
_OTS_REFUSED_INCOMPLETE_YEARS = {
    "social_security_benefits": (
        range(2018, 2024),
        (
            "OTS is not used for retirement income before 2024 in this "
            "integration: no independent evidence checks its Social Security "
            "worksheet for those years, and the graph backend computes 2024-2025 "
            "only. Pass social_security_benefits=0 to compute without it."
        ),
    ),
    "ira_distributions": (
        range(2018, 2024),
        (
            "OTS is not used for retirement income before 2024 in this "
            "integration: no independent evidence checks its Social Security "
            "worksheet for those years, and the graph backend computes 2024-2025 "
            "only. Pass ira_distributions=0 to compute without it."
        ),
    ),
    "pensions": (
        range(2018, 2024),
        (
            "OTS is not used for retirement income before 2024 in this "
            "integration: no independent evidence checks its Social Security "
            "worksheet for those years, and the graph backend computes 2024-2025 "
            "only. Pass pensions=0 to compute without it."
        ),
    ),
    "unemployment_compensation": (
        range(2018, 2024),
        (
            "OTS is not used for retirement income before 2024 in this "
            "integration: no independent evidence checks its Social Security "
            "worksheet for those years, and the graph backend computes 2024-2025 "
            "only. Pass unemployment_compensation=0 to compute without it."
        ),
    ),
    "self_employment_income": (
        range(2018, 2024),
        (
            "This integration cannot determine the Schedule SE and QBI amounts "
            "the return needs before 2024: OTS does not orchestrate Schedule SE "
            "or Form 8995, so self-employment tax, its "
            "deductible half and the QBI deduction would be omitted. "
            "backend='graph' covers "
            "2024-2025 only. Pass self_employment_income=0 only if the return "
            "has no self-employment income."
        ),
    ),
}


# Special-rate gains refused on every OTS year: upstream defects
# (docs/upstream-ots-reports.md report 30), and collectibles in 2020-2021,
# where no defect is known and the input has not been enabled.
_OTS_SPECIAL_GAIN_NOT_ENABLED = (
    "tenforty has not enabled it for 2020 and 2021. No defect is known in "
    "that Schedule D Tax Worksheet, but tenforty's tests check it against an "
    "independent derivation on one return a year only"
)
_OTS_REFUSED_SPECIAL_GAIN_YEARS: dict[
    str, tuple[tuple[range | tuple[int, ...], str], ...]
] = {
    "collectibles_gain": (
        (
            (2018,),
            (
                "its 2018 Schedule D Tax Worksheet follows the pre-2018 layout, "
                "without the line that taxes 28% rate gain at ordinary rates up to "
                "the top of the 24% bracket"
            ),
        ),
        (
            (2019,),
            (
                "its 2019 Schedule D Tax Worksheet starts from wages instead of "
                "taxable income, and its line 45 adds gain amounts in place of the "
                "taxes on them"
            ),
        ),
        (range(2020, 2022), _OTS_SPECIAL_GAIN_NOT_ENABLED),
        (
            range(2022, 2026),
            (
                "its Schedule D Tax Worksheet computes lines 33-43 only when line 1 "
                "equals line 32, the reverse of the instruction, so the 20%, 25% and "
                "28% taxes are left out"
            ),
        ),
    ),
    "unrecaptured_section_1250_gain": (
        (
            range(2018, 2020),
            ("its 2018 and 2019 programs have no line for Schedule D line 19"),
        ),
        (
            range(2020, 2026),
            (
                "its Form 6251 Part III never computes lines 35-37, so the AMT "
                "leaves unrecaptured section 1250 gain untaxed"
            ),
        ),
    ),
}


def _require_ots_special_gains(
    year: int, state: OTSState, natural_form_values: dict[str, Any]
) -> None:
    for name, defects in _OTS_REFUSED_SPECIAL_GAIN_YEARS.items():
        value = natural_form_values.get(name, 0.0)
        if not value:
            continue
        for years, why in defects:
            if year in years:
                raise UnsupportedInputError(
                    f"OTS cannot compute {name}={value!r} on "
                    f"{_ots_return_where(year, state)}: {why}. "
                    + (
                        "backend='graph' computes it."
                        if year >= 2024
                        else f"No backend computes it for {year}: the graph "
                        "covers 2024 and later."
                    ),
                    code="ots_special_rate_gain",
                    identifier=name,
                )


def _ots_return_input_maps(
    year: int, state: OTSState
) -> list[tuple[str, dict[str, Any]]]:
    form_ids = ["US_1040"]
    if (state_form_id := STATE_TO_FORM.get(state)) is not None:
        form_ids.append(state_form_id)
    maps = [
        (form_id, config.input_map)
        for form_id in form_ids
        if (config := ots_catalog().natural.get((year, form_id))) is not None
    ]
    maps += [
        (sub_cfg.form_id, sub_cfg.input_map)
        for sub_cfg in ots_catalog().subordinate.get(year, [])
    ]
    return maps


def ots_drops_input(name: str, year: int, state: OTSState) -> bool:
    """Whether a map in this year's OTS return sends the input to a missing line.

    The key is not a line of the program's template, so the value is dropped
    before it reaches OTS, whatever any other program in the return does.
    """
    return any(
        isinstance(ots_key := input_map.get(name), str)
        and (year, form_id) in ots_catalog().forms
        and ots_key not in _ots_template_keys(year, form_id)
        for form_id, input_map in _ots_return_input_maps(year, state)
    )


def ots_reads_input(name: str, year: int, state: OTSState) -> bool:
    """Whether any OTS program in this year's return uses the natural input.

    The return is the federal 1040, the state's program and the year's
    subordinate forms; a computed carrier field counts as reading its input.
    A mapping onto a key the program accepts but never uses
    (``OTS_UNREAD_INPUT_KEYS``) does not count, nor does one onto a key the
    year's template lacks, which never reaches OTS at all.
    """
    carrier = OTS_INPUT_CARRIERS.get(name)
    form_ids = ["US_1040"]
    if (state_form_id := STATE_TO_FORM.get(state)) is not None:
        form_ids.append(state_form_id)
    maps = [
        (form_id, config.input_map)
        for form_id in form_ids
        if (config := ots_catalog().natural.get((year, form_id))) is not None
    ]
    for sub_cfg in ots_catalog().subordinate.get(year, []):
        if name in sub_cfg.activation_naturals:
            return True
        maps.append((sub_cfg.form_id, sub_cfg.input_map))

    def used(form_id: str, input_map: dict[str, Any], natural: str | None) -> bool:
        if natural is None or natural not in input_map:
            return False
        ots_key = input_map[natural]
        if not isinstance(ots_key, str):
            return True
        unread = OTS_UNREAD_INPUT_KEYS.get((year, form_id), frozenset())
        on_template = (year, form_id) not in ots_catalog().forms or ots_key in (
            _ots_template_keys(year, form_id)
        )
        return on_template and ots_key not in unread

    return any(
        used(form_id, input_map, name) or used(form_id, input_map, carrier)
        for form_id, input_map in maps
    )


def _require_ots_one_schedule_se(
    year: int, state: OTSState, natural_form_values: dict[str, Any]
) -> None:
    """Refuse the per-spouse Schedule SE inputs: OTS figures one Schedule SE."""
    supplied = [
        name for name in SE_OWNER_INPUTS if natural_form_values.get(name) is not None
    ]
    if not supplied:
        return
    remedy = (
        " backend='graph' computes a Schedule SE for each spouse for 2024-2025."
        if year in (2024, 2025)
        else " No backend computes a Schedule SE for each spouse for this year: "
        "the graph covers 2024-2025."
    )
    raise UnsupportedInputError(
        f"OTS figures one Schedule SE per return, so it cannot take "
        f"{', '.join(supplied)} on {_ots_return_where(year, state)}.{remedy}",
        code="unsupported_input",
        identifier=supplied[0],
        details={"engine": "ots", "year": year},
    )


def _require_ots_reads_inputs(
    year: int, state: OTSState, natural_form_values: dict[str, Any]
) -> None:
    for name, remedy in _OTS_REFUSED_WHEN_UNREAD.items():
        value = natural_form_values.get(name, 0.0)
        if not value or ots_reads_input(name, year, state):
            continue
        where = _ots_return_where(year, state)
        raise UnsupportedInputError(
            f"OTS does not use {name}={value!r} on {where}, so it would "
            f"compute the return without it. {remedy}"
        )
    for name, (years, remedy) in _OTS_REFUSED_INCOMPLETE_YEARS.items():
        value = natural_form_values.get(name, 0.0)
        if value and year in years:
            raise UnsupportedInputError(
                f"OTS cannot compute {name}={value!r} completely on "
                f"{_ots_return_where(year, state)}, so it would compute the "
                f"return without what it requires. {remedy}"
            )
    _require_ots_social_security_inputs(year, state, natural_form_values)
    for name, remedy in _OTS_REFUSED_WHEN_DROPPED.items():
        value = natural_form_values.get(name, 0.0)
        if value and ots_drops_input(name, year, state):
            raise UnsupportedInputError(
                f"OTS does not use {name}={value!r} on {_ots_return_where(year, state)}"
                f", so it would compute the return without it. {remedy}"
            )


_DEPENDENT_WORKSHEET_BY_YEAR: dict[int, tuple[int, dict[OTSFilingStatus, int]]] = {
    year: (
        add_on,
        {
            OTSFilingStatus.SINGLE: single,
            OTSFilingStatus.MARRIED_SEPARATE: single,
            OTSFilingStatus.MARRIED_JOINT: joint,
            OTSFilingStatus.HEAD_OF_HOUSEHOLD: head,
        },
    )
    for year, add_on, single, joint, head in (
        (2018, 350, 12_000, 24_000, 18_000),
        (2019, 350, 12_200, 24_400, 18_350),
        (2020, 350, 12_400, 24_800, 18_650),
        (2021, 350, 12_550, 25_100, 18_800),
        (2022, 400, 12_950, 25_900, 19_400),
        (2023, 400, 13_850, 27_700, 20_800),
        (2024, 450, 14_600, 29_200, 21_900),
        (2025, 450, 15_750, 31_500, 23_625),
    )
}
"""Standard Deduction Worksheet for Dependents: the line 2 add-on and the line 3
basic amounts, by year (Form 1040 instructions for each year;
tests/fixtures/claimable-dependent/evidence.md lists the pages)."""


_EARNINGS_AFTER_MAX_SE_DEDUCTION = (
    1 - SCHEDULE_SE_NET_EARNINGS_RATE * Fraction(153, 1000) / 2
)
"""Schedule SE: the deductible half of SE tax is at most half of 15.3% of 92.35%
of the profit, so earned income keeps at least this share of it."""


def _exact_amount(value: object) -> Fraction:
    return Fraction(str(value or 0))


def _earned_income_floor(
    natural_form_values: dict[str, Any],
) -> tuple[Fraction, bool]:
    """Return a lower bound on worksheet earned income, and whether it is exact.

    Amounts are read as the decimals the caller wrote, and the bound is exact
    rational arithmetic, so a sum the caller sees as equal to the cap is not
    lost to binary rounding. Wages count in full, and so does a business loss.
    A profit whose net earnings (92.35% of it, Schedule SE line 4a) are under
    $400 owes no self-employment tax (line 4c), so it counts in full too; the
    stop is tested on both the exact product and the engines' floating-point
    one, and either reaching $400 takes the bound. Above the stop, the profit
    keeps at least ``_EARNINGS_AFTER_MAX_SE_DEDUCTION`` of itself.
    """
    wages = _exact_amount(natural_form_values.get("w2_income"))
    business = natural_form_values.get("self_employment_income") or 0
    profit = _exact_amount(business)
    below_stop = (
        profit * SCHEDULE_SE_NET_EARNINGS_RATE < SCHEDULE_SE_MINIMUM_NET_EARNINGS
        and float(business) * 0.9235 < SCHEDULE_SE_MINIMUM_NET_EARNINGS
    )
    if profit <= 0 or below_stop:
        return wages + profit, True
    return wages + profit * _EARNINGS_AFTER_MAX_SE_DEDUCTION, False


def _require_ots_dependent_worksheet(
    year: int, state: OTSState, natural_form_values: dict[str, Any]
) -> None:
    """Refuse a claimable filer's OTS return unless the worksheet gives the basic amount.

    No OTS federal program has the Standard Deduction Worksheet for Dependents:
    each applies the full basic standard deduction and prints that it assumes
    nobody can claim the filer. The worksheet's amount (before the age and
    blindness boxes) is the larger of earned income plus the add-on and a
    minimum, but no more than the basic amount, so it is the basic amount
    exactly when earned income plus the add-on reaches it. There OTS is right
    and the return is computed. The test uses ``_earned_income_floor``, exact
    for wages, losses and profits under the Schedule SE stop, and a lower
    bound above it. So OTS never computes a return the worksheet limits; it
    can refuse a return with a larger profit whose exact earned income just
    reaches the basic amount, and its message then says only that OTS cannot
    establish the full amount.
    """
    filing_status = natural_form_values.get("filing_status")
    joint = filing_status == OTSFilingStatus.MARRIED_JOINT
    flags = [
        name
        for name in (
            "filer_claimable_as_dependent",
            "spouse_claimable_as_dependent",
        )
        if natural_form_values.get(name)
        and (name == "filer_claimable_as_dependent" or joint)
    ]
    if not flags or year not in _DEPENDENT_WORKSHEET_BY_YEAR:
        return
    add_on, basic_amounts = _DEPENDENT_WORKSHEET_BY_YEAR[year]
    basic = basic_amounts.get(filing_status)
    if basic is None:
        return
    earned, exact = _earned_income_floor(natural_form_values)
    if earned + add_on >= basic:
        return
    if exact:
        finding = (
            f"Here earned income ({float(earned):,.2f} from w2_income and "
            f"self_employment_income) plus ${add_on:,} is below the ${basic:,} "
            "basic amount, so the worksheet limits the standard deduction."
        )
    else:
        finding = (
            f"Here earned income is at least about {float(earned):,.2f} (w2_income, and "
            "self_employment_income less the most its deductible half of "
            f"self-employment tax can be), and that plus ${add_on:,} is below "
            f"the ${basic:,} basic amount, so tenforty cannot establish that the "
            "worksheet allows the full basic amount."
        )
    raise UnsupportedInputError(
        "OTS has no Standard Deduction Worksheet for Dependents: its "
        f"{year} federal program applies the full basic standard deduction, "
        "assuming nobody can claim the filer, so it cannot apply "
        f"{flags[0]}=True on {_ots_return_where(year, state)}. "
        + finding
        + _graph_remedy(year, state)
    )


def _require_ots_social_security_inputs(
    year: int, state: OTSState, natural_form_values: dict[str, Any]
) -> None:
    """Refuse Social Security inputs OTS's own worksheet would not honour."""
    benefits = natural_form_values.get("social_security_benefits") or 0.0
    if not benefits:
        return
    where = _ots_return_where(year, state)
    separate = (
        natural_form_values.get("filing_status") == OTSFilingStatus.MARRIED_SEPARATE
    )
    if separate and natural_form_values.get("lived_with_spouse") is None:
        raise UnsupportedInputError(
            "A Married/Sep return with social_security_benefits needs "
            "lived_with_spouse: the Social Security Benefits Worksheet's base "
            "amount is $25,000 if the filer lived apart from the spouse all year "
            "and $0 if they lived together at any time. Pass lived_with_spouse.",
            code="required_fact",
            identifier="lived_with_spouse",
        )
    if natural_form_values.get("lived_with_spouse"):
        raise UnsupportedInputError(
            "OTS gives every married-filing-separately return the $25,000 "
            f"Social Security base amount on {where} and has no input for a "
            "filer who lived with the spouse, whose base amount is $0, so it "
            "can understate the taxable benefits (upstream OTS report 32). "
            "Use backend='graph'."
        )


def _ots_return_where(year: int, state: OTSState) -> str:
    state_form_id = STATE_TO_FORM.get(state)
    if state_form_id is not None:
        return f"{state.value} {year} ({state_form_id})"
    if state == OTSState.NONE:
        return f"the {year} federal return with no state"
    return f"{state.value} {year}, which has no state income tax return"


def _schedule_a_inputs(natural_form_values: dict[str, Any]) -> dict[str, object]:
    """Return the nonzero public inputs OTS enters on the federal Schedule A."""
    found: dict[str, object] = {}
    for name in OTS_INPUT_CARRIERS:
        value = natural_form_values.get(name)
        if isinstance(value, dict):
            if any(value.values()):
                found[name] = value
        elif value:
            found[name] = value
    return found


def _graph_remedy(year: int | None, state: OTSState) -> str:
    """Suggest graph only where it computes the whole requested return."""
    tax_state = None if state in (None, OTSState.NONE) else state
    if year is not None and graph_covers(year, tax_state):
        if graph_state_in_scope(tax_state, year):
            return " backend='graph' computes it."
        return (
            " backend='graph' with allow_unvalidated=True computes it on the graph "
            "backend, which is not yet validated for this state."
        )
    return " No other backend computes this return."


def _require_ots_federal_itemized(
    state: OTSState, natural_form_values: dict[str, Any], year: int | None
) -> None:
    """Refuse federal_itemized combinations OTS cannot carry exactly."""
    model = natural_form_values.get("federal_itemized")
    if not model:
        return
    regular, amt = model["regular_tax"], model["amt"]
    if amt > regular:
        raise UnsupportedInputError(
            f"OTS cannot take federal_itemized with amt ({amt!r}) above "
            f"regular_tax ({regular!r}): it carries regular_tax - amt on Schedule "
            "A line 6, which cannot be negative." + _graph_remedy(year, state)
        )
    if state in _OTS_STATES_READING_FEDERAL_SCHEDULE_A and (regular or amt):
        raise UnsupportedInputError(
            f"OTS cannot yet take a nonzero federal_itemized for {state.value}: its "
            f"{state.value} program reads the federal Schedule A by line, and the "
            "split OTS uses for federal_itemized (lines 6 and 16) would change its "
            "state deduction in ways not yet established. The "
            "deprecated itemized_deductions keeps working for "
            f"{state.value} on OTS during the transition." + _graph_remedy(year, state)
        )


_CA_LINE_62_THRESHOLD = Decimal(1_000_000)
_CA_LINE_62_RATE = Decimal("0.01")


def _ca_line_62(state: OTSState, state_return: dict[str, Any] | None) -> int:
    """Form 540 line 62 from line 19 of a CA_540 run, or 0.

    Line 62 is the Mental Health Services Tax (the Behavioral Health Services
    Tax from 2025): 1% of line 19 taxable income over $1,000,000, "using whole
    dollars only" (Form 540 booklet, line 62 worksheet, 2018-2025). OTS CA_540
    reads line 62 as an entered amount and adds it into total tax (line 64;
    line 65 in 2020 and 2021), so it is computed here and entered on a second
    run. Nothing OTS computes before line 64 reads line 62, so line 19 is the
    same on both runs.
    """
    if state != OTSState.CA or not state_return:
        return 0
    context = DECIMAL_CONTEXT
    taxable_income = Decimal(str(state_return["L19"])).quantize(
        Decimal(1), ROUND_HALF_UP, context=context
    )
    excess = context.subtract(taxable_income, _CA_LINE_62_THRESHOLD)
    if excess <= 0:
        return 0
    return int(
        context.multiply(excess, _CA_LINE_62_RATE).quantize(
            Decimal(1), ROUND_HALF_UP, context=context
        )
    )


# OTS NY IT-201 picks a tax computation worksheet in `tax_computation_worksheet`
# once line 33 (NY AGI) is over $107,650. Where its choice or arithmetic departs
# from IT-201-I for a return natural inputs reach, tenforty refuses the return
# before OTS runs its NY program (tenforty-s48h.94, upstream report 9):
#
# - 2021-2025, Single and Married/Sep: worksheet 10 is guarded by line 38 <=
#   $5,000,000 where IT-201-I says more than $5,000,000, so line 38 over
#   $5,000,000 with line 33 at most $25,000,000 reaches "AGI Case not handled"
#   and `exit(1)`, ending the Python process. Above $25,000,000, worksheet 11
#   multiplies by 0.0109 where IT-201-I prints 10.9%.
# - 2021 only (2021 IT-201-I worksheets, pp. 52-56): worksheet 4 skips its
#   phase-in from $5,050,000 of line 33 instead of $2,205,350, and worksheet 5
#   enters line 33 less $63,086 on line 6 instead of $63,086 (joint and
#   surviving spouse); worksheets 14-16 multiply by 0.0109 where IT-201-I prints
#   9.65%, 10.3% and 10.9% (head of household); worksheet 9 skips its phase-in
#   from $1,127,500 instead of $1,127,550 (single and separate).
#
# The NY map passes OTS no NY-only line, so line 33 is federal AGI as OTS
# rebuilds it from the federal return (lines 20-23 and 25-31 take no natural
# input), line 36 is 0, and line 34 is the standard deduction: above $1,000,000
# of line 33, IT-196 allows only half the charitable gifts of federal Schedule A
# lines 11-13 (OTS `wrksheet5` and `wrksheet6`), which no natural input fills.
# Every interval below lies above $1,000,000, so each is a line 33 interval.
_NY_STANDARD_DEDUCTION = {
    OTSFilingStatus.SINGLE: 8_000.0,
    OTSFilingStatus.MARRIED_SEPARATE: 8_000.0,
    OTSFilingStatus.MARRIED_JOINT: 16_050.0,
    OTSFilingStatus.WIDOW_WIDOWER: 16_050.0,
    OTSFilingStatus.HEAD_OF_HOUSEHOLD: 11_200.0,
}
_NY_WORKSHEET_10_TAXABLE_INCOME = 5_000_000.0
_NY_WORKSHEET_11_AGI = 25_000_000.0
_SEPARATE_OR_SINGLE = frozenset(
    {OTSFilingStatus.SINGLE, OTSFilingStatus.MARRIED_SEPARATE}
)
_JOINT_OR_SURVIVING = frozenset(
    {OTSFilingStatus.MARRIED_JOINT, OTSFilingStatus.WIDOW_WIDOWER}
)
_EXIT_PROBLEM = (
    "its New York taxable income (IT-201 line 38) is over $5,000,000, a case "
    "OTS's worksheet selection does not handle: its NY program would end the "
    "whole Python process"
)
_TENTH_PROBLEM = (
    "its New York AGI (IT-201 line 33) is over $25,000,000, where OTS's tax "
    "computation worksheet 11 multiplies taxable income by 1.09% instead of the "
    "10.9% IT-201-I prints, so OTS would report a tenth of the tax"
)


@dataclass(frozen=True)
class _NyWorksheetDefect:
    """Line 33 from ``low`` (inclusive) up to ``high`` (exclusive) is misstated."""

    years: range
    statuses: frozenset[OTSFilingStatus]
    low: float
    high: float
    problem: str


# Line 38 over $5,000,000 is line 33 over $5,000,000 plus the $8,000 deduction.
# The 2021 phase-in multipliers are rounded to four places (Round, half up), so
# OTS and IT-201-I agree until (line 33 - base) / 50,000 rounds away from 1.
_NY_WORKSHEET_DEFECTS = (
    _NyWorksheetDefect(
        range(2021, 2026),
        _SEPARATE_OR_SINGLE,
        math.nextafter(_NY_WORKSHEET_10_TAXABLE_INCOME + 8_000.0, math.inf),
        math.nextafter(_NY_WORKSHEET_11_AGI, math.inf),
        _EXIT_PROBLEM,
    ),
    _NyWorksheetDefect(
        range(2021, 2026),
        _SEPARATE_OR_SINGLE,
        math.nextafter(_NY_WORKSHEET_11_AGI, math.inf),
        math.inf,
        _TENTH_PROBLEM,
    ),
    _NyWorksheetDefect(
        range(2021, 2022),
        _SEPARATE_OR_SINGLE,
        1_127_500.0,
        1_127_547.5,
        "OTS's 2021 worksheet 9 skips its phase-in from $1,127,500 of New York "
        "AGI (IT-201 line 33) where IT-201-I says $1,127,550, so it would "
        "overstate the tax",
    ),
    _NyWorksheetDefect(
        range(2021, 2022),
        _JOINT_OR_SURVIVING,
        2_205_352.5,
        5_049_997.5,
        "its New York AGI (IT-201 line 33) is over $2,205,350 and under "
        "$5,049,997.50, where OTS's 2021 worksheet 4 keeps phasing in past the "
        "$2,205,350 IT-201-I stops at and its worksheet 5 enters line 33 less "
        "$63,086 where IT-201-I enters $63,086, so OTS would misstate the tax",
    ),
    _NyWorksheetDefect(
        range(2021, 2022),
        frozenset({OTSFilingStatus.HEAD_OF_HOUSEHOLD}),
        math.nextafter(1_616_450.0 + 11_200.0, math.inf),
        math.inf,
        "its New York taxable income (IT-201 line 38) is over $1,616,450, where "
        "OTS's 2021 worksheets 14 to 16 multiply it by 1.09% instead of the "
        "9.65%, 10.3% and 10.9% IT-201-I prints, so OTS would report about a "
        "tenth of the tax",
    ),
)

_NY_LINE_INPUTS = (
    "w2_income",
    "taxable_interest",
    "ordinary_dividends",
    "short_term_capital_gains",
    "long_term_capital_gains",
    "self_employment_income",
    "rental_income",
    "schedule_1_income",
)


def _positive_input_total(natural_form_values: dict[str, Any]) -> float:
    """Bound federal AGI from above: no natural input adds more than its value."""
    return sum(
        float(value)
        for value in natural_form_values.values()
        if isinstance(value, numbers.Real) and value > 0
    )


def _ny_line_33_slack(natural_form_values: dict[str, Any]) -> float:
    """How far OTS's line 33 can sit from federal AGI.

    OTS's NY program imports each federal line rounded to the dollar
    (``ImportFederalReturnData``) and adds them up, so with cents in the inputs,
    or the cents of the deductible half of self-employment tax, line 33 can
    differ from federal AGI by half a dollar per such line. Whole-dollar
    inputs without self-employment income leave no slack.
    """
    values = [float(natural_form_values.get(name) or 0.0) for name in _NY_LINE_INPUTS]
    with_cents = sum(1 for value in values if value != int(value))
    self_employed = 2 if natural_form_values.get("self_employment_income") else 0
    if not with_cents and not self_employed:
        return 0.0
    return 0.5 * (sum(1 for value in values if value) + self_employed)


def _require_ots_ny_tax_worksheets(
    year: int, state: OTSState, natural_form_values: dict[str, Any]
) -> None:
    """Refuse the NY returns OTS's tax computation worksheets cannot compute."""
    if state != OTSState.NY:
        return
    status = natural_form_values.get("filing_status")
    defects = [
        defect
        for defect in _NY_WORKSHEET_DEFECTS
        if year in defect.years and status in defect.statuses
    ]
    if not defects:
        return
    slack = _ny_line_33_slack(natural_form_values)
    lowest = min(defect.low for defect in defects)
    if _positive_input_total(natural_form_values) + slack < lowest:
        return
    federal = evaluate_natural_input_form(
        OTSYear(year), OTSState.NONE, natural_form_values
    )
    line_33 = federal["federal_adjusted_gross_income"]
    for defect in defects:
        if line_33 + slack >= defect.low and line_33 - slack < defect.high:
            raise UnsupportedInputError(
                f"This {year} NY {OTSFilingStatus(status).value} return, with "
                f"federal AGI {line_33:,.2f}, is outside what OTS computes: "
                f"{defect.problem} (upstream OTS defect)." + _graph_remedy(year, state)
            )


def _ots_template_keys(year: int, form_id: str) -> frozenset[str]:
    return frozenset(field.key for field in ots_catalog().forms[(year, form_id)].fields)


def _ots_template_lines_only(
    year: int, form_id: str, form_values: dict[str, Any]
) -> dict[str, Any]:
    template_keys = _ots_template_keys(year, form_id)
    return {key: value for key, value in form_values.items() if key in template_keys}


def require_ots_supports(
    year: int, state: OTSState, natural_form_values: dict[str, Any]
) -> None:
    """Refuse an OTS return OTS would compute wrongly, before it is evaluated.

    It would drop an input, misstate the deduction election, or misplace a
    federal_itemized combination OTS cannot carry exactly, or the return is one
    OTS refuses outright (``routing.OTS_REFUSED_RETURNS``).
    """
    require_ots_serves(year, state)
    _require_ots_one_schedule_se(year, state, natural_form_values)
    _require_ots_special_gains(year, state, natural_form_values)
    _require_ots_reads_inputs(year, state, natural_form_values)
    _require_ots_dependent_worksheet(year, state, natural_form_values)
    require_ots_state_inputs(year, state, natural_form_values)
    _require_ots_federal_itemized(state, natural_form_values, year)
    _require_ots_ny_tax_worksheets(year, state, natural_form_values)
    if state not in _OTS_STATES_READING_FEDERAL_SCHEDULE_A:
        return
    if natural_form_values.get("standard_or_itemized") != OTSDeductionType.STANDARD:
        return
    schedule_a = _schedule_a_inputs(natural_form_values)
    if not schedule_a:
        return
    details = ", ".join(f"{name}={value!r}" for name, value in schedule_a.items())
    raise UnsupportedInputError(
        f"OTS cannot force standard_or_itemized='Standard' for {state.value} "
        f"with Schedule A inputs ({details}): its {state.value} program builds the "
        "state itemized deduction from the federal Schedule A, which OTS must "
        "leave empty to force the standard deduction. Use backend='graph' where "
        "it covers the year (with allow_unvalidated=True for a state outside "
        "graph scope), or standard_or_itemized='Auto'."
    )


def evaluate_natural_input_form(
    year: OTSYear,
    state: OTSState,
    natural_form_values: dict[str, Any],
    on_error: str = "raise",
) -> dict[str, Any]:
    """Evaluate OTS return, starting from natural input.

    Raises:
        UnsupportedReturnError: The year is graph-only (code
            "graph_only_year"), or OTS refuses the return.
        BackendUnavailableError: This install has no OTS extension.

    """
    require_ots_year(year)
    load_otslib()
    require_ots_supports(year.value, state, natural_form_values)
    federal_form_id = "US_1040"
    federal_natural_config = ots_catalog().natural.get((year.value, federal_form_id))
    if federal_natural_config is None:
        raise ValueError(f"OTS does not support {year.value}/{federal_form_id}")
    federal_form_values = _ots_template_lines_only(
        year.value,
        federal_form_id,
        map_natural_to_ots_input(natural_form_values, federal_natural_config.input_map),
    )

    subordinate_configs = ots_catalog().subordinate.get(year.value, [])
    subordinate_natural_outputs: dict[str, Any] = {}

    # Phase 1: Evaluate subordinate forms that don't need federal results.
    for sub_cfg in subordinate_configs:
        if sub_cfg.phase != 1:
            continue
        if (year.value, sub_cfg.form_id) not in ots_catalog().forms:
            continue
        if not subordinate_form_applies(sub_cfg, natural_form_values):
            continue
        sub_form_values = sub_cfg.defaults | map_natural_to_ots_input(
            natural_form_values, sub_cfg.input_map
        )
        sub_result = _evaluate_subordinate(
            year.value, sub_cfg.form_id, sub_form_values, on_error=on_error
        )
        for sub_key, fed_key in sub_cfg.export_map.items():
            if sub_key in sub_result:
                federal_form_values[fed_key] = sub_result[sub_key]
        for ots_key, natural_name in sub_cfg.output_map.items():
            if ots_key in sub_result:
                subordinate_natural_outputs[natural_name] = sub_result[ots_key]

    # State setup.
    state_form_id = STATE_TO_FORM.get(state)
    if state_form_id is None:
        state_natural_config = None
        state_form_values = None
    else:
        state_natural_config = ots_catalog().natural.get((year.value, state_form_id))
        if state_natural_config is None:
            raise ValueError(f"OTS does not support {year.value}/{state_form_id}")
        state_form_values = _ots_template_lines_only(
            year.value,
            state_form_id,
            map_natural_to_ots_input(
                natural_form_values, state_natural_config.input_map
            ),
        )
    logger.debug(f"{state_form_values=}")

    # Phase 2: Run a preliminary 1040 for forms whose result feeds back into it.
    # Each form gets a fresh preliminary 1040 carrying every earlier phase-2
    # export, so Schedule 8812's tax limit sees the QBI deduction from Form 8995.
    for sub_cfg in subordinate_configs:
        if sub_cfg.phase != 2:
            continue
        if (year.value, sub_cfg.form_id) not in ots_catalog().forms:
            continue
        if not subordinate_form_applies(sub_cfg, natural_form_values):
            continue

        federal_form_config = ots_catalog().forms[(year.value, federal_form_id)]
        preliminary_form_text = generate_ots_return(
            federal_form_values, federal_form_config
        )
        preliminary_output = load_otslib()._evaluate_form(
            year.value,
            federal_form_id,
            preliminary_form_text,
            on_error=on_error,
        )
        preliminary_return = parse_ots_return(
            preliminary_output,
            year=year.value,
            form_id=federal_form_id,
        )
        is_form_8995 = sub_cfg.form_id == "Form_8995"
        if is_form_8995:
            sub_form_values = sub_cfg.defaults | _form_8995_input_values(
                year.value, preliminary_return
            )
        else:
            sub_form_values = sub_cfg.defaults | map_natural_to_ots_input(
                natural_form_values, sub_cfg.input_map
            )
            for fed_key, sub_key in sub_cfg.fed_import_map.items():
                if fed_key in preliminary_return:
                    sub_form_values[sub_key] = preliminary_return[fed_key]
        sub_result = _evaluate_subordinate(
            year.value,
            sub_cfg.form_id,
            sub_form_values,
            on_error=on_error,
            fed_form_text=preliminary_output,
        )

        if not is_form_8995:
            for sub_key, fed_key in sub_cfg.export_map.items():
                if sub_key in sub_result:
                    federal_form_values[fed_key] = sub_result[sub_key]
            for ots_key, natural_name in sub_cfg.output_map.items():
                if ots_key in sub_result:
                    subordinate_natural_outputs[natural_name] = sub_result[ots_key]
            continue

        qbi_deduction = _form_8995a_deduction(
            year.value,
            natural_form_values["filing_status"],
            natural_form_values,
            preliminary_return,
            sub_result,
        )
        for fed_key in sub_cfg.export_map.values():
            federal_form_values[fed_key] = qbi_deduction
        for natural_name in sub_cfg.output_map.values():
            subordinate_natural_outputs[natural_name] = qbi_deduction

    # Evaluate the final 1040 (and state) with injected subordinate results.
    fed_import_map = (
        state_natural_config.fed_import_map if state_natural_config else None
    )
    ots_output = _evaluate_form_typed(
        year.value,
        federal_form_id,
        state_form_id,
        federal_form_values,
        state_form_values,
        on_error,
        fed_import_map or None,
    )
    ca_line_62 = _ca_line_62(state, ots_output["state"])
    if ca_line_62:
        state_form_values["L62"] = ca_line_62
        ots_output = _evaluate_form_typed(
            year.value,
            federal_form_id,
            state_form_id,
            federal_form_values,
            state_form_values,
            on_error,
            fed_import_map or None,
        )

    # Phase 3: Evaluate subordinate forms that need federal results.
    for sub_cfg in subordinate_configs:
        if sub_cfg.phase != 3:
            continue
        if (year.value, sub_cfg.form_id) not in ots_catalog().forms:
            continue
        if not subordinate_form_applies(sub_cfg, natural_form_values):
            continue
        sub_form_values = sub_cfg.defaults | map_natural_to_ots_input(
            natural_form_values, sub_cfg.input_map
        )
        federal_return = ots_output["federal"]
        for fed_key, sub_key in sub_cfg.fed_import_map.items():
            if fed_key in federal_return:
                sub_form_values[sub_key] = federal_return[fed_key]
        sub_result = _evaluate_subordinate(
            year.value, sub_cfg.form_id, sub_form_values, on_error=on_error
        )
        for ots_key, natural_name in sub_cfg.output_map.items():
            if ots_key in sub_result:
                subordinate_natural_outputs[natural_name] = sub_result[ots_key]
        if sub_cfg.total_tax_key and sub_cfg.total_tax_key in sub_result:
            tax_amount = sub_result[sub_cfg.total_tax_key]
            if isinstance(tax_amount, (int, float)) and tax_amount > 0:
                ots_output["federal"]["L24"] = (
                    ots_output["federal"].get("L24", 0) + tax_amount
                )

    # Map outputs to natural names.
    federal_natural_output = map_ots_to_natural_output(
        ots_output["federal"],
        federal_natural_config.output_map,
        transforms=federal_natural_config.output_transforms,
    )

    if ots_output["state"] is None:
        state_natural_output = {}
    else:
        state_natural_output = map_ots_to_natural_output(
            ots_output["state"],
            state_natural_config.output_map,
            transforms=state_natural_config.output_transforms,
            line_transforms=state_natural_config.output_line_transforms,
        )

    itemizing = ots_output["federal"].get(_ITEMIZING_FIELD)
    return _rates_not_defined_as_none(
        prefix_keys(federal_natural_output, "federal")
        | prefix_keys(subordinate_natural_outputs, "federal")
        | prefix_keys(state_natural_output, "state")
        | {
            "total_tax": federal_natural_output["total_tax"]
            + state_natural_output.get("total_tax", 0),
            FEDERAL_ITEMIZES: None if itemizing is None else bool(itemizing),
        }
    )


def _require_available(engine: Engine, groups: Iterable[tuple[object, object]]) -> None:
    """Raise before evaluation if the engine is not installed.

    An OTS refusal names the returns that need OTS and what the graph backend
    could do instead.
    """
    from .backends import require_available

    try:
        require_available(engine)
    except BackendUnavailableError as error:
        if engine == "ots":
            message = f"{error} {explain_ots_route(groups)}"
        else:
            message = f"{error}. {explain_graph_route(groups)}"
        raise BackendUnavailableError(message) from None


def _warn_failed(engine: Engine, tax_input: TaxReturnInput, error: Exception) -> None:
    state = tax_input.state.value if tax_input.state else None
    message = (
        f"{engine} backend failed for {tax_input.year.value}/{state} "
        f"({tax_input.filing_status.value}); returning a failed return with every "
        f"field NaN: {error!r}"
    )
    logger.warning(message, exc_info=error)
    warnings.warn(message, RuntimeWarning, stacklevel=5)


StateFactsArgument = StateFacts | tuple[StateFacts, ...] | None


def _check_routed_facts(
    models: dict[str, StateFacts], rows: list[_facts.FactRow]
) -> None:
    """Phases 4 and 4b: capability of active facts, then required facts."""
    _facts.check_capability(models, rows, _facts.wired_fact_lowerings())
    _facts.check_required(models, rows)


def _attach_facts(
    tax_input: TaxReturnInput, models: dict[str, StateFacts], row: _facts.FactRow
) -> None:
    tax_input._state_facts = _facts.active_facts(models.get(row.state or ""), row)


def _present_inputs(tax_input: TaxReturnInput) -> frozenset[str]:
    return frozenset(
        name
        for name in tax_input.model_fields_set
        if getattr(tax_input, name) is not None
    )


def _separate_parent_records(
    tax_input: TaxReturnInput, row: _facts.FactRow, credit: float | None
) -> list[Assumption]:
    route = tax_input.separate_eic_route
    if (
        row.engine != "graph"
        or row.year not in (2024, 2025)
        or route is None
        or tax_input.eitc_eligible is False
        or not tax_input.eic_answers_supplied
    ):
        return []
    path = None
    if credit is None:
        path = tax_input.missing_eic_fact
        route = "undetermined"
        text = f"The separate filer's earned income credit is undetermined. Supply {path} to continue the eligibility test."
    elif route == "no_child":
        text = "A separate filer without an EIC qualifying child receives no earned income credit."
    elif route == "barred":
        text = "Neither separation test is met, so the earned income credit is zero."
    elif route == "apart":
        text = "The parents had different main homes throughout July through December, satisfying the separate-filer residence test."
    elif route == "document":
        text = (
            "Separate households at year end and a qualifying agreement or decree satisfy sections 32(d)(2) and 121(d)(3)(C). "
            "This includes related instruments and support or maintenance decrees. Publication 596 Rule 3 describes legal separation under state law by written agreement or separate maintenance decree more narrowly."
        )
    else:
        return []
    records = [
        Assumption(
            id="federal.schedule_eic.separate_parent",
            state=None,
            input_path=path,
            value=route,
            text=text,
        )
    ]
    if (
        row.state == "VA"
        and credit
        and not tax_input.filer_65_or_older
        and not tax_input.filer_blind
    ):
        records.append(
            Assumption(
                id="va.schedule_adj.separate_federal_earnings",
                state="VA",
                input_path=None,
                value=1,
                text="Virginia Schedule ADJ line 14 uses the filer's full federal earned income credit because only this filer's earnings qualified on the separate federal return.",
            )
        )
    return records


def recorded_assumptions(
    legacy_itemized: float,
    engine: Engine,
    row: _facts.FactRow,
    itemizes: bool | None,
    inputs: Mapping[str, object],
    state_facts: Mapping[str, object],
    reported_lines: Iterable[str] = (),
    present: frozenset[str] = frozenset(),
    net_qbi: float | None = None,
    federal_total_tax: float | None = None,
    *,
    tax_input: TaxReturnInput | None = None,
    federal_eic: float | None = None,
    figures: Mapping[str, float] | None = None,
) -> tuple[Assumption, ...]:
    """Every convention this engine applied to this return, ordered by id.

    The legacy itemized convention is applied only when the aggregate is
    nonzero and the engine's Form 1040 itemized. An engine that does not report
    its choice is a defect, not a reason to stay silent. ``inputs`` are the
    return's natural inputs, for conventions that apply only when an amount is
    present. ``reported_lines`` are the ids of the graph's line-conditional
    assumptions whose line was 1 for this return. ``present`` names the
    inputs the caller supplied non-null. ``net_qbi`` is Form 8995's net
    qualified business income on a return split by spouse, else None.
    inputs the caller supplied non-null. ``federal_total_tax`` is the
    computed Form 1040 line 24, for records that depend on it. The validated
    input and federal EIC distinguish an unanswered question from a zero credit.
    """
    records = list(
        _facts.recorded_assumptions(
            row,
            state_facts,
            inputs,
            tuple(reported_lines),
            present,
            eic_known=federal_eic is not None if tax_input is not None else None,
        )
    )
    az_gain = _facts.az_long_term_gain_assumption(row, state_facts, inputs)
    if az_gain is not None:
        records.append(az_gain)
    ots_separate_spouse = _facts.ots_separate_spouse_assumption(row)
    if ots_separate_spouse is not None:
        records.append(ots_separate_spouse)
    special_rate_gain = _facts.state_special_rate_gain_assumption(row, inputs)
    if special_rate_gain is not None:
        records.append(special_rate_gain)
    az_us_interest = _facts.az_us_obligation_interest_assumption(row, inputs)
    if az_us_interest is not None:
        records.append(az_us_interest)
    pa_joint_classes = _facts.pa_joint_class_assumption(row, inputs)
    if pa_joint_classes is not None:
        records.append(pa_joint_classes)
    records.extend(_facts.pa_line_assumptions(row, inputs, state_facts))
    nj_age_65 = _facts.nj_age_65_assumption(row, inputs)
    if nj_age_65 is not None:
        records.append(nj_age_65)
    nj_property_tax = _facts.nj_property_tax_assumption(row, state_facts)
    if nj_property_tax is not None:
        records.append(nj_property_tax)
    records.extend(_facts.nj_line_assumptions(row, inputs, state_facts))
    ny_414h = _facts.ny_414h_assumption(row, inputs)
    if ny_414h is not None:
        records.append(ny_414h)
    records.extend(_facts.ma_line_assumptions(row, inputs, state_facts))
    records.extend(_facts.ca_line_assumptions(row, inputs, state_facts))
    records.extend(_facts.il_line_assumptions(row, inputs, state_facts))
    records.extend(_facts.mi_line_assumptions(row, inputs, state_facts))
    records.extend(_facts.me_line_assumptions(row, inputs))
    if tax_input is not None:
        records.extend(_separate_parent_records(tax_input, row, federal_eic))
    if tax_input is not None and _facts.screen_state_eic(row, federal_eic):
        from .backends.graph import omitted_state_eic_possible

        if omitted_state_eic_possible(tax_input, federal_eic):
            records.append(
                _facts.state_eic_notice(
                    row,
                    undetermined=federal_eic is None,
                    has_dependents=tax_input.num_dependents > 0,
                )
            )
    records.extend(_facts.nc_line_assumptions(row, inputs))
    rental_qbi = _facts.rental_qbi_assumption(row, inputs)
    if rental_qbi is not None:
        records.append(rental_qbi)
    ots_year_records = (
        _facts.ots_dependent_credits_assumption(row, inputs),
        _facts.ots_itemized_election_assumption(row, inputs, itemizes),
        _facts.ots_niit_assumption(row, inputs),
        _facts.ots_additional_medicare_assumption(row, inputs),
    )
    records.extend(record for record in ots_year_records if record is not None)
    oh_business = _facts.oh_business_income_assumption(row, state_facts, inputs)
    if oh_business is not None:
        records.append(oh_business)
    records.extend(_facts.oh_ots_assumptions(row, inputs))
    oregon_spouse = _facts.or_spouse_eligibility_assumption(row, inputs, state_facts)
    if oregon_spouse is not None:
        records.append(oregon_spouse)
    records.extend(_facts.or_ots_assumptions(row, inputs))
    exempt_interest = _facts.state_tax_exempt_interest_assumption(
        row, state_facts, inputs
    )
    if exempt_interest is not None:
        records.append(exempt_interest)
    if legacy_itemized != 0:
        if itemizes is None:
            raise RuntimeError(
                f"The {engine} backend did not report whether the return itemized, "
                "so the legacy itemized_deductions convention cannot be reported."
            )
        if itemizes:
            records.append(_facts.legacy_itemized_assumption(engine))
    retirement_records = (
        _facts.retirement_distributions_assumption(row, inputs),
        _facts.state_retirement_income_assumption(row, inputs, state_facts),
    )
    records.extend(record for record in retirement_records if record is not None)
    medicare_wages = _facts.federal_medicare_wages_assumption(row, inputs)
    if medicare_wages is not None:
        records.append(medicare_wages)
    joint_schedule_se = _facts.joint_schedule_se_assumption(row, inputs)
    if joint_schedule_se is not None:
        records.append(joint_schedule_se)
    spouse_eligibility = _facts.spouse_eligibility_assumption(row, inputs, itemizes)
    if spouse_eligibility is not None:
        records.append(spouse_eligibility)
    qbi_loss = _facts.qbi_loss_carryforward_assumption(row, inputs, net_qbi)
    if qbi_loss is not None:
        records.append(qbi_loss)
    ctc_children = _facts.ctc_qualifying_children_assumption(row, inputs)
    if ctc_children is not None:
        records.append(ctc_children)
    records.extend(_facts.state_blindness_assumptions(row, inputs))
    dependent_records = (
        _facts.form_8615_assumption(row, inputs),
        _facts.dependent_joint_return_assumption(row, inputs, federal_total_tax),
    )
    records.extend(record for record in dependent_records if record is not None)
    records.extend(_facts.state_claimable_dependent_assumptions(row, inputs))
    if row.year in (2024, 2025) and tax_input is not None and figures is not None:
        from .return_notices import federal_notices, state_notices

        records.extend(
            federal_notices(
                tax_input, itemizes, federal_eic, figures, graph=engine == "graph"
            )
        )
        if row.state:
            records.extend(
                state_notices(
                    row.state,
                    tax_input,
                    federal_eic,
                    figures["state_taxable_income"],
                    figures["federal_adjusted_gross_income"],
                )
            )
    return tuple(sorted(records, key=lambda record: record.id))


_FEDERAL_ITEMIZED = TypeAdapter(FederalItemized | None)
"""Normalize each federal_itemized batch value to the model (a dict included)
before anything is evaluated, so the expanded rows and the echo hold models."""


def warn_legacy_itemized(values: Iterable[float], stacklevel: int = 3) -> None:
    """Warn once when any requested itemized_deductions is nonzero."""
    if any(value != 0 for value in values):
        warnings.warn(
            LEGACY_ITEMIZED_MESSAGE,
            LegacyItemizedDeductionsWarning,
            stacklevel=stacklevel,
        )


Route = Callable[[object, object], Engine]
"""Select the engine for a (year, state) group, or raise before evaluation."""


@dataclass(frozen=True)
class _ChoiceRoute:
    """Route by the public ``backend`` and ``allow_unvalidated`` arguments."""

    backend: str
    allow_unvalidated: bool

    def __call__(self, year: object, state: object) -> Engine:
        return select_backend(
            self.backend, year, state, allow_unvalidated=self.allow_unvalidated
        )


def _choice_route(backend: str, allow_unvalidated: bool) -> Route:
    """Route by the public ``backend`` and ``allow_unvalidated`` arguments."""
    return _ChoiceRoute(backend, allow_unvalidated)


def _evaluate_with_engine(
    tax_input: TaxReturnInput,
    engine: Engine,
    policy: OTSErrorPolicy,
    row: _facts.FactRow,
) -> InterpretedTaxReturn:
    try:
        if engine == "ots":
            values = evaluate_natural_input_form(
                tax_input.year,
                tax_input.state,
                tax_input.model_dump(exclude={"year", "state"}),
            )
            itemizes = values.pop(FEDERAL_ITEMIZES, None)
            result = InterpretedTaxReturn(**values)
            reported_lines: tuple[str, ...] = _facts.ca_ots_reported_lines(
                row, result.state_adjusted_gross_income, result.state_total_tax
            )
        else:
            from .backends.graph import GraphBackend

            result = GraphBackend().evaluate(tax_input, allow_unvalidated=True)
            itemizes = result._federal_itemizes
            reported_lines = result._reported_lines
        net_qbi = result._net_qbi
        return result.model_copy(
            update={
                "assumptions": recorded_assumptions(
                    tax_input.itemized_deductions,
                    engine,
                    row,
                    itemizes,
                    tax_input.model_dump(),
                    tax_input._state_facts,
                    reported_lines,
                    _present_inputs(tax_input),
                    net_qbi,
                    result.federal_total_tax,
                    tax_input=tax_input,
                    federal_eic=result.federal_earned_income_credit,
                    figures=vars(result),
                )
            }
        )
    except (UnsupportedReturnError, BackendUnavailableError):
        raise
    except Exception as error:
        if policy == OTSErrorPolicy.RAISE:
            raise
        if policy == OTSErrorPolicy.WARN:
            _warn_failed(engine, tax_input, error)
        return InterpretedTaxReturn.failed()


RATE_FIELDS = (
    "federal_tax_bracket",
    "federal_effective_tax_rate",
    "state_tax_bracket",
    "state_effective_tax_rate",
)


def _rates_not_defined_as_none(result: dict[str, Any]) -> dict[str, Any]:
    """Apply the public rate contract to an OTS result.

    A bracket OTS did not print is "not defined" (None), not a 0% rate. An
    effective rate is the returned tax as a percent of taxable income, computed
    here: OTS prints a pre-credit rate rounded to 0.1%, which is a different
    quantity. It is not defined when taxable income is not positive or, for the
    state rate, when there is no state return.
    """
    rates = {field: None for field in RATE_FIELDS} | result
    rates["federal_effective_tax_rate"] = _effective_rate(
        rates.get("federal_total_tax"), rates.get("federal_taxable_income")
    )
    rates["state_effective_tax_rate"] = _effective_rate(
        rates.get("state_total_tax"), rates.get("state_taxable_income")
    )
    return rates


def _effective_rate(tax: float | None, taxable_income: float | None) -> float | None:
    if tax is None or taxable_income is None or taxable_income <= 0:
        return None
    return tax / taxable_income * 100.0


## LEVEL 2: Map from validated user models to natural description.
_P = ParamSpec("_P")
_R = TypeVar("_R")


def _records_supplied(
    serve: Callable[[], Callable[..., _R]],
) -> Callable[[Callable[_P, _R]], Callable[_P, _R]]:
    """Evaluate a public call through ``serve()``, telling it the names passed.

    ``serve`` returns the function that evaluates, which is defined below the
    public one. That function receives the route, ``supplied`` (the names the caller passed,
    before defaults) and every argument. A default the caller left out is
    then not an explicit value; an explicit 0 still is. A body cannot tell
    an omitted numeric default from the same value passed, so the capture
    happens here. ``public`` stays an operational function that treats every
    argument as supplied, as ``inspect.unwrap`` exposes it. A call the
    signature refuses goes to ``public`` for Python's own ``TypeError``. The
    wrapper takes ``public``'s place in the stack, so the warnings raised
    below keep their stack levels.
    """

    def adapt(public: Callable[_P, _R]) -> Callable[_P, _R]:
        signature = inspect.signature(public)

        @functools.wraps(public)
        def call(*args: _P.args, **kwargs: _P.kwargs) -> _R:
            with guidance(signature, args, kwargs):
                try:
                    bound = signature.bind(*args, **kwargs)
                except TypeError:
                    return public(*args, **kwargs)
                supplied = frozenset(bound.arguments)
                bound.apply_defaults()
                arguments = dict(bound.arguments)
                route = _choice_route(
                    arguments.pop("backend"), arguments.pop("allow_unvalidated")
                )
                return serve()(route, supplied=supplied, **arguments)

        call.__signature__ = signature  # type: ignore[attr-defined]
        return call

    return adapt


@_records_supplied(lambda: _evaluate_return)
def evaluate_return(
    year: int = 2025,
    state: str | None = None,
    #
    filing_status: str = "Single",
    num_dependents: int = 0,
    dependent_exemptions: float = 0.0,
    standard_or_itemized: str = "Auto",
    w2_income: float = 0.0,
    taxable_interest: float = 0.0,
    qualified_dividends: float = 0.0,
    ordinary_dividends: float = 0.0,
    short_term_capital_gains: float = 0.0,
    long_term_capital_gains: float = 0.0,
    self_employment_income: float = 0.0,
    qbi_w2_wages: float = 0.0,
    qbi_ubia: float = 0.0,
    qbi_is_sstb: bool | None = None,
    rental_income: float = 0.0,
    schedule_1_income: float = 0.0,
    itemized_deductions: float = 0.0,
    state_adjustment: float = 0.0,
    incentive_stock_option_gains: float = 0.0,
    on_error: str = "raise",
    backend: BackendChoice = "auto",
    *,
    state_and_local_taxes: float = 0.0,
    qualified_tips: float = 0.0,
    qualified_overtime: float = 0.0,
    vehicle_loan_interest: float = 0.0,
    filer_65_or_older: bool = False,
    spouse_65_or_older: bool = False,
    filer_blind: bool = False,
    spouse_blind: bool = False,
    filer_self_employment_income: float | None = None,
    spouse_self_employment_income: float | None = None,
    filer_social_security_wages: float | None = None,
    spouse_social_security_wages: float | None = None,
    collectibles_gain: float = 0.0,
    unrecaptured_section_1250_gain: float = 0.0,
    filer_claimable_as_dependent: bool = False,
    spouse_claimable_as_dependent: bool = False,
    social_security_benefits: float = 0.0,
    ira_distributions: float = 0.0,
    taxable_ira_distributions: float | None = None,
    pensions: float = 0.0,
    taxable_pensions: float | None = None,
    unemployment_compensation: float = 0.0,
    apart_last_six_months: bool | None = None,
    separation_agreement_or_decree: bool | None = None,
    separate_homes_at_year_end: bool | None = None,
    lived_with_spouse: bool | None = None,
    num_ctc_dependents: int | None = None,
    tax_exempt_interest: float = 0.0,
    num_eitc_children: int | None = None,
    eitc_eligible: bool | None = None,
    federal_itemized: FederalItemized | None = None,
    state_facts: StateFactsArgument = None,
    allow_unvalidated: bool = False,
) -> InterpretedTaxReturn:
    """print(tf.guide(year=2025, state="OH"))
    print(tf.check(year=2025, state="OH", w2_income=60_000))
    print(tf.evaluate_return(year=2025, state="OH", w2_income=60_000))

    Use import tenforty as tf. Calculate an estimated tax return based on the provided parameters.

    Every 2026 estimate is provisional pending verification against final
    IRS instructions. The assumptions include one federal.provisional record
    per applicable check, including Form 1040 line 16 (November 24, 2026).
    Read each record in ``result.assumptions``.

    Federal 2026 estimate refusals use ``UnsupportedReturnError.code``.
    ``federal_missing_fact`` means a missing fact the caller can supply using
    the argument named by ``identifier``. ``federal_pending_guidance`` means
    waiting on final official guidance. ``federal_out_of_scope`` means
    outside this estimate's scope. For 2026, AK, FL, NV, SD, TN, TX, WA and
    WY have state estimates. Other states raise ``state_year_unavailable``
    with the state code in ``identifier``, even with ``allow_unvalidated``.

    Start with ``tenforty.guide()`` for coverage and ``tenforty.guide(year=2025)``
    for a federal checklist. Pass these same inputs to ``tenforty.check(...)``
    to review problems and assumptions before estimating.
    Add ``state="OH"`` for Ohio, or your own state code for its checklist.

    ``backend`` is "auto" (the default), "ots", or "graph". The year picks the
    engine: OTS for 2018-2023, graph from 2024. "auto" computes a 2018-2023
    return on OTS and a 2024-2026 return on graph when it is federal-only or
    its state is in graph scope (``tenforty.graph_scope``). "ots" computes a
    2018-2023 return on OTS; for 2024 or later it raises
    ``UnsupportedReturnError`` with code "graph_only_year". "graph" computes a
    2024-2026 return on graph. A state outside graph scope raises
    ``UnsupportedReturnError``. Only 2024 and 2025 allow a caller to opt in
    with ``allow_unvalidated=True``. An explicit backend is never
    reinterpreted. A request no backend can serve raises
    ``UnsupportedReturnError`` before evaluation, whatever ``on_error`` says. A
    computation that fails raises under ``on_error="raise"``; under "warn" or
    "ignore" it returns ``InterpretedTaxReturn.failed()``, whose every field is
    NaN, never a zero that could pass for a real return.

    ``state_facts`` takes the state-specific facts in ``tenforty.state_facts``
    (one model, or a tuple for distinct states). A fact that does not apply, or
    that the selected backend cannot honour, and a required fact left out, all
    raise ``UnsupportedInputError`` before evaluation. ``result.assumptions``
    lists the recorded conventions the computation used.

    ``federal_itemized`` takes ``tenforty.FederalItemized(regular_tax=...,
    amt=...)``: the federal itemized deductions other than taxes, net of every
    federal limit, as allowed for the regular tax and for the AMT. It replaces
    the deprecated ``itemized_deductions``; passing both raises ``ValueError``.
    """  # noqa: D205, D400, D415 - open help with runnable Python
    arguments = dict(locals())
    route = _choice_route(arguments.pop("backend"), arguments.pop("allow_unvalidated"))
    return _evaluate_return(route, **arguments)


def _evaluate_return(
    route: Route,
    *,
    supplied: frozenset[str] | None = None,
    year: int,
    state: str | None,
    filing_status: str,
    num_dependents: int,
    dependent_exemptions: float,
    standard_or_itemized: str,
    w2_income: float,
    taxable_interest: float,
    qualified_dividends: float,
    ordinary_dividends: float,
    short_term_capital_gains: float,
    long_term_capital_gains: float,
    self_employment_income: float,
    qbi_w2_wages: float,
    qbi_ubia: float,
    qbi_is_sstb: bool | None,
    rental_income: float,
    schedule_1_income: float,
    itemized_deductions: float,
    state_adjustment: float,
    incentive_stock_option_gains: float,
    on_error: str,
    state_and_local_taxes: float,
    qualified_tips: float,
    qualified_overtime: float,
    vehicle_loan_interest: float,
    filer_65_or_older: bool,
    spouse_65_or_older: bool,
    filer_blind: bool,
    spouse_blind: bool,
    filer_self_employment_income: float | None,
    spouse_self_employment_income: float | None,
    filer_social_security_wages: float | None,
    spouse_social_security_wages: float | None,
    collectibles_gain: float,
    unrecaptured_section_1250_gain: float,
    filer_claimable_as_dependent: bool,
    spouse_claimable_as_dependent: bool,
    social_security_benefits: float,
    ira_distributions: float,
    taxable_ira_distributions: float | None,
    pensions: float,
    taxable_pensions: float | None,
    unemployment_compensation: float,
    apart_last_six_months: bool | None,
    separation_agreement_or_decree: bool | None,
    separate_homes_at_year_end: bool | None,
    lived_with_spouse: bool | None,
    num_ctc_dependents: int | None,
    tax_exempt_interest: float,
    num_eitc_children: int | None,
    eitc_eligible: bool | None,
    federal_itemized: FederalItemized | None,
    state_facts: StateFactsArgument,
) -> InterpretedTaxReturn:
    """Evaluate one return on the engine ``route`` selects for its year and state."""
    if getattr(year, "value", year) == 2026:
        engine = route(year, state)
        _require_available(engine, [(year, state)])
        from .backends.graph import GraphBackend
        from .federal.projection import scalar_arguments

        warn_legacy_itemized([itemized_deductions], stacklevel=4)
        return GraphBackend()._federal_estimate(scalar_arguments(locals(), supplied))
    policy = validate_on_error(on_error)
    models = _facts.normalize(state_facts)
    warn_legacy_itemized([itemized_deductions], stacklevel=4)
    refuse_aggregate_with_owner_split(locals())
    input_data = TaxReturnInput(
        year=year,
        state=state,
        filing_status=filing_status,
        num_dependents=num_dependents,
        num_ctc_dependents=num_ctc_dependents,
        num_eitc_children=num_eitc_children,
        eitc_eligible=eitc_eligible,
        tax_exempt_interest=tax_exempt_interest,
        dependent_exemptions=dependent_exemptions,
        standard_or_itemized=standard_or_itemized,
        w2_income=w2_income,
        taxable_interest=taxable_interest,
        qualified_dividends=qualified_dividends,
        ordinary_dividends=ordinary_dividends,
        short_term_capital_gains=short_term_capital_gains,
        long_term_capital_gains=long_term_capital_gains,
        self_employment_income=self_employment_income,
        qbi_w2_wages=qbi_w2_wages,
        qbi_ubia=qbi_ubia,
        qbi_is_sstb=qbi_is_sstb,
        rental_income=rental_income,
        schedule_1_income=schedule_1_income,
        itemized_deductions=itemized_deductions,
        state_adjustment=state_adjustment,
        incentive_stock_option_gains=incentive_stock_option_gains,
        state_and_local_taxes=state_and_local_taxes,
        qualified_tips=qualified_tips,
        qualified_overtime=qualified_overtime,
        vehicle_loan_interest=vehicle_loan_interest,
        filer_65_or_older=filer_65_or_older,
        spouse_65_or_older=spouse_65_or_older,
        filer_blind=filer_blind,
        spouse_blind=spouse_blind,
        filer_self_employment_income=filer_self_employment_income,
        spouse_self_employment_income=spouse_self_employment_income,
        filer_social_security_wages=filer_social_security_wages,
        spouse_social_security_wages=spouse_social_security_wages,
        collectibles_gain=collectibles_gain,
        unrecaptured_section_1250_gain=unrecaptured_section_1250_gain,
        filer_claimable_as_dependent=filer_claimable_as_dependent,
        spouse_claimable_as_dependent=spouse_claimable_as_dependent,
        social_security_benefits=social_security_benefits,
        ira_distributions=ira_distributions,
        taxable_ira_distributions=taxable_ira_distributions,
        pensions=pensions,
        taxable_pensions=taxable_pensions,
        unemployment_compensation=unemployment_compensation,
        apart_last_six_months=apart_last_six_months,
        separation_agreement_or_decree=separation_agreement_or_decree,
        separate_homes_at_year_end=separate_homes_at_year_end,
        lived_with_spouse=lived_with_spouse,
        federal_itemized=federal_itemized,
    )
    if supplied is not None:
        input_data = with_fields_set(input_data, supplied)
    require_modeled_special_rate_gains(input_data)
    require_released_amounts(input_data)

    row = _facts.fact_row(
        input_data.year, input_data.state, input_data.filing_status, None
    )
    _facts.check_projection(models, [row])
    engine = route(input_data.year, input_data.state)
    row = replace(row, engine=engine)
    _check_routed_facts(models, [row])
    _require_available(engine, [(input_data.year, input_data.state)])
    if engine == "ots":
        require_ots_supports(
            input_data.year.value,
            input_data.state,
            input_data.model_dump(exclude={"year", "state"}),
        )
    _attach_facts(input_data, models, row)
    return _evaluate_with_engine(input_data, engine, policy, row)


@_records_supplied(lambda: _evaluate_returns)
def evaluate_returns(
    year: list[int] | int = 2025,
    state: list[str | None] | str | None = None,
    filing_status: list[str] | str = "Single",
    num_dependents: list[int] | int = 0,
    dependent_exemptions: list[float] | float = 0.0,
    standard_or_itemized: list[str] | str = "Auto",
    w2_income: list[float] | float = 0.0,
    taxable_interest: list[float] | float = 0.0,
    qualified_dividends: list[float] | float = 0.0,
    ordinary_dividends: list[float] | float = 0.0,
    short_term_capital_gains: list[float] | float = 0.0,
    long_term_capital_gains: list[float] | float = 0.0,
    self_employment_income: list[float] | float = 0.0,
    qbi_w2_wages: list[float] | float = 0.0,
    qbi_ubia: list[float] | float = 0.0,
    qbi_is_sstb: list[bool | None] | bool | None = None,
    rental_income: list[float] | float = 0.0,
    schedule_1_income: list[float] | float = 0.0,
    itemized_deductions: list[float] | float = 0.0,
    state_adjustment: list[float] | float = 0.0,
    incentive_stock_option_gains: list[float] | float = 0.0,
    on_error: str = "raise",
    backend: BackendChoice = "auto",
    mode: Literal["cross", "zip"] = "cross",
    *,
    state_and_local_taxes: list[float] | float = 0.0,
    qualified_tips: list[float] | float = 0.0,
    qualified_overtime: list[float] | float = 0.0,
    vehicle_loan_interest: list[float] | float = 0.0,
    filer_65_or_older: list[bool] | bool = False,
    spouse_65_or_older: list[bool] | bool = False,
    filer_blind: list[bool] | bool = False,
    spouse_blind: list[bool] | bool = False,
    filer_self_employment_income: list[float | None] | float | None = None,
    spouse_self_employment_income: list[float | None] | float | None = None,
    filer_social_security_wages: list[float | None] | float | None = None,
    spouse_social_security_wages: list[float | None] | float | None = None,
    collectibles_gain: list[float] | float = 0.0,
    unrecaptured_section_1250_gain: list[float] | float = 0.0,
    filer_claimable_as_dependent: list[bool] | bool = False,
    spouse_claimable_as_dependent: list[bool] | bool = False,
    social_security_benefits: list[float] | float = 0.0,
    ira_distributions: list[float] | float = 0.0,
    taxable_ira_distributions: list[float | None] | float | None = None,
    pensions: list[float] | float = 0.0,
    taxable_pensions: list[float | None] | float | None = None,
    unemployment_compensation: list[float] | float = 0.0,
    apart_last_six_months: list[bool | None] | bool | None = None,
    separation_agreement_or_decree: list[bool | None] | bool | None = None,
    separate_homes_at_year_end: list[bool | None] | bool | None = None,
    lived_with_spouse: list[bool | None] | bool | None = None,
    num_ctc_dependents: list[int | None] | int | None = None,
    tax_exempt_interest: list[float] | float = 0.0,
    num_eitc_children: list[int | None] | int | None = None,
    eitc_eligible: list[bool | None] | bool | None = None,
    federal_itemized: list[FederalItemized | None] | FederalItemized | None = None,
    state_facts: StateFactsArgument = None,
    allow_unvalidated: bool = False,
) -> pl.DataFrame:
    """Evaluate tax returns for a grid (cross) or aligned samples (zip) of inputs.

    Every 2026 estimate is provisional pending verification against final
    IRS instructions. The assumptions include one federal.provisional record
    per applicable check, including Form 1040 line 16 (November 24, 2026).
    Each batch row carries its records as JSON strings in ``assumptions``.

    Federal 2026 estimate refusals use ``UnsupportedReturnError.code``.
    ``federal_missing_fact`` means a missing fact the caller can supply using
    the argument named by ``identifier``. ``federal_pending_guidance`` means
    waiting on final official guidance. ``federal_out_of_scope`` means
    outside this estimate's scope. For 2026, AK, FL, NV, SD, TN, TX, WA and
    WY have state estimates. Other states raise ``state_year_unavailable``
    with the state code in ``identifier``, even with ``allow_unvalidated``.

    Pass ``mode="cross"`` (default) for Cartesian product or ``mode="zip"``
    for element-wise evaluation with scalar broadcasting. ``backend`` is chosen
    as in ``evaluate_return``: "ots" or "graph" forces one engine, and
    "auto" (the default) splits the batch by year and picks the engine per year and state.
    "ots" for 2024 or later refuses the whole batch, as in ``evaluate_return``.
    ``allow_unvalidated`` is as in ``evaluate_return``. Every row is routed
    before any is evaluated, so one refused row refuses the whole batch.

    For 2026 federal estimate refusals, the first error also lists all
    refusing positions in ``details["refusals"]``, in original order. Each
    entry has ``row_index`` (zero-based), ``code`` and ``identifier``. For
    example, in zip mode collect ``{r["row_index"] for r in
    error.details["refusals"]}`` and correct or omit those rows before
    retrying. A 2026 row validation or routing error carries its own
    code and zero-based details["row_index"] and stops the batch.

    Example:
    -------
        >>> evaluate_returns(year=[2021, 2022], filing_status=["Single", "Married/Joint"], w2_income=[50000, 100000])
        # mode="cross": 2x2x2 = 8 rows  (Cartesian product)
        # mode="zip":   2 rows           (element-wise)

    ``state_facts`` is one model or a tuple of models for distinct states,
    applied to each row by its state, never a product or zip axis. Within a
    state, a supplied field applies to the rows whose filing status it declares
    and is ignored, by that projection, on the others; it must apply to at
    least one row. Every check runs before any row is evaluated.

    ``federal_itemized`` is one ``FederalItemized`` (or None), or a list of
    them: each model is one axis value, crossed or zipped like any list input,
    and echoed as ``federal_itemized_regular_tax`` and ``federal_itemized_amt``
    (null when not supplied). A call that passes any model may not pass a
    nonzero ``itemized_deductions`` in any row.

    """
    arguments = dict(locals())
    route = _choice_route(arguments.pop("backend"), arguments.pop("allow_unvalidated"))
    return _evaluate_returns(route, **arguments)


def _indexed_validation(error: ValidationError, index: int) -> ValidationError:
    errors = error.errors(include_url=False)
    indexed = ValidationError.from_exception_data(f"Row {index}: {error.title}", errors)
    indexed.code = errors[0]["type"]
    indexed.details = {"row_index": index}
    return indexed


def _evaluate_returns(
    route: Route,
    *,
    supplied: frozenset[str] | None = None,
    year: list[int] | int,
    state: list[str | None] | str | None,
    filing_status: list[str] | str,
    num_dependents: list[int] | int,
    dependent_exemptions: list[float] | float,
    standard_or_itemized: list[str] | str,
    w2_income: list[float] | float,
    taxable_interest: list[float] | float,
    qualified_dividends: list[float] | float,
    ordinary_dividends: list[float] | float,
    short_term_capital_gains: list[float] | float,
    long_term_capital_gains: list[float] | float,
    self_employment_income: list[float] | float,
    qbi_w2_wages: list[float] | float,
    qbi_ubia: list[float] | float,
    qbi_is_sstb: list[bool | None] | bool | None,
    rental_income: list[float] | float,
    schedule_1_income: list[float] | float,
    itemized_deductions: list[float] | float,
    state_adjustment: list[float] | float,
    incentive_stock_option_gains: list[float] | float,
    on_error: str,
    mode: Literal["cross", "zip"],
    state_and_local_taxes: list[float] | float,
    qualified_tips: list[float] | float,
    qualified_overtime: list[float] | float,
    vehicle_loan_interest: list[float] | float,
    filer_65_or_older: list[bool] | bool,
    spouse_65_or_older: list[bool] | bool,
    filer_blind: list[bool] | bool,
    spouse_blind: list[bool] | bool,
    filer_self_employment_income: list[float | None] | float | None,
    spouse_self_employment_income: list[float | None] | float | None,
    filer_social_security_wages: list[float | None] | float | None,
    spouse_social_security_wages: list[float | None] | float | None,
    collectibles_gain: list[float] | float,
    unrecaptured_section_1250_gain: list[float] | float,
    filer_claimable_as_dependent: list[bool] | bool,
    spouse_claimable_as_dependent: list[bool] | bool,
    social_security_benefits: list[float] | float,
    ira_distributions: list[float] | float,
    taxable_ira_distributions: list[float | None] | float | None,
    pensions: list[float] | float,
    taxable_pensions: list[float | None] | float | None,
    unemployment_compensation: list[float] | float,
    apart_last_six_months: list[bool | None] | bool | None,
    separation_agreement_or_decree: list[bool | None] | bool | None,
    separate_homes_at_year_end: list[bool | None] | bool | None,
    lived_with_spouse: list[bool | None] | bool | None,
    num_ctc_dependents: list[int | None] | int | None,
    tax_exempt_interest: list[float] | float,
    num_eitc_children: list[int | None] | int | None,
    eitc_eligible: list[bool | None] | bool | None,
    federal_itemized: list[FederalItemized | None] | FederalItemized | None,
    state_facts: StateFactsArgument,
) -> pl.DataFrame:
    """Evaluate a batch, each (year, state) group on the engine ``route`` selects."""
    arguments = dict(locals())
    policy = validate_on_error(on_error)
    models = _facts.normalize(state_facts)

    def ensure_list(x):
        return x if isinstance(x, list) else [x]

    parameter_names = [
        "year",
        "state",
        "filing_status",
        "num_dependents",
        "dependent_exemptions",
        "standard_or_itemized",
        "w2_income",
        "taxable_interest",
        "qualified_dividends",
        "ordinary_dividends",
        "short_term_capital_gains",
        "long_term_capital_gains",
        "self_employment_income",
        "qbi_w2_wages",
        "qbi_ubia",
        "qbi_is_sstb",
        "rental_income",
        "schedule_1_income",
        "itemized_deductions",
        "state_adjustment",
        "incentive_stock_option_gains",
        "state_and_local_taxes",
        "qualified_tips",
        "qualified_overtime",
        "vehicle_loan_interest",
        "filer_65_or_older",
        "spouse_65_or_older",
        "filer_blind",
        "spouse_blind",
        "filer_self_employment_income",
        "spouse_self_employment_income",
        "filer_social_security_wages",
        "spouse_social_security_wages",
        "collectibles_gain",
        "unrecaptured_section_1250_gain",
        "filer_claimable_as_dependent",
        "spouse_claimable_as_dependent",
        "social_security_benefits",
        "ira_distributions",
        "taxable_ira_distributions",
        "pensions",
        "taxable_pensions",
        "unemployment_compensation",
        "apart_last_six_months",
        "separation_agreement_or_decree",
        "separate_homes_at_year_end",
        "lived_with_spouse",
        "num_ctc_dependents",
        "tax_exempt_interest",
        "num_eitc_children",
        "eitc_eligible",
        "federal_itemized",
    ]
    years = [getattr(y, "value", y) for y in ensure_list(year)]

    def locate_invalid_cell(error, column, index):
        # The first occurrence of a bad cell in product order follows
        # every combination of the axes to its right.
        if (
            not years
            or years[
                index if mode == "zip" and len(years) > 1 and index < len(years) else 0
            ]
            != 2026
        ):
            return
        if mode == "cross":
            index *= math.prod(
                len(ensure_list(arguments[name]))
                for name in parameter_names[parameter_names.index(column) + 1 :]
            )
        raise _indexed_validation(error, index) from error

    try:
        FINITE_FLOAT_COLUMNS.validate_python(
            {name: ensure_list(arguments[name]) for name in TAX_RETURN_FLOAT_FIELDS}
        )
    except ValidationError as error:
        locate_invalid_cell(error, *error.errors()[0]["loc"][:2])
        raise
    federal_itemized_values = []
    for index, value in enumerate(ensure_list(federal_itemized)):
        try:
            federal_itemized_values.append(_FEDERAL_ITEMIZED.validate_python(value))
        except ValidationError as error:
            locate_invalid_cell(error, "federal_itemized", index)
            raise
    legacy_values = ensure_list(itemized_deductions)
    if any(value is not None for value in federal_itemized_values) and any(
        value != 0 for value in legacy_values
    ):
        raise ValueError(
            "Pass federal_itemized or the deprecated itemized_deductions, not both: "
            "a call with a federal_itemized model may not give any row a nonzero "
            "itemized_deductions."
        )
    warn_legacy_itemized(legacy_values, stacklevel=4)

    states_of_residence = ensure_list(state)
    filing_statuses = ensure_list(filing_status)
    nums_dependents = ensure_list(num_dependents)
    nums_ctc_dependents = ensure_list(num_ctc_dependents)
    tax_exempt_interests = ensure_list(tax_exempt_interest)
    nums_eitc_children = ensure_list(num_eitc_children)
    eitc_eligibles = ensure_list(eitc_eligible)
    dep_exemptions = ensure_list(dependent_exemptions)
    std_or_items = ensure_list(standard_or_itemized)
    w2_incomes = ensure_list(w2_income)
    taxable_interests = ensure_list(taxable_interest)
    qual_dividends = ensure_list(qualified_dividends)
    ord_dividends = ensure_list(ordinary_dividends)
    st_cap_gains = ensure_list(short_term_capital_gains)
    lt_cap_gains = ensure_list(long_term_capital_gains)
    se_incomes = ensure_list(self_employment_income)
    qbi_w2_wage_values = ensure_list(qbi_w2_wages)
    qbi_ubia_values = ensure_list(qbi_ubia)
    qbi_sstb_values = ensure_list(qbi_is_sstb)
    rental_incomes = ensure_list(rental_income)
    sched1_incomes = ensure_list(schedule_1_income)
    item_deductions = ensure_list(itemized_deductions)
    state_adjs = ensure_list(state_adjustment)
    iso_gains = ensure_list(incentive_stock_option_gains)
    state_and_local_taxes_values = ensure_list(state_and_local_taxes)
    qualified_tips_values = ensure_list(qualified_tips)
    qualified_overtime_values = ensure_list(qualified_overtime)
    vehicle_loan_interest_values = ensure_list(vehicle_loan_interest)
    filer_65_or_older_values = ensure_list(filer_65_or_older)
    spouse_65_or_older_values = ensure_list(spouse_65_or_older)
    filer_blind_values = ensure_list(filer_blind)
    spouse_blind_values = ensure_list(spouse_blind)
    filer_self_employment_income_values = ensure_list(filer_self_employment_income)
    spouse_self_employment_income_values = ensure_list(spouse_self_employment_income)
    filer_social_security_wages_values = ensure_list(filer_social_security_wages)
    spouse_social_security_wages_values = ensure_list(spouse_social_security_wages)
    collectibles_gain_values = ensure_list(collectibles_gain)
    unrecaptured_section_1250_gain_values = ensure_list(unrecaptured_section_1250_gain)
    filer_claimable_as_dependent_values = ensure_list(filer_claimable_as_dependent)
    spouse_claimable_as_dependent_values = ensure_list(spouse_claimable_as_dependent)
    social_security_benefits_values = ensure_list(social_security_benefits)
    ira_distributions_values = ensure_list(ira_distributions)
    taxable_ira_distributions_values = ensure_list(taxable_ira_distributions)
    pensions_values = ensure_list(pensions)
    taxable_pensions_values = ensure_list(taxable_pensions)
    unemployment_compensation_values = ensure_list(unemployment_compensation)
    apart_last_six_months_values = ensure_list(apart_last_six_months)
    separation_agreement_or_decree_values = ensure_list(separation_agreement_or_decree)
    separate_homes_at_year_end_values = ensure_list(separate_homes_at_year_end)
    lived_with_spouse_values = ensure_list(lived_with_spouse)

    if mode == "zip":
        all_lists = [
            ("year", years),
            ("state", states_of_residence),
            ("filing_status", filing_statuses),
            ("num_dependents", nums_dependents),
            ("num_ctc_dependents", nums_ctc_dependents),
            ("dependent_exemptions", dep_exemptions),
            ("standard_or_itemized", std_or_items),
            ("w2_income", w2_incomes),
            ("taxable_interest", taxable_interests),
            ("qualified_dividends", qual_dividends),
            ("ordinary_dividends", ord_dividends),
            ("short_term_capital_gains", st_cap_gains),
            ("long_term_capital_gains", lt_cap_gains),
            ("self_employment_income", se_incomes),
            ("qbi_w2_wages", qbi_w2_wage_values),
            ("qbi_ubia", qbi_ubia_values),
            ("qbi_is_sstb", qbi_sstb_values),
            ("rental_income", rental_incomes),
            ("schedule_1_income", sched1_incomes),
            ("itemized_deductions", item_deductions),
            ("state_adjustment", state_adjs),
            ("incentive_stock_option_gains", iso_gains),
            ("state_and_local_taxes", state_and_local_taxes_values),
            ("qualified_tips", qualified_tips_values),
            ("qualified_overtime", qualified_overtime_values),
            ("vehicle_loan_interest", vehicle_loan_interest_values),
            ("filer_65_or_older", filer_65_or_older_values),
            ("spouse_65_or_older", spouse_65_or_older_values),
            ("filer_blind", filer_blind_values),
            ("spouse_blind", spouse_blind_values),
            ("filer_self_employment_income", filer_self_employment_income_values),
            ("spouse_self_employment_income", spouse_self_employment_income_values),
            ("filer_social_security_wages", filer_social_security_wages_values),
            ("spouse_social_security_wages", spouse_social_security_wages_values),
            ("collectibles_gain", collectibles_gain_values),
            ("unrecaptured_section_1250_gain", unrecaptured_section_1250_gain_values),
            ("filer_claimable_as_dependent", filer_claimable_as_dependent_values),
            ("spouse_claimable_as_dependent", spouse_claimable_as_dependent_values),
            ("social_security_benefits", social_security_benefits_values),
            ("ira_distributions", ira_distributions_values),
            ("taxable_ira_distributions", taxable_ira_distributions_values),
            ("pensions", pensions_values),
            ("taxable_pensions", taxable_pensions_values),
            ("unemployment_compensation", unemployment_compensation_values),
            ("apart_last_six_months", apart_last_six_months_values),
            ("separation_agreement_or_decree", separation_agreement_or_decree_values),
            ("separate_homes_at_year_end", separate_homes_at_year_end_values),
            ("lived_with_spouse", lived_with_spouse_values),
            ("tax_exempt_interest", tax_exempt_interests),
            ("num_eitc_children", nums_eitc_children),
            ("eitc_eligible", eitc_eligibles),
            ("federal_itemized", federal_itemized_values),
        ]
        lengths = {name: len(vals) for name, vals in all_lists if len(vals) != 1}
        if lengths:
            unique_lengths = set(lengths.values())
            if len(unique_lengths) > 1:
                detail = ", ".join(f"{k}={v}" for k, v in sorted(lengths.items()))
                raise ValueError(
                    f"All list inputs must have the same length, got: {detail}"
                )
            n = unique_lengths.pop()
        else:
            n = 1

        def broadcast(vals):
            return vals * n if len(vals) == 1 else vals

        years = broadcast(years)
        states_of_residence = broadcast(states_of_residence)
        filing_statuses = broadcast(filing_statuses)
        nums_dependents = broadcast(nums_dependents)
        nums_ctc_dependents = broadcast(nums_ctc_dependents)
        dep_exemptions = broadcast(dep_exemptions)
        std_or_items = broadcast(std_or_items)
        w2_incomes = broadcast(w2_incomes)
        taxable_interests = broadcast(taxable_interests)
        qual_dividends = broadcast(qual_dividends)
        ord_dividends = broadcast(ord_dividends)
        st_cap_gains = broadcast(st_cap_gains)
        lt_cap_gains = broadcast(lt_cap_gains)
        se_incomes = broadcast(se_incomes)
        qbi_w2_wage_values = broadcast(qbi_w2_wage_values)
        qbi_ubia_values = broadcast(qbi_ubia_values)
        qbi_sstb_values = broadcast(qbi_sstb_values)
        rental_incomes = broadcast(rental_incomes)
        sched1_incomes = broadcast(sched1_incomes)
        item_deductions = broadcast(item_deductions)
        state_adjs = broadcast(state_adjs)
        iso_gains = broadcast(iso_gains)
        state_and_local_taxes_values = broadcast(state_and_local_taxes_values)
        qualified_tips_values = broadcast(qualified_tips_values)
        qualified_overtime_values = broadcast(qualified_overtime_values)
        vehicle_loan_interest_values = broadcast(vehicle_loan_interest_values)
        filer_65_or_older_values = broadcast(filer_65_or_older_values)
        spouse_65_or_older_values = broadcast(spouse_65_or_older_values)
        filer_blind_values = broadcast(filer_blind_values)
        spouse_blind_values = broadcast(spouse_blind_values)
        filer_self_employment_income_values = broadcast(
            filer_self_employment_income_values
        )
        spouse_self_employment_income_values = broadcast(
            spouse_self_employment_income_values
        )
        filer_social_security_wages_values = broadcast(
            filer_social_security_wages_values
        )
        spouse_social_security_wages_values = broadcast(
            spouse_social_security_wages_values
        )
        collectibles_gain_values = broadcast(collectibles_gain_values)
        unrecaptured_section_1250_gain_values = broadcast(
            unrecaptured_section_1250_gain_values
        )
        filer_claimable_as_dependent_values = broadcast(
            filer_claimable_as_dependent_values
        )
        spouse_claimable_as_dependent_values = broadcast(
            spouse_claimable_as_dependent_values
        )
        social_security_benefits_values = broadcast(social_security_benefits_values)
        ira_distributions_values = broadcast(ira_distributions_values)
        taxable_ira_distributions_values = broadcast(taxable_ira_distributions_values)
        pensions_values = broadcast(pensions_values)
        taxable_pensions_values = broadcast(taxable_pensions_values)
        unemployment_compensation_values = broadcast(unemployment_compensation_values)
        apart_last_six_months_values = broadcast(apart_last_six_months_values)
        separation_agreement_or_decree_values = broadcast(
            separation_agreement_or_decree_values
        )
        separate_homes_at_year_end_values = broadcast(separate_homes_at_year_end_values)
        lived_with_spouse_values = broadcast(lived_with_spouse_values)
        tax_exempt_interests = broadcast(tax_exempt_interests)
        nums_eitc_children = broadcast(nums_eitc_children)
        eitc_eligibles = broadcast(eitc_eligibles)
        federal_itemized_values = broadcast(federal_itemized_values)

    all_vals = [
        years,
        states_of_residence,
        filing_statuses,
        nums_dependents,
        dep_exemptions,
        std_or_items,
        w2_incomes,
        taxable_interests,
        qual_dividends,
        ord_dividends,
        st_cap_gains,
        lt_cap_gains,
        se_incomes,
        qbi_w2_wage_values,
        qbi_ubia_values,
        qbi_sstb_values,
        rental_incomes,
        sched1_incomes,
        item_deductions,
        state_adjs,
        iso_gains,
        state_and_local_taxes_values,
        qualified_tips_values,
        qualified_overtime_values,
        vehicle_loan_interest_values,
        filer_65_or_older_values,
        spouse_65_or_older_values,
        filer_blind_values,
        spouse_blind_values,
        filer_self_employment_income_values,
        spouse_self_employment_income_values,
        filer_social_security_wages_values,
        spouse_social_security_wages_values,
        collectibles_gain_values,
        unrecaptured_section_1250_gain_values,
        filer_claimable_as_dependent_values,
        spouse_claimable_as_dependent_values,
        social_security_benefits_values,
        ira_distributions_values,
        taxable_ira_distributions_values,
        pensions_values,
        taxable_pensions_values,
        unemployment_compensation_values,
        apart_last_six_months_values,
        separation_agreement_or_decree_values,
        separate_homes_at_year_end_values,
        lived_with_spouse_values,
        nums_ctc_dependents,
        tax_exempt_interests,
        nums_eitc_children,
        eitc_eligibles,
        federal_itemized_values,
    ]

    columns = dict(zip(parameter_names, all_vals, strict=True))

    if mode == "cross":
        row_count = math.prod(len(values) for values in all_vals)
        request_rows = (
            list(itertools.product(years, states_of_residence, filing_statuses))
            if row_count
            else []
        )
    else:
        request_rows = list(
            zip(years, states_of_residence, filing_statuses, strict=True)
        )
    stride = math.prod(len(values) for values in all_vals[3:]) if mode == "cross" else 1
    fact_rows = []
    for position, (row_year, row_state, row_status) in enumerate(request_rows):
        try:
            fact_rows.append(_facts.fact_row(row_year, row_state, row_status, None))
        except ValueError as error:
            if row_year == 2026:
                index = position * stride
                error.args = (f"Row {index}: {error}",)
                error.code = "invalid_input"
                error.details = {"row_index": index}
            raise
    _facts.check_projection(models, fact_rows)

    if mode == "cross":
        groups = list(itertools.product(years, states_of_residence))
    else:
        groups = list(zip(years, states_of_residence, strict=True))
    engines = {}
    for position, group in enumerate(groups):
        if group in engines:
            continue
        try:
            engines[group] = route(*group)
        except ValueError as error:
            if group[0] == 2026:
                index = (
                    position * stride * len(filing_statuses)
                    if mode == "cross"
                    else position
                )
                error.args = (f"Row {index}: {error}",)
                error.code = getattr(error, "code", None) or "invalid_input"
                error.details = {**getattr(error, "details", {}), "row_index": index}
            raise
    _check_routed_facts(
        models,
        [
            replace(
                fact_row,
                engine=engines[(request_row[0], request_row[1])],
            )
            for fact_row, request_row in zip(fact_rows, request_rows, strict=True)
        ],
    )
    for engine in dict.fromkeys(engines.values()):
        _require_available(
            engine, [group for group, routed in engines.items() if routed == engine]
        )

    if mode == "cross":
        group_params = {
            (y, s): list(_cross_params(y, s, columns, parameter_names))
            for (y, s) in engines
        }
    else:
        zip_groups: dict[tuple, list[int]] = defaultdict(list)
        for i, group in enumerate(groups):
            zip_groups[group].append(i)
        group_params = {
            group: [
                {name: columns[name][i] for name in parameter_names} for i in indices
            ]
            for group, indices in zip_groups.items()
        }
    federal_rows = []
    if mode == "cross":
        row_indices = {}
        offset = 0
        for group in groups:
            size = len(group_params[group])
            row_indices.setdefault(group, range(offset, offset + size))
            if group[0] == 2026:
                # A repeated year/state axis contributes a fresh block of positions.
                federal_rows.extend(enumerate(group_params[group], offset))
            offset += size
    else:
        row_indices = zip_groups
        for group, indices in zip_groups.items():
            if group[0] == 2026:
                federal_rows.extend(zip(indices, group_params[group], strict=True))
        federal_rows.sort(key=lambda pair: pair[0])

    validated_groups = _preflight(group_params, engines, models, row_indices, supplied)
    projections = {}
    if federal_rows:
        from .federal.projection import projected_rows

        projections = projected_rows(federal_rows, supplied)

    def evaluate_group(group: tuple, start: int | None = None) -> list[dict]:
        rows = group_params[group]
        engine = engines[group]
        row_facts = [_row_fact_rows(params, engine) for params in rows]
        evaluated = None
        if group[0] == 2026:
            positions = (
                row_indices[group] if start is None else range(start, start + len(rows))
            )
            evaluated = [
                params
                | result.model_dump(exclude={"assumptions"})
                | {"assumptions": [record.to_json() for record in result.assumptions]}
                for params, result in zip(
                    rows,
                    (projections[i] for i in positions),
                    strict=True,
                )
            ]
        elif engine == "graph":
            active_facts = [
                _facts.active_facts(models.get(row.state or ""), row)
                for row in row_facts
            ]
            outputs = _graph_batch_outputs(
                *group, rows, policy, active_facts, supplied, row_indices[group]
            )
            if outputs is not None:
                evaluated = [
                    params
                    | {name: output[name] for name in _OUTPUT_COLUMNS}
                    | {
                        "assumptions": [
                            record.to_json()
                            for record in recorded_assumptions(
                                validated_input.itemized_deductions,
                                engine,
                                row,
                                output[FEDERAL_ITEMIZES],
                                validated_input.model_dump(),
                                facts,
                                output.get(REPORTED_LINES, ()),
                                _present_inputs(validated_input),
                                output.get(NET_QBI),
                                output["federal_total_tax"],
                                tax_input=validated_input,
                                federal_eic=output["federal_earned_income_credit"],
                                figures=output,
                            )
                        ]
                    }
                    for params, validated_input, output, row, facts in zip(
                        rows,
                        validated_groups[group],
                        outputs,
                        row_facts,
                        active_facts,
                        strict=True,
                    )
                ]
        if evaluated is None:
            evaluated = _scalar_rows(
                rows, engine, policy, models, row_facts, supplied, row_indices[group]
            )
        return [
            result | {"state_facts": _echo_facts(models, row)}
            for result, row in zip(evaluated, row_facts, strict=True)
        ]

    if mode == "cross":
        results = []
        for group in groups:
            results.extend(evaluate_group(group, len(results)))
    else:
        results_indexed: list[dict | None] = [None] * n
        for group, indices in zip_groups.items():
            for idx, row in zip(indices, evaluate_group(group), strict=True):
                results_indexed[idx] = row
        results = results_indexed

    return _batch_frame(results)


def _batch_row(params: dict, supplied: frozenset[str] | None) -> TaxReturnInput:
    """Validate one batch row; its fields set is what the caller passed."""
    refuse_aggregate_with_owner_split(params)
    tax_input = TaxReturnInput(**params)
    require_modeled_special_rate_gains(tax_input)
    return tax_input if supplied is None else with_fields_set(tax_input, supplied)


def _preflight(
    group_params: dict[tuple, list[dict]],
    engines: dict[tuple, Engine],
    models: dict[str, StateFacts],
    row_indices: dict,
    supplied: frozenset[str] | None = None,
) -> dict[tuple, list[TaxReturnInput]]:
    """Preflight legacy routes. The 2026 projection validates its own rows."""
    validated = {
        group: [_batch_row(params, supplied) for params in rows]
        for group, rows in group_params.items()
        if group[0] != 2026
    }
    for group, tax_inputs in validated.items():
        for index, tax_input in zip(row_indices[group], tax_inputs, strict=True):
            require_released_amounts(tax_input, index)
            row = _facts.fact_row(
                tax_input.year, tax_input.state, tax_input.filing_status, engines[group]
            )
            _attach_facts(tax_input, models, row)
    graph_rows = sorted(
        (
            (index, tax_input)
            for group, tax_inputs in validated.items()
            if engines[group] == "graph" and group[0] != 2026
            for index, tax_input in zip(row_indices[group], tax_inputs, strict=True)
        ),
        key=lambda row: row[0],
    )
    if graph_rows:
        from .backends.graph import require_supported_inputs

        indices, graph_inputs = zip(*graph_rows, strict=True)
        require_supported_inputs(graph_inputs, row_indices=indices)
    for group, tax_inputs in validated.items():
        if engines[group] != "ots":
            continue
        for tax_input in tax_inputs:
            require_ots_supports(
                tax_input.year.value,
                tax_input.state,
                tax_input.model_dump(exclude={"year", "state"}),
            )
    return validated


_BATCH_AXIS_FIELDS = frozenset(
    {
        "year",
        "state",
        "filing_status",
        "num_dependents",
        "dependent_exemptions",
        "standard_or_itemized",
    }
)
_BATCH_OPTIONS = frozenset({"on_error", "backend", "mode", "allow_unvalidated"})
_GRAPH_PASSTHROUGH_FIELDS = tuple(
    name
    for name in inspect.signature(evaluate_returns).parameters
    if name not in _BATCH_AXIS_FIELDS | _BATCH_OPTIONS | {"state_facts"}
)


_INPUT_PARAMETERS = tuple(
    name
    for name in inspect.signature(evaluate_returns).parameters
    if name not in _BATCH_OPTIONS
)
FEDERAL_ITEMIZED_COLUMNS = ("federal_itemized_regular_tax", "federal_itemized_amt")
"""The echo of federal_itemized: its two amounts, at its signature position."""
_INPUT_COLUMNS = tuple(
    column
    for name in _INPUT_PARAMETERS
    for column in (FEDERAL_ITEMIZED_COLUMNS if name == "federal_itemized" else (name,))
)
_OUTPUT_COLUMNS = NUMERIC_OUTPUT_FIELDS


def _row_fact_rows(params: dict, engine: Engine) -> _facts.FactRow:
    return _facts.fact_row(
        params["year"], params["state"], params["filing_status"], engine
    )


def _echo_facts(models: dict[str, StateFacts], row: _facts.FactRow) -> str | None:
    """Echo the requested model for this row's state, as request metadata."""
    model = models.get(row.state or "")
    return None if model is None else model.to_json()


def _input_dtype(name: str) -> pl.DataType:
    if name == "state_facts":
        return pl.String
    if name in FEDERAL_ITEMIZED_COLUMNS:
        return pl.Float64
    if name in {"year", "num_dependents", "num_ctc_dependents", "num_eitc_children"}:
        return pl.Int64
    if name in {"state", "filing_status", "standard_or_itemized"}:
        return pl.String
    if TaxReturnInput.model_fields[name].annotation in (bool, bool | None):
        return pl.Boolean
    return pl.Float64


BATCH_SCHEMA = pl.Schema(
    [(name, _input_dtype(name)) for name in _INPUT_COLUMNS]
    + [(name, pl.Float64) for name in _OUTPUT_COLUMNS]
    + [("assumptions", pl.List(pl.String))]
)
"""The evaluate_returns frame: request inputs in signature order, then the
numeric outputs, then ``assumptions``: each recorded convention as the canonical
JSON of its complete record; [] when none was recorded, null on a failed row."""


def _echo_converter(name: str) -> Callable[[object], object]:
    """Coerce one input as its TaxReturnInput field does, without model validators.

    The echo is the caller's value in the field's declared type: "false" is
    False and "1.0" is 1, as validation accepted them, while model-level
    normalization (the qualified-into-ordinary dividend lift) is not applied.
    An enum echoes its value, so OTSState.NONE is a null state.
    """
    if name == "state_facts" or name in FEDERAL_ITEMIZED_COLUMNS:
        return lambda value: value
    adapter = TypeAdapter(TaxReturnInput.model_fields[name].annotation)

    def convert(value: object) -> object:
        validated = adapter.validate_python(value)
        return getattr(validated, "value", validated)

    return convert


def _output_converter(value: object) -> float | None:
    return None if value is None else float(value)


_COLUMN_CONVERTERS = (
    {name: _echo_converter(name) for name in _INPUT_COLUMNS}
    | {name: _output_converter for name in _OUTPUT_COLUMNS}
    | {"assumptions": lambda value: value}
)


def _federal_itemized_echo(row: dict) -> dict:
    model = row["federal_itemized"]
    if model is None:
        return dict.fromkeys(FEDERAL_ITEMIZED_COLUMNS)
    return dict(
        zip(FEDERAL_ITEMIZED_COLUMNS, (model.regular_tax, model.amt), strict=True)
    )


def _batch_frame(rows: list[dict]) -> pl.DataFrame:
    """Build the frame in BATCH_SCHEMA, converting values; nothing is inferred."""
    rows = [row | _federal_itemized_echo(row) for row in rows]
    return pl.DataFrame(
        {
            name: list(map(_COLUMN_CONVERTERS[name], (row[name] for row in rows)))
            for name in BATCH_SCHEMA
        },
        schema=BATCH_SCHEMA,
    )


def _graph_batch_failed(
    error: Exception, policy: OTSErrorPolicy, year: int, state: str | None
) -> None:
    if policy == OTSErrorPolicy.RAISE:
        raise error
    if policy == OTSErrorPolicy.WARN:
        logger.warning(
            "Graph batch evaluation failed for %s/%s; evaluating its rows one by one.",
            year,
            state,
            exc_info=error,
        )


def _graph_batch_outputs(
    year: int,
    state: str | None,
    rows: list[dict],
    policy: OTSErrorPolicy,
    facts: list[dict[str, object]],
    supplied: frozenset[str] | None = None,
    row_indices: Sequence[int] | None = None,
) -> list[dict] | None:
    """Evaluate one (year, state) group's rows as a graph batch; None on failure.

    The rows are already in the frame's order, so the batch runs them as given
    (zip) and contributes only the return fields; the caller's request supplies
    the input columns.
    """
    from .backends.graph import GraphBackend

    if not rows:
        return []
    inputs = {name: [row[name] for row in rows] for name in _GRAPH_PASSTHROUGH_FIELDS}
    inputs["num_dependents"] = [float(row["num_dependents"]) for row in rows]
    inputs["dependent_exemptions"] = [row["dependent_exemptions"] for row in rows]
    inputs["standard_or_itemized"] = [row["standard_or_itemized"] for row in rows]
    try:
        batch = GraphBackend().evaluate_batch(
            year,
            OTSState(state) if state else OTSState.NONE,
            inputs,
            [row["filing_status"] for row in rows],
            mode="zip",
            facts=facts,
            allow_unvalidated=True,
            supplied=supplied,
            row_indices=None if row_indices is None else list(row_indices),
        )
        return [
            {
                field: batch[field][i]
                for field in (
                    *_OUTPUT_COLUMNS,
                    FEDERAL_ITEMIZES,
                    REPORTED_LINES,
                    NET_QBI,
                )
            }
            for i in range(len(rows))
        ]
    except (UnsupportedReturnError, BackendUnavailableError):
        raise
    except Exception as error:
        _graph_batch_failed(error, policy, year, state)
        return None


def _cross_params(
    year: int,
    state: str | None,
    columns: dict[str, list],
    parameter_names: list[str],
) -> Iterator[dict]:
    rest = parameter_names[2:]
    for combo in itertools.product(*(columns[name] for name in rest)):
        yield {"year": year, "state": state} | dict(zip(rest, combo, strict=True))


def _evaluate_row(
    engine: Engine,
    params: dict,
    policy: OTSErrorPolicy,
    state_facts: StateFactsArgument,
    supplied: frozenset[str] | None = None,
) -> InterpretedTaxReturn:
    """Evaluate one batch row on the engine the batch already routed it to."""
    return _evaluate_return(
        lambda year, state: engine,
        supplied=supplied,
        **params,
        on_error=policy,
        state_facts=state_facts,
    )


def _scalar_rows(
    params_rows: Iterable[dict],
    engine: Engine,
    policy: OTSErrorPolicy,
    models: dict[str, StateFacts],
    fact_rows: list[_facts.FactRow],
    supplied: frozenset[str] | None = None,
    row_indices: Sequence[int] | None = None,
) -> list[dict]:
    """Evaluate rows one by one, each with only the facts active on it.

    The batch routed every row before evaluating any, under the caller's
    ``allow_unvalidated``, so ``engine`` is already the decision; a row is not
    routed again.
    """
    results = []
    indices = range(len(fact_rows)) if row_indices is None else row_indices
    for params, row, index in zip(params_rows, fact_rows, indices, strict=True):
        model = models.get(row.state or "")
        active = _facts.active_facts(model, row)
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", LegacyItemizedDeductionsWarning)
            try:
                result = _evaluate_row(
                    engine,
                    params,
                    policy,
                    type(model)(**active) if active else None,
                    supplied,
                )
            except UnsupportedInputError as error:
                if error.details.get("row_index") is None:
                    error.details["row_index"] = index
                raise
        output = result.model_dump(exclude={"assumptions"})
        output["assumptions"] = (
            None
            if result.assumptions is None
            else [record.to_json() for record in result.assumptions]
        )
        results.append(params | output)
    return results


_DISCRETE_INPUTS = frozenset(
    name
    for name, field in TaxReturnInput.model_fields.items()
    if field.annotation in (bool, bool | None)
)


def _require_differentiable(tax_input: TaxReturnInput, name: str) -> None:
    """Refuse a derivative or solve axis the itemized contract does not offer."""
    if name.split(".")[0] == "federal_itemized":
        raise GraphInputError(
            f"{name} is unsupported as a derivative or solve axis: federal_itemized "
            "amounts are prepared amounts, held fixed.",
            code="invalid_axis",
            stage="prepare",
            details={"input": name},
        )
    if name == "itemized_deductions" and tax_input.federal_itemized is not None:
        raise GraphInputError(
            "itemized_deductions is not an axis of a call that passes "
            "federal_itemized, whose amounts are held fixed.",
            code="invalid_axis",
            stage="prepare",
            details={"input": name},
        )


def _graph_facts(
    tax_input: TaxReturnInput,
    state_facts: StateFactsArgument,
    allow_unvalidated: bool,
) -> _facts.FactRow:
    """Route a graph-only call and apply its state facts, held fixed throughout.

    A state return outside graph scope is refused unless ``allow_unvalidated``.
    """
    require_modeled_special_rate_gains(tax_input)
    require_released_amounts(tax_input)
    models = _facts.normalize(state_facts)
    row = _facts.fact_row(
        tax_input.year, tax_input.state, tax_input.filing_status, None
    )
    _facts.check_projection(models, [row])
    select_backend(
        "graph", tax_input.year, tax_input.state, allow_unvalidated=allow_unvalidated
    )
    row = replace(row, engine="graph")
    _check_routed_facts(models, [row])
    _attach_facts(tax_input, models, row)
    return row


def _require_form_8995_at(tax_input: TaxReturnInput) -> None:
    """Check business type and the two-business limit at a rate or solve point."""
    if not tax_input.splits_self_employment and not (
        tax_input.self_employment_income > 0 and tax_input.qbi_is_sstb is None
    ):
        return
    from .backends.graph import GraphBackend

    GraphBackend().evaluate(tax_input, allow_unvalidated=True)


def _recorded_rate(backend, tax_input, row, output, wrt=None):
    """Read released conventions and rates from the same bound exact evaluator."""
    evaluator, _ = backend._create_evaluator(tax_input)
    result = backend._evaluate_point(tax_input, evaluator)
    records = recorded_assumptions(
        tax_input.itemized_deductions,
        "graph",
        row,
        result._federal_itemizes,
        tax_input.model_dump(),
        tax_input._state_facts,
        result._reported_lines,
        _present_inputs(tax_input),
        result._net_qbi,
        result.federal_total_tax,
        tax_input=tax_input,
        federal_eic=result.federal_earned_income_credit,
        figures=vars(result),
    )
    from .return_notices import gross_rate_notices

    if wrt is None:
        rates = backend._gradients_at(tax_input, evaluator, output)
        axes = [
            name
            for name, rate in rates.items()
            if rate == 0 and getattr(tax_input, name, None)
        ]
        return MarginalRatesResult(
            rates=rates,
            assumptions=tuple(
                sorted((*records, *gross_rate_notices(axes)), key=lambda r: r.id)
            ),
        )
    records = tuple(sorted((*records, *gross_rate_notices([wrt])), key=lambda r: r.id))
    return MarginalRateResult(
        rate=backend._gradient_at(tax_input, evaluator, output, wrt),
        assumptions=records,
    )


def _route_federal_rate(function):
    """Bind before defaults so an omitted business type stays distinguishable."""
    original = inspect.signature(function)
    signature = original.replace(
        parameters=[
            value for name, value in original.parameters.items() if name != "_supplied"
        ]
    )

    @functools.wraps(function)
    def dispatch(*args, **kwargs):
        with guidance(signature, args, kwargs):
            if type(kwargs.get("with_assumptions", False)) is not bool:
                raise TypeError("with_assumptions must be a boolean")
            year = args[0] if args else kwargs.get("year")
            if getattr(year, "value", year) != 2026:
                return function(
                    *args,
                    _supplied=frozenset(signature.bind(*args, **kwargs).arguments),
                    **kwargs,
                )
            bound = signature.bind(*args, **kwargs)
            values = dict(bound.arguments)
            values["year"] = 2026
            state = values.get("state")
            _choice_route("graph", values.get("allow_unvalidated", False))(year, state)
            _require_available("graph", [(year, state)])
            warn_legacy_itemized([values.get("itemized_deductions", 0)])
            from .federal.projection import (
                projected_marginal_rate,
                projected_marginal_rates,
            )

            call = (
                projected_marginal_rate
                if "wrt" in signature.parameters
                else projected_marginal_rates
            )
            return call(**values)

    dispatch.__signature__ = signature
    return dispatch


@_route_federal_rate
def marginal_rate(
    year: int = 2025,
    state: str | None = None,
    filing_status: str = "Single",
    num_dependents: int = 0,
    standard_or_itemized: str = "Auto",
    w2_income: float = 0.0,
    taxable_interest: float = 0.0,
    qualified_dividends: float = 0.0,
    ordinary_dividends: float = 0.0,
    short_term_capital_gains: float = 0.0,
    long_term_capital_gains: float = 0.0,
    self_employment_income: float = 0.0,
    qbi_w2_wages: float = 0.0,
    qbi_ubia: float = 0.0,
    qbi_is_sstb: bool | None = None,
    rental_income: float = 0.0,
    schedule_1_income: float = 0.0,
    itemized_deductions: float = 0.0,
    state_adjustment: float = 0.0,
    incentive_stock_option_gains: float = 0.0,
    dependent_exemptions: float = 0.0,
    *,
    state_and_local_taxes: float = 0.0,
    qualified_tips: float = 0.0,
    qualified_overtime: float = 0.0,
    vehicle_loan_interest: float = 0.0,
    filer_65_or_older: bool = False,
    spouse_65_or_older: bool = False,
    filer_blind: bool = False,
    spouse_blind: bool = False,
    filer_self_employment_income: float | None = None,
    spouse_self_employment_income: float | None = None,
    filer_social_security_wages: float | None = None,
    spouse_social_security_wages: float | None = None,
    collectibles_gain: float = 0.0,
    unrecaptured_section_1250_gain: float = 0.0,
    filer_claimable_as_dependent: bool = False,
    spouse_claimable_as_dependent: bool = False,
    social_security_benefits: float = 0.0,
    ira_distributions: float = 0.0,
    taxable_ira_distributions: float | None = None,
    pensions: float = 0.0,
    taxable_pensions: float | None = None,
    unemployment_compensation: float = 0.0,
    apart_last_six_months: bool | None = None,
    separation_agreement_or_decree: bool | None = None,
    separate_homes_at_year_end: bool | None = None,
    lived_with_spouse: bool | None = None,
    num_ctc_dependents: int | None = None,
    tax_exempt_interest: float = 0.0,
    num_eitc_children: int | None = None,
    eitc_eligible: bool | None = None,
    federal_itemized: FederalItemized | None = None,
    state_facts: StateFactsArgument = None,
    allow_unvalidated: bool = False,
    wrt: str = "w2_income",
    output: str = "total_tax",
    with_assumptions: bool = False,
    _supplied: frozenset[str] | None = None,
) -> float | MarginalRateResult:
    """Compute a planning rate or a MarginalRateResult with .rate.

    The rate reflects all taxes in ``output`` and can be above or below the
    bracket. For ``total_tax``, this includes Additional Medicare Tax, net
    investment income tax, self-employment tax, alternative minimum tax (AMT)
    and the effects of credit phase-outs.

    When qualified_dividends is below ordinary_dividends, the rate for
    ``wrt='qualified_dividends'`` measures a change in classification.
    The dividend total stays fixed, so the rate is often negative.
    At or above the total, both amounts rise. For a new qualified dividend,
    compare two evaluate_return() calls. Increase both dividend inputs by
    the same amount in the second call.

    Pass ``with_assumptions=True`` for the rate result with ``assumptions``.
    The gross axes ira_distributions and pensions hold taxable amounts
    fixed. Use taxable_ira_distributions or taxable_pensions for taxable income.
    Otherwise a 2026 call emits one ``ProvisionalRateWarning`` because the
    estimate uses draft IRS guidance. The detailed records include draft
    worksheets reached only by a supported increasing direction.
    For 2026, increasing gross IRA or pension income holds the taxable
    part fixed. At full taxability, including zero gross, increasing the
    taxable part raises gross by the same amount.

    Federal 2026 estimate refusals use ``UnsupportedReturnError.code``.
    ``federal_missing_fact`` means a missing fact the caller can supply using
    the argument named by ``identifier``. ``federal_pending_guidance`` means
    waiting on final official guidance. ``federal_out_of_scope`` means
    outside this estimate's scope. For 2026, AK, FL, NV, SD, TN, TX, WA and
    WY have state estimates. Other states raise ``state_year_unavailable``
    with the state code in ``identifier``, even with ``allow_unvalidated``.

    The exact graph follows an increase in `wrt` and rounds the planning
    slope of `output` to a float once. At a smooth point this gives the
    derivative. At a jump the rate excludes the size of the jump. A state
    return outside graph scope, which graph is not yet validated for, raises
    ``UnsupportedReturnError`` before computing unless ``allow_unvalidated=True``.
    Whole-dollar rounding on a line carries an identity planning slope, so
    state and total-tax slopes include the state's rate; a step phase-out
    (a floor of whole thousands or intervals) contributes zero.

    If increasing the input from zero directly requires a missing state
    fact, a state or combined rate raises UnsupportedInputError with code
    required_fact. Federal-only rates remain available. An unavailable
    exact direction raises GraphDirectionalError naming the input and output.
    """
    if wrt in _DISCRETE_INPUTS:
        raise ValueError(f"{wrt} is discrete and cannot be differentiated")
    warn_legacy_itemized([itemized_deductions])
    refuse_aggregate_with_owner_split(locals())
    tax_input = TaxReturnInput(
        year=year,
        state=state,
        filing_status=filing_status,
        num_dependents=num_dependents,
        num_ctc_dependents=num_ctc_dependents,
        num_eitc_children=num_eitc_children,
        eitc_eligible=eitc_eligible,
        tax_exempt_interest=tax_exempt_interest,
        standard_or_itemized=standard_or_itemized,
        w2_income=w2_income,
        taxable_interest=taxable_interest,
        qualified_dividends=qualified_dividends,
        ordinary_dividends=ordinary_dividends,
        short_term_capital_gains=short_term_capital_gains,
        long_term_capital_gains=long_term_capital_gains,
        self_employment_income=self_employment_income,
        qbi_w2_wages=qbi_w2_wages,
        qbi_ubia=qbi_ubia,
        qbi_is_sstb=qbi_is_sstb,
        rental_income=rental_income,
        schedule_1_income=schedule_1_income,
        itemized_deductions=itemized_deductions,
        state_adjustment=state_adjustment,
        incentive_stock_option_gains=incentive_stock_option_gains,
        state_and_local_taxes=state_and_local_taxes,
        qualified_tips=qualified_tips,
        qualified_overtime=qualified_overtime,
        vehicle_loan_interest=vehicle_loan_interest,
        filer_65_or_older=filer_65_or_older,
        spouse_65_or_older=spouse_65_or_older,
        filer_blind=filer_blind,
        spouse_blind=spouse_blind,
        filer_self_employment_income=filer_self_employment_income,
        spouse_self_employment_income=spouse_self_employment_income,
        filer_social_security_wages=filer_social_security_wages,
        spouse_social_security_wages=spouse_social_security_wages,
        collectibles_gain=collectibles_gain,
        unrecaptured_section_1250_gain=unrecaptured_section_1250_gain,
        filer_claimable_as_dependent=filer_claimable_as_dependent,
        spouse_claimable_as_dependent=spouse_claimable_as_dependent,
        social_security_benefits=social_security_benefits,
        ira_distributions=ira_distributions,
        taxable_ira_distributions=taxable_ira_distributions,
        pensions=pensions,
        taxable_pensions=taxable_pensions,
        unemployment_compensation=unemployment_compensation,
        apart_last_six_months=apart_last_six_months,
        separation_agreement_or_decree=separation_agreement_or_decree,
        separate_homes_at_year_end=separate_homes_at_year_end,
        lived_with_spouse=lived_with_spouse,
        federal_itemized=federal_itemized,
        dependent_exemptions=dependent_exemptions,
    )

    from .backends import require_available

    if with_assumptions and _supplied is not None:
        tax_input = with_fields_set(tax_input, _supplied)
    row = _graph_facts(tax_input, state_facts, allow_unvalidated)
    backend = require_available("graph")
    if not with_assumptions:
        _require_form_8995_at(tax_input)

    _require_differentiable(tax_input, wrt)
    if with_assumptions:
        return _recorded_rate(backend, tax_input, row, output, wrt)
    result = backend.gradient(tax_input, output, wrt, allow_unvalidated=True)
    if result is None:
        raise RuntimeError("Graph backend does not support autodiff")

    return result


@_route_federal_rate
def marginal_rates(
    year: int = 2025,
    state: str | None = None,
    filing_status: str = "Single",
    num_dependents: int = 0,
    standard_or_itemized: str = "Auto",
    w2_income: float = 0.0,
    taxable_interest: float = 0.0,
    qualified_dividends: float = 0.0,
    ordinary_dividends: float = 0.0,
    short_term_capital_gains: float = 0.0,
    long_term_capital_gains: float = 0.0,
    self_employment_income: float = 0.0,
    qbi_w2_wages: float = 0.0,
    qbi_ubia: float = 0.0,
    qbi_is_sstb: bool | None = None,
    rental_income: float = 0.0,
    schedule_1_income: float = 0.0,
    itemized_deductions: float = 0.0,
    state_adjustment: float = 0.0,
    incentive_stock_option_gains: float = 0.0,
    dependent_exemptions: float = 0.0,
    *,
    state_and_local_taxes: float = 0.0,
    qualified_tips: float = 0.0,
    qualified_overtime: float = 0.0,
    vehicle_loan_interest: float = 0.0,
    filer_65_or_older: bool = False,
    spouse_65_or_older: bool = False,
    filer_blind: bool = False,
    spouse_blind: bool = False,
    filer_self_employment_income: float | None = None,
    spouse_self_employment_income: float | None = None,
    filer_social_security_wages: float | None = None,
    spouse_social_security_wages: float | None = None,
    collectibles_gain: float = 0.0,
    unrecaptured_section_1250_gain: float = 0.0,
    filer_claimable_as_dependent: bool = False,
    spouse_claimable_as_dependent: bool = False,
    social_security_benefits: float = 0.0,
    ira_distributions: float = 0.0,
    taxable_ira_distributions: float | None = None,
    pensions: float = 0.0,
    taxable_pensions: float | None = None,
    unemployment_compensation: float = 0.0,
    apart_last_six_months: bool | None = None,
    separation_agreement_or_decree: bool | None = None,
    separate_homes_at_year_end: bool | None = None,
    lived_with_spouse: bool | None = None,
    num_ctc_dependents: int | None = None,
    tax_exempt_interest: float = 0.0,
    num_eitc_children: int | None = None,
    eitc_eligible: bool | None = None,
    federal_itemized: FederalItemized | None = None,
    state_facts: StateFactsArgument = None,
    allow_unvalidated: bool = False,
    output: str = "total_tax",
    with_assumptions: bool = False,
    _supplied: frozenset[str] | None = None,
) -> dict[str, float | None] | MarginalRatesResult:
    """Compute planning rates or a MarginalRatesResult with .rates.

    The rate reflects all taxes in ``output`` and can be above or below the
    bracket. For ``total_tax``, this includes Additional Medicare Tax, net
    investment income tax, self-employment tax, alternative minimum tax (AMT)
    and the effects of credit phase-outs.

    When qualified_dividends is below ordinary_dividends, the rate for
    ``qualified_dividends`` measures a change in classification.
    The dividend total stays fixed, so the rate is often negative.
    At or above the total, both amounts rise. For a new qualified dividend,
    compare two evaluate_return() calls. Increase both dividend inputs by
    the same amount in the second call.

    Pass ``with_assumptions=True`` for the rate result with ``assumptions``.
    The gross axes ira_distributions and pensions hold taxable amounts
    fixed. Use taxable_ira_distributions or taxable_pensions for taxable income.
    Otherwise a 2026 call emits one ``ProvisionalRateWarning`` because the
    estimate uses draft IRS guidance. The detailed records include draft
    worksheets reached only by a supported increasing direction.
    For 2026, increasing gross IRA or pension income holds the taxable
    part fixed. At full taxability, including zero gross, increasing the
    taxable part raises gross by the same amount.

    Federal 2026 estimate refusals use ``UnsupportedReturnError.code``.
    ``federal_missing_fact`` means a missing fact the caller can supply using
    the argument named by ``identifier``. ``federal_pending_guidance`` means
    waiting on final official guidance. ``federal_out_of_scope`` means
    outside this estimate's scope. For 2026, AK, FL, NV, SD, TN, TX, WA and
    WY have state estimates. Other states raise ``state_year_unavailable``
    with the state code in ``identifier``, even with ``allow_unvalidated``.

    Each input uses the same exact planning rule as :func:`marginal_rate`.
    Unavailable directions have value None. A state
    return outside graph scope, which graph is not yet validated for, raises
    ``UnsupportedReturnError`` before computing unless ``allow_unvalidated=True``.
    Whole-dollar rounding on a line carries an identity planning slope, so
    state and total-tax slopes include the state's rate; a step phase-out
    (a floor of whole thousands or intervals) contributes zero.

    For state or combined outputs, an entry is None if increasing that
    input from zero directly requires a missing state fact. Request that
    input with marginal_rate to see which fact to supply.
    """
    warn_legacy_itemized([itemized_deductions])
    refuse_aggregate_with_owner_split(locals())
    tax_input = TaxReturnInput(
        year=year,
        state=state,
        filing_status=filing_status,
        num_dependents=num_dependents,
        num_ctc_dependents=num_ctc_dependents,
        num_eitc_children=num_eitc_children,
        eitc_eligible=eitc_eligible,
        tax_exempt_interest=tax_exempt_interest,
        standard_or_itemized=standard_or_itemized,
        w2_income=w2_income,
        taxable_interest=taxable_interest,
        qualified_dividends=qualified_dividends,
        ordinary_dividends=ordinary_dividends,
        short_term_capital_gains=short_term_capital_gains,
        long_term_capital_gains=long_term_capital_gains,
        self_employment_income=self_employment_income,
        qbi_w2_wages=qbi_w2_wages,
        qbi_ubia=qbi_ubia,
        qbi_is_sstb=qbi_is_sstb,
        rental_income=rental_income,
        schedule_1_income=schedule_1_income,
        itemized_deductions=itemized_deductions,
        state_adjustment=state_adjustment,
        incentive_stock_option_gains=incentive_stock_option_gains,
        state_and_local_taxes=state_and_local_taxes,
        qualified_tips=qualified_tips,
        qualified_overtime=qualified_overtime,
        vehicle_loan_interest=vehicle_loan_interest,
        filer_65_or_older=filer_65_or_older,
        spouse_65_or_older=spouse_65_or_older,
        filer_blind=filer_blind,
        spouse_blind=spouse_blind,
        filer_self_employment_income=filer_self_employment_income,
        spouse_self_employment_income=spouse_self_employment_income,
        filer_social_security_wages=filer_social_security_wages,
        spouse_social_security_wages=spouse_social_security_wages,
        collectibles_gain=collectibles_gain,
        unrecaptured_section_1250_gain=unrecaptured_section_1250_gain,
        filer_claimable_as_dependent=filer_claimable_as_dependent,
        spouse_claimable_as_dependent=spouse_claimable_as_dependent,
        social_security_benefits=social_security_benefits,
        ira_distributions=ira_distributions,
        taxable_ira_distributions=taxable_ira_distributions,
        pensions=pensions,
        taxable_pensions=taxable_pensions,
        unemployment_compensation=unemployment_compensation,
        apart_last_six_months=apart_last_six_months,
        separation_agreement_or_decree=separation_agreement_or_decree,
        separate_homes_at_year_end=separate_homes_at_year_end,
        lived_with_spouse=lived_with_spouse,
        federal_itemized=federal_itemized,
        dependent_exemptions=dependent_exemptions,
    )

    from .backends import require_available

    if with_assumptions and _supplied is not None:
        tax_input = with_fields_set(tax_input, _supplied)
    row = _graph_facts(tax_input, state_facts, allow_unvalidated)
    backend = require_available("graph")
    if with_assumptions:
        return _recorded_rate(backend, tax_input, row, output)
    _require_form_8995_at(tax_input)
    result = backend.gradients(tax_input, output, allow_unvalidated=True)
    if result is None:
        raise RuntimeError("Graph backend does not support autodiff")

    return result


def _route_federal_solve(function):
    """Preserve omitted arguments, particularly qbi_is_sstb, on each trial."""
    signature = inspect.signature(function)

    @functools.wraps(function)
    def dispatch(*args, **kwargs):
        with guidance(signature, args, kwargs):
            year = args[1] if len(args) > 1 else kwargs.get("year")
            if getattr(year, "value", year) != 2026:
                return function(*args, **kwargs)
            from .federal.solve import solve

            return solve(evaluate_return, **signature.bind(*args, **kwargs).arguments)

    return dispatch


@_route_federal_solve
def solve_for_income(
    target_tax: float,
    year: int = 2025,
    state: str | None = None,
    filing_status: str = "Single",
    num_dependents: int = 0,
    standard_or_itemized: str = "Auto",
    w2_income: float = 0.0,
    taxable_interest: float = 0.0,
    qualified_dividends: float = 0.0,
    ordinary_dividends: float = 0.0,
    short_term_capital_gains: float = 0.0,
    long_term_capital_gains: float = 0.0,
    self_employment_income: float = 0.0,
    qbi_w2_wages: float = 0.0,
    qbi_ubia: float = 0.0,
    qbi_is_sstb: bool | None = None,
    rental_income: float = 0.0,
    schedule_1_income: float = 0.0,
    itemized_deductions: float = 0.0,
    state_adjustment: float = 0.0,
    incentive_stock_option_gains: float = 0.0,
    *,
    state_and_local_taxes: float = 0.0,
    qualified_tips: float = 0.0,
    qualified_overtime: float = 0.0,
    vehicle_loan_interest: float = 0.0,
    filer_65_or_older: bool = False,
    spouse_65_or_older: bool = False,
    filer_blind: bool = False,
    spouse_blind: bool = False,
    filer_self_employment_income: float | None = None,
    spouse_self_employment_income: float | None = None,
    filer_social_security_wages: float | None = None,
    spouse_social_security_wages: float | None = None,
    collectibles_gain: float = 0.0,
    unrecaptured_section_1250_gain: float = 0.0,
    filer_claimable_as_dependent: bool = False,
    spouse_claimable_as_dependent: bool = False,
    social_security_benefits: float = 0.0,
    ira_distributions: float = 0.0,
    taxable_ira_distributions: float | None = None,
    pensions: float = 0.0,
    taxable_pensions: float | None = None,
    unemployment_compensation: float = 0.0,
    apart_last_six_months: bool | None = None,
    separation_agreement_or_decree: bool | None = None,
    separate_homes_at_year_end: bool | None = None,
    lived_with_spouse: bool | None = None,
    num_ctc_dependents: int | None = None,
    tax_exempt_interest: float = 0.0,
    num_eitc_children: int | None = None,
    eitc_eligible: bool | None = None,
    federal_itemized: FederalItemized | None = None,
    state_facts: StateFactsArgument = None,
    allow_unvalidated: bool = False,
    for_input: str = "w2_income",
    output: str = "total_tax",
    on_step: str = "raise",
    with_assumptions: bool = False,
) -> float | SolveResult:
    """Solve for an input value that produces a target output (graph backend only).

    A state return outside graph scope, which graph is not yet validated for, raises
    ``UnsupportedReturnError`` before computing unless ``allow_unvalidated=True``.

    In 2026, the provisional federal estimate covers all statuses, alone
    or with AK, FL, NV, SD, TN, TX, WA or WY. Vary one federal dollar
    argument while holding other arguments fixed. Select total_tax or a
    determined federal dollar output or bracket. State fields, effective
    rates, raw nodes and structured facts are unavailable. Search whole
    cents from $0 through $2,097,152 within component bounds. Try the
    supplied value first, then sample endpoints and powers of two from
    $1,024 and bisect the first sampled crossing. If none appears,
    refine both sides of nearby sampled peaks and troughs. Credits can make tax
    fall. For flat outputs in all graph years, the solver searches for the
    lower edge on the branch it found. Other branches may start lower. A missed
    crossing does not rule out other solutions. Refused probes have no sign.
    Search each admissible side separately, within 128 evaluations
    including replay. A fixed refusal stops immediately. If the search
    fails, the first refusal keeps its code, axis and income. Inspect
    refusals in the detailed result for skipped trials. Replay the public output
    and compare its decimal value within SOLVE_TOLERANCE.
    Use on_step="closer" for the nearer result (lower income on ties).
    Below $100,000 of taxable income the Tax Table often skips targets.
    The default raises bracket_exhausted with both neighbours.
    A plain success emits ProvisionalSolveWarning for draft IRS guidance.
    Pass with_assumptions=True in 2026 for ProvisionalSolveResult with
    assumptions, step_assumptions, search_range and sampled inputs instead.

    The remaining details apply to 2024 and 2025.

    On a natural amount (``w2_income``, ``self_employment_income``, dividends,
    interest, gains and the other dollar inputs) the solve is exact. It
    checks the input's value in this call, then a candidate proposed by the
    float solver (capped; an untrusted proposer whose candidate is accepted
    only by the exact check), and otherwise searches outward from the input's
    value, never below zero, for two inputs whose exact outputs straddle the
    target and bisects between them. ``collectibles_gain`` and
    ``unrecaptured_section_1250_gain`` are searched only up to
    ``long_term_capital_gains`` less the other part (and held at 0 beside a
    short-term loss), and ``long_term_capital_gains`` only down to their sum,
    so every trial is a return the input model accepts. It returns an input whose exact output
    is within ``tenforty.SOLVE_TOLERANCE`` of the target, inclusively; which of
    several such inputs is not promised. The target is read
    as the shortest decimal that round-trips its float. Every returned input is
    replayed through public evaluation first. On a stepped output (Tax Table
    rows, whole-dollar state rounding) any input on the target's step may be
    returned. The tolerance bounds the exact output: at large magnitudes the
    float the result reports can differ from the float target by more.

    ``target_tax`` is in the units ``evaluate_return`` reports for ``output``:
    ``federal_tax_bracket`` and ``state_tax_bracket`` are percentages (24.0,
    not 0.24). An output that is not a fixed multiple of a sum of lines (the
    effective tax rates, ``federal_income_tax``) raises ``GraphInputError``
    with code ``invalid_config``. A dollar input the return has no line for
    raises ``GraphInputError`` with code ``invalid_axis``, as does a count.

    Raises ``GraphSolverError`` with ``stage`` ``"solve"`` when no input is
    accepted: ``code`` ``no_bracket`` when the outward probes found no input on
    the other side of the target, ``bracket_exhausted`` when two adjacent float
    inputs straddle the target and neither is within tolerance (the message
    and ``details["neighbours"]`` give both inputs and their outputs, as
    floats up to 2**53 - 1 and decimal strings beyond, as all error details
    do; it is evidence about that interval only, e.g. a target between two
    Tax Table rows), or ``iteration_limit``. A replay that
    disagrees raises ``replay_mismatch`` at stage ``"replay"``. A candidate the
    public path would refuse (a state fact it needs, a failed consistency
    check) raises that refusal.

    ``on_step="closer"`` returns a ``SolveResult`` instead of a float: the
    input as ``value``, the output there as ``output_value``, and the miss as
    ``residual`` (output minus target) and ``hit``. Where ``"raise"`` (the
    default) would raise ``bracket_exhausted``, it returns the one of the two
    adjacent inputs whose exact output is closer to the target, the lower
    input on a tie, with ``hit=False`` and both ends in ``step``. The chosen
    end is re-evaluated exactly and replayed publicly before it is returned. That is the
    closer end of the step the solve found, not a proven nearest reachable
    value: another input elsewhere can come closer. Every other failure still
    raises, ``no_bracket`` included. The float solver has no step to report,
    so it refuses ``on_step="closer"`` with ``invalid_config``.

    On an Ohio or Virginia return the solve does not need ``eitc_eligible``:
    it counts an undetermined federal earned income credit as 0, as
    evaluation does, and then checks that the exact output at the input it
    returns (or the two inputs it reports) is the same with every value of the facts
    (not eligible; eligible with 0 to 3 children). Where it is not, it raises
    ``UnsupportedInputError`` asking for them.

    On a Married/Joint return in a state whose form declares a joint
    ownership rule (MS, VA), a state-dependent output raises
    ``planning_needs_owner``; a federal-only output solves exactly, and the
    form's consistency rules decide each candidate: VA solves; MS's joint AGI
    facts are held fixed, and if the solve reaches an income at which they no
    longer satisfy Mississippi's consistency rule, it raises
    ``UnsupportedInputError`` with code ``invariant_failed`` (pass
    ``state=None`` to solve a federal-only output).

    A line alias or raw graph node as ``for_input``, and a state with no
    manifest declaration (``allow_unvalidated``), use the float solver, whose
    ``code`` on failure is ``iteration_limit`` or ``no_progress``.
    """
    if with_assumptions is not False:
        raise TypeError("with_assumptions for income solving requires year=2026")

    if for_input in _DISCRETE_INPUTS:
        raise GraphInputError(
            f"{for_input} is discrete and cannot be solved continuously",
            code="discrete_axis",
            stage="prepare",
            details={"input": for_input},
        )
    warn_legacy_itemized([itemized_deductions])
    arguments = dict(
        year=year,
        state=state,
        filing_status=filing_status,
        num_dependents=num_dependents,
        num_ctc_dependents=num_ctc_dependents,
        num_eitc_children=num_eitc_children,
        eitc_eligible=eitc_eligible,
        tax_exempt_interest=tax_exempt_interest,
        standard_or_itemized=standard_or_itemized,
        w2_income=w2_income,
        taxable_interest=taxable_interest,
        qualified_dividends=qualified_dividends,
        ordinary_dividends=ordinary_dividends,
        short_term_capital_gains=short_term_capital_gains,
        long_term_capital_gains=long_term_capital_gains,
        self_employment_income=self_employment_income,
        qbi_w2_wages=qbi_w2_wages,
        qbi_ubia=qbi_ubia,
        qbi_is_sstb=qbi_is_sstb,
        rental_income=rental_income,
        schedule_1_income=schedule_1_income,
        itemized_deductions=itemized_deductions,
        state_adjustment=state_adjustment,
        incentive_stock_option_gains=incentive_stock_option_gains,
        state_and_local_taxes=state_and_local_taxes,
        qualified_tips=qualified_tips,
        qualified_overtime=qualified_overtime,
        vehicle_loan_interest=vehicle_loan_interest,
        filer_65_or_older=filer_65_or_older,
        spouse_65_or_older=spouse_65_or_older,
        filer_blind=filer_blind,
        spouse_blind=spouse_blind,
        filer_self_employment_income=filer_self_employment_income,
        spouse_self_employment_income=spouse_self_employment_income,
        filer_social_security_wages=filer_social_security_wages,
        spouse_social_security_wages=spouse_social_security_wages,
        collectibles_gain=collectibles_gain,
        unrecaptured_section_1250_gain=unrecaptured_section_1250_gain,
        filer_claimable_as_dependent=filer_claimable_as_dependent,
        spouse_claimable_as_dependent=spouse_claimable_as_dependent,
        social_security_benefits=social_security_benefits,
        ira_distributions=ira_distributions,
        taxable_ira_distributions=taxable_ira_distributions,
        pensions=pensions,
        taxable_pensions=taxable_pensions,
        unemployment_compensation=unemployment_compensation,
        apart_last_six_months=apart_last_six_months,
        separation_agreement_or_decree=separation_agreement_or_decree,
        separate_homes_at_year_end=separate_homes_at_year_end,
        lived_with_spouse=lived_with_spouse,
        federal_itemized=federal_itemized,
    )

    from .backends import require_available

    def rebuild(value: float) -> TaxReturnInput:
        candidate = TaxReturnInput(**(arguments | {for_input: value}))
        _graph_facts(candidate, state_facts, allow_unvalidated)
        return candidate

    refuse_aggregate_with_owner_split(arguments)
    tax_input = TaxReturnInput(**arguments)
    _graph_facts(tax_input, state_facts, allow_unvalidated)
    backend = require_available("graph")
    _require_form_8995_at(tax_input)

    _require_differentiable(tax_input, for_input)
    result = backend.solve(
        tax_input,
        output=output,
        target=target_tax,
        var=for_input,
        allow_unvalidated=True,
        rebuild=rebuild,
        original_ordinary=float(ordinary_dividends),
        on_step=on_step,
    )
    if result is None:
        raise RuntimeError("Graph backend is not available")
    _require_form_8995_at(
        rebuild(result.value if isinstance(result, SolveResult) else result)
    )
    return result
