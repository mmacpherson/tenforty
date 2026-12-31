"""Collect independent return problems using the public evaluator and its rules."""

import inspect
from dataclasses import dataclass

from pydantic import ValidationError

from . import state_facts
from .core import evaluate_return
from .guidance import input_name, next_call, public_text
from .models import (
    RETIREMENT_DISTRIBUTION_PAIRS,
    Assumption,
    BackendUnavailableError,
    OTSError,
    OTSParseError,
    TaxReturnInput,
    require_released_amounts,
    validate_on_error,
)
from .routing import select_backend

_SIGNATURE = inspect.signature(evaluate_return)
_INPUT_ERRORS = (
    ValueError,
    TypeError,
    BackendUnavailableError,
    OTSError,
    OTSParseError,
    OverflowError,
)


@dataclass(frozen=True)
class Problem:
    """One issue and a next step for the caller."""

    code: str
    input: str
    message: str
    how_to_fix: str

    @property
    def affected_total(self) -> str:
        """Which calculation is blocked."""
        return "state_total_tax" if self.input.startswith("state") else "total_tax"


@dataclass(frozen=True)
class CheckResult:
    """Review problems before relying on an estimate. Fixes can reveal more problems."""

    ok: bool
    problems: tuple[Problem, ...]
    assumptions: tuple[Assumption, ...]

    @property
    def blockers(self) -> tuple[Problem, ...]:
        """Problems preventing computation."""
        return self.problems

    @property
    def omissions(self) -> tuple[Assumption, ...]:
        """Known omissions, including those clear before computation."""
        return tuple(a for a in self.assumptions if a.is_omission)

    @property
    def other_assumptions(self) -> tuple[Assumption, ...]:
        """Conventions apart from the material omissions."""
        return tuple(a for a in self.assumptions if not a.is_omission)

    def __str__(self):
        """Summarize what to resolve before using an estimate."""
        from .briefing import section

        return "\n".join(
            [
                f"Input check · ok={self.ok} (computable only). {self.guidance}",
                section("Blockers", self.blockers),
                section("Material omissions", self.omissions)
                if self.ok or self.omissions
                else "Material omissions pending computation",
                section("Assumptions", self.other_assumptions)
                if self.ok
                else "Assumptions pending computation",
            ]
        )

    @property
    def guidance(self) -> str:
        """Tell callers what remains to check."""
        if self.ok:
            return "Review the omissions and assumptions before using the estimate."
        return "Fix the listed problems and check again. An answer can reveal more requirements."


class _Review:
    def __init__(self, values):
        self.values = values
        self.problems = {}
        self.known = []
        self.next = next_call(values["year"], values["state"])

    def add(self, code, key, message, fix=None):
        message = public_text(message)
        if not fix:
            if key.startswith("state_facts.") and key.count(".") == 2:
                _, state, field = key.split(".", 2)
                fix = f"Supply state_facts=tf.state_facts.{state}({field}=...)."
            elif code == "state_year_unavailable":
                fix = (
                    "Check available states. Keep the requested year and jurisdiction."
                )
            elif code == "federal_pending_guidance":
                fix = "Wait for final instructions before estimating this return."
            elif code == "federal_out_of_scope":
                fix = "No supported way to model this return. Do not recode inputs to imitate it."
            elif key in _SIGNATURE.parameters:
                fix = f"Check {key} against the return."
            else:
                fix = "Check the supported inputs and coverage."
        name = "state" if code == "state_year_unavailable" else key
        self.problems.setdefault(
            key, Problem(code, name, message, f"{fix} See {self.next}")
        )

    def report(self, error, field=None):
        if isinstance(error, ValidationError):
            for item in error.errors():
                loc = item["loc"]
                msg = item["msg"]
                key = str(loc[0]) if loc else input_name(msg, _SIGNATURE.parameters)
                self.add(item["type"], key, msg)
            return
        msg = str(error).split(" Next: tf.guide(")[0]
        code = getattr(error, "code", None) or "invalid_input"
        key = (
            getattr(error, "identifier", None)
            or field
            or input_name(msg, _SIGNATURE.parameters)
        )
        for name in (getattr(error, "details", None) or {}).get("missing", ()) or (
            key,
        ):
            self.add(code, name, msg)

    def attempt(self, fn, *args, field=None, **kwargs):
        try:
            return fn(*args, **kwargs)
        except _INPUT_ERRORS as error:
            self.report(error, field)
            return None

    def collect(self):
        """Run independent checks even if a different group failed validation."""
        v = self.values
        self.attempt(validate_on_error, v["on_error"], field="on_error")
        route = self.attempt(
            select_backend,
            v["backend"],
            v["year"],
            v["state"],
            allow_unvalidated=v["allow_unvalidated"],
            field="backend",
        )
        models = self.attempt(
            state_facts.normalize, v["state_facts"], field="state_facts"
        )
        common = {"year": v["year"], "filing_status": v["filing_status"]}
        if v["state"] is not None:
            common["state"] = v["state"]
        base = self.attempt(TaxReturnInput, **common)
        data = {
            k: x
            for k, x in v.items()
            if k in TaxReturnInput.model_fields and x is not None
        }
        if base and base.year.value == 2026:
            self.projection(base)
        row = self.attempt(TaxReturnInput, **data)
        if base is None:
            return
        year = base.year.value
        self.known_omissions(base, data, route, models)
        if row is None:
            for group in (
                *RETIREMENT_DISTRIBUTION_PAIRS,
                ("lived_with_spouse", "social_security_benefits"),
                ("itemized_deductions", "federal_itemized"),
                (
                    "num_dependents",
                    "num_ctc_dependents",
                    "filer_claimable_as_dependent",
                    "spouse_claimable_as_dependent",
                ),
                (
                    "long_term_capital_gains",
                    "collectibles_gain",
                    "unrecaptured_section_1250_gain",
                ),
                (
                    "self_employment_income",
                    "filer_self_employment_income",
                    "spouse_self_employment_income",
                    "w2_income",
                    "filer_social_security_wages",
                    "spouse_social_security_wages",
                ),
                ("spouse_65_or_older", "spouse_blind"),
                ("w2_income", "qualified_tips", "qualified_overtime"),
            ):
                if not any(k in data for k in group):
                    continue
                part = self.attempt(
                    TaxReturnInput, **common, **{k: data[k] for k in group if k in data}
                )
                if part and year in (2024, 2025, 2026):
                    self.household(part)
        elif year in (2024, 2025, 2026):
            self.household(row)
        if route is None or models is None:
            return
        context = state_facts.fact_row(base.year, base.state, base.filing_status, route)
        for code, model in models.items():
            for key, value in model.supplied().items():
                single = {code: type(model)(**{key: value})}
                self.attempt(
                    state_facts.check_projection,
                    single,
                    [context],
                    field=f"state_facts.{code}.{key}",
                )
                if route == "graph" and year in (2024, 2025):
                    self.attempt(
                        state_facts.check_capability,
                        single,
                        [context],
                        state_facts.wired_fact_lowerings(),
                        field=f"state_facts.{code}.{key}",
                    )
        if route == "graph" and year in (2024, 2025):
            self.state_checks(row, base, context, models)

    def known_omissions(self, base, values, route, models):
        """Check independent facts without completing an invalid return."""
        from .return_notices import household_notices

        def valid_group(*names):
            try:
                return TaxReturnInput(
                    year=base.year,
                    filing_status=base.filing_status,
                    **{name: values[name] for name in names if name in values},
                )
            except ValidationError:
                return None

        year = base.year.value
        if year not in (2024, 2025, 2026):
            return
        # These notices depend only on the supplied inputs, never on tax lines.
        for group in (
            ("num_dependents", "w2_income"),
            (
                "num_dependents",
                "self_employment_income",
                "filer_self_employment_income",
                "spouse_self_employment_income",
            ),
            ("rental_income",),
            ("schedule_1_income",),
        ):
            part = valid_group(*group)
            if part:
                for note in household_notices(
                    year, base.filing_status.value, vars(part), None
                ):
                    if note.is_omission and note not in self.known:
                        self.known.append(note)
        if route != "graph" or year == 2026 or not base.state or models is None:
            return
        state = base.state.value
        if state in state_facts._STATE_RETIREMENT_REFUSALS:
            return
        context = state_facts.fact_row(base.year, base.state, base.filing_status, route)
        supplied = state_facts.active_facts(models.get(state), context)
        amounts = {}
        for gross, taxable in RETIREMENT_DISTRIBUTION_PAIRS:
            pair = valid_group(gross, taxable)
            if pair and getattr(pair, taxable) is not None:
                amounts.update(
                    {gross: getattr(pair, gross), taxable: getattr(pair, taxable)}
                )
        if amounts:
            note = state_facts.state_retirement_income_assumption(
                context, amounts, supplied
            )
            if note and note.is_omission:
                self.known.append(note)

    def projection(self, base):
        """Collect the 2026 questions whose triggers need no calculated lines."""
        from .federal.refusals import REFUSALS

        v = self.values
        for key in ("dependent_exemptions", "state_adjustment"):
            if isinstance(v[key], (int, float)) and v[key]:
                self.add(
                    "federal_out_of_scope"
                    if key == "dependent_exemptions"
                    else "unsupported_input",
                    key,
                    f"{key} is unavailable on a 2026 estimate.",
                )
        if base.filing_status.value == "Married/Sep":
            for key in ("qualified_tips", "qualified_overtime"):
                if isinstance(v[key], (int, float)) and v[key] > 0:
                    self.add(*REFUSALS[key])
        for gross, taxable in RETIREMENT_DISTRIBUTION_PAIRS:
            if (
                isinstance(v[gross], (int, float))
                and v[gross] > 0
                and v[taxable] is None
            ):
                self.add(*REFUSALS[taxable])

    def household(self, row):
        from .backends import graph

        for fn in (
            graph._require_retirement_facts,
            graph._require_self_employment_split,
        ):
            self.attempt(fn, row, None)
        if row.year.value in (2024, 2025):
            self.attempt(require_released_amounts, row)
            self.attempt(graph._require_eic_facts, row)

    def state_checks(self, row, base, context, models):
        from .backends import graph
        from .form_manifest import jurisdiction_form

        form = jurisdiction_form(context.year, context.state)
        if not form:
            return
        facts = state_facts.active_facts(models.get(context.state), context)
        if row:
            row._state_facts = facts
            self.attempt(graph._require_state_retirement_inputs, row, None)
            for state, year, name, value in graph.unsupported_inputs([row]):
                self.attempt(
                    graph._raise_unsupported, [(name, value)], state, year, field=name
                )
        for fact in form["facts"]:
            if fact["kind"] != "state" or facts.get(fact["field"]) is not None:
                continue
            path = f"state_facts.{context.state}.{fact['field']}"
            if state_facts._status_absence(fact, context.status) == "required":
                self.add("required_fact", path, fact["description"])
            if not fact.get("required_when"):
                continue
            # Test each trigger separately, without filling in any missing amounts.
            for condition, key in graph._required_input_fields(
                base, fact["required_when"]
            ):
                value = getattr(row, key) if row else self.values.get(key)
                if key in self.problems:
                    continue
                if hasattr(value, "regular_tax"):
                    value = value.regular_tax or value.amt
                if isinstance(value, (int, float)) and value:
                    self.report(
                        graph._required_fact_error(
                            context.state, fact["field"], condition, key, None
                        )
                    )
            if row and any("line" in c for c in fact["required_when"]):
                self.attempt(
                    graph._require_line_conditional_facts,
                    row,
                    {**form, "facts": [fact]},
                )

        if (
            row
            and form["invariants"]
            and not any(p.code == "required_fact" for p in self.problems.values())
        ):
            prepared = self.attempt(graph._input_runtime, row)
            if prepared is None:
                return
            runtime, _ = prepared
            for rule in form["invariants"]:
                if context.status in rule["statuses"]:
                    self.attempt(runtime.check_invariants, [rule["id"]])


def check(*args, **kwargs) -> CheckResult:
    """print(tf.guide(year=2025, state="OH"))
    print(tf.check(year=2025, state="OH", w2_income=60_000))
    print(tf.evaluate_return(year=2025, state="OH", w2_income=60_000))

    Use import tenforty as tf. Check the same inputs as evaluate_return, without raising for return problems.

    Read problems for codes, inputs, messages and how to fix them. Check again
    after corrections. Some requirements depend on earlier answers. A successful
    check means computable only. Read blockers, omissions and other_assumptions
    for the affected totals and next steps.
    """  # noqa: D205, D400, D415 - open help with runnable Python
    try:
        result = evaluate_return(*args, **kwargs)
    except _INPUT_ERRORS as error:
        known = {k: x for k, x in kwargs.items() if k in _SIGNATURE.parameters}
        try:
            bound = _SIGNATURE.bind(*args, **known)
        except TypeError:
            return CheckResult(
                False,
                (
                    Problem(
                        "invalid_arguments",
                        "arguments",
                        str(error),
                        f"Check help(tf.evaluate_return). See {error.next_call}",
                    ),
                ),
                (),
            )
        bound.apply_defaults()
        review = _Review(bound.arguments)
        for k in kwargs:
            if k in known:
                continue
            review.add(
                "unknown_argument",
                k,
                f"Unknown argument {k!r}.",
                f"Remove {k} or correct its spelling.",
            )
        if len(known) == len(kwargs):
            review.report(error)
        else:
            review.attempt(evaluate_return, *args, **known)
        review.collect()
        return CheckResult(False, tuple(review.problems.values()), tuple(review.known))
    if result.assumptions is None:
        bound = _SIGNATURE.bind(*args, **kwargs)
        bound.apply_defaults()
        hint = next_call(bound.arguments["year"], bound.arguments["state"])
        return CheckResult(
            False,
            (
                Problem(
                    "ots_process_error",
                    "backend",
                    "OpenTaxSolver could not compute the return.",
                    f"Use on_error='raise' for details. See {hint}",
                ),
            ),
            (),
        )
    return CheckResult(True, (), result.assumptions)


check.__signature__ = _SIGNATURE.replace(return_annotation=CheckResult)
