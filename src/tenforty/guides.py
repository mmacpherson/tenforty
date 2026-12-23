"""Offline preparation guides for people and their assistants."""

from dataclasses import dataclass

from . import state_facts
from .models import OTSFilingStatus
from .routing import select_backend

_GUIDE_TITLES = {None: "Federal", "IN": "Indiana"}


@dataclass(frozen=True)
class Question:
    """A question to ask and the inputs its answers inform."""

    inputs: tuple[str, ...]
    prompt: str


@dataclass(frozen=True)
class TaxGuide:
    """A preparation checklist. State inputs are fields of that state's facts model.

    Required, conditional and optional classify the inputs in the checklist,
    which covers common situations rather than every evaluate_return argument.
    The assumptions are things to check before computing. Read the result's
    assumptions for the particular return.
    """

    year: int
    state: str | None
    summary: str
    questions: tuple[Question, ...]
    required_inputs: tuple[str, ...]
    conditional_inputs: tuple[str, ...]
    optional_inputs: tuple[str, ...]
    assumptions: tuple[str, ...]
    limitations: tuple[str, ...]
    example: str
    sources: tuple[tuple[str, str], ...]

    def __str__(self) -> str:
        """Render this checklist as Markdown."""
        place = _GUIDE_TITLES[self.state]
        lines = [
            f"# {place} income tax for {self.year}",
            "",
            self.summary,
            "",
            "## What to ask",
            "",
            (
                "Ask only for facts the estimate needs. Leave out names and identifying numbers. "
                "Check missing facts before using a default."
            ),
            "",
        ]
        for question in self.questions:
            fields = ", ".join(f"`{name}`" for name in question.inputs)
            lines.append(f"- {question.prompt} ({fields})")
        for heading, items in (
            ("Defaults to check", self.assumptions),
            ("What the estimate covers", self.limitations),
        ):
            lines.extend(["", f"## {heading}", ""])
            lines.extend(f"- {item}" for item in items)
        lines.extend(
            [
                "",
                "## Try a sample return",
                "",
                "```python",
                self.example,
                "```",
                "",
                "## Official sources",
                "",
            ]
        )
        lines.extend(f"- [{label}]({url})" for label, url in self.sources)
        return "\n".join(lines)


def _example(year: int, state: str | None) -> str:
    extra = ""
    if state:
        extra = """
    state="IN",
    state_facts=tf.state_facts.IN(county_code=49),  # Marion County"""
    field = "state_total_tax" if state else "federal_total_tax"
    return f"""import tenforty as tf

result = tf.evaluate_return(
    year={year},{extra}
    filing_status="Single",
    w2_income=60_000,
)
print(result.{field})
for note in result.assumptions:
    print(note.text)"""


def _federal(year: int) -> TaxGuide:
    statuses = ", ".join(f"`{s.value}`" for s in OTSFilingStatus)
    questions = (
        Question(("filing_status",), f"How are you filing? Choose from {statuses}."),
        Question(
            ("filer_65_or_older", "spouse_65_or_older"), "Who qualifies as 65 or older?"
        ),
        Question(
            ("num_dependents", "num_ctc_dependents"),
            "How many dependents? How many qualify for the child tax credit? Give both counts, even if zero.",
        ),
        Question(
            ("eitc_eligible", "num_eitc_children"),
            "Have you checked earned income credit eligibility and the separate qualifying child count?",
        ),
        Question(("w2_income",), "What wages appear in W-2 box 1?"),
        Question(
            ("taxable_interest", "tax_exempt_interest"),
            "How much interest was taxable or tax-exempt?",
        ),
        Question(
            ("ordinary_dividends", "qualified_dividends"),
            "What are the totals in 1099-DIV boxes 1a and 1b? Box 1a already includes 1b.",
        ),
        Question(
            ("short_term_capital_gains", "long_term_capital_gains"),
            "What were your net gains or losses by holding period? Use gains after basis and costs, never sale proceeds.",
        ),
        Question(
            ("self_employment_income", "rental_income", "schedule_1_income"),
            "Any net business, rental or other Schedule 1 income? Count each amount once.",
        ),
        Question(
            ("standard_or_itemized", "federal_itemized", "state_and_local_taxes"),
            "Itemizing? Prepare allowable non-tax deductions for regular tax and AMT with `tf.FederalItemized(regular_tax=..., amt=...)`. Enter state and local taxes separately.",
        ),
    )
    if year == 2025:
        questions += (
            Question(
                ("qualified_tips", "qualified_overtime", "vehicle_loan_interest"),
                "Any qualifying tips or overtime premium already in wages, or qualifying vehicle loan interest? Check Schedule 1-A.",
            ),
        )
    return TaxGuide(
        year,
        None,
        "Start here for a federal estimate. Add a state guide for local questions.",
        questions,
        (),
        (),
        tuple(name for q in questions for name in q.inputs),
        assumptions=(
            "Filing status defaults to Single. Omitted income amounts generally count as zero.",
            (
                'The default `standard_or_itemized="Auto"` takes the larger deduction. '
                'If you file separately and your spouse itemizes federally, pass `standard_or_itemized="Itemized"`.'
            ),
            "Omitting the child tax credit count treats every dependent as qualifying.",
            "With eligibility unknown, the earned income credit can be undetermined. Check for `None`.",
        ),
        limitations=(
            "`federal_total_tax` estimates Form 1040 line 24, including modeled self-employment, net investment income and Additional Medicare taxes. Ordinary employee payroll taxes are excluded.",
            "Withholding, payments and refundable credits affect your balance. This estimate cannot tell you your refund.",
        ),
        example=_example(year, None),
        sources=(
            (
                "Form 1040, line 24",
                f"https://www.irs.gov/pub/irs-prior/f1040--{year}.pdf",
            ),
            (
                "Form 1040 instructions",
                f"https://www.irs.gov/pub/irs-prior/i1040gi--{year}.pdf",
            ),
        ),
    )


def _indiana(year: int) -> TaxGuide:
    facts = {f.name: f for f in state_facts.available("IN", year)}
    required = tuple(f.name for f in facts.values() if "graph" in f.required_by)
    conditional = tuple(
        f.name
        for f in facts.values()
        if any(c.engine == "graph" for c in f.required_when)
    )
    form = {2024: 16344, 2025: 16914}[year]
    return TaxGuide(
        year,
        "IN",
        f"For full-year residents. Start with `tf.guide(year={year})` for federal inputs. "
        "Pass these additional facts together in `tf.state_facts.IN(...)`.",
        questions=(
            Question(
                ("county_code",),
                f"Where did the primary filer live on January 1, {year}? Use that county's CT-40 code (1 to 92). Every return needs it.",
            ),
            Question(
                (
                    "additional_exemption_children",
                    "first_time_additional_exemption_children",
                ),
                "With dependents, how many children qualify for the additional exemption? How many for the first time? Give both counts, including zero.",
            ),
            Question(
                ("taxable_exempt_interest",),
                "If `tax_exempt_interest` is nonzero, how much does Indiana tax? Check Schedule 1 line 3.",
            ),
            Question(
                ("taxable_other_income",),
                "If `schedule_1_income` is nonzero, how much does Indiana tax after Schedule 2 deductions?",
            ),
            Question(
                ("rent_paid", "property_tax_paid"),
                "Did you rent or own your principal home? Check eligible payments on Schedule 2 lines 1 and 2. If you did both, enter both amounts.",
            ),
        ),
        required_inputs=required,
        conditional_inputs=conditional,
        optional_inputs=tuple(n for n in facts if n not in required + conditional),
        assumptions=(
            "Missing housing payments give no deduction. Supplying either payment clears the reminder for both.",
            "For required amounts, enter zero only if you know the answer is zero.",
        ),
        limitations=(
            "`state_total_tax` adds state and county tax on IT-40 lines 8 and 9 before credits.",
            "The estimate uses one county. It cannot handle spouses living in different counties on January 1.",
        ),
        example=_example(year, "IN"),
        sources=(
            ("IT-40", f"https://forms.in.gov/Download.aspx?id={form}"),
            ("CT-40 county codes", facts["county_code"].source),
            ("IT-40 instructions", facts["additional_exemption_children"].source),
            ("Schedule 1", facts["taxable_exempt_interest"].source),
            ("Schedule 2", facts["rent_paid"].source),
        ),
    )


def guide(*, year: int, state: str | None = None) -> TaxGuide:
    """Print or inspect a federal or Indiana checklist for 2024 or 2025 offline.

    Use print(guide(year=2025, state="IN")) for Markdown. A missing guide
    raises ValueError for a supported return. An unsupported return raises
    UnsupportedReturnError, as in evaluate_return.
    """
    if type(year) is not int or (
        state is not None and (not isinstance(state, str) or not state)
    ):
        raise ValueError("Pass an integer year and a state code or None.")
    select_backend("auto", year, state)
    if year not in (2024, 2025) or state not in _GUIDE_TITLES:
        raise ValueError(
            "Guides cover federal (state=None) and Indiana (state='IN') for 2024 and 2025."
        )
    return _federal(year) if state is None else _indiana(year)
