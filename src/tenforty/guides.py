"""Offline preparation guides for people and their assistants."""

import re
from dataclasses import dataclass

from . import state_facts
from .briefing import CARE_CREDIT, NY_PENSION, STATE_NOTICES
from .graph_scope import graph_state_in_scope
from .guidance import public_text
from .models import (
    STATE_TO_FORM,
    InterpretedTaxReturn,
    OTSDeductionType,
    OTSErrorPolicy,
    OTSFilingStatus,
    OTSState,
    TaxReturnInput,
)
from .routing import GRAPH_YEARS, OTS_YEARS, graph_covers, ots_serves, select_backend

COVERAGE_URL = "https://github.com/mmacpherson/tenforty/blob/main/docs/coverage.md"

_GUIDE_TITLES = {None: "Federal", "IN": "Indiana"}
_GUIDE_YEARS: tuple[int, ...] = (2024, 2025)


# CT-40 county charts, page 2 of https://forms.in.gov/Download.aspx?id=16337
# (2024) and https://forms.in.gov/Download.aspx?id=16902 (2025).
_IN_COUNTY_CODES = (
    ("Adams", 1),
    ("Allen", 2),
    ("Bartholomew", 3),
    ("Benton", 4),
    ("Blackford", 5),
    ("Boone", 6),
    ("Brown", 7),
    ("Carroll", 8),
    ("Cass", 9),
    ("Clark", 10),
    ("Clay", 11),
    ("Clinton", 12),
    ("Crawford", 13),
    ("Daviess", 14),
    ("Dearborn", 15),
    ("Decatur", 16),
    ("DeKalb", 17),
    ("Delaware", 18),
    ("Dubois", 19),
    ("Elkhart", 20),
    ("Fayette", 21),
    ("Floyd", 22),
    ("Fountain", 23),
    ("Franklin", 24),
    ("Fulton", 25),
    ("Gibson", 26),
    ("Grant", 27),
    ("Greene", 28),
    ("Hamilton", 29),
    ("Hancock", 30),
    ("Harrison", 31),
    ("Hendricks", 32),
    ("Henry", 33),
    ("Howard", 34),
    ("Huntington", 35),
    ("Jackson", 36),
    ("Jasper", 37),
    ("Jay", 38),
    ("Jefferson", 39),
    ("Jennings", 40),
    ("Johnson", 41),
    ("Knox", 42),
    ("Kosciusko", 43),
    ("LaGrange", 44),
    ("Lake", 45),
    ("LaPorte", 46),
    ("Lawrence", 47),
    ("Madison", 48),
    ("Marion", 49),
    ("Marshall", 50),
    ("Martin", 51),
    ("Miami", 52),
    ("Monroe", 53),
    ("Montgomery", 54),
    ("Morgan", 55),
    ("Newton", 56),
    ("Noble", 57),
    ("Ohio", 58),
    ("Orange", 59),
    ("Owen", 60),
    ("Parke", 61),
    ("Perry", 62),
    ("Pike", 63),
    ("Porter", 64),
    ("Posey", 65),
    ("Pulaski", 66),
    ("Putnam", 67),
    ("Randolph", 68),
    ("Ripley", 69),
    ("Rush", 70),
    ("St. Joseph", 71),
    ("Scott", 72),
    ("Shelby", 73),
    ("Spencer", 74),
    ("Starke", 75),
    ("Steuben", 76),
    ("Sullivan", 77),
    ("Switzerland", 78),
    ("Tippecanoe", 79),
    ("Tipton", 80),
    ("Union", 81),
    ("Vanderburgh", 82),
    ("Vermillion", 83),
    ("Vigo", 84),
    ("Wabash", 85),
    ("Warren", 86),
    ("Warrick", 87),
    ("Washington", 88),
    ("Wayne", 89),
    ("Wells", 90),
    ("White", 91),
    ("Whitley", 92),
)


@dataclass(frozen=True)
class Question:
    """A question to ask and the inputs its answers inform. A scope question informs none."""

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

    county_codes: tuple[tuple[str, int], ...] = ()
    omissions: tuple[str, ...] = ()
    refusal_codes: tuple[str, ...] = ()

    def county_code(self, name: str) -> int:
        """Look up a county by name, with or without the County suffix."""
        if not self.county_codes:
            raise ValueError("This guide has no county codes.")
        key = name.strip().casefold().removesuffix(" county").strip()
        aliases = {
            "st joseph": "st. joseph",
            "saint joseph": "st. joseph",
            "la porte": "laporte",
            "de kalb": "dekalb",
            "la grange": "lagrange",
        }
        key = aliases.get(key, key)
        for county, code in self.county_codes:
            if county.casefold() == key:
                return code
        raise ValueError(f"Unknown county {name!r} for {self.state} in {self.year}.")

    def field(self, name: str) -> str:
        """Show the complete question and sources. Prefix federal. to disambiguate."""
        if name.startswith("federal."):
            return guide(self.year).field(name.removeprefix("federal."))
        name = name.removeprefix(f"state_facts.{self.state}.")
        matches = [q.prompt for q in self.questions if name in q.inputs]
        if not matches and self.state:
            return guide(self.year).field(name)
        if self.state is None or self.year == 2026:
            field = TaxReturnInput.model_fields.get(name)
            if name in ("federal_tax_bracket", "state_tax_bracket"):
                field = InterpretedTaxReturn.model_fields[name]
            if field and field.description and field.description not in matches:
                matches.append(_online_paths(public_text(field.description)))
        if not matches:
            raise ValueError(
                f"Unknown field {name!r}. See tf.guide({self.year}).full()"
            )
        return "\n".join(
            [name, *matches, *(f"{title} {url}" for title, url in self.sources)]
        )

    def __str__(self) -> str:
        """Show a first interview. Use full() before supplying unfamiliar fields."""
        year, state = self.year, self.state
        args = f"year={year}" + (f', state="{state}"' if state else "")
        guide_args = args
        engine = "graph" if year in GRAPH_YEARS else "ots"
        lines = [
            f"{year} federal"
            + (f" + {state}" if state else "")
            + " income tax · full-year residents"
        ]
        if year == 2026:
            lines.append(self.summary)
        elif state and year in GRAPH_YEARS and not graph_state_in_scope(state, year):
            lines.append(
                "Unvalidated. Figures may be wrong. Opt in only if you accept that risk."
            )
            args += ', backend="graph", allow_unvalidated=True'
        lines.extend(
            [
                f"filing_status — {_choices(OTSFilingStatus)}",
                f"standard_or_itemized — {_choices(OTSDeductionType)}",
                f'backend — "auto" or "{engine}". on_error — {_choices(OTSErrorPolicy)}. Batch modes — cross, zip.',
            ]
        )
        if year in GRAPH_YEARS:
            lines.extend(
                [
                    "Report gross and taxable retirement amounts separately (taxable_pensions, taxable_ira_distributions), including zero. Married/Sep with benefits needs lived_with_spouse.",
                    "Joint self-employment and wages — both filer_social_security_wages and spouse_social_security_wages are required, even if one is zero. For split rates set wrt to filer_self_employment_income or spouse_self_employment_income.",
                    "High business income may require qbi_is_sstb. For credits check num_dependents, num_ctc_dependents, eitc_eligible and num_eitc_children. Separate parents may need separation facts.",
                ]
            )
            if year >= 2025:
                lines.append(
                    "Age flags apply the senior deduction automatically when eligible."
                )
        if state and year != 2026:
            lines.extend(self._state_interview())
        if year in GRAPH_YEARS:
            lines.append("For the rate on the next dollar use marginal_rate().")
        lines.append("What this leaves out")
        lines.append(
            CARE_CREDIT
            if state or year == 2026
            else "Withholding, refunds and balances due. " + CARE_CREDIT
        )
        if year == 2026:
            lines.append(
                "Tax table steps may skip a target. Try on_step='closer' when solving."
            )
            lines.extend(line for line in self.omissions if line != CARE_CREDIT)
        elif state:
            lines.extend(self.omissions)
        lines.append(
            f"Print tf.check({args}, **inputs) before using a total. ok means computable only."
        )
        lines.append(
            f"Use g = tf.guide({guide_args}), then print(g.field('filing_status')) or print(g.full()) for all warnings and sources."
        )
        return "\n".join(lines)

    def _state_interview(self):
        facts = state_facts.available(self.state, self.year)
        if facts:
            yield f"Supply state_facts=tf.state_facts.{self.state}(...). Check g.field(name) before entering an amount."
            for f in facts:
                if f.required_by:
                    statuses = f.required_statuses or f.statuses
                    when = (
                        "All statuses"
                        if len(statuses) == len(OTSFilingStatus)
                        else ", ".join(statuses)
                    )
                    yield f"{when} — {f.name}"
            conditional = [
                f.name
                for f in facts
                if f.name in self.conditional_inputs and not f.required_by
            ]
            if conditional:
                yield "Depending on your inputs — " + ", ".join(conditional)
            if self.state == "CA":
                yield "incentive_stock_option_gains requires alternative_minimum_tax from Schedule P."
        if self.state == "IN" and facts:
            yield "Use the January 1 county. Stop if spouses lived in different counties."
        yield from (
            line
            for line in self.limitations
            if line.startswith(("Nonzero general inputs", "Positive amounts refused"))
        )

    def full(self) -> str:
        """Render this checklist as Markdown."""
        place = _GUIDE_TITLES.get(self.state, self.state)
        lines = [
            f"# {place} income tax for {self.year}",
            "",
            self.summary
            if self.year != 2026
            else "Every 2026 estimate is provisional.",
            "",
            "## What to ask",
            "",
            (
                "Ask a few relevant questions at a time. Leave out names and identifying numbers. "
                "Check missing facts before using a default."
            ),
            "",
        ]
        for question in self.questions:
            fields = ", ".join(f"`{name}`" for name in question.inputs)
            lines.append(
                f"- {question.prompt} ({fields})" if fields else f"- {question.prompt}"
            )
        if self.year == 2026:
            lines.extend(["", self.summary])
        if self.state is None:
            backend = "graph" if self.year in GRAPH_YEARS else "ots"
            lines.extend(
                [
                    "",
                    (
                        f'Use backend="auto" or "{backend}". Choices for on_error are {_choices(OTSErrorPolicy)}. '
                        'Batch mode accepts "cross" or "zip".'
                    ),
                ]
            )
            if self.year in GRAPH_YEARS:
                lines.append('Income solving accepts on_step="raise" or "closer".')
        if self.year in GRAPH_YEARS:
            lines.extend(["", "## Brackets and marginal rates", ""])
            results = InterpretedTaxReturn.model_fields
            lines.append(
                f"- `federal_tax_bracket` — {results['federal_tax_bracket'].description}"
            )
            if self.state and self.year in (2024, 2025):
                from .form_manifest import jurisdiction_form

                form = jurisdiction_form(self.year, self.state) or {}
                if any(
                    row["field"] == "state_tax_bracket"
                    for row in form.get("outputs", ())
                ):
                    lines.append(
                        f"- `state_tax_bracket` — {results['state_tax_bracket'].description}"
                    )
            lines.append(
                f"- `qualified_dividends` — {TaxReturnInput.model_fields['qualified_dividends'].description}"
            )
        for heading, items in (
            ("Defaults to check", self.assumptions),
            (
                "What the estimate covers",
                tuple(
                    item for item in self.limitations if item not in self.refusal_codes
                ),
            ),
            ("What this leaves out", self.omissions),
        ):
            if not items:
                continue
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
                *(["## Official sources"] if self.sources else []),
                "",
            ]
        )
        lines.extend(f"- [{label}]({url})" for label, url in self.sources)
        if self.refusal_codes:
            lines.extend(["", "## Refusal codes", ""])
            lines.extend(f"- {item}" for item in self.refusal_codes)
        return "\n".join(lines)


SE_SPLIT_YEARS = (2024, 2025)


def _joint_se_limitation(year: int) -> str:
    split = (
        "Passing each spouse's self-employment income and Social Security wages instead computes a "
        "Schedule SE for each spouse, and no such record appears. "
        if year in SE_SPLIT_YEARS
        else ""
    )
    return (
        "On a joint return given only self_employment_income, wages and self-employment income are "
        "household totals, so self-employment tax is not worked out per spouse and can be too high or too low. "
        "A joint return with at least $433.14 of self-employment income ($400 of net earnings) "
        "records federal.schedule_se.joint_one_schedule_se in result.assumptions. "
        "Below that, including a zero or negative total, no record appears, "
        "yet if one spouse's business loss offsets the other spouse's profit, "
        "self-employment tax on that profit is left out and tax can be understated. "
        + split
    )


def _example(year: int, state: str | None) -> str:
    extra = ""
    if state and year == 2026:
        extra = f'\n    state="{state}",'
    elif state:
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


def _choices(options):
    return ", ".join(f"`{option.value}`" for option in options)


_JOINT_BUSINESS = (
    "On a joint return with business income split by spouse and W-2 wages, both filer_social_security_wages "
    "and spouse_social_security_wages are required, even if one is zero. Use W-2 boxes 3 plus 7 for each spouse. "
    "For a marginal rate on that business income, set wrt to filer_self_employment_income or spouse_self_employment_income "
    "instead of the household total self_employment_income."
)


def _projection_prompt(question, fields):
    if "filing_status" in fields:
        return "Choose from " + _choices(OTSFilingStatus) + ". " + question
    if "standard_or_itemized" in fields:
        return "Choose from " + _choices(OTSDeductionType) + ". " + question
    if "filer_social_security_wages" in fields:
        return _JOINT_BUSINESS + " " + question
    return question


def _federal(year: int) -> TaxGuide:
    statuses = _choices(OTSFilingStatus)
    questions = (
        Question(
            (),
            (
                f"Was the filer a US citizen or resident alien (green card test or substantial presence test) for all of {year}? "
                "On a joint return, was the spouse too? If you and your spouse chose to be treated as US residents "
                "for the entire year (Publication 519, chapter 1), count both as residents. "
                "A nonresident spouse on a separate return, or a nonresident dependent, does not by itself put the "
                "return out of scope. "
                "If the filer, or on a joint return either spouse, was otherwise a nonresident alien or a dual-status "
                "alien, stop: tenforty computes only a resident Form 1040, not Form 1040-NR or a dual-status return. "
                "Those returns generally get no standard "
                "deduction and cannot use the joint or head of household status. For a nonresident, they tax only "
                "US-source income and certain income connected with a US trade or business, tax certain US-source income not "
                "connected with one at a flat 30% or a lower treaty rate, and can apply treaty exemptions. "
                "A resident estimate can be too high or too low. "
                "For a state estimate, was each person filing the state return a full-year resident of that state "
                "for its income tax? "
                "Part-year resident and nonresident state returns are not computed."
            ),
        ),
        Question(("filing_status",), f"How are you filing? Choose from {statuses}."),
        Question(
            ("filer_65_or_older", "spouse_65_or_older"),
            (
                "The age flags apply the senior deduction automatically where eligible. "
                if year == 2025
                else ""
            )
            + "Who qualifies as 65 or older?",
        ),
        Question(
            ("filer_blind", "spouse_blind"),
            (
                "Was the filer or spouse blind at the end of the year (no better than 20/200 in the better eye "
                "with correction, or a field of vision of 20 degrees or less)? Each yes is a box that increases "
                "the standard deduction when it is taken. On a married-filing-separately return, count the "
                "spouse's box only if the spouse had no gross income, is not filing a return, and cannot be "
                "claimed as a dependent on another person's return."
            ),
        ),
        Question(
            ("filer_claimable_as_dependent", "spouse_claimable_as_dependent"),
            (
                "Can someone claim you as a dependent, or your spouse if you file jointly? If so, the standard "
                "deduction is limited to earned income plus a small add-on (the Standard Deduction Worksheet for "
                "Dependents), and you cannot claim dependents yourself. On a joint return, answer yes only if the "
                "return is filed just to get back withheld or estimated tax."
            ),
        ),
        Question(
            ("num_dependents", "num_ctc_dependents"),
            "How many dependents? How many qualify for the child tax credit? Give both counts, even if zero.",
        ),
        Question(
            ("eitc_eligible", "num_eitc_children"),
            "Have you checked earned income credit eligibility and the separate qualifying child count?",
        ),
        Question(
            (
                "apart_last_six_months",
                "separation_agreement_or_decree",
                "separate_homes_at_year_end",
            ),
            "Married/Sep with an EIC child living with you over half the year? Did you have different main homes "
            "throughout July to December? If no, did you have a qualifying separation agreement or decree and, "
            "if so, separate households at year end? Check filing status first. A separate maintenance decree may "
            "make you unmarried for filing purposes. With eitc_eligible=True and a positive child count but no "
            "separation answers, the former zero becomes None if a credit is possible. Missouri opt-in then refuses "
            "and names the missing fact. Income too high for any credit gives zero without further questions.",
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
            "Was the sale in a taxable account or a retirement account? For taxable sales, ask for net proceeds after fees, adjusted basis, holding period and other gains or losses. Enter net gains or losses by holding period. Never enter the sale price as the gain.",
        ),
        Question(
            ("collectibles_gain", "unrecaptured_section_1250_gain"),
            (
                "Does the long-term gain include 28% rate gain (Schedule D line 18: collectibles such as art, coins, "
                "precious metals, or a collectibles fund) or unrecaptured section 1250 gain (line 19: depreciation "
                "taken on real property sold at a gain)? Enter each as the part of the long-term gain it is; "
                "it is not added again. Zero if none."
            ),
        ),
        Question(
            ("social_security_benefits", "lived_with_spouse"),
            (
                "What is the total in box 5 (net benefits) of all Forms SSA-1099 and RRB-1099? "
                "Filing separately with benefits: did you live with your spouse at any time during the year? "
                "Stop, out of scope: a lump-sum payment of benefits for an earlier year (the Pub. 915 election), "
                "repayments larger than the year's benefits (box 5 below zero), and a return filing Form 2555, "
                "4563 or 8815 or excluding employer adoption benefits or Puerto Rico income: "
                "each changes the Social Security Benefits Worksheet."
            ),
        ),
        Question(
            (
                "ira_distributions",
                "taxable_ira_distributions",
                "pensions",
                "taxable_pensions",
            ),
            (
                "For each Form 1099-R from a traditional IRA, or from a pension, annuity or employer plan: "
                "the gross distribution (box 1) and the taxable amount. The taxable amount is box 2a, or the amount "
                "you work out: after Form 8606 basis, by the Simplified Method, for a Roth distribution, "
                "a rollover, a conversion or a qualified charitable distribution. Give 0 if none is taxable; "
                "it is never assumed. Stop, out of scope: the 10% additional tax on an early distribution "
                "(Form 5329), the excise tax on a missed required minimum distribution, and Form 4972 "
                "lump-sum averaging. tenforty assumes none applies and records "
                "federal.retirement_distributions.no_additional_tax."
            ),
        ),
        Question(
            ("unemployment_compensation",),
            "What unemployment compensation is in Form 1099-G box 1, less any you repaid in the same year?",
        ),
        Question(
            ("self_employment_income", "rental_income", "schedule_1_income"),
            (
                "Any net business, rental or other Schedule 1 income? Count each amount once: "
                "Social Security, IRA, pension and unemployment amounts have their own inputs and "
                "do not belong in schedule_1_income."
            ),
        ),
        Question(
            ("standard_or_itemized", "federal_itemized", "state_and_local_taxes"),
            "Itemizing? Prepare allowable non-tax deductions for regular tax and AMT with `tf.FederalItemized(regular_tax=..., amt=...)`. Enter state and local taxes separately.",
        ),
    )
    if year in SE_SPLIT_YEARS:
        qbi, loss = (191_950, 305_000) if year == 2024 else (197_300, 313_000)
        questions += (
            Question(
                ("qbi_is_sstb",),
                f"Is the business a specified service trade or business? With positive qualified business income, "
                f"answer True or False if taxable income before the deduction exceeds ${qbi:,} "
                f"(${2 * qbi:,} on a joint return). Losses that could exceed the Form 461 limit of "
                f"${loss:,} (${2 * loss:,} on a joint return) are outside this estimate.",
            ),
            Question(
                (
                    "filer_self_employment_income",
                    "spouse_self_employment_income",
                    "filer_social_security_wages",
                    "spouse_social_security_wages",
                ),
                (
                    "Married filing jointly with self-employment income? Ask which spouse earned it: each "
                    "spouse with a business files their own Schedule SE. Pass each spouse's net profit "
                    "(Schedule C line 31) as filer_self_employment_income and spouse_self_employment_income, "
                    "zero allowed, instead of self_employment_income. "
                    + _JOINT_BUSINESS
                ),
            ),
        )
    if year == 2025:
        questions += (
            Question(
                ("qualified_tips", "qualified_overtime", "vehicle_loan_interest"),
                "Any qualifying tips or overtime premium already in wages, or qualifying vehicle loan interest? Tips and overtime together cannot exceed W-2 wages. Check Schedule 1-A.",
            ),
        )
    return TaxGuide(
        year,
        None,
        "Start here for a federal estimate on Form 1040 for US citizens and resident aliens. "
        "Add a state guide for local questions.",
        questions,
        (),
        (),
        tuple(name for q in questions for name in q.inputs),
        assumptions=(
            "Filing status defaults to Single. Omitted income amounts generally count as zero.",
            (
                'The default `standard_or_itemized="Auto"` takes the larger deduction. Use `"Standard"` or `"Itemized"` to choose explicitly. '
                'If you file separately and your spouse itemizes federally, pass `standard_or_itemized="Itemized"`.'
            ),
            "On a separate return, counting a spouse's age or blindness for the standard deduction assumes the spouse had no gross income, is not filing a return and cannot be claimed as a dependent.",
            "A net qualified business loss can reduce next year's deduction. This estimate does not track the loss carryforward.",
            "Omitting the child tax credit count treats every dependent as qualifying.",
            "With eligibility unknown, the earned income credit can be undetermined. Check for `None`.",
        ),
        limitations=(
            "This checklist covers taxable sales. Keep trades inside retirement accounts out of taxable stock gains.",
            "`federal_total_tax` estimates Form 1040 line 24, including modeled self-employment, net investment income and Additional Medicare taxes. Ordinary employee payroll taxes are excluded.",
            "Withholding, payments and refundable credits affect your balance. This estimate cannot tell you your refund.",
            (
                "Some items have no input and may be omitted silently. "
                "They include adjustments to income other than the deductible half of self-employment tax "
                "(a traditional IRA deduction while covered by a workplace plan also changes the Social Security "
                "worksheet, Pub. 590-A, and is out of scope); "
                "and Schedule 3 credits such as the education and saver's credits."
            ),
            CARE_CREDIT,
            (
                "Some situations are computed without their special treatment, also without a warning: "
                "a nonresident or dual-status alien is computed as a full-year resident, which is outside scope."
            ),
            (
                _joint_se_limitation(year)
                + "28% rate gain and unrecaptured section 1250 gain are taken as the Schedule D line 18 and 19 amounts: "
                "losses netted against them, the section 1202 exclusion and Form 4952 line 4g are not modeled, "
                "and either amount with a short-term loss is refused."
            ),
            (
                "A blind filer or spouse gets the federal additional standard deduction when the standard deduction is taken. "
                "Maine adds the blind boxes to its own standard deduction; on a Maine married-filing-separately "
                "return a spouse box also needs dependent_exemptions=10000 (2024) or 10300 (2025) for the spouse's "
                "exemption, and result.assumptions reports me.form_1040me.line_13.spouse_exemption_not_included "
                "until the rounded total reaches it. No other state return applies a state's own blindness exemption, deduction or credit "
                "automatically from the blind flags. "
                "Where tenforty knows the return's state has one, result.assumptions records each such provision as not applied; "
                "where the state's provisions for that year were not researched, it records state.blindness.provision_not_researched instead. "
                "In Hawaii, Indiana, Maryland, New Jersey and, for 2024, Louisiana a dependent_exemptions total that includes the blind exemption applies it. "
                "For Hawaii that is the final Form N-11 line 25 total, in which a blind person's $7,000 disability exemption replaces that person's personal exemption and no dependents' exemptions or own age exemption are added (a non-disabled spouse's amounts still count). "
                "For Louisiana 2024 it is the full exemption dollar total, the $4,500 or $9,000 base included, never a count or the $1,000 additional amounts alone. "
                "On a married-filing-separately return, include a spouse's amount only if the state's rules allow it for that spouse, not because the federal spouse box is checked."
            ),
            (
                "A filer who can be claimed as a dependent gets the limited standard deduction of the Standard Deduction Worksheet for Dependents. "
                "Form 8615, the tax on certain children's unearned income, is not computed: "
                "result.assumptions records federal.form_8615.not_applied when the unearned-income inputs are over the year's threshold, "
                "unless the filer is marked 65 or older. "
                "A state's own rule for a dependent filer is not applied; a return for a state with an income tax records "
                "state.claimable_dependent.follows_federal_figure where the state reads the federal deduction or taxable income, "
                "and state.claimable_dependent.provision_not_researched otherwise. A state without an income tax records nothing."
            ),
            (
                "Social Security benefits, IRA distributions, pensions and unemployment compensation are computed "
                "federally: the Social Security Benefits Worksheet, Form 1040 lines 4a-6b and Schedule 1 line 7. "
                "The credit for the elderly (Schedule R) is computed for a filer or spouse 65 or older; "
                "the under-65 disability route and nontaxable veterans' and other non-Code pensions (line 13b, taken as 0) are not. "
                "AZ, CA, IL, IN, ME, NC, NY, OH, OR and VA subtract the federally taxable "
                "Social Security benefits. Check state.retirement_income.not_applied in "
                "result.assumptions for other state provisions the estimate leaves out."
            ),
            (
                f"See docs/coverage.md ({COVERAGE_URL}) for each item's effect on the estimate."
            ),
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
                "Were you a full-year Indiana resident? On a joint return, confirm this for both spouses. "
                f"Which county did each of you live in on January 1, {year}? "
                "Stop for part-year residents or different counties. "
                f'Look up the code offline with `tf.guide(year={year}, state="IN").county_code("Hamilton")`.',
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
        county_codes=_IN_COUNTY_CODES,
        example=_example(year, "IN"),
        sources=(
            ("IT-40", f"https://forms.in.gov/Download.aspx?id={form}"),
            ("CT-40 county codes", facts["county_code"].source),
            ("IT-40 instructions", facts["additional_exemption_children"].source),
            ("Schedule 1", facts["taxable_exempt_interest"].source),
            ("Schedule 2", facts["rent_paid"].source),
        ),
    )


@dataclass(frozen=True)
class GuideIndex:
    """Available state codes by year, separated by validation status."""

    states: dict[int, tuple[str, ...]]
    opt_in: dict[int, tuple[str, ...]]

    def __str__(self):
        """Show the supported returns and how to start an interview."""
        lines = [
            "# Choose a tax year and state",
            "Federal estimates are available for each year below. The default is 2025. Every 2026 estimate is provisional.",
            '2018-2023 require an installation with OpenTaxSolver. Opt-in states require `backend="graph"` and `allow_unvalidated=True` and may give incorrect results.',
        ]
        for year, codes in self.states.items():
            lines.append(f"- **{year}** " + ", ".join(codes))
            if self.opt_in[year]:
                lines.append("  - Opt-in only — " + ", ".join(self.opt_in[year]))
        lines.append(
            'Next, call `tf.guide(year=2025)` for federal questions or `tf.guide(year=2025, state="OH")` for a state. Use your actual year and state. Then call `tf.check(...)` before estimating.'
        )
        return "\n".join(lines)


def _index():
    states, opt_in = {}, {}
    for y in sorted(set(OTS_YEARS + GRAPH_YEARS)):
        available, other = [], []
        for code in OTSState:
            if code == OTSState.NONE:
                continue
            if graph_covers(y, code):
                (available if graph_state_in_scope(code, y) else other).append(
                    code.value
                )
            elif ots_serves(y, code):
                available.append(code.value)
        states[y] = tuple(sorted(available))
        opt_in[y] = tuple(sorted(other))
    return GuideIndex(states, opt_in)


_PENSIONS = {
    "OH": "For the Ohio retirement income credit, pass the qualifying amount already in Ohio AGI as retirement_income. Include distributions received on account of retirement. Exclude Social Security and amounts already deducted. See Ohio Schedule of Credits, line 2.",
    "IL": "Illinois subtracts qualifying federally taxed retirement income on IL-1040 line 5. To model it here, add the eligible pension or IRA amount to other_subtractions once. This is an estimate shortcut, not an instruction to put it on Schedule M. Social Security is already subtracted.",
    "MI": "Work out the allowed retirement or pension deduction using Form 4884. Include it in subtractions with the rest of Schedule 1, following the exclusions below. Do not assume the entire pension qualifies.",
}


def _online_paths(text):
    return re.sub(
        r"(?<!/)\bdocs/",
        "https://github.com/mmacpherson/tenforty/blob/main/docs/",
        text,
    )


def _fact_question(fact, year, *, details_only=False):
    from .form_manifest import concept_fields, jurisdiction_form

    row = next(
        (
            f
            for f in jurisdiction_form(year, fact.state)["facts"]
            if f.get("field") == fact.name
        ),
        {},
    )
    kind = {
        "number": "dollar amount",
        "integer": "whole number",
        "boolean": "True or False",
    }.get(fact.value_type, fact.value_type)
    constraints = dict(fact.constraints)
    if constraints.get("multiple_of") == 1:
        kind = "whole dollars"
    if "ge" in constraints:
        kind += f", at least {constraints['ge']}"
    allowed = dict(fact.supported_values).get("graph")
    if allowed is not None:
        kind += ", allowed values " + ", ".join(map(str, allowed))
    triggers = [
        concept_fields(year)[concept][0]
        for cond in row.get("required_when", ())
        for concept in cond.get("concepts", ())
    ]
    description = fact.description
    if fact.required_by:
        when = (
            "Required for " + ", ".join(fact.required_statuses or fact.statuses) + "."
        )
    elif fact.name == "alternative_minimum_tax":
        when = "The triggering input is incentive_stock_option_gains."
    elif any(
        term in description
        for term in ("Required", "Zero if absent.", "Absent means none")
    ) or fact.name in {
        "state_wages",
        "spouse_dependents",
        "spouse_federal_agi",
        "cap_deduction",
    }:
        when = ""
    elif triggers:
        when = "Needed when " + " or ".join(triggers) + " is nonzero"
        if any(cond.get("unless_standard") for cond in row["required_when"]):
            when += " unless you choose Standard"
        when += ". Optional otherwise."
    elif fact.required_when:
        when = " ".join(c.description for c in fact.required_when)
    elif fact.baselines:
        when = (
            "Default where applicable: "
            + ", ".join(str(v) for v in dict.fromkeys(v for _, v in fact.baselines))
            + "."
        )
    elif any(policy["absence"] == "zero" for policy in row.get("policies", ())):
        when = (
            "Defaults to False."
            if fact.value_type == "boolean"
            else "Defaults to zero."
        )
    else:
        when = "Optional. Leave unset if it does not apply."
    detail = f"{description.rstrip('.')}. Type — {kind}. Source — {fact.source}"
    if not details_only and when:
        detail = f"{when} {detail}"
    return Question((fact.name,), public_text(_online_paths(detail)))


def _state_omissions(year, state, form):
    from .graph_scope import NO_INCOME_TAX_STATES

    if OTSState(state) in NO_INCOME_TAX_STATES:
        yield "Only state income tax is covered. Other state and local taxes are outside this estimate."
        if state == "WA":
            yield "Washington capital gains excise tax is not included."
        return
    from .briefing import treasury_warning

    if warning := treasury_warning(state, year):
        yield warning
    if year in OTS_YEARS:
        yield "No separate state facts are available. Do not rely on this estimate for state pension or IRA adjustments."
        return
    if (
        "taxable_pensions"
        not in state_facts._STATE_RETIREMENT_REFUSALS.get(state, ((), ""))[0]
    ):
        if state in ("GA", "IA") and year == 2025:
            yield "Pension and IRA relief depends on the retirement facts above. The estimate cannot determine eligibility from federal amounts alone."
        elif form:
            yield (
                "Pensions and IRA distributions. "
                + state_facts._state_retirement_text(
                    state,
                    year,
                    "graph",
                    ["taxable_pensions", "taxable_ira_distributions"],
                    [],
                )[1]
            )
        else:
            yield "State pension and IRA adjustments have not been validated. Check the state instructions."
    for entry in form.get("reported_when", ()):
        if entry.get("value") == "not_included":
            yield entry["message"]
    if state in state_facts._STATE_EIC_LINES and (state != "IA" or year == 2025):
        name, first, second, caveat = state_facts._STATE_EIC_LINES[state]
        yield f"The refundable earned income credit is outside state_total_tax. Check {name} line {first if year == 2024 else second}. {caveat}".strip()
    extra = {
        "CA": "The estimate excludes other nonrefundable credits such as child and dependent care. Supply California alternative minimum tax separately.",
        "OR": "The state total excludes Portland-area local taxes and refundable credits.",
        "VA": "The refundable earned income credit is outside state_total_tax.",
        "IL": "The refundable Illinois Child Tax Credit is excluded. Check Schedule IL-E/EITC Step 5.",
        "IN": "The total excludes credits.",
        "ME": "The refundable Maine dependent exemption tax credit and earned income credit are excluded.",
    }
    for jurisdiction, first, text in STATE_NOTICES.values():
        if jurisdiction == state and year >= first:
            yield text
    if state == "NY":
        yield NY_PENSION
    if state in extra:
        yield extra[state]
    if year == 2025 and state == "IA":
        yield "The total stops before refundable child care credits."
    yield "This is an income tax estimate. It does not calculate a state refund or balance due."


def _state_guide(year, state):
    from .form_manifest import jurisdiction_form
    from .mappings import state_natural_to_node
    from .ots_state_gaps import OTS_STATE_DOMAIN_LIMITS, OTS_STATE_INPUT_GAPS

    facts = sorted(
        state_facts.available(state, year),
        key=lambda f: (
            0
            if f.required_by
            else 1
            if f.required_when
            or f.name == "income_subtractions_exclude_social_security"
            else 2
        ),
    )
    opt_in = year in GRAPH_YEARS and not graph_state_in_scope(state, year)
    summary = (
        f"Full-year residents. Start with tf.guide(year={year}) for federal inputs."
    )
    if opt_in:
        summary = (
            '**Unvalidated state estimate. Figures may be wrong. Pass backend="graph", allow_unvalidated=True only if you accept that risk.** '
            + summary
        )
    if facts:
        summary += f" Pass state_facts=tf.state_facts.{state}(...) with the fields below. An omitted fact can trigger a refusal. Run tf.check with the complete return."
    else:
        summary += " No separate state_facts fields are available."
    limits = []
    form = {}
    if year in GRAPH_YEARS:
        mapping = state_natural_to_node(OTSState(state), year)
        refused = [
            name
            for name in ("dependent_exemptions", "state_adjustment")
            if name not in mapping
        ]
        if refused:
            limits.append(
                "Nonzero general inputs refused here: " + ", ".join(refused) + "."
            )
        form = jurisdiction_form(year, state) or {}
        for entry in (
            *form.get("rejections", ()),
            *form.get("unavailable_statuses", ()),
        ):
            limits.append(public_text(entry["message"]))
        if state in state_facts._STATE_RETIREMENT_REFUSALS:
            names, reason = state_facts._STATE_RETIREMENT_REFUSALS[state]
            limits.append(
                "Positive amounts refused for " + ", ".join(names) + ". " + reason
            )
        if state in _PENSIONS:
            summary += " " + _PENSIONS[state]
    else:
        for gap in (*OTS_STATE_INPUT_GAPS, *OTS_STATE_DOMAIN_LIMITS):
            if year in gap.years and gap.form_id == STATE_TO_FORM.get(OTSState(state)):
                limits.append(
                    public_text(
                        f"Check {gap.name} before filing. OTS may refuse it. "
                        + (gap.form_line if hasattr(gap, "form_line") else gap.reason)
                    )
                )
    required = tuple(
        f.name
        for f in facts
        if f.required_statuses is None and len(f.statuses) == len(OTSFilingStatus)
    )
    conditional = tuple(
        f.name
        for f in facts
        if f.name not in required
        and (
            f.required_by
            or f.required_when
            or f.name == "income_subtractions_exclude_social_security"
        )
    )
    example = (
        f'import tenforty as tf\n\nprint(tf.check(year={year}, state="{state}", w2_income=60000'
        + (', backend="graph", allow_unvalidated=True' if opt_in else "")
        + "))"
    )
    return TaxGuide(
        year,
        state,
        summary,
        tuple(_fact_question(f, year) for f in facts),
        required,
        conditional,
        tuple(f.name for f in facts if f.name not in required + conditional),
        ("Check result.assumptions for the choices used on this return.",),
        tuple(limits),
        example,
        (),
        omissions=tuple(
            public_text(_online_paths(line))
            for line in _state_omissions(year, state, form)
        ),
    )


def guide(year: int | None = None, state: str | None = None) -> TaxGuide | GuideIndex:
    """Return the offline coverage index or a checklist for a specific return.

    Print tf.guide() to choose a year. Try tf.guide(2025, "OH") for state
    inputs and tf.check(...) to review the facts before evaluating. Print
    the checklist for a summary, .field(name) for one input or .full() for details.
    """
    import inspect

    from .guidance import guidance

    with guidance(inspect.signature(guide), (), dict(year=year, state=state)):
        return _guide(year, state)


def _guide(year, state):
    if year is None and state is None:
        return _index()
    if type(year) is not int or (
        state is not None and (not isinstance(state, str) or not state)
    ):
        message = "Pass an integer year and a state code or None."
        if type(year) in (str, float, bool):
            message += f" Received year {year!r}."
        raise ValueError(message)
    select_backend(
        "graph" if year in (2024, 2025) else "auto",
        year,
        state,
        allow_unvalidated=year in (2024, 2025),
    )
    if year == 2026:
        from .federal.policy import RULES
        from .federal.solve import _AXES, _OUTPUTS, GUIDANCE
        from .graph_scope import NO_INCOME_TAX_STATES

        states = ", ".join(sorted(s.value for s in NO_INCOME_TAX_STATES))
        summary = f"Federal estimate with optional state income tax for {states}. Every 2026 result is provisional until verified against final IRS guidance. Line 16 uses draft Form 1040 instructions dated November 24, 2026. The assumptions name each applicable draft and final check. For rates, pass with_assumptions=True for those records or expect one ProvisionalRateWarning per call."
        if state:
            from .federal.projection import _year
            from .federal.states import _zero_routes

            summary += " " + _zero_routes(_year())[state]["statement"]
        unavailable = {"dependent_exemptions", "state_adjustment", "state_facts"}
        questions = tuple(
            Question(fields, _projection_prompt(rule.question, fields))
            for rule in RULES.values()
            if (
                fields := tuple(
                    k for k in rule.parameters.split() if k not in unavailable
                )
            )
        )
        required = ("year", "filing_status")
        conditional = (
            "filer_self_employment_income",
            "spouse_self_employment_income",
            "filer_social_security_wages",
            "spouse_social_security_wages",
            "qbi_is_sstb",
            "qbi_w2_wages",
            "qbi_ubia",
            "taxable_ira_distributions",
            "taxable_pensions",
            "lived_with_spouse",
            "num_ctc_dependents",
            "eitc_eligible",
            "num_eitc_children",
            "apart_last_six_months",
            "separation_agreement_or_decree",
            "separate_homes_at_year_end",
        )
        codes = (
            "federal_missing_fact — Missing fact the caller can supply. Pass the argument named by identifier.",
            "federal_pending_guidance — Waiting on final official guidance. Changing the deduction election changes the return. Using Standard in place of itemizing can overstate tax.",
            "federal_out_of_scope — Outside this estimate's scope. No additional fact resolves the refusal for the same return.",
            "state_year_unavailable — The requested state estimate is not yet available. The identifier gives the state code.",
        )
        return TaxGuide(
            year,
            state,
            summary,
            questions,
            required,
            conditional,
            tuple(
                k
                for q in questions
                for k in q.inputs
                if k not in required + conditional
            ),
            (
                "Omitted income starts at zero. The filing status defaults to Single.",
                "The age flags apply the senior deduction automatically where eligible.",
                "Give the taxable part of each pension or IRA distribution, even if zero.",
                "Check child counts and eligibility before relying on credits. An undetermined credit appears as None.",
                "Report each spouse's business income separately on a joint return when both have businesses.",
                "Read result.assumptions for the choices and draft instructions used.",
            ),
            (
                "Federal income tax and credits for the income sources listed above. State coverage is limited to "
                + states
                + ".",
                'A 2026 federal batch stops atomically. Each entry in error.details["refusals"] gives row_index, code and identifier in original order. In zip mode, fix or omit those positions across all input columns before retrying. Scalars and routing, validation and engine errors have no list.',
                GUIDANCE,
                "Solve inputs include " + ", ".join(_AXES) + ".",
                "Solve outputs include " + ", ".join(_OUTPUTS) + ".",
                *codes,
            ),
            _example(year, state),
            (("Form 1040", "https://www.irs.gov/forms-pubs/about-form-1040"),),
            refusal_codes=codes,
            omissions=(
                "Refunds and balances due are unavailable for 2026.",
                "The estimate leaves out the charitable deduction for nonitemizers.",
                CARE_CREDIT,
                "Nonzero dependent_exemptions and state_adjustment are refused. State facts are unavailable.",
                *(_state_omissions(year, state, {}) if state else ()),
            ),
        )
    if year < 2024 and not state:
        return TaxGuide(
            year,
            None,
            "OpenTaxSolver federal estimate. Check that your installation includes OTS.",
            (
                Question(
                    ("filing_status",),
                    "How are you filing? Choose from "
                    + _choices(OTSFilingStatus)
                    + ".",
                ),
                Question(
                    ("standard_or_itemized",),
                    "Choose from " + _choices(OTSDeductionType) + ".",
                ),
                Question(("w2_income",), "What are your wages?"),
            ),
            ("year",),
            (),
            ("filing_status", "standard_or_itemized", "w2_income"),
            ("Omitted income defaults to zero.",),
            (
                "Check unsupported inputs with tf.check. Retirement distributions and Social Security are unavailable on this route.",
            ),
            _example(year, None),
            (("Form 1040", f"https://www.irs.gov/pub/irs-prior/i1040gi--{year}.pdf"),),
        )
    if state is None:
        return _federal(year)
    if state == "IN" and year in _GUIDE_YEARS:
        from dataclasses import replace

        indiana = _indiana(year)
        general = _state_guide(year, state)
        return replace(
            indiana,
            questions=tuple(
                Question(
                    q.inputs,
                    q.prompt
                    + " "
                    + " ".join(
                        dict.fromkeys(
                            _fact_question(f, year, details_only=True).prompt
                            for f in state_facts.available(state, year)
                            if f.name in q.inputs
                        )
                    ),
                )
                for q in indiana.questions
            ),
            limitations=indiana.limitations + general.limitations,
            omissions=general.omissions,
        )
    return _state_guide(year, state)
