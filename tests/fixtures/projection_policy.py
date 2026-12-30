"""The estimate ledger is separate from private worksheet attestations."""

from collections.abc import Callable
from dataclasses import dataclass, field
from fractions import Fraction

from tenforty import state_facts
from tenforty.models import Assumption, separate_parent_route
from tests.development_runner import DevelopmentRefusalError


@dataclass(frozen=True)
class Rule:
    """One omission decision, keyed to the fact named in the brief."""

    source: str
    treatment: str
    parameters: str = ""
    scope: str = ""
    decided: bool = False
    departure: bool = False
    apply: Callable | None = None


def _reject(field_name, rule):
    raise DevelopmentRefusalError(
        RULES[rule].treatment, stage="prepare", field=field_name
    )


def _owners(v, estimate):
    split = v["filer_self_employment_income"] is not None
    if not split and not any(
        v[k]
        for k in ("self_employment_income", "qbi_w2_wages", "qbi_ubia", "qbi_is_sstb")
    ):
        return
    estimate.used.add("owners")
    estimate.business = True
    if v["filing_status"] == "Married/Joint":
        if not split:
            estimate.unsplit_joint = True
            v.update(
                filer_self_employment_income=v["self_employment_income"],
                spouse_self_employment_income=0,
                self_employment_income=0,
            )
        for owner in ("filer", "spouse"):
            key = owner + "_social_security_wages"
            if v[key] is None:
                if split and v["w2_income"]:
                    _reject(key, "owners")
                estimate.missing_covered = split
                v[key] = 0


def _children(v, estimate):
    if v["num_ctc_dependents"] is None:
        v["num_ctc_dependents"] = v["num_dependents"]
        if v["num_dependents"]:
            estimate.used.add("children")


SEPARATION_INPUTS = {
    "refunds_Apart": "apart_last_six_months",
    "refunds_Agreement": "separation_agreement_or_decree",
    "refunds_Homes": "separate_homes_at_year_end",
}


def _eic(v, estimate):
    estimate.used.add("eic")
    eligible = v["eitc_eligible"]
    if v["filing_status"] == "Married/Sep":
        estimate.route = separate_parent_route(
            v["num_eitc_children"],
            v["apart_last_six_months"],
            v["separation_agreement_or_decree"],
            v["separate_homes_at_year_end"],
        )
    if eligible is False or estimate.route in ("no_child", "barred"):
        estimate.eic = False
    elif eligible and v["num_eitc_children"] is not None:
        if v["schedule_1_income"]:
            estimate.used.add("other_earnings")
        elif estimate.route in (None, "apart", "document"):
            estimate.eic = True


RULES = {
    "route": Rule(
        "Scalar contract",
        "Select 2026 explicitly. Use auto or graph for federal alone or a verified zero-tax state. Reject other years, unavailable states, state detail, OTS and non-raising error modes. Unvalidated opt-in cannot enable a year or state.",
        "year state backend state_facts state_adjustment allow_unvalidated on_error",
        departure=True,
    ),
    "status": Rule(
        "Residency, community allocation and qualifying status",
        "Estimate a full-year resident return with the stated filing status and amounts already allocated. Omitted status means Single.",
        "filing_status",
        "ResidentAllYear StatusVerified StatusAndStandardDeductionVerified NoCommunityAllocation",
    ),
    "scope": Rule(
        "Care, HSA, saver, repayments and other credits",
        "Exclude additional income, adjustments, AMT preferences, repayments, care, HSA, saver and other unmodeled taxes and credits. Dependent exemptions have no federal effect.",
        "dependent_exemptions taxable_interest tax_exempt_interest incentive_stock_option_gains",
        "NoOtherIncomeOrAdjustments NoOtherAMTItems NoCreditsBeyondAgeOrOtherTaxes",
    ),
    "charity": Rule(
        "Non-itemizer charity, new line 12f",
        "The standard deduction estimate excludes charitable contributions on line 12f. A known claim requires a separate calculation.",
        scope="NoLine12fCharity",
        decided=True,
    ),
    "components": Rule(
        "Non-tax components before section 68",
        "The estimate uses the supplied regular and AMT amounts after component limits and before section 68. Returns needing the overall reduction remain outside scope.",
        scope="BeforeSection68 NonTaxAmountsNetOfComponentLimits",
        decided=True,
        departure=True,
    ),
    "participation": Rule(
        "Active business and material participation",
        "The estimate models each Schedule C owner as materially participating for the active QBI minimum and the Form 8960 line 4b exclusion.",
        scope="MaterialParticipation",
        decided=True,
    ),
    "elections": Rule(
        "Nonstandard benefit or investment election",
        "The estimate uses current-year benefits and ordinary investment treatment. It excludes a lump-sum benefit election and a Form 4952 election.",
        scope="NetSSA1099NoRepaymentOrLumpSumElection NoWorksheetExclusionsOrSpecialAdjustments",
        decided=True,
    ),
    "medicare": Rule(
        "Box 5",
        "Use household box 1 as total box 5. The model needs only their totals for Medicare tax.",
        "w2_income",
    ),
    "owners": Rule(
        "Joint earnings and covered wages",
        "One Schedule SE on unsplit profit. Count capped wages for a nonjoint owner and no covered wages for an unsplit joint business. With a split and wages, require each owner's box 3 plus box 7 total across employers. With zero wages omitted amounts are zero. Each Schedule SE applies its own wage base. A sole nonzero profit or loss identifies its owner.",
        "self_employment_income filer_self_employment_income spouse_self_employment_income filer_social_security_wages spouse_social_security_wages",
        "CoveredWagesEqualCappedBox1",
        apply=_owners,
    ),
    "payroll": Rule(
        "Boxes 4 and 6 and ACTC eligibility",
        "Leave line 28 undetermined. Do not estimate payroll withholding or a refund.",
    ),
    "deduction": Rule(
        "MFS spouse itemizes, spouse age or blindness eligibility",
        "Auto compares deduction amounts and takes Standard on ties. Separate filers must choose Itemized if required. Otherwise assume Standard available. The estimate treats the age and blindness flags as qualifying boxes.",
        "standard_or_itemized filer_65_or_older spouse_65_or_older filer_blind spouse_blind",
        "SpouseNotItemizing SpouseNoGrossIncomeNotFilingNotClaimable",
    ),
    "living": Rule(
        "Living arrangement on M",
        "Require lived_with_spouse for positive benefits or a contingent age credit on separate returns.",
        "lived_with_spouse",
    ),
    "children": Rule(
        "CTC subset, ages and IDs",
        "Count all dependents as qualifying children when the subset is omitted. The remainder qualifies for ODC. Neither count determines EIC.",
        "num_dependents num_ctc_dependents",
        apply=_children,
    ),
    "eic": Rule(
        "EIC eligibility and child count",
        "Use the independent EIC child count, capped at three only for table lookup. True covers the other eligibility rules, including childless Rule 11. Separate filers need a qualifying child and either different main homes throughout July to December or a qualifying document and separate households at year end. A decisive bar gives zero. Leave line 27a undetermined when a missing answer could change it.",
        "eitc_eligible num_eitc_children apart_last_six_months separation_agreement_or_decree separate_homes_at_year_end",
        apply=_eic,
    ),
    "rent": Rule(
        "Rental participation, losses, investment expenses and signed other income",
        "Use allowed net passive rent with no investment expenses. Other income is outside investment income. Refuse potential excess business losses without the Form 461 classification.",
        "rental_income schedule_1_income",
        "PassiveRentAndNoInvestmentExpenses OtherIncomeIsNoninvestment SignedLine9Verified",
        decided=True,
        departure=True,
    ),
    "other_earnings": Rule(
        "Schedule 1 line 9 and EIC earned income",
        "The other income total does not identify earnings. Leave line 27a undetermined when EIC would otherwise be calculated. Keep the nonrefundable credit and total tax.",
        departure=True,
    ),
    "business": Rule(
        "Business qualification, loss carryovers and SSTB",
        "Use domestic regular-method Schedule C with allowed losses, no carryovers and supplied expensed wages and qualified basis. Require explicit SSTB status for positive QBI above the income threshold. Refuse two businesses requiring 8995-A.",
        "qbi_is_sstb qbi_w2_wages qbi_ubia",
        "DomesticNonfarm RegularSEMethod LossesFullyAllowed NoOtherQBIOrCarryovers NoBusinessWagesOrUBIA VerifiedBusinessWagesAlreadyExpensed VerifiedQualifiedPropertyBasis NoQBIOrCarryovers AcceptDraft8995 AcceptDraft8995A",
        decided=True,
        departure=True,
    ),
    "gains": Rule(
        "Gain character, carryovers and AMT basis",
        "Use final eligible components and equal AMT basis without Form 4952 adjustments. Total dividends include the qualified portion.",
        "ordinary_dividends qualified_dividends short_term_capital_gains long_term_capital_gains collectibles_gain unrecaptured_section_1250_gain",
        "EligibleQualifiedDividends FinalScheduleDComponents NoForm4952OrBasisDifference AcceptDraftGainWorksheets",
    ),
    "salt": Rule(
        "SALT exclusions, legacy AMT split",
        "No excluded income added to SALT MAGI. Allow the legacy non-tax total equally for AMT unless a structured split is supplied instead.",
        "federal_itemized itemized_deductions state_and_local_taxes",
        "NoSALTExclusions AcceptDraftScheduleA",
    ),
    "distribution": Rule(
        "Taxable distribution portions, early tax, disability, Schedule R line 13b",
        "Require taxable portions for positive distributions. Estimate qualified plans with rollover or basis recovery, no additional distribution taxes, no disability wages or credit and zero Schedule R line 13b.",
        "ira_distributions taxable_ira_distributions pensions taxable_pensions unemployment_compensation social_security_benefits",
        "UntaxedIRAIsRolloverOrBasis UntaxedPensionIsCodeCostRecovery QualifiedPlansOnly NoEarlyDistributionTax NoMissedDistributionTax NoPreRetirementDisabilityPension NoOtherScheduleRExclusions AgeRouteOnlyNoDisabilityCredit NoDisabilityOrNontaxableBenefits",
    ),
    "qualified": Rule(
        "Scalar contract, Schedule 1-A",
        "Use qualified amounts only. Tips and overtime are included in wages.",
        "qualified_tips qualified_overtime vehicle_loan_interest",
        "AmountsEligibleAndFullyAllowed",
    ),
    "claim": Rule(
        "Lift 5 dependent screen",
        "Claimable flags default to false. Refuse joint claims by either spouse, surviving spouse claims and claimable unearned income over $2,700. Claimable with benefits, other income or ISO also awaits evidence.",
        "filer_claimable_as_dependent spouse_claimable_as_dependent",
        "NotClaimable ClaimableStatusVerified",
        decided=True,
        departure=True,
    ),
}


@dataclass
class Estimate:
    """Resolve the scalar estimate without manufacturing verified flags."""

    used: set[str] = field(default_factory=set)
    business: bool = False
    require_type: bool = False
    unsplit_joint: bool = False
    missing_covered: bool = False

    eic: bool | None = None
    route: str | None = None

    def missing_eic_fact(self, values):
        """Name the next answer needed to decide line 27a."""
        for name in ("eitc_eligible", "num_eitc_children"):
            if values[name] is None:
                return name
        return self.route if self.route in SEPARATION_INPUTS.values() else None

    @classmethod
    def resolve(cls, values, supplied):
        """Apply the ordered policies to a fresh scalar binding."""
        estimate = cls({"scope", "living", "payroll"})
        if values["w2_income"]:
            estimate.used.add("medicare")
        for rule in RULES.values():
            if rule.apply:
                rule.apply(values, estimate)
        estimate.require_type = estimate.business and "qbi_is_sstb" not in supplied
        return estimate

    def _route_records(self, values):
        route = self.route
        path = None
        if self.eic is None and self.missing_eic_fact(values):
            path = self.missing_eic_fact(values)
            route = "undetermined"
            text = f"The separate filer's earned income credit is undetermined. Supply {path} to continue the eligibility test."
        elif route == "no_child":
            text = "A separate filer without an EIC qualifying child receives no earned income credit."
        elif route == "barred":
            text = (
                "Neither separation test is met, so the earned income credit is zero."
            )
        elif route == "apart":
            text = "The parents had different main homes throughout July through December, satisfying the separate-filer residence test."
        elif route == "document":
            text = (
                "Separate households at year end and a qualifying agreement or decree satisfy sections 32(d)(2) and 121(d)(3)(C). "
                "This includes related instruments and support or maintenance decrees. Publication 596 Rule 3 describes legal separation under state law by written agreement or separate maintenance decree more narrowly."
            )
        else:
            return []
        return [
            Assumption(
                id="federal.schedule_eic.separate_parent",
                state=None,
                input_path=path,
                value=route,
                text=text,
            )
        ]

    def credit_inputs(self, values, wages):
        """Use 8812 and line 27a only. No claim is made on line 28."""
        ct = values["num_ctc_dependents"]
        return dict(
            us_form_8812_L4=ct,
            us_form_8812_L6=values["num_dependents"] - ct,
            us_form_8812_AutoLimit=1,
            refunds_L18a=wages / 100,
            refunds_SeparateEIC=1,
            refunds_EICChildren=values["num_eitc_children"] or 0,
            refunds_Barred=int(values["eitc_eligible"] is False),
            **{
                node: int(values[name] is True)
                for node, name in SEPARATION_INPUTS.items()
            },
        )

    def account(self, names):
        """Fail closed if a new worksheet condition lacks an estimate rule."""
        for name in names:
            for key, rule in RULES.items():
                if name in rule.scope.split():
                    self.used.add(key)
                    break
            else:
                raise DevelopmentRefusalError(
                    "No estimate policy", stage="prepare", field=name
                )

    def _shared_records(self, values, net_qbi):
        """Use released semantic IDs for conventions shared with 2024/25."""
        if "medicare" in self.used:
            yield state_facts.FEDERAL_MEDICARE_WAGES_ASSUMPTION
        if "children" in self.used:
            yield Assumption(
                id=state_facts.CTC_QUALIFYING_CHILDREN_ID,
                state=None,
                input_path="num_ctc_dependents",
                value="all_dependents",
                text=RULES["children"].treatment,
            )
        if values["taxable_ira_distributions"] or values["taxable_pensions"]:
            yield state_facts.RETIREMENT_DISTRIBUTIONS_ASSUMPTION
        if values["collectibles_gain"] or values["unrecaptured_section_1250_gain"]:
            yield Assumption(
                id="federal.schedule_d.lines_18_19.final_amounts_as_supplied",
                state=None,
                input_path=None,
                value="as_supplied",
                text="Use the supplied final Schedule D lines 18 and 19 without refiguring the special components.",
            )
        if self.unsplit_joint:
            profit = Fraction(str(values["filer_self_employment_income"]))
            if (
                profit * state_facts.SCHEDULE_SE_NET_EARNINGS_RATE
                >= state_facts.SCHEDULE_SE_MINIMUM_NET_EARNINGS
            ):
                yield Assumption(
                    id=state_facts.JOINT_SCHEDULE_SE_ID,
                    state=None,
                    input_path=None,
                    value="one_spouse",
                    text=RULES["owners"].treatment,
                )
        elif values["filer_self_employment_income"] is not None and net_qbi < 0:
            yield Assumption(
                id=state_facts.QBI_LOSS_CARRYFORWARD_ID,
                state=None,
                input_path=None,
                value="not_tracked",
                text="The combined Schedule C businesses have a net QBI loss. This estimate does not track the Form 8995 loss carryforward.",
            )

    def records(self, values, net_qbi, result):
        """Report material estimates without suggesting unused income sources."""
        if not self.business:
            self.used.discard("business")
        if any(
            values[name]
            for name in (
                "self_employment_income",
                "filer_self_employment_income",
                "spouse_self_employment_income",
            )
        ):
            self.used.add("participation")
        else:
            self.used.discard("participation")
        if values["filing_status"] != "Married/Sep":
            self.used.discard("living")
        if values["standard_or_itemized"] == "Standard":
            self.used.difference_update({"components", "salt"})
        if not (values["federal_itemized"] or values["itemized_deductions"]):
            self.used.discard("components")
        if not any(values[k] for k in RULES["distribution"].parameters.split()):
            self.used.discard("distribution")
        if not any(values[k] for k in RULES["qualified"].parameters.split()):
            self.used.discard("qualified")
        if values["social_security_benefits"] or any(
            values[k] for k in RULES["gains"].parameters.split()
        ):
            self.used.add("elections")
        else:
            self.used.discard("elections")

        shared = tuple(self._shared_records(values, net_qbi))
        covered = {"medicare", "children"}
        if any(record.id == state_facts.JOINT_SCHEDULE_SE_ID for record in shared):
            covered.add("owners")
        records = list(shared)
        if (
            self.route
            and values["eitc_eligible"] is not False
            and any(
                values[name] is not None for name in RULES["eic"].parameters.split()
            )
        ):
            records.extend(self._route_records(values))
        if result.federal_effective_tax_rate is None:
            records.append(
                Assumption(
                    id="preview.effective",
                    state=None,
                    input_path=None,
                    value="undetermined",
                    text="Federal taxable income is zero, so the effective rate has no denominator.",
                )
            )
        for key in sorted(self.used - covered):
            unknown = key in {"eic", "other_earnings"} and self.eic is None
            path = None
            if key == "eic" and unknown:
                path = self.missing_eic_fact(values)
            records.append(
                Assumption(
                    id=f"preview.{key}",
                    state=None,
                    input_path=path,
                    value="undetermined" if unknown else "estimate",
                    text=RULES[key].treatment,
                )
            )
        return tuple(records)


MARKER = "## Public argument rehearsal"


def render(signature):
    """Render the same rules used for admission, including scalar defaults."""
    rows = [
        MARKER,
        "",
        "Private estimates only. The source column identifies the omitted-facts rows of the 26 December 2026 path-combination brief, supplemented by the scalar contract and dependent screen. Defaults follow each argument. Records describe estimate conventions and do not certify caller facts. Departure marks a difference from 2025. Decided marks the omission policies adopted on 2026-12-28.",
        "",
        "| Record or rule | Source and omitted arguments | Treatment | Decision |",
        "|---|---|---|---|",
    ]
    for key, rule in RULES.items():
        params = ", ".join(
            f"`{k}={signature.parameters[k].default!r}`"
            for k in rule.parameters.split()
        )
        flags = [
            label
            for label, active in (
                ("Decided 2026-12-28", rule.decided),
                ("Departure", rule.departure),
            )
            if active
        ]
        rows.append(
            f"| `preview.{key}` | {rule.source}{(' ' + params) if params else ''} | {rule.treatment} | {', '.join(flags) or 'Convention'} |"
        )
    return "\n".join(rows) + "\n\n"


if __name__ == "__main__":
    from inspect import signature

    from scripts.generate_federal_preview import MARKER as manifest_marker
    from scripts.generate_federal_preview import PAGE
    from tenforty import evaluate_return

    text = PAGE.read_text(encoding="utf-8")
    start = text.split(manifest_marker)[0].split(MARKER)[0]
    PAGE.write_text(
        start
        + render(signature(evaluate_return))
        + text[text.index(manifest_marker) :],
        encoding="utf-8",
    )
