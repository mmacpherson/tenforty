"""The estimate ledger is separate from private worksheet attestations."""

from collections.abc import Callable
from dataclasses import dataclass, field

from tenforty import state_facts
from tenforty.federal.runtime import DevelopmentRefusalError
from tenforty.models import Assumption, separate_parent_route


@dataclass(frozen=True)
class Rule:
    """One omission decision, keyed to the fact named in the brief."""

    question: str
    treatment: str
    parameters: str = ""
    scope: str = ""
    decided: bool = False
    departure: bool = False
    apply: Callable | None = None


def _reject(field_name, rule):
    raise DevelopmentRefusalError(
        RULES[rule].treatment, stage="prepare", field=field_name, condition=field_name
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
                if split and not estimate.missing_covered:
                    estimate.missing_covered = key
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
        "Which year and state, if any, should the estimate cover?",
        "Select 2026 explicitly. Use auto or graph. Optional state estimates cover AK, FL, NV, SD, TN, TX, WA and WY only. Omit state detail and adjustments. OTS is unavailable. All three error policies preserve support refusals. Unvalidated opt-in cannot enable a state or year.",
        "year state backend state_facts state_adjustment allow_unvalidated on_error",
        departure=True,
    ),
    "status": Rule(
        "Which filing status applies to your full-year resident return?",
        "Estimate a full-year resident return with the stated filing status and amounts already allocated. Omitted status means Single.",
        "filing_status",
        "ResidentAllYear StatusVerified StatusAndStandardDeductionVerified NoCommunityAllocation",
    ),
    "scope": Rule(
        "How much taxable interest, tax-exempt interest and incentive stock option income do you have?",
        "Exclude additional income, adjustments, AMT preferences, repayments, care, HSA, saver and other unmodeled taxes and credits. Leave dependent_exemptions at zero for 2026.",
        "dependent_exemptions taxable_interest tax_exempt_interest incentive_stock_option_gains",
        "NoOtherIncomeOrAdjustments NoOtherAMTItems NoCreditsBeyondAgeOrOtherTaxes",
    ),
    "charity": Rule(
        "Are you claiming a charitable deduction without itemizing?",
        "The standard deduction estimate excludes charitable contributions on line 12f. A known claim requires a separate calculation.",
        scope="NoLine12fCharity",
        decided=True,
    ),
    "components": Rule(
        "Have you applied each deduction's own limits before the overall limit?",
        "The estimate uses the supplied regular and AMT amounts after component limits and before section 68. Returns needing the overall reduction remain outside scope.",
        scope="BeforeSection68 NonTaxAmountsNetOfComponentLimits",
        decided=True,
        departure=True,
    ),
    "participation": Rule(
        "Did each business owner materially participate?",
        "The estimate models each Schedule C owner as materially participating for the active QBI minimum and the Form 8960 line 4b exclusion.",
        scope="MaterialParticipation",
        decided=True,
    ),
    "elections": Rule(
        "Did you elect special treatment for lump-sum benefits or investment interest?",
        "The estimate uses current-year benefits and ordinary investment treatment. It excludes a lump-sum benefit election and a Form 4952 election.",
        scope="NetSSA1099NoRepaymentOrLumpSumElection NoWorksheetExclusionsOrSpecialAdjustments",
        decided=True,
    ),
    "medicare": Rule(
        "The estimate uses total W-2 box 1 wages for box 5. What are your total box 1 wages?",
        "Use household box 1 as total box 5. The model needs only their totals for Medicare tax.",
        "w2_income",
    ),
    "owners": Rule(
        "How much business profit or loss and Social Security wages belong to each spouse?",
        "One Schedule SE on unsplit profit. Count capped wages for a nonjoint owner and no covered wages for an unsplit joint business. With a split and wages, require each owner's box 3 plus box 7 total across employers. With zero wages omitted amounts are zero. Each Schedule SE applies its own wage base. A sole nonzero profit or loss identifies its owner.",
        "self_employment_income filer_self_employment_income spouse_self_employment_income filer_social_security_wages spouse_social_security_wages",
        "CoveredWagesEqualCappedBox1",
        apply=_owners,
    ),
    "payroll": Rule(
        "Do you need a refund estimate or the refundable child credit?",
        "Leave line 28 undetermined. Do not estimate payroll withholding or a refund.",
    ),
    "deduction": Rule(
        "For 2026, age 65 or older means born before January 2, 1962. Which deduction will you take, and who qualifies for the extra age or blindness amounts?",
        "Auto compares deduction amounts and takes Standard on ties. Separate filers must choose Itemized if required. Otherwise assume Standard available. The estimate treats the age and blindness flags as qualifying boxes.",
        "standard_or_itemized filer_65_or_older spouse_65_or_older filer_blind spouse_blind",
        "SpouseNotItemizing SpouseNoGrossIncomeNotFilingNotClaimable",
    ),
    "living": Rule(
        "If filing separately, did you live with your spouse at any time during the year?",
        "Require lived_with_spouse for positive benefits or a contingent age credit on separate returns.",
        "lived_with_spouse",
    ),
    "children": Rule(
        "How many dependents do you claim, and how many qualify for the child tax credit?",
        "When no subset is supplied, the estimate treats every dependent as a qualifying child with a valid work-authorized Social Security number. The remainder qualifies for ODC. Neither count determines EIC.",
        "num_dependents num_ctc_dependents",
        apply=_children,
    ),
    "eic": Rule(
        "Are you eligible for the earned income credit, how many children qualify, and if filing separately which separation test applies?",
        "Use the independent EIC child count, capped at three only for table lookup. True covers the other eligibility rules, including childless Rule 11. For a positive childless credit with every relevant adult marked 65 or older, the estimate assumes at least one was born on January 1, 1962. Separate filers need a qualifying child and either different main homes throughout July to December or a qualifying document and separate households at year end. A decisive bar gives zero. Leave line 27a undetermined when a missing answer could change it.",
        "eitc_eligible num_eitc_children apart_last_six_months separation_agreement_or_decree separate_homes_at_year_end",
        apply=_eic,
    ),
    "rent": Rule(
        "Enter only rental losses allowed this year after passive loss limits. No input applies the business deduction to S corporation or partnership income on Schedule K-1. How much net rent and other Schedule 1 income do you have?",
        "Use allowed net passive rent with no investment expenses. Other income is outside investment income. Refuse potential excess business losses without the Form 461 classification.",
        "rental_income schedule_1_income",
        "PassiveRentAndNoInvestmentExpenses OtherIncomeIsNoninvestment SignedLine9Verified",
        decided=True,
        departure=True,
    ),
    "other_earnings": Rule(
        "Does your other income include earnings?",
        "The other income total does not identify earnings. Leave line 27a undetermined when EIC would otherwise be calculated. Keep the nonrefundable credit and total tax.",
        departure=True,
    ),
    "business": Rule(
        "Is the business a specified service trade or business (for example, health, law, accounting or consulting), and what wages and property qualify for the business deduction?",
        "Use domestic regular-method Schedule C with allowed losses, no carryovers and supplied expensed wages and qualified basis. Require explicit SSTB status for positive QBI above the income threshold. Report omitted business wages or property when zero limits the deduction. Refuse two businesses requiring 8995-A.",
        "qbi_is_sstb qbi_w2_wages qbi_ubia",
        "DomesticNonfarm RegularSEMethod LossesFullyAllowed NoOtherQBIOrCarryovers NoBusinessWagesOrUBIA VerifiedBusinessWagesAlreadyExpensed VerifiedQualifiedPropertyBasis NoQBIOrCarryovers AcceptDraft8995 AcceptDraft8995A",
        decided=True,
        departure=True,
    ),
    "gains": Rule(
        "What dividends and capital gains do you have, including qualified dividends and special-rate gains?",
        "Use final eligible components and equal AMT basis without Form 4952 adjustments. Total dividends include the qualified portion.",
        "ordinary_dividends qualified_dividends short_term_capital_gains long_term_capital_gains collectibles_gain unrecaptured_section_1250_gain",
        "EligibleQualifiedDividends FinalScheduleDComponents NoForm4952OrBasisDifference AcceptDraftGainWorksheets",
    ),
    "salt": Rule(
        "What state and local taxes and other deductions would you claim if you itemized?",
        "No excluded income added to SALT MAGI. Allow the legacy non-tax total equally for AMT unless a structured split is supplied instead.",
        "federal_itemized itemized_deductions state_and_local_taxes",
        "NoSALTExclusions AcceptDraftScheduleA",
    ),
    "distribution": Rule(
        "What benefits and distributions did you receive, and how much of each IRA distribution and pension is taxable?",
        "Require taxable portions for positive distributions. Estimate qualified plans with rollover or basis recovery, no additional distribution taxes, no disability wages or credit and zero Schedule R line 13b.",
        "ira_distributions taxable_ira_distributions pensions taxable_pensions unemployment_compensation social_security_benefits",
        "UntaxedIRAIsRolloverOrBasis UntaxedPensionIsCodeCostRecovery QualifiedPlansOnly NoEarlyDistributionTax NoMissedDistributionTax NoPreRetirementDisabilityPension NoOtherScheduleRExclusions AgeRouteOnlyNoDisabilityCredit NoDisabilityOrNontaxableBenefits",
    ),
    "qualified": Rule(
        "Include only the overtime premium above regular pay. How much eligible tip income, overtime premium and vehicle loan interest do you have?",
        "Use qualified amounts only. Tips and overtime are included in wages.",
        "qualified_tips qualified_overtime vehicle_loan_interest",
        "AmountsEligibleAndFullyAllowed",
    ),
    "claim": Rule(
        "Can another taxpayer claim you or your spouse as a dependent?",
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
    omitted_business_inputs: tuple[str, ...] = ()
    unsplit_joint: bool = False
    missing_covered: str | None = None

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
        estimate = cls()
        if values["w2_income"]:
            estimate.used.add("medicare")
        for rule in RULES.values():
            if rule.apply:
                rule.apply(values, estimate)
        estimate.require_type = estimate.business and "qbi_is_sstb" not in supplied
        estimate.omitted_business_inputs = tuple(
            name for name in ("qbi_w2_wages", "qbi_ubia") if name not in supplied
        )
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
                raise RuntimeError(f"No estimate policy for {name}")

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
                text=state_facts._CTC_QUALIFYING_CHILDREN_TEXT,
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
            record = state_facts.joint_schedule_se_assumption(
                state_facts.fact_row(2026, None, values["filing_status"], "graph"),
                dict(
                    values,
                    self_employment_income=values["filer_self_employment_income"],
                    filer_self_employment_income=None,
                ),
            )
            if record:
                yield record
        if self.business and net_qbi < 0:
            yield Assumption(
                id=state_facts.QBI_LOSS_CARRYFORWARD_ID,
                state=None,
                input_path=None,
                value="not_tracked",
                text="The return has a net QBI loss. This estimate does not track the Form 8995 loss carryforward.",
            )

    def records(self, values, net_qbi, result):
        """Report conventions used by this return, separately from coverage checks."""
        records = list(self._shared_records(values, net_qbi))

        def report(key, path=None, *, unknown=False):
            identifier, text = DISCLOSURES[key]
            records.append(
                Assumption(
                    id=identifier,
                    state=None,
                    input_path=path,
                    value="undetermined" if unknown else "estimate",
                    text=text,
                )
            )

        if "charity" in self.used:
            report("charity")
        if any(
            values[k]
            for k in (
                "self_employment_income",
                "filer_self_employment_income",
                "spouse_self_employment_income",
            )
        ):
            report("participation")
        if result.federal_effective_tax_rate is None:
            report("effective", unknown=True)
        if "other_earnings" in self.used:
            report("other_earnings", "schedule_1_income", unknown=True)
        elif (
            self.eic is None
            and not self.route
            and ("possible_credit" in self.used or values["eitc_eligible"])
        ):
            report("eic", self.missing_eic_fact(values), unknown=True)
        if (
            self.route
            and values["eitc_eligible"] is not False
            and (
                "possible_credit" in self.used
                or any(
                    values[name] is not None for name in RULES["eic"].parameters.split()
                )
            )
        ):
            records.extend(self._route_records(values))

        if values["filing_status"] == "Married/Sep" and "charity" in self.used:
            report("deduction", "standard_or_itemized")
            if values["spouse_65_or_older"] or values["spouse_blind"]:
                report(
                    "spouse_boxes",
                    "spouse_65_or_older"
                    if values["spouse_65_or_older"]
                    else "spouse_blind",
                )
        item = values["federal_itemized"]
        if values["standard_or_itemized"] == "Standard":
            if (
                values["state_and_local_taxes"]
                or values["itemized_deductions"]
                or (item and (item.regular_tax or item.amt))
            ):
                report("ignored_itemized", "standard_or_itemized")
        else:
            if values["itemized_deductions"] or (
                item and (item.regular_tax or item.amt)
            ):
                report(
                    "components", "federal_itemized" if item else "itemized_deductions"
                )
            if values["state_and_local_taxes"]:
                report("salt", "state_and_local_taxes")
        if values["rental_income"]:
            report("rent", "rental_income")
        if values["schedule_1_income"]:
            report("other", "schedule_1_income")
        if values["social_security_benefits"]:
            report("elections", "social_security_benefits")
        if values["ira_distributions"] or values["pensions"]:
            report("distribution")
        if any(values[k] for k in RULES["qualified"].parameters.split()):
            report("qualified")
        if any(
            values[k]
            for k in RULES["gains"].parameters.split()
            if k != "ordinary_dividends"
        ):
            report("gains")
        if any(
            values[k]
            for k in (
                "self_employment_income",
                "filer_self_employment_income",
                "spouse_self_employment_income",
                "qbi_w2_wages",
                "qbi_ubia",
            )
        ):
            report("business")
            if (
                values["filing_status"] != "Married/Joint"
                and values["w2_income"]
                and result.federal_se_tax
            ):
                report("owners", "w2_income")
        return tuple(records)


DISCLOSURES = {
    "ignored_itemized": (
        "federal.form_1040.line_12e.itemized_amounts_unused",
        "The Standard election leaves the supplied itemized amounts out of the calculation. Choose Auto to compare deductions or Itemized to use those amounts.",
    ),
    "participation": (
        "federal.form_8995.line_16.material_participation",
        RULES["participation"].treatment,
    ),
    "charity": ("federal.form_1040.line_12f.no_charity", RULES["charity"].treatment),
    "effective": (
        "federal.form_1040.line_15.effective_rate",
        "Federal taxable income is zero, so the effective rate has no denominator.",
    ),
    "eic": (
        "federal.form_1040.line_27a.missing_eligibility_or_count",
        "Supply eitc_eligible and num_eitc_children to determine the earned income credit.",
    ),
    "other_earnings": (
        "federal.form_1040.line_27a.unclassified_earnings",
        "The earned portion of Schedule 1 other income is unknown, so the earned income credit is undetermined.",
    ),
    "spouse_boxes": (
        "federal.form_1040.line_12e.spouse_eligibility",
        "The extra standard deduction for the spouse assumes the spouse had no gross income, is not filing a return and cannot be claimed as a dependent.",
    ),
    "deduction": (
        "federal.form_1040.line_12e.spouse_not_itemizing",
        "The standard deduction is available because the other spouse is assumed not to itemize.",
    ),
    "components": (
        "federal.schedule_a.line_18.component_limits",
        "Non-tax deductions are supplied after component limits and before the overall itemized deduction limit.",
    ),
    "salt": (
        "federal.schedule_a.line_5e.no_exclusions",
        "The state and local tax limit uses adjusted gross income without adding excluded income.",
    ),
    "rent": (
        "federal.schedule_e.line_26.passive_rental",
        "The estimate deducts rental losses in full. Passive loss limits can suspend losses until you have passive income or dispose of the property. Enter only losses allowed this year after applying Form 8582.",
    ),
    "other": (
        "federal.schedule_1.line_9.noninvestment",
        "Other income is outside net investment income.",
    ),
    "elections": (
        "federal.form_1040.line_6b.current_year_benefits",
        "Social Security benefits are current-year net benefits without a lump-sum election or repayment adjustment.",
    ),
    "distribution": (
        "federal.schedule_r.line_13b.qualified_distributions",
        "Distributions are from qualified plans. Untaxed amounts reflect rollovers or cost recovery and do not reduce the elderly credit.",
    ),
    "qualified": (
        "federal.schedule_1a.line_44.eligible_amounts",
        "The amounts supplied for Schedule 1-A meet the eligibility requirements before deduction limits.",
    ),
    "gains": (
        "federal.schedule_d.line_16.equal_amt_basis",
        "Enter gains and losses after carryovers. The estimate uses the same basis for regular and alternative minimum tax and assumes no investment interest election.",
    ),
    "business": (
        "federal.form_8995.line_2.domestic_business",
        "The estimate uses domestic Schedule C income with allowed losses, the regular self-employment method and no prior business loss carryovers.",
    ),
    "owners": (
        "federal.schedule_se.line_8a.capped_wages",
        "The estimate uses W-2 wages up to the Social Security wage base as covered wages.",
    ),
}
