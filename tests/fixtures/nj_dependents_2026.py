"""Resident counts for the supported 2026 child, student and parent households."""

from dataclasses import dataclass

from tests.development_runner import DevelopmentRefusalError


@dataclass(frozen=True)
class Person:
    """Full-year supported parent or child, with no competing claims except those stated."""

    relationship: str
    age: int
    income: int
    nights: int | None
    released: bool | None
    claimed_by_spouse: bool
    college_months: int
    tuition_and_maintenance: int
    paid_by_filer: int
    supported_by_filer: bool | None


def _require(condition, field):
    if not condition:
        raise DevelopmentRefusalError(
            f"Missing or unsupported dependent fact: {field}",
            stage="prepare",
            field=field,
        )


def counts(people):
    """Count the two NJ exemption lines together. Keep EIC residence independent."""
    dependents = ctc = eic = students = young = 0
    for p in people:
        _require(p.relationship in ("child", "parent"), "relationship")
        _require(type(p.age) is int and p.age >= 0, "age")
        _require(type(p.nights) is int and 0 <= p.nights <= 365, "nights")
        _require(type(p.released) is bool, "released")
        _require(type(p.claimed_by_spouse) is bool, "claimed_by_spouse")
        _require(type(p.income) is int and p.income >= 0, "income")
        _require(
            type(p.college_months) is int and 0 <= p.college_months <= 12,
            "college_months",
        )
        child = p.relationship == "child"
        student = p.college_months >= 5
        if p.college_months:
            _require(
                child
                and p.age >= 17
                and p.nights == 365
                and type(p.tuition_and_maintenance) is int
                and p.tuition_and_maintenance > 0,
                "tuition_and_maintenance",
            )
            _require(
                type(p.paid_by_filer) is int
                and 0 <= p.paid_by_filer <= p.tuition_and_maintenance,
                "paid_by_filer",
            )
        custodial = p.nights > 182
        qc = child and (p.age < 19 or (p.age < 24 and student))
        eic += int(qc and custodial and not p.claimed_by_spouse)
        if qc:
            _require(
                not p.released or (0 < p.nights < 365 and not p.claimed_by_spouse),
                "released",
            )
            claimed = (custodial != p.released) and not p.claimed_by_spouse
        else:
            _require(
                p.nights == 365 and not p.released and not p.claimed_by_spouse,
                "relationship",
            )
            _require(type(p.supported_by_filer) is bool, "supported_by_filer")
            claimed = p.income < 5300 and p.supported_by_filer
        if claimed:
            dependents += 1
            ctc += int(child and p.age < 17)
            young += int(child and p.age <= 5)
            students += int(
                child
                and student
                and p.age < 22
                and 2 * p.paid_by_filer >= p.tuition_and_maintenance
            )
    return (
        dict(num_dependents=dependents, num_ctc_dependents=ctc, num_eitc_children=eic),
        dict(Students=students, OtherDependents=dependents - ctc, UnderSix=young),
    )
