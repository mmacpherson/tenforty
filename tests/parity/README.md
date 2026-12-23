# Comparing the graph with standalone OpenTaxSolver

Run this optional check from a Linux x86-64 checkout with the graph extension
installed. A graph-only installation works. The command runs three upstream
executables from the pinned 2025 v23.06 Linux archive in this repository.
It uses synthetic data and needs no network access.

```sh
uv run --no-sync python -m tests.fixtures.standalone_ots > comparison.json
```

Exit zero means all fields matched. A difference produces a nonzero exit
and the complete JSON report. A runner or parsing error stops the run with
a traceback. Treat an incomplete run as inconclusive.

The 70 federal cases vary filing status, wages and taxable interest, including
points on both sides of the Tax Table boundary. They assume standard deductions,
no dependents, no EIC, identical W-2 boxes 1 and 5, and no adjustments to
investment income or AGI. Filing statuses select calculation paths. These
synthetic cases do not establish eligibility.

The runner uses each program's own blank template. It passes wages to Form 8959
and interest and wages plus interest (modified AGI for these cases) to Form
8960. It carries both results through Schedule 2 into the standalone 1040.
It checks the values read back by OTS before comparing AGI, taxable income,
Additional Medicare Tax, net investment income tax and total tax with the
graph. It compares the printed amounts directly, with no tolerance.

## Investigating a difference

Start with the inputs and the transfers between forms. Then use the
[contributor evidence rules](../../docs/contributor-standards.md) to check the
disputed calculation against the official form for that year. Agreement alone
cannot establish the correct tax. Preserve a reproducible case for each
confirmed defect and follow the [upstream policy](../../AGENTS.md) for OTS defects.

## Tax year 2026

Keep production support graph-only. Validate against official sources as they
become available. When upstream publishes a 2026 release, obtain its archive
separately for testing, verify its provenance and pin its digest. Review the
templates, filing statuses, line transfers and boundaries for that edition
before adding a separate comparison. Keep historical comparisons reproducible.
OTS availability does not gate a release.
