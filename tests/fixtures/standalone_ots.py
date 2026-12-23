"""Optional federal comparison against the stock OTS executable on Linux x86-64."""

import hashlib
import io
import json
import re
import subprocess
import tarfile
from decimal import Decimal
from pathlib import Path
from tempfile import TemporaryDirectory

from tenforty import evaluate_return

RELEASE = "OpenTaxSolver2025_23.06_linux64"
ARCHIVE = (
    Path(__file__).resolve().parents[2] / "ots" / "ots-releases" / f"{RELEASE}.tgz"
)
SHA256 = "0cc7e54030afb215399967df597b66704a879be0d746344e0e47f23e418e5e6b"
FIELDS = {
    "L11a": "federal_adjusted_gross_income",
    "L15": "federal_taxable_income",
    "L24": "federal_total_tax",
}
# Probe the Tax Table / worksheet transition under each standard deduction.
STATUSES = {
    "Single": 15750,
    "Married/Joint": 31500,
    "Married/Sep": 15750,
    "Head_of_House": 23625,
    "Widow(er)": 31500,
}


FORMS = {
    "1040": ("taxsolve_US_1040_2025", "US_1040"),
    "8959": ("taxsolve_f8959_2025", "Form_8959"),
    "8960": ("taxsolve_f8960_2025", "Form_8960"),
}


def prepare(directory: Path) -> dict[str, tuple[Path, str]]:
    """Verify the release and copy only the selected binaries and blank templates."""
    data = ARCHIVE.read_bytes()
    if hashlib.sha256(data).hexdigest() != SHA256:
        raise ValueError(f"Unexpected archive digest for {RELEASE}")
    forms = {}
    with tarfile.open(fileobj=io.BytesIO(data)) as archive:
        for form, (name, folder) in FORMS.items():
            executable = archive.extractfile(f"{RELEASE}/bin/{name}")
            template = archive.extractfile(
                f"{RELEASE}/tax_form_files/{folder}/{folder}_template.txt"
            )
            if executable is None or template is None:
                raise ValueError(f"Missing upstream binary or template for {form}")
            binary = directory / name
            binary.write_bytes(executable.read())
            binary.chmod(0o700)
            forms[form] = binary, template.read().decode("ascii")
    return forms


def replace_once(template: str, pattern: str, replacement: str) -> str:
    """Reject template drift that could silently drop an input."""
    template, count = re.subn(pattern, replacement, template, flags=re.MULTILINE)
    if count != 1:
        raise ValueError(f"Expected one template match for {pattern}")
    return template


def render(template: str, status: str, amounts: dict[str, int | Decimal]) -> str:
    """Fill a synthetic return using the original OTS field order."""
    if template.startswith("Title:  US Federal 1040"):
        template = replace_once(template, r"^Status[ \t]+Single\b", f"Status {status}")
    else:
        template = replace_once(template, r"^YourName:$", "YourName: Synthetic")
        template = replace_once(template, r"^YourSocSec#:$", "YourSocSec#: 000-00-0000")
        template = replace_once(template, r"^Status ", f"Status {status} ")
        if template.startswith("Title: 2025 Form 8960"):
            template = replace_once(template, r"^Entity ", "Entity Individual ")
            for key in ("Sec6013g", "Sec6013h", "Sec1141_10g"):
                template = replace_once(template, rf"^{key} ", f"{key} N ")
    for line, amount in amounts.items():
        template = replace_once(template, rf"^{line}\s*;", f"{line} {amount} ;")
    return template


def parse(
    output: str, status: str, inputs: dict[str, int | Decimal], lines: tuple[str, ...]
) -> dict[str, Decimal]:
    """Require unambiguous output and verify every amount the program read."""
    if re.findall(r"^Status = (\S+)", output, re.MULTILINE) != [status]:
        raise ValueError("OTS filing status mismatch")
    values = {}
    for line in (*inputs, *lines):
        matches = re.findall(rf"^{line} = [ \t]*(\S+)", output, re.MULTILINE)
        if len(matches) != 1 or not re.fullmatch(r"-?\d+\.\d\d", matches[0]):
            raise ValueError(f"Expected one dollar amount for {line}, got {matches}")
        values[line] = Decimal(matches[0])
        if line in inputs and values[line] != inputs[line]:
            raise ValueError(f"OTS input mismatch for {line}")
    return {line: values[line] for line in lines}


def run_form(
    form: tuple[Path, str], status: str, amounts: dict[str, int | Decimal], *lines: str
) -> dict[str, Decimal]:
    """Run one form in a fresh directory so stale output can never match."""
    binary, template = form
    with TemporaryDirectory() as work:
        path = Path(work) / "case.txt"
        path.write_text(render(template, status, amounts), encoding="ascii")
        completed = subprocess.run(
            [str(binary), path.name],
            cwd=work,
            check=True,
            timeout=10,
            capture_output=True,
            text=True,
        )
        if "ERROR" in completed.stdout or completed.stderr:
            raise ValueError(
                f"{binary.name} failed: {completed.stdout} {completed.stderr}"
            )
        output = path.with_name("case_out.txt").read_text(encoding="ascii")
    return parse(output, status, amounts, lines)


def compare(
    forms: dict[str, tuple[Path, str]], status: str, wages: int, interest: int
) -> dict:
    """Compare the same household through two independent input mappings."""
    medicare = run_form(forms["8959"], status, {"L1": wages}, "L18")["L18"]
    niit = run_form(
        forms["8960"], status, {"L1": interest, "L13": wages + interest}, "L17"
    )["L17"]
    amounts: dict[str, int | Decimal] = {"L1a": wages, "L2b": interest}
    # The 1040 output omits zero-valued Schedule 2 entries.
    if medicare:
        amounts["S2_11"] = medicare
    if niit:
        amounts["S2_12"] = niit
    lines = run_form(forms["1040"], status, amounts, *FIELDS, "L23")
    if lines["L23"] != medicare + niit:
        raise ValueError("Schedule 2 did not carry to Form 1040")
    ots = {field: lines[line] for line, field in FIELDS.items()}
    ots.update(federal_additional_medicare_tax=medicare, federal_niit=niit)
    inputs = dict(
        year=2025,
        filing_status=status,
        w2_income=wages,
        taxable_interest=interest,
        eitc_eligible=False,
    )
    result = evaluate_return(**inputs, backend="graph")
    graph = {name: Decimal(str(getattr(result, name))) for name in ots}
    return {
        "inputs": inputs,
        "ots": ots,
        "graph": graph,
        "differences": [name for name in ots if ots[name] != graph[name]],
    }


def main() -> int:
    """Write the entire comparison and return nonzero for any discrepancy."""
    rows = []
    with TemporaryDirectory() as directory:
        forms = prepare(Path(directory))
        for status, deduction in STATUSES.items():
            for income in (
                50000,
                100000,
                99999 + deduction,
                100000 + deduction,
                100001 + deduction,
                180000,
                350000,
            ):
                for interest in (0, 250):
                    rows.append(compare(forms, status, income - interest, interest))
    print(
        json.dumps({"release": RELEASE, "sha256": SHA256, "cases": rows}, default=str)
    )
    return int(any(row["differences"] for row in rows))


if __name__ == "__main__":
    raise SystemExit(main())
