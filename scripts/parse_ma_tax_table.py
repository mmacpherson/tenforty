"""Parse the Massachusetts Income Tax Table at the 5.0% rate from the official PDF.

Usage: python scripts/parse_ma_tax_table.py YEAR PDF PAGE SOURCE_URL > CSV

Reads the page with ``pdftotext -layout`` and takes every row of the six
column groups as printed: "More than", "But not more than", "TAX". Nothing is
computed; the rows are checked only for gaps and overlaps.
"""

import datetime
import hashlib
import itertools
import re
import subprocess
import sys
from pathlib import Path

AMOUNT = r"(?:\$\s*)?([\d,]+)"
ROW = re.compile(rf"{AMOUNT}\s+{AMOUNT}\s+{AMOUNT}")


def _amount(text: str) -> int:
    return int(text.replace(",", ""))


def parse(text: str) -> list[tuple[int, int, int]]:
    """Return (more_than, not_more_than, tax) rows in income order."""
    rows = []
    for line in text.splitlines():
        found = ROW.findall(line)
        if len(found) < 2:
            continue
        rows.extend(tuple(_amount(part) for part in triple) for triple in found)
    rows.sort()
    for (_, upper, _), (lower, _, _) in itertools.pairwise(rows):
        if upper != lower:
            raise ValueError(f"gap or overlap at {upper} / {lower}")
    return rows


def main() -> None:
    year, pdf, page, url = sys.argv[1:5]
    text = subprocess.run(
        ["pdftotext", "-f", page, "-l", page, "-layout", pdf, "-"],
        check=True,
        capture_output=True,
        text=True,
    ).stdout
    rows = parse(text)
    digest = hashlib.sha256(Path(pdf).read_bytes()).hexdigest()
    print(
        f"# {year} Massachusetts Income Tax Table at the 5.0% Rate "
        "(Form 1 line 22, line 21 of not more than $24,000), parsed by "
        "scripts/parse_ma_tax_table.py"
    )
    print(f"# source_url: {url}")
    print(f"# source_sha256: {digest}")
    print(f"# source_pdf_pages: {page}")
    print(f"# parsed_on: {datetime.date.today().isoformat()}")
    print(
        "# printed note: if your 5.0% income for the tax table is less than $10, "
        "your tax is 0"
    )
    print("more_than,not_more_than,tax")
    for row in rows:
        print(",".join(str(value) for value in row))


if __name__ == "__main__":
    main()
