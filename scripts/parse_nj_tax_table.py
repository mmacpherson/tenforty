"""Parse the NJ-1040 Tax Table (pdftotext -layout of the instructions) into CSV rows."""

import re
import sys
from itertools import pairwise
from pathlib import Path

NUMBER = re.compile(r"\d{1,3}(?:,\d{3})*")
ROW = 50


def rows(text):
    """Return each (at least, less than, status 1 or 3, status 2, 4 or 5) row."""
    found = set()
    in_table = False
    for line in text.splitlines():
        if "NEW JERSEY TAX TABLE" in line:
            in_table = True
        if not in_table or re.search(r"[A-Za-z]", line):
            continue
        numbers = [int(n.replace(",", "")) for n in NUMBER.findall(line)]
        if len(numbers) % 4 or not numbers:
            continue
        blocks = [tuple(numbers[i : i + 4]) for i in range(0, len(numbers), 4)]
        if all(low + ROW == high for low, high, _, _ in blocks):
            found.update(blocks)
    return sorted(found)


def main(path, year, url, sha):
    """Print the CSV fixture for one year's table, checking it is contiguous."""
    table = rows(Path(path).read_text(encoding="utf-8"))
    assert table[0][0] == 0, table[0]
    for previous, current in pairwise(table):
        assert current[0] == previous[1], (previous, current)
    assert table[-1][1] == 100_000, table[-1]
    print(
        f"# {year} New Jersey Tax Table (NJ-1040 line 43, line 42 taxable income less than $100,000), parsed by script"
    )
    print(f"# source_url: {url}")
    print(f"# source_sha256: {sha}")
    print("# parsed_from: pdftotext -layout, scripts/parse_nj_tax_table.py")
    print("# retrieved_on: 2026-12-16")
    print(
        "# rows are 'At least' and 'But less than'; columns are filing status 1 or 3, and 2, 4 or 5"
    )
    print("at_least,less_than,single_or_mfs,mfj_hoh_qw")
    for row in table:
        print(",".join(map(str, row)))
    print(len(table), file=sys.stderr)


main(*sys.argv[1:])
