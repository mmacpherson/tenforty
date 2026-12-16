"""Parse the FTB California Tax Table (pdftotext -layout) into CSV rows."""

import re
import sys
from itertools import pairwise
from pathlib import Path

NUMBER = re.compile(r"\$?(\d{1,3}(?:,\d{3})*)")


def rows(text):
    """Return each (at least, but not over, columns 1-3) row of the table text."""
    found = []
    for line in text.splitlines():
        numeric_part = re.split(r"[A-Za-z]", line, maxsplit=1)[0]
        numbers = [int(n.replace(",", "")) for n in NUMBER.findall(numeric_part)]
        if len(numbers) not in (5, 10, 15):
            continue
        for i in range(0, len(numbers), 5):
            found.append(tuple(numbers[i : i + 5]))
    return sorted(set(found))


def main(path, year, url, sha):
    """Print the CSV fixture for one year's table, checking it is contiguous."""
    table = rows(Path(path).read_text(encoding="utf-8"))
    assert table[0][0] == 1, table[0]
    for previous, current in pairwise(table):
        assert current[0] == previous[1] + 1, (previous, current)
    assert table[-1][1] == 100_000, table[-1]
    print(
        f"# {year} California Tax Table (Form 540 line 31, taxable income $100,000 or less), parsed by script"
    )
    print(f"# source_url: {url}")
    print(f"# source_sha256: {sha}")
    print("# parsed_from: pdftotext -layout, scripts/parse_ca_tax_table.py")
    print("# retrieved_on: 2026-12-16")
    print("# rows are inclusive whole-dollar ranges: 'At Least' and 'But Not Over'")
    print("at_least,but_not_over,single_or_mfs,mfj_or_qss,head_of_household")
    for row in table:
        print(",".join(map(str, row)))
    print(len(table), file=sys.stderr)


main(*sys.argv[1:])
