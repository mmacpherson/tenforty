"""Parse the New York State Tax Table (IT-201 instructions web page) to CSV."""

import re
import sys
from html.parser import HTMLParser
from itertools import pairwise
from pathlib import Path

TABLE_CEILING = 65_000


class _Cells(HTMLParser):
    """Collect the text of each table row's cells, in document order."""

    def __init__(self):
        super().__init__()
        self.rows: list[list[str]] = []
        self._row: list[str] | None = None
        self._cell: list[str] | None = None

    def handle_starttag(self, tag, attrs):
        if tag == "tr":
            self._row = []
        elif tag in ("td", "th") and self._row is not None:
            self._cell = []

    def handle_endtag(self, tag):
        if tag in ("td", "th") and self._cell is not None and self._row is not None:
            self._row.append(" ".join("".join(self._cell).split()))
            self._cell = None
        elif tag == "tr" and self._row is not None:
            self.rows.append(self._row)
            self._row = None

    def handle_data(self, data):
        if self._cell is not None:
            self._cell.append(data)


def _amount(text: str) -> int | None:
    match = re.fullmatch(r"\$?([\d,]+)", text)
    return int(match.group(1).replace(",", "")) if match else None


def rows(html: str) -> list[tuple[int, int, int, int, int]]:
    """Return the New York State table's (at least, less than, S/MFS, MFJ, HoH) rows."""
    parser = _Cells()
    parser.feed(html)
    found = []
    for cells in parser.rows:
        numbers = [_amount(cell) for cell in cells if cell]
        if len(numbers) != 5 or None in numbers:
            continue
        found.append(tuple(numbers))
        if numbers[1] == TABLE_CEILING:
            break
    return found


def main(path, year, url, sha):
    """Print the CSV fixture for one year's table, checking it is contiguous."""
    table = rows(Path(path).read_text(encoding="utf-8"))
    assert table[0][0] == 0, table[0]
    for previous, current in pairwise(table):
        assert current[0] == previous[1], (previous, current)
    assert table[-1][1] == TABLE_CEILING, table[-1]
    print(
        f"# {year} New York State Tax Table (IT-201 line 39, taxable income "
        "under $65,000), parsed by script"
    )
    print(f"# source_url: {url}")
    print(f"# source_sha256: {sha}")
    print("# parsed_from: HTML table cells, scripts/parse_ny_tax_table.py")
    print("# retrieved_on: 2026-12-16")
    print("# rows are half-open: 'At least' and 'But less than'")
    print("at_least,less_than,single_or_mfs,mfj_or_qss,head_of_household")
    for row in table:
        print(",".join(map(str, row)))
    print(len(table), file=sys.stderr)


if __name__ == "__main__":
    main(*sys.argv[1:])
