# New York IT-201, 2024 and 2025: line 39 methods, dependents and itemizing

Evidence kind: **Independent derivation.** Derived 2026-12-16 from official NYS
Department of Taxation and Finance and IRS documents only, with no repository
access and no tax software output. Two open-weight models ran it cold
(GLM-5.3-Flash and DeepSeek-V4.1-Flash-1017). They disagreed on 2024 line 36
and on worksheet line 4, so the conductor (Claude Fable 5.2) adjudicated from the
same documents, recomputing line 39 of every case except N12. The verbatim
task, source index, adjudication and both submissions are archived in
[`ny-2024-2025-line39-worksheets/`](ny-2024-2025-line39-worksheets/); the
repository's formatters normalize only trailing whitespace and final newlines.
`adjudication.md` is the authority for the figures below.

Which submission supplies each case's full set of lines: N1, N2 and N5 to N12,
GLM-5.3-Flash's primary answer; N3, DeepSeek's primary answer; N4, DeepSeek's
alternate reading (line 36 = 1,000).

## Figures pinned

`state_taxable_income` is IT-201 line 37 (copied to line 38) and
`state_total_tax` is line 46.

| Case | Year | Status | Inputs | Line 38 | Line 39 | Line 46 | Method |
| --- | --- | --- | --- | ---: | ---: | ---: | --- |
| N1 | 2025 | MFJ | wages 130,000; 2 dependents | 111,950 | 5,973 | 5,973 | Worksheet 1 |
| N2 | 2024 | MFJ | wages 130,000; 2 dependents | 111,950 | 5,973 | 5,973 | Worksheet 1 |
| N3 | 2025 | Single | wages 120,000 | 112,000 | 6,292 | 6,292 | Worksheet 7 |
| N4 | 2024 | HoH | wages 140,000; 1 dependent | 127,800 | 7,390 | 7,390 | Worksheet 12 |
| N5 | 2025 | Single | wages 400,000 | 392,000 | 26,852 | 26,852 | Worksheet 8 |
| N6 | 2025 | MFJ | wages 360,000; IT-196 line 49 30,000 | 330,000 | 21,880 | 21,880 | Worksheet 3 |
| N7 | 2024 | HoH | wages 300,000; 1 dependent | 287,800 | 18,831 (or 18,830) | 18,831 (or 18,830) | Worksheet 13 |
| N8 | 2025 | Single | wages 160,000 | 152,000 | 9,120 | 9,120 | Worksheet 7, flat 6% |
| N9 | 2024 | Single | wages 90,000; IT-196 line 49 20,000 | 70,000 | 3,686 | 3,686 | Rate schedule (exactly 3,685.50) |
| N10 | 2025 | MFJ | wages 100,000; 3 dependents | 80,950 | 4,120 | 4,120 | Rate schedule |
| N11 | 2024 | QSS | wages 115,000; 1 dependent | 97,950 | 5,104 | 5,104 | Worksheet 1 |
| N12 | 2025 | Single | wages 16,000 | 8,000 | 321 | 276 | Tax table; household credit 45 |

## Rounding

The worksheets state one rounding rule: the phase-in ratio goes to four
decimal places. IT-201-I p. 2 (identical wording in 2024 and 2025): "When you
enter amounts on your return, enter whole dollar amounts only. This includes
amounts on any credit forms, schedules, or other forms you submit with your New
York State return." Worksheets are not submitted, so only the result carried to
line 39 is rounded, half up. N7 is the one case where rounding every worksheet
money line changes line 39 (18,830 instead of 18,831): 18,831 is the primary
outcome and 18,830 a permitted alternative.

N12's line 39 is the 2025 table row 8,000-8,050 (Single 321), checked against
`tests/fixtures/ny_tax_table/ny_tax_table_2025.csv` before any comparison with
the graph.
