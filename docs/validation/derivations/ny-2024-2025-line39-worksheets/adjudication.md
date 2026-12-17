# New York IT-201 line 39: adjudication of two blind derivations (2026-12-16)

Derivers: DeepSeek-V4.1-Flash-1017 and GLM-5.3-Flash, separately, from the official documents in sources/INDEX.md
only. Adjudicator: Claude Fable 5.2, from the same documents, by recomputing line 39 of all 12 cases except N12
(a tax table row) from the printed rate schedules and worksheet constants. No tenforty output was used.

| Case | Year | Line 38 | Line 39 | Method | Derivers |
|---|---|---:|---:|---|---|
| N1 | 2025 | 111,950 | 5,973 | Worksheet 1 | agree |
| N2 | 2024 | 111,950 | 5,973 | Worksheet 1 | GLM; DeepSeek gives it as its alternate |
| N3 | 2025 | 112,000 | 6,292 | Worksheet 7 | DeepSeek; GLM wrong on worksheet line 4 |
| N4 | 2024 | 127,800 | 7,390 | Worksheet 12 | DeepSeek's alternate; neither primary answer is right |
| N5 | 2025 | 392,000 | 26,852 | Worksheet 8 | agree |
| N6 | 2025 | 330,000 | 21,880 | Worksheet 3 | agree |
| N7 | 2024 | 287,800 | 18,831 (or 18,830) | Worksheet 13 | GLM; DeepSeek gives it as its alternate |
| N8 | 2025 | 152,000 | 9,120 | Worksheet 7, flat 6% | agree |
| N9 | 2024 | 70,000 | 3,686 | rate schedule (exactly 3,685.50) | agree |
| N10 | 2025 | 80,950 | 4,120 | rate schedule | agree |
| N11 | 2024 | 97,950 | 5,104 | Worksheet 1 | GLM; DeepSeek gives it as its alternate |
| N12 | 2025 | 8,000 | 321 | tax table row; line 40 credit 45, line 46 276 | agree, not recomputed |

## Disagreement 1: 2024 line 36 (N2, N4, N7, N11)
DeepSeek entered the number of dependents. Line 36 is that number times $1,000. The 2024 Form IT-201 preprints
"000.00" in the line 36 box, and IT-201-I (2024) p. 11 says "The value of each New York State dependent exemption is
$1,000."

## Disagreement 2: worksheet line 4 (N3, N4)
GLM stayed in the 5.5% bracket. IT-201-I p. 33 in both years:
- Single: "80,650 to 215,400: 4,271 plus 6%". N3: 4,271 + 6% x 31,350 = 6,152. Worksheet 7: 6,720 - 6,152 = 568;
  568 x .2470 = 140.296; total 6,292.296.
- Head of household: "107,650 to 269,300: 5,672 plus 6%". N4: 5,672 + 6% x 20,150 = 6,881. Worksheet 12:
  7,668 - 6,881 = 787; 787 x .6470 = 509.189; total 7,390.189.

## Open point: rounding worksheet lines
The worksheets state one rounding rule: line 8 (worksheets 3, 8, 13) or the matching ratio line goes to four decimal
places. "Enter whole dollar amounts" is about entries on the return. The primary figures round only the result carried
to line 39. Rounding every money line gives the same line 39 in every worksheet case except N7: 16,638 + 787 + 1,405 =
18,830, against 16,638.25 + 787 + 1,405.446 = 18,830.696, which rounds to 18,831.
