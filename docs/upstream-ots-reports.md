# Upstream OpenTaxSolver reports

tenforty vendors OpenTaxSolver unmodified. When we find an issue in OTS itself
we report it upstream rather than patching our copy — see `AGENTS.md`. This
file is the staging area for those reports: what we found, how we verified it,
and the text to send.

**Sending status.** Mike sent report 2 on 2026-06-08. The maintainer
acknowledged it on 2026-06-29. [OpenTaxSolver 2025 v23.07](https://opentaxsolver.sourceforge.net/download2025.html)
includes the Arizona fix for 2025 and corrects report 12. Leave both out of
the next email. Mike sends the remaining reports after review.

**Pending from the November 4 bundle** are reports 1, 4–11 and 13–18. Reports 22 and 23 (2026-11-07 and later), 24-26 (2026-12-18), 28-31 (2026-12-24) and 32-33 (2026-12-25) are newer and not yet in that bundle. Report 3 is withdrawn
(our own error). Report 9 was rewritten on 2026-12-18: its worksheet 10 and 11
items are now reproduced end to end. The "Pending adjudication" section at the end lists
OTS-vs-Tax-Calculator disagreements that are **not** yet established as OTS
defects; leave them out of the email.

Maintainer: Aston Roberts (OpenTaxSolver).

---

## 1. 2024 Head-of-Household 32% bracket floor is $191,150; should be $191,950

**Release:** OpenTaxSolver2024_22.06
**Files:**
- `src/taxsolve_US_1040_2024.c:84`
- `src/taxsolve_f2210_2024.c:55` (second copy of the same table)
- `src/archive/taxsolve_US_1040_2024_01_07_2025.c:84`

The Head-of-Household row of `brkpt` begins the 32% bracket at `191150.0`:

```c
{ 0.0,  11600.0,  47150.0, 100525.0, 191950.0, 243725.0, 609350.0, 9e19 },  /* Single */
{ 0.0,  23200.0,  94300.0, 201050.0, 383900.0, 487450.0, 731201.0, 9e19 },  /* Married, filing jointly. */
{ 0.0,  11600.0,  47150.0, 100525.0, 191950.0, 243725.0, 365600.0, 9e19 },  /* Married, filing separate. */
{ 0.0,  16550.0,  63100.0, 100500.0, 191150.0, 243700.0, 609350.0, 9e19 },  /* Head of Household. */
```

IRS Rev. Proc. 2023-34 puts the 2024 Head-of-Household 32% bracket at
**$191,950** — the same figure Single and Married-filing-separately already
carry correctly in the rows above. It looks like a digit transposition
(191,150 vs 191,950) confined to the one row.

Two details that support this reading:

- **The same file already uses $191,950 for Head of Household elsewhere.** In
  `sched_D_tax_worksheet()`, the step that caps income at the start of the 32%
  bracket reads:

  ```c
  case HEAD_OF_HOUSEHOLD:                     ws[19] = smallerof( ws[1], 191950.0 );  break;
  ```

  (`taxsolve_US_1040_2024.c:1473`). So the release carries both figures for the
  same boundary — the correct one in the worksheet, the transposed one in the
  bracket table.
- **The 2025 table is correct**, so this is isolated to 2024.

**Effect:** a flat **$64.00** overcharge (32% − 24% = 8%, applied to the $800
of income misclassified into the higher bracket) on every 2024
Head-of-Household return with taxable income at or above the true boundary.

**How we found it:** differential testing against two independent engines. Both
the PSL Tax-Calculator and our own independent implementation produce the IRS
figure; OTS was the odd one out, and the revenue procedure confirmed the
majority. Bisecting OTS's marginal rate locates the boundary at exactly
$191,150.

Note the fix is needed in **two** places — `taxsolve_f2210_2024.c` carries its
own copy of the 2024 rate table with the same bad row.

---

## 2. `getAZStdDedAmt()` reads out of bounds for Widow(er) filers

**Reported and acknowledged.** In v23.07, `taxsolve_AZ_140_2025.c` has six
rows and uses the Head of Household amount ($23,625) for status 5. The 2023
and 2024 releases require separate checks. Keep OTS-P5 for the versions
vendored here.

**Releases:** OpenTaxSolver2023_21.06, OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06
**Files:**
- `src/taxsolve_AZ_140_2023.c:32`
- `src/taxsolve_AZ_140_2024.c:50`
- `src/taxsolve_AZ_140_2025.c:50`

```c
double getAZStdDedAmt()
{
	double azStdDedAmt[5][1]={				/* Updated for 2024. */
			{0.0},
			{ 14600.0 },  /* Single */
			{ 29200.0 },  /* Married, filing jointly. */
			{ 14600.0 },  /* Married, filing separate. */
			{ 21900.0 }   /* Head of Household. */
			     };
	return azStdDedAmt[status][0];
}
```

The table has five rows (valid indices 0–4) and is indexed by `status`. But
`WIDOW` is **5** (`taxsolve_get_fed_return_data.c:41`), and
`taxsolve_get_fed_return_data.c:541` assigns `status = WIDOW` whenever the
federal return says `Widow`. So an Arizona return for a qualifying widow(er)
reads one element past the end of the array.

This is undefined behaviour, and it behaves like it. Building the identical
source on two platforms, the read returned:

| platform | value returned | resulting AZ state taxable income, 2024, $50k W-2 |
|---|---|---|
| Linux (x86-64) | `0.0` | `$50,000.00` — the standard deduction silently vanishes |
| macOS | garbage | `1.583028576620421e+85` |

Correct result for that return is `$28,100.00` of state taxable income
(`$702.50` tax), using the Head-of-Household deduction.

**Suggested fix:** add a sixth row carrying the Head-of-Household amount.
Arizona Form 140 has no Widow(er) checkbox — AZ DOR instructions have a
qualifying widow(er) file as Head of Household, and the form's own checkbox
logic in the same file (`taxsolve_AZ_140_2024.c:194`) handles only MFJ, HoH,
MFS and Single, with no Widow(er) branch. So Head of Household is both the
in-bounds fix and the substantively correct figure:

```c
	double azStdDedAmt[6][1]={				/* Updated for 2024. */
			{0.0},
			{ 14600.0 },  /* Single */
			{ 29200.0 },  /* Married, filing jointly. */
			{ 14600.0 },  /* Married, filing separate. */
			{ 21900.0 },  /* Head of Household. */
			{ 21900.0 }   /* Widow(er) - AZ maps QW to HoH. */
			     };
```

The same shape applies to 2023 (`20800.0`) and 2025 (`23625.0`).

**Note on our copy:** because this one is a memory-safety defect rather than a
tax-logic disagreement, we do apply it locally, as a narrow and documented
exception, via `patch_az_widow_std_deduction` in `ots/amalgamate.py` (registry entry
OTS-P5, `docs/ots-patches.md`). We would
much rather drop that patch and track the release.

---

## 3. ~~Form 6251 line 1 goes negative when Form 1040 taxable income is zero~~ — WITHDRAWN, do not send

Withdrawn before sending. This draft claimed Form 6251 line 1 is the floored
Form 1040 line 15. The form says otherwise: when line 15 is zero, line 1 is line
11 less line 14, "If less than zero, enter as a negative amount" (2024 line 1;
2025 line 1b). OTS's `amtws[1] = L[11] - L[14]` fallback is exactly that rule,
and its $29,718.00 on the Head-of-Household reproducer is correct. The floored
reading was a defect in tenforty's own graph backend, fixed by `tenforty-nng`;
see F22 in `docs/taxcalc-differential-audit.md`.

---

## 4. The 2024 Form 6251 MFS line-4 rule uses 2023 constants

**Release:** OpenTaxSolver2024_22.06
**File:** `src/taxsolve_US_1040_2024.c`,
`form6251_AlternativeMinimumTax`

OpenTaxSolver implements the special high-income married-filing-separately
increase, but the 2024 routine starts it at $831,150 and caps it at $63,250:

```c
if ((status == MARRIED_FILING_SEPARATE) && (amtws[4] > 831150.0))
  {
   if (amtws[4] > 1084150.0)
    amtws[4] = amtws[4] + 63250.0;
   else
    amtws[4] = amtws[4] + 0.25 * (amtws[4] - 831150.0);
  }
```

Those are the 2023 amounts. The 2024 Form 6251 instructions use a threshold of
**$875,950**, a terminal point of **$1,142,550**, and a cap of **$66,650**.
The routine's exemption logic immediately below already carries the correct
2024 $875,950 terminal threshold and $66,650 exemption, so the file is
internally inconsistent.

**Reproducer:** 2024 married filing separately, $750,000 wages, standard
deduction, and a $300,000 ISO adjustment. Pre-increase AMTI is $1,050,000.

| implementation | line-4 addition | AMT |
|---|---:|---:|
| official 2024 rule | $43,512.50 | **$68,696.75** |
| OpenTaxSolver2024_22.06 | $54,712.50 | **$71,832.75** |

The $3,136 overstatement is 28% of the $11,200 excessive addition. The 2025
OTS routine has the correct current-year constants, so the problem is confined
to the 2024 release.

We have not patched the vendored source because this is a tax-logic change. A
strict-xfail records it until an upstream release carries the corrected table.

---

## 5. Form 6251 loses qualified dividends when regular taxable income is zero

**Releases:** OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06
**Files:**
- `src/taxsolve_US_1040_2024.c`
- `src/taxsolve_US_1040_2025.c`

The 1040 routine deliberately skips its qualified-dividend and Schedule D tax
worksheets when regular taxable income is zero:

```c
if (L[15] <= 0.0)
  {
   /* Do not use QDCGT or Schedule D Tax Worksheets. */
  }
else if (Do_QDCGTW)
  capgains_qualdividends_worksheets(status);
```

Form 6251 Part III still uses the worksheet arrays when qualified dividends or
capital gains are present:

```c
if ((L[7] != 0.0) || (L3a != 0.0)
    || ((SchedD[15] > 0.0) && (SchedD[16] > 0.0)))
  {
   amtws[13] = largerof(qcgws[4], ws_sched_D[13]);
   /* ... */
  }
```

Because the skipped worksheets never populate `qcgws`, Part III sees no
preferential income and applies the ordinary AMT rate to the entire base.

**Minimal reproducer:** 2024 Head of Household, under age 65, a $200,000 ISO
adjustment on `AMTws3`, and ordinary dividends all reported as qualified.

| qualified dividends | regular taxable income | OpenTaxSolver AMT | correct AMT |
|---:|---:|---:|---:|
| $21,900 | $0 | **$35,412.00** | **$29,718.00** |
| $21,901 | $1 | **$29,718.00** | **$29,718.00** |

At exactly the $21,900 standard deduction, Form 6251 line 1 is zero. The
$5,694 AMT drop caused by adding one dollar of income therefore isolates this
issue: $5,694 is exactly 26% of the $21,900 qualified dividend. The cliff occurs
precisely where the regular-tax preferential worksheet starts running. The same
boundary reproduces in 2025, where OTS falls from $35,236.50 to $29,094.00
between $0 and $1 of regular taxable income.

The original differential witness used $17,322 of qualified dividends, where
Form 6251 line 1 is -$4,578:

| quantity | Form 6251 | OpenTaxSolver2024_22.06 |
|---|---:|---:|
| AMT taxable income | $131,622.00 | $131,622.00 |
| preferential income recognized | $17,322.00 | $0.00 |
| ordinary AMT income | $114,300.00 | $131,622.00 |
| AMT | **$29,718.00** | **$34,221.72** |

The AMT base agrees; skipping the preferential worksheet adds exactly
$4,503.72, or 26% of the $17,322 qualified dividend.

**Suggested fix:** make the preferential-income inputs required by Form 6251
Part III available independently of whether the regular-tax worksheet itself
is applicable. Calling the regular worksheet unconditionally may not match its
instructions; deriving or initializing the Part III inputs inside the AMT path
would avoid coupling them to Form 1040 line 15.

We have not patched the vendored source because this changes a computed tax
figure. A strict-xfail records the defect until an upstream release carries a
correction.

---

## 6. NC D-400 line 15 can go negative (finding NC-OTS-NEGATIVE-TAX)

**Releases:** OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06
**Files:**
- `src/taxsolve_NC_D400_2024.c:341`
- `src/taxsolve_NC_D400_2025.c:323`

```c
 L[12] = L[8] - L12a;

 L[14] = L[13] * L[12];		 /* NC Taxable Income. */

 L[15] = flat_tax_rate * L[14];	 /* NC Income Tax. */
```

The 2024 D-400 (web-fill version, https://www.ncdor.gov/2024-d-400-web-fill-version/open,
p.1) reads, for line 15: "Multiply Line 14 by 4.5% (0.0450). If zero or less,
enter a zero." The D-401 instructions say the same for 2024 and 2025
(https://www.ncdor.gov/2024-d-401-individual-income-tax-instructions/open, p.14).
As far as we can tell, the code above multiplies without that floor. A negative
line 14 therefore produces a negative tax on line 15, which then carries to
line 17.

The negative line 14 itself appears to be intended. D-401 p.14 says: "If North
Carolina taxable income is negative, enter the amount on Line 14 and fill in
the circle." So we are only raising the line 15 tax.

**Minimal reproducer:** 2024, Single, no income. OTS reports income tax of
**-$573.75** (4.5% of -$12,750). Per line 15 we would have expected $0. The
2025 release behaves the same way at 4.25% (-$541.88).

**Possible fix:** floor line 15, e.g.
`L[15] = NotLessThanZero( flat_tax_rate * L[14] );`.

**Possibly related, noticed in passing (not verified against a return):** in the
Single / Married-filing-separately branch of the child deduction table
(`taxsolve_NC_D400_2024.c:323`, `taxsolve_NC_D400_2025.c:305`), the fourth row
reads `if (L[6] <= 500000.0)`. Next to the neighbouring 40,000 and 60,000 rows,
it looks like it may have been meant as 50,000.

We have not patched the vendored source, because this changes a computed tax
figure. A strict-xfail legal-value witness and a bounded parity signature
(`tests/parity/`) record it until an upstream release carries a correction.

---

## 7. VA 760: tax is not zeroed below the filing threshold (finding VA-OTS-BELOW-THRESHOLD)

**Releases:** OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06
**Files:**
- `src/taxsolve_VA_760_2024.c:313`, `:333`, `:404`
- `src/taxsolve_VA_760_2025.c:359`, `:371`, `:451`

The 2024 Form 760 instructions
(https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf,
PDF p.41, printed p.34) say, directly above the tax rate schedule: "If your
Virginia Adjusted Gross Income is less than the filing threshold, do not use
the rate schedule or tax table below. Enter $0 as your tax instead." The
thresholds are $11,950 (single, married filing separately) and $23,900
(married filing jointly) (PDF p.9 and p.17). The 2025 instructions say the same
(PDF p.41).

The program does notice the condition:

```c
 if (L[9] < min2file)
  {
   fprintf(outfile,"\nYour VAGI is less than the minimum required to file a return.\n");
   ...
    fprintf(outfile,"You do not need to file return.  Your VA Tax is zero.\n");
  }
```

As far as we can tell, though, lines 16 and 18 keep the rate-schedule tax.
Line 18 is computed as `L[18] = L[16] - L[17];` (`taxsolve_VA_760_2024.c:333`)
before this check runs, and nothing sets it to zero afterwards.

A related case: line 15 (`L[15] = L[9] - L[14];`, `:313`) is not floored, and
`TaxRateFunction` returns 2% of a negative amount, so the tax can also go
negative. The instructions for line 15 say only "Subtract Line 14 from Line 9",
so we are not raising the negative line 15 itself. But every return where line
15 is negative is also below the filing threshold here, so its tax should be
$0 too.

**Minimal reproducers:** 2024, Married filing jointly.
- $20,000 of wages: VAGI $20,000, below $23,900. OTS reports tax of **$22.80**;
  we would have expected $0.
- No income: OTS reports **-$377.20**; we would have expected $0.

**Possible fix:** set lines 16 and 18 to zero when `L[9] < min2file`, before
the line 18 subtraction.

Not patched locally, for the same reason as report 6.

---

## 8. NY IT-201 line 39 keeps the tax table above $65,000 of taxable income (finding NY-OTS-TABLE-ABOVE-65K)

**Releases:** OpenTaxSolver2024_22.06 (the same code is in OpenTaxSolver2025_23.06)
**Files:**
- `src/taxsolve_NY_IT201_2024.c:1525`
- `src/taxsolve_NY_IT201_2025.c:1524`

```c
 if (L[33] <= 107650.0)
   L[39] = TaxRateLookup( L[38], status );
 else
   tax_computation_worksheet( status );
```

As we read the 2024 IT-201-I line 39 instructions:
- If line 33 is $107,650 or less and line 38 is **less than $65,000**, the NYS
  tax table applies.
- If line 38 is $65,000 or more, the NYS tax rate schedule applies.

`TaxRateLookup` prices taxable income at the midpoint of a $50 row and rounds
to the dollar. Under the condition above it is also used for taxable income
between $65,000 and $107,650, where the schedule would apply to the exact
amount.

**Effect:** small, at most about $2. Example: 2024 Single, $89,000 wages,
taxable income $81,000. The schedule gives $4,271 + 6% x $350 = $4,292.00,
while OTS reports $4,294 (6% of $81,025, rounded).

**Possible fix:** call `TaxRateLookup` only when `L[38] < 65000.0` and use
`TaxRateFunction` otherwise, inside the `L[33] <= 107650.0` branch.

Not patched locally, for the same reason as report 6.

---

## 9. NY IT-201: the worksheet 10 guard ends the program, and worksheet 11 uses 1.09% (plus a head-of-household typo and four 2021 worksheet slips)

**Status: draft, not sent.** Mike sends.

**Releases:** OpenTaxSolver2021_19.08 through OpenTaxSolver2025_23.06 (NY_IT201)

We first noticed the worksheet items while tracing report 8 and offered them
tentatively. Two of them we have since reproduced end to end, and they are the
serious ones; we would be grateful for a second look at all of them.

- **Worksheet 10 guard (2021-2025): `exit(1)` for single and separate filers
  with taxable income over $5,000,000.** In `tax_computation_worksheet`, the
  single / married-filing-separately branch reads

  ```c
     if ((L[33] > 107750.0) && (L[38] <= 5000000.0))
      worksheet9();
     else
     if  ((L[33] > 5000000.0) && (L[38] <= 5000000.0))
      worksheet10();
     else
      { printf("AGI Case not handled.\n"); ... exit(1); }
  ```

  (`taxsolve_NY_IT201_2021.c:1114`, `_2022.c:973`, `_2023.c:973`,
  `_2024.c:985`, `_2025.c:961`). Worksheet 9 has already taken every line 38
  up to $5,000,000, so the worksheet 10 test can never succeed, and IT-201-I
  says worksheet 10 is for line 33 over $5,000,000 (not over $25,000,000) and
  line 38 **more than** $5,000,000 (2024 IT-201-I p. 36). As written, every
  such return prints "AGI Case not handled" and exits. Reproducer: 2024
  Single, wages $5,100,000 (line 33 $5,100,000, line 38 $5,092,000): the
  program exits with status 1. Worksheet 10 gives $449,929 + 10.3% x $92,000 =
  $459,405, plus the $32,571 recapture base and the $32,500 incremental benefit
  = $524,476. Wages $5,008,000 (line 38 exactly $5,000,000) compute normally.
  The joint and head-of-household branches just above and below test
  `L[38] > 5000000.0`, so we think `<=` was meant to be `>`.
- **Worksheet 11 rate (2021-2025).** `ws[2] = 0.0109 * ws[1];`
  (`taxsolve_NY_IT201_2022.c:840`, `_2023.c:840`, `_2024.c:852`,
  `_2025.c:828`; 2021 `ws[3] = 0.0109 * ws[2];` at `:916`). IT-201-I worksheet
  11 multiplies line 38 by 10.9% (.109) (2024 p. 37), as worksheets 6 and 16
  do in the same file. Reproducer: 2025 Single, wages $30,000,000: OTS reports
  $326,912.80; the worksheet gives 10.9% x $29,992,000 = $3,269,128, ten times
  as much.
- **Head of Household, first bracket ceiling (2024, 2025).** `TaxRateFunction`
  reads `if (income <= 12080.0)` (`taxsolve_NY_IT201_2024.c:548`,
  `taxsolve_NY_IT201_2025.c:524`), but the next line computes
  `512.0 + 0.045 * (income - 12800.0)`, and `Report_bracket_info` uses 12800. It
  looks like a transposition of 12,800. For taxable income from $12,080 to
  $12,800 the tax would come out up to about $3.60 low. Not yet reproduced end
  to end.
- **2021 only: four worksheet slips.** Comparing the 2021 program with the 2021
  IT-201-I (pp. 52-56):
  - Worksheet 4 (joint, line 38 over $2,155,350): the stop test reads
    `if (ws[1] >= 5050000.0)` where the form skips lines 4-10 once line 1 is
    $2,205,350 or more. Above $2,205,350 the line 9 ratio exceeds 1. 2021
    Married/Joint, wages $4,000,000: OTS reports $2,550,603.60; the worksheet
    gives 9.65% x $3,983,950 = $384,451.18.
  - Worksheet 5 (joint, line 38 over $5,000,000): `ws[6] = ws[1] - 63086.0;`
    where line 6 is the constant $63,086. It matters only while the line 9
    ratio rounds below 1.0000, for line 33 under $5,049,997.50.
  - Worksheets 14, 15 and 16 (head of household): `ws[3] = 0.0109 * ws[2];`
    in all three, where the form prints 9.65%, 10.3% and 10.9%. 2021 Head of
    Household, wages $2,000,000: OTS reports $21,677.92; worksheet 14 gives
    9.65% x $1,988,800 = $191,919.20.
  - Worksheet 9 (single): `if (ws[1] >= 1127500.0)` where the form says
    $1,127,550, which changes the tax only for line 33 from $1,127,500 to
    $1,127,547.
  The 2022-2025 programs restructured these worksheets; reading them against
  the 2024 and 2025 forms, we did not find other departures in 2022-2025.

**Possible fix:** `L[38] > 5000000.0` in the worksheet 10 test; `0.109` in
worksheet 11 (and, for 2021, the constants above).

We may be misreading the intent, and offer the last two items more
tentatively than the first two. Not patched locally. tenforty refuses the
affected returns before calling the NY program (tenforty-s48h.94) and records
the reproducers as strict xfails in `tests/ots_ny_worksheet_exit_test.py`, run
in a child process because the exit would end the test run.

---

## 10. NJ-1040 taxes gross income exactly at the filing threshold (finding NJ-OTS-THRESHOLD-BOUNDARY)

**Releases:** OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06
**Files:**
- `src/taxsolve_NJ_1040_2024.c:572` (threshold set at :357)
- `src/taxsolve_NJ_1040_2025.c:578` (threshold set at :363)

```c
 if ((L[29] < filing_threshold) || (L[43] < 0.0))
  L[43] = 0.0;
```

As we read the 2024 NJ-1040 instructions, a return is required only when gross
income is *more than* the filing threshold: $10,000 for single or
married-filing-separately filers, $20,000 for everyone else (p.3, "Do You Have
to File"). The instructions also say you are "not required to file a return if
your income is at or below the filing threshold" (p.22). That reads as no tax at
the threshold itself. The strict `<` above zeroes tax only below it, so income
of exactly $10,000 (or $20,000) is taxed.

**Minimal reproducer:** 2024 Single, $10,000 of wages. OTS reports NJ taxable
income of $9,000 and tax of **$126**. At $9,999 it reports $0, and at $10,001 it
reports $126. 2025 behaves the same way. We would have expected $0 at exactly
$10,000.

**Possible fix:** `if ((L[29] <= filing_threshold) || (L[43] < 0.0))`. The
"You do not need to file" message a few lines earlier uses the same `<` and
may want the same change.

We may be misreading the threshold's inclusivity, so we offer this tentatively.
Not patched locally, for the same reason as report 6.

---

## 11. 2025 SALT worksheet is not entered for MFS between $250,000 and $500,000

**Release:** OpenTaxSolver2025_23.06
**File:** `src/taxsolve_US_1040_2025.c:2462-2463`

```c
 if (((L[11] > 500000.0) &&  (localtax[4] > 10000.0)) ||
     ((status ==  MARRIED_FILING_SEPARATE) && (L[11] > 500000.0) && (localtax[4] > 5000.0)))
```

As we read the 2025 Instructions for Schedule A (PDF p.7, line 5e and the State
and Local Tax Deduction Worksheet), the worksheet applies when Form 1040 line
11b is more than $500,000, **or more than $250,000 if married filing
separately**. The worksheet body already uses the $250,000 MFS threshold on line
5 (`ws[5] = 250000.0`), but the entry test above requires line 11b > $500,000
for MFS too. An MFS return with line 11b between $250,000 and $500,000 therefore
keeps the flat $20,000 cap.

**Minimal reproducers** (2025, MFS, wages only, forced itemizing, nothing else on
Schedule A; worksheet arithmetic from the instructions):

| line 11b | line 5d | worksheet line 10 (expected 5e) | OTS line 5e |
|---:|---:|---:|---:|
| $300,000 | $25,000 | 40,000 − 0.30 × 50,000 = 25,000; half = **$12,500** | **$20,000** |
| $400,000 | $30,000 | max(40,000 − 45,000, 10,000) = 10,000; half = **$5,000** | **$20,000** |

Above $500,000 the MFS path already gives the expected results, so the effect is
confined to that band.

**Possible fix:** use `250000.0` in the MFS clause of the entry test, e.g.
`((status == MARRIED_FILING_SEPARATE) && (L[11] > 250000.0) && (localtax[4] > 5000.0))`,
and exclude MFS from the first clause. We may be missing a reason for the
current form; offered tentatively.

Not patched locally: it changes a computed figure. Recorded as strict-xfails
(`tests/obbba_2025_test.py`, cases S-3 and S-4).

---

## 12. 2025 Schedule 1-A line 28 truncates instead of rounding up; line 29 uses $300

**Fixed upstream in 2025 v23.07.** The source increments the line 28 count
when the quotient has a fractional part and uses $200 on line 29. This
matches [Schedule 1-A, Part IV, lines 28–29](https://www.irs.gov/pub/irs-prior/f1040s1a--2025.pdf#page=2).
The separate filing-status issue in report 13 remains. Keep the strict
xfail and known-defect signature for report 12 until the vendored version
contains the correction.

**Release:** OpenTaxSolver2025_23.06
**File:** `src/taxsolve_US_1040_2025.c:1890-1894`

```c
    j = sched1A_L[27] / 1000.0;
    sched1A_L[28] = j;
    fprintf(outfile, "S1A_28 = %d\n", j );
    sched1A_L[29] = 300.0 * sched1A_L[28];
    showline_wlabelnz( "S1A_20", sched1A_L[20] );
```

Two things here look different from the 2025 Schedule 1-A Part IV as we read it:

- **Line 28** says to divide line 27 by $1,000 and, if the result is not a whole
  number, **increase it to the next whole number** (the statute's "$200 for each
  $1,000 (or portion thereof)" in IRC 163(h)(4)). The integer assignment
  truncates instead, as lines 11 and 19 correctly do for tips and overtime.
- **Line 29** multiplies line 28 by **$200** on the form; the code uses `300.0`.

**Minimal reproducers** (2025, wages only, under 65, standard deduction):

| case | line 27 | expected 28 / 29 / 30 | OTS 28 / 29 / 30 |
|---|---:|---|---|
| Single, AGI $112,300, interest $4,500 | 12,300 | 13 / 2,600 / **1,900** | 12 / 3,600 / **900** |
| MFJ, AGI $215,000, interest $12,000 | 15,000 | 15 / 3,000 / **7,000** | 15 / 4,500 / **5,500** |

**Possible fix:**

```c
    j = (int)ceil( sched1A_L[27] / 1000.0 );
    ...
    sched1A_L[29] = 200.0 * sched1A_L[28];
    showline_wlabelnz( "S1A_29", sched1A_L[29] );
```

The last line is a separate cosmetic slip: the line-29 amount is printed under
the `S1A_20` label. tenforty used to relabel that output line locally; it no
longer does (2026-11-06), because a relabel is neither portability nor memory
safety (see `docs/ots-patches.md`). That changes the raw OTS output key back to
`S1A_20`; no computed tax amount or mapped tax result reads it.

Not patched locally. Recorded as strict-xfails (`tests/obbba_2025_test.py`,
cases C-1 and C-2).

---

## 13. 2025 Schedule 1-A Part IV (car loan interest) is skipped for MFS

**Release:** OpenTaxSolver2025_23.06
**File:** `src/taxsolve_US_1040_2025.c:1824`

```c
 if (status != MARRIED_FILING_SEPARATE)	/* Now do the Part II-V calculations only if not MFS. */
```

Married filing separately may not claim the tips (Part II), overtime (Part III)
or senior (Part V) deductions. As far as we can tell, the car loan interest
deduction (Part IV) has no such restriction: IRC 163(h)(4) has no joint-return
requirement, and the 2025 Instructions for Form 1040 (p.109, line 26) give the
threshold as "Married filing jointly — $200,000; all other filing statuses —
$100,000". Because the one `if` wraps all four parts, an MFS return gets no Part
IV deduction at all.

**Minimal reproducer:** 2025 MFS, wages $100,000, $5,000 of qualified interest on
`S1A_22aiii`. Expected: line 24 $5,000, line 27 $0, line 30 **$5,000**, taxable
income $79,250. OTS: line 30 **$0**, taxable income $84,250.

**Possible fix:** move Part IV (lines 23-30) outside the MFS test, keeping Parts
II, III and V inside it.

Not patched locally. Recorded as a strict-xfail
(`test_married_filing_separately_claims_car_loan_interest`).

---

## 14. 2025 Form 6251 line 1a does not add back the senior deduction

**Release:** OpenTaxSolver2025_23.06
**File:** `src/taxsolve_US_1040_2025.c:228-237`

```c
 double sched1a_l38=0.0;
 ...
 amtws1a = L[14] - sched1a_l38;
 amtws[1] = L[11] - amtws1a;
```

2025 Form 6251 line 1a is Form 1040 line 14 **minus Schedule 1-A line 37** (the
enhanced deduction for seniors, which the 2025 Instructions for Form 6251, p.1,
treat as a personal exemption added back to AMTI). Here `sched1a_l38` is a local
initialized to zero and never assigned, so line 1a is line 14 and the senior
deduction stays deducted for the AMT. (The name also suggests line 38, the total
of all four Schedule 1-A deductions; the form subtracts only line 37, so tips,
overtime and car loan interest stay deducted.)

**Minimal reproducer:** 2025 Single, born 1959, wages $90,000, $200,000 on
`AMTws3` (an ISO-style adjustment). Senior deduction 6,000 − 0.06 × 15,000 =
$5,100. Expected: line 1a 17,750, line 1b 72,250, AMTI 290,000, line 6 201,900,
tentative minimum tax 0.26 × 201,900 = **$52,494**, which is line 24. OTS: AMTI
284,900, line 24 **$51,168**.

**Possible fix:** keep Schedule 1-A line 37 in a file-scope variable (as `L13b`
holds line 38) when `sched_1A()` computes it, and subtract that on line 1a.

Not patched locally. Recorded as a strict-xfail
(`test_amt_adds_back_the_senior_deduction`).

---

## 15. 2025 `over65you` / `over65spouse` are set on Y but never reset on N

**Release:** OpenTaxSolver2025_23.06
**File:** `src/taxsolve_US_1040_2025.c:73, 2053, 2070`

```c
int over65you=0, over65spouse=0;
...
   over65you = 1;
...
   over65spouse = 1;
```

Both flags are file-scope, and the age questions set them to 1 on a Y answer;
nothing assigns 0 on an N answer. In OTS's usual one-return-per-process use the
initializer makes this harmless. A host that runs several returns in one process
(as tenforty does, through an in-process build of the source) sees a later N
return inherit an earlier Y, and that return then takes Schedule 1-A lines
36a/36b (the senior deduction) it does not claim.

**Reproducer (in one process):** 2025 Single, wages $95,000, You_65+Over? Y;
then 2025 Single, wages $162,500, qualified tips (S1A_4a) $20,000,
You_65+Over? N. The second return should have taxable income $127,950; it gets
$127,200, the extra $750 being a senior deduction of 6,000 − 0.06 × 87,500.

**Possible fix:** assign both in either branch, e.g. `over65you = (j != 0);`
and `over65spouse = (j != 0);`. Low priority, since a standalone run is not
affected; offered in case embedding matters to you.

*Local note (not for sending):* the vendored source is unchanged. tenforty's
Cython binding (`ots/ots.template.pyx`, `_restore_fresh_process_state`) sets both
flags back to 0 before each 2025 US 1040 call, restoring the fresh-process state
OTS assumes. It is a temporary workaround. Its only removal gate is the
strict-xfail tripwire in `tests/ots_age_flag_reset_test.py`: it compiles the
unmodified vendored program and runs, through one process, an age-65 filer then
an under-65 filer, and a spouse-only-65 joint return then an under-65 joint
return. It flips only when neither flag leaks, whatever form the upstream fix
takes; a one-flag fix or a comment does not flip it.

---

## 16. NJ-1040 bracket report skips the 8.97% band for joint filers (finding NJ-OTS-MFJ-897)

**Releases:** OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06
**Files:**
- `src/taxsolve_NJ_1040_2024.c:93`
- `src/taxsolve_NJ_1040_2025.c:93`

In `Report_bracket_info()`, the branch for married/joint, head of household and
widow(er) filers reads:

```c
   if (x < 500000.0)  rate = 0.0637;    else
   if (x < 100000.0)  rate = 0.0897;
   else		      rate = 0.1075;
```

The second test can never succeed once the first has failed, so we think
`100000.0` was meant to be `1000000.0`. As written, a joint filer with taxable
income between $500,000 and $1,000,000 is told "You are in the 10.8% marginal
tax bracket", where Tax Rate Schedule B (NJ-1040 instructions, p.63, both years)
puts that income in the 8.97% band. The single/separate branch just above reads
`if (x < 1000000.0) rate = 0.0897;` and looks right.

**Effect:** only the informational bracket line. The tax itself comes from
`TaxRateFormula()`, which we believe has the right breakpoint, so no tax amount
changes.

**Minimal reproducer:** 2024 or 2025 Married/Joint, $700,000 of wages. OTS
prints a 10.8% marginal bracket; Schedule B gives 8.97%.

**Possible fix:** `if (x < 1000000.0) rate = 0.0897;` in both files.

Offered tentatively: we may have missed a reason for the figure. Recorded locally
as a strict-xfail in `tests/parity/state_bracket_parity_test.py`, not patched.

---

## 17. Form 6251 lines 2b and 2e read Schedule 1 line 8z (finding OTS-6251-8Z)

**Releases:** OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06
**Files:**
- `src/taxsolve_US_1040_2024.c:243`, `:248` (Form 6251), `:2063-2107` (Schedule 1 read loop)
- `src/taxsolve_US_1040_2025.c:244`, `:249` (Form 6251), `:2257-2301` (Schedule 1 read loop)

The Schedule 1 read loop reads each of lines 8a through 8z into `Sched1[8]`
and adds it to `Sched1[9]`:

```c
 GetLineFnz( "S1_8a", &Sched1[8] );	/* Net operating loss */
 Sched1[9] = -absolutev( Sched1[8] );
 ...
 GetLineFnz( "S1_8z", &Sched1[8] );	/* Other income. */
 Sched1[9] = Sched1[9] + Sched1[8];
```

so after the loop `Sched1[8]` holds line **8z**. Form 6251 then uses it as if
it were the refund on line 8z and the NOL on line 8a:

```c
 amtws2b = -(Sched1[1] + Sched1[8]);
 ...
 amtws2e = absolutev( Sched1[8] );
```

Line 2b is "Tax refund from Schedule 1, line 1 or line 8z", and the
instructions limit the 8z part to refunds of certain taxes. Line 2e is the "Net
operating loss deduction from Schedule 1, line 8a". With line 8z holding
ordinary other income `x`, line 2b becomes `-x` and line 2e `|x|`:

- **Positive 8z:** the two cancel, so AMTI is right by coincidence.
- **Negative 8z:** AMTI rises by `2|x|`.
- **Real NOL on 8a:** it never reaches line 2e, because line 2e reads line 8z.

**Minimal reproducer:** 2024 Married filing separately, wages $80,000,
`S1_8z` −15,000. AGI is 65,000, taxable income 50,400 and Tax Table tax $6,147.
Lines 2b and 2e are 0, so AMTI is 65,000, below the $66,650 exemption, and AMT
is **$0**. OTS: AMTI 95,000, tentative minimum tax (95,000 − 66,650) × 26% =
7,371, AMT **$1,224**. For 2025 the same return gives $0 against OTS's
**$1,135** (exemption $68,500, Tax Table tax $5,755).

**Possible fix:** keep line 8a and the 8z tax refund in their own variables in
the read loop, and use those for lines 2e and 2b. (We are not sure how OTS
means a user to mark an 8z amount as a refund.)

The same two Form 6251 statements appear in the 2020–2023 programs. We have not
reproduced the effect for those years.

Not patched locally. Recorded as a strict-xfail
(`test_ots_negative_other_income_adds_nothing_to_amti`). The expected values
are an independent derivation from IRS sources
(`docs/validation/derivations/form-6251-line-8z-2024-2025.md`).

---

## 18. 2018 and 2019: an AMTwsN line is parsed but never stored

**Releases:** OpenTaxSolver2018_16.06, OpenTaxSolver2019_17.03
**Files:**
- `src/taxsolve_US_1040_2018.c:1807-1816` (read loop), `:258` (line 3)
- `src/taxsolve_US_1040_2019.c:1832-1841` (read loop), `:263` (line 3)

We may be misreading the intent here, so please treat this as a question. The
Schedule 2 read loop accepts optional `AMTwsN` lines, but the range test that
decides whether to keep one appears to be unsatisfiable:

```c
   if (strstr( labelx, "AMTws" ) != 0)
    {
     get_parameters( infile, 'f', &tmpval, labelx );
     if ((sscanf( &(labelx[5]), "%d", &j) == 1) && (j >= 3) && (j < 3))
      amtws[j] = tmpval;
     else
      {
        printf("ERROR reading '%s'.\n", labelx );
        fprintf(outfile,"ERROR reading '%s'.\n", labelx );
      }
    }
```

No `j` satisfies `(j >= 3) && (j < 3)`, so an `AMTws3` line (or any other
numbered `AMTws` line) is read, reported as an error and dropped. The
assignment that would otherwise set line 3 is commented out:

```c
 // amtws[3] = 0.0;	/* Other adjustments, including income-based related adjustments */
```

Form 6251 line 3 ("Other adjustments") therefore stays 0 whatever the input
says. A Form 6251 adjustment supplied there, such as an incentive stock
option spread, has no effect on the AMT: in our runs, a 2018 Single return
with $150,000 of wages and `AMTws3` 200,000 gives the same result as the
same return with no `AMTws3` line, and reports no AMT.

The 2020 and later programs read the line directly, which suggests the newer
form is the intended behavior:

```c
 GetLine( "AMTws3", &amtws[3] );
```

(`src/taxsolve_US_1040_2020.c:1992`, and likewise through 2025.)

**Possible fix:** if these releases are still maintained, either widen the
range test to the lines the 2018/2019 worksheet uses (for example
`(j >= 3) && (j <= 3)`) or read `AMTws3` with `GetLine` as 2020 does. We
realize 2018 and 2019 may be past the point where changes are worthwhile; in
that case this is just for the record.

Not patched locally. tenforty now refuses a nonzero
`incentive_stock_option_gains` on 2018 and 2019 OTS returns
(`OTS_UNREAD_INPUT_KEYS`, tenforty-bmem), and
`test_unread_amtws3_matches_the_vendored_release_source` checks each vendored
release's source, so a corrected release would fail that test and prompt the
refusal's removal.

---

## 19. Schedule A limits computed from a negative AGI (2025 charity; medical floor)

**Releases:** OpenTaxSolver2025_23.06 (charity and medical), OpenTaxSolver2024_22.06 (medical)
**Files:**
- `src/taxsolve_US_1040_2025.c:2424`, `:2434` (charity limits), `:2456-2457` (medical floor)
- `src/taxsolve_US_1040_2024.c:2271-2272` (medical floor)

When AGI (`L[11]`) is negative and the user elects to itemize (`A18 Y`), Schedule A
is computed from that negative AGI:

```c
 if (charityCC > 0.60 * L[11])
  { ... charityCC = 0.60 * L[11]; }
 ...
 if (charityOT > 0.30 * L[11])
  { ... charityOT = 0.30 * L[11]; }
 ...
 SchedA[2] = L[11];
 SchedA[3] = Conditional_Round( 0.075 * SchedA[2] );
 SchedA[4] = NotLessThanZero( SchedA[1] - SchedA[3] );
```

With no contributions, `0 > 0.60 * L[11]` holds, so cash contributions become
60% of the negative AGI, and other contributions 30% of it. With no medical
expenses, line 3 is negative and line 4 becomes 7.5% of |AGI|.

**Minimal reproducer:** 2025 head of household, Schedule C profit $84,
long-term capital loss $8,289 (AGI −$2,916), ISO bargain element $200,000
(`AMTws3`), `A18 Y`, nothing else on Schedule A.

- OTS prints `A4 = 218.70`, and line 12 = line 14 = −2,405.70.
- Form 6251 line 1b is then −510.30 instead of −2,916.
- AMT is **$28,961.32**.
- With Schedule A at 0, line 1b is −2,916, AMTI 197,084, and AMT **$28,335.84**.

**The charity half** seems clear to us: a limit of a percentage of AGI should
not make a zero contribution negative.

**The medical half** we raise as a question. Read literally, the form gives
line 4 = $218.70 when AGI is negative, since line 3 is then negative and so is
"not more than" line 1. IRC 213(a), though, allows only expenses paid in excess
of 7.5% of AGI, so we read line 4 as 0. Tax-Calculator applies the percentage
to AGI floored at zero. In 2024, where only this half is present, the same
return gives OTS $28,902.98 against $28,959.84 under that reading.

**Possible fix, if you agree:**
- Floor the AGI used by these limits at zero, e.g. `0.60 * NotLessThanZero(L[11])`.
- Compute `SchedA[3]` from `NotLessThanZero(SchedA[2])`.

Not patched locally. Recorded as strict-xfails
(`test_ots_schedule_a_with_negative_agi_2025`, `_2024`) and signature F36. The
expected values are a blind derivation from IRS sources
(`docs/validation/derivations/ots-amt-zero-taxable-income-2025.md`).

---

## 20. OR-40 Schedule OR-A line 9 adds `SchA_L[8]`, which is never set

**Releases:** OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06
**Files:**
- `src/taxsolve_OR_40_2024.c:824` (declaration), `:998` (read)
- `src/taxsolve_OR_40_2025.c:892` (declaration), `:1066` (read)

Schedule OR-A's array is a local with no initializer:

```c
    #define SCH_A_LINES 23
    double SchA_L[SCH_A_LINES + 1]; // Allow 1 extra for 1-based counting
```

Lines 5, 6 and 7 are read with `GetLine`. As far as we can see nothing assigns
`SchA_L[8]`, but line 9 adds it:

```c
    SchA_L9_Sum = SchA_L[5] + SchA_L[6] + SchA_L[7] + SchA_L[8];
    SchA_L[9] = SmallerOf(SchA_L9_Sum, p_cfg->income_and_property_tax_deduction_limit);
```

So line 9, and from it the Oregon itemized deduction on line 16, depends on
whatever happens to be on the stack. On the form, line 8 is reserved:

- 2024 Schedule OR-A (150-101-007, Rev. 06-17-24), page 1: "8. Reserved",
  and line 9 "Total income and property taxes. Add lines 5 through 8. Don't
  enter more than $10,000 ($5,000 if married filing separately)."
  https://www.oregon.gov/dor/forms/FormsPubs/schedule-or-a_101-007_2024.pdf
- 2025 Schedule OR-A (Rev. 07-29-25), page 1: the same, with $40,000
  ($20,000 if married filing separately).
  https://www.oregon.gov/dor/forms/FormsPubs/schedule-or-a_101-007_2025.pdf

So unless we are missing an input meant to fill it, the intended value of
`SchA_L[8]` is 0, and the sum is otherwise as the form describes.

**What we see:**
- On Linux with gcc or clang at default settings, the slot happens to hold 0,
  and the results look right.
- On an Intel Mac build, a 2024 Single return with $420,000 of wages and
  nothing else gave Oregon taxable income of $410,000. That is a $10,000
  deduction (the line 9 limit) instead of the $2,745 standard deduction, which
  gives $417,255.

**Deterministic reproducer.** Building with clang's
`-ftrivial-auto-var-init=pattern` (which fills uninitialized locals with a
fixed byte pattern) makes the difference reproducible on any platform. Same
return: federal 1040 Single, `L1a 420000`, and the stock `OR_40_2024_template.txt`
pointing at its output.

| Build | 2024 L18 | 2024 L19 | 2025 L18 | 2025 L19 |
|---|---|---|---|---|
| `-ftrivial-auto-var-init=zero` | 2,745 | 417,255 | 2,835 | 417,165 |
| `-ftrivial-auto-var-init=pattern` | 10,000 | 410,000 | 40,000 | 380,000 |

With `pattern`, `SchA_L[8]` is a NaN. `SmallerOf(NaN, limit)` returns the limit,
because `NaN < limit` is false, so line 9 becomes the full limit. With real
stack contents, line 9 of any 2024 or 2025 return can carry anything up to
the limit, whether or not the filer itemizes.

The 2025 `OR_40_2025_example.txt` shows the same thing: line 19 is 50,203 with
`zero` and 14,647 with `pattern`. MemorySanitizer
(`clang -fsanitize=memory -fsanitize-memory-track-origins`) also reports the
read, tracing the uninitialized value back to `SchA_L` at `:892`.

**Possible fix, if you agree:** initialize the array
(`double SchA_L[SCH_A_LINES + 1] = {0};`), which also guards any future
unused slot. Or set `SchA_L[8] = 0.0;` before the sum.

**A smaller one in the same 2024 code path, offered tentatively.**
`GrabLineAlloc` in `src/taxsolve_routines.c:1155-1168` (2024 only) trims
trailing spaces with no lower bound:

```c
  int cpos = strlen(twrd) - 1;
  while (twrd[cpos] == ' ') {
   --cpos;
  }
  twrd[cpos + 1] = '\0';
```

An empty imported string comes back from `GrabLineString` as `" "`. The loop
then reads `twrd[-1]`, and if that byte is a space it keeps going and writes
before the buffer. MemorySanitizer flags it on the OR-40 example. As far as we
can see it only affects imported text fields, not amounts. A guard such as
`while (cpos >= 0 && twrd[cpos] == ' ')` would do. The 2025 import routines
no longer have this loop.

**Locally:** both are patched as memory-safety fixes, and no formula changes.
- OTS-P10, `patch_or_40_sch_a_zero_init`, zero-initializes `SchA_L`. That is
  the form's own value for line 8, and what our Linux builds already read.
- OTS-P11, `patch_grablinealloc_trim_bound`, bounds the trim loop.

See `docs/ots-patches.md`. Each entry has a source witness
(`test_source_witness[OTS-P10]`, `[OTS-P11]`) that fails once a release
carries the correction, which prompts retiring the patch.
`test_or_40_sch_a_line_8_is_platform_independent` builds the OR-40 program
with clang's `pattern` and `zero` initialization. It shows the unpatched
program deducting the line 9 limit, and the patched program printing the
same return under both builds.

---

## 21. 2018-2020 CA-540 truncates the name fields past their `strdup` buffer

**Releases:** OpenTaxSolver2018_16.06, OpenTaxSolver2019_17.03,
OpenTaxSolver2020_18.05
**Files:**
- `src/taxsolve_CA_540_2018.c:1101`, `:1105`, `:1114`, `:1118`
- `src/taxsolve_CA_540_2019.c:1286`, `:1290`, `:1299`, `:1303`
- `src/taxsolve_CA_540_2020.c:1326`, `:1330`, `:1339`, `:1343`

The CA-540 program shortens the names for its printed output in place:

```c
 Your1stName = GetTextLineF( "Your1stName:" );
 YourMidInitial = pull_initial( Your1stName );
 Your1stName[11] = '\0';
 ...
 YourLastName   = GetTextLineF( "YourLastName:" );
 YourLastName[15] = '\0';
```

and the same for `Spouse1stName[11]` and `SpouseLastName[15]`.
`GetTextLineF` in `taxsolve_routines.c` returns `strdup( line )`, a buffer
of `strlen( line ) + 1` bytes, so a name shorter than the cut writes the
terminator past the end of its allocation. An empty name, which a return
without names has, gives a 1-byte buffer.

**What we see:** valgrind memcheck on a CA 2018, 2019 or 2020 return with
no names reports four errors each:

```
Invalid write of size 1
   at taxsolve_CA_540_2018::main
 Address ... is 10 bytes after a block of size 1 alloc'd
   at malloc
   by strdup
```

(14 bytes after, for the last names.) On glibc this has not crashed for us.
With musl's allocator, the overrun damaged its metadata, and the process
later crashed in `free()`. As far as we can tell the names are only printed,
so no computed figure is affected. From 2021 the program no longer reads
these names.

**Possible fix, if you agree:** cut only a longer name, e.g.

```c
 if (strlen( Your1stName ) > 11) Your1stName[11] = '\0';
```

or copy into a fixed buffer, as the 2021 program does with `YourName`.

**Locally:** patched as a memory-safety fix, OTS-P12
(`patch_ca540_name_truncation_bound`), with exactly that guard on the 12
lines. See `docs/ots-patches.md`. A source witness
(`test_source_witness[OTS-P12]`) fails once a release carries the
correction, which prompts retiring the patch.

---

## 22. NJ-1040 tax table: income on a row's lower edge is priced as the row below (finding NJ-OTS-TABLE-ROW-EDGE)

**Releases:** OpenTaxSolver2023_21.06, OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06
**Files:** `src/taxsolve_NJ_1040_2023.c:112`, `src/taxsolve_NJ_1040_2024.c:112`,
`src/taxsolve_NJ_1040_2025.c:112` (`TaxRateFunction`)

```c
   k = (income - 0.000001) / x;
   x = x * (double)k + dx;
```

As we read the NJ-1040 instructions, the tax table's rows are "At least" /
"But less than" (2025 booklet, Tax Table, p.54 onward; the 2023 and 2024
booklets read the same). Taxable income of exactly $69,000 therefore falls in
the row "69,000 / 69,050", tax $2,321 for status 1 or 3. Subtracting the
epsilon before dividing puts it in the row "68,950 / 69,000" instead, so the
program prices that row's midpoint and reports $2,318. We checked this at
four lower edges, $29,000, $53,000, $68,500 and $69,000 (status 1 or 3), in
2023, 2024 and 2025, where OTS is $1 to $3 under the table. We have not
checked every edge. From the code it looks as though other positive multiples
of $50 under $100,000 would also be priced one row low, but the visible effect
can vary: it is nil where the two adjacent rows round to the same tax, it does
not arise at zero, and it can reach about $4 in the top single-filer table
band.

**Minimal reproducer:** 2025 Single, $70,000 of wages, no other entries. Line
39/42 is $69,000. OTS reports line 43 = $2,318; the table gives $2,321. At
$70,001 of wages it reports $2,321. 2023 and 2024 behave the same way.

**Possible fix:** `k = income / x;` (the row containing `income` when rows are
at-least/less-than). We may be missing why the epsilon is there, so we offer
this tentatively. Not patched locally: it changes a computed figure. Recorded
as a strict signature in `tests/ots_nj_gains_business_test.py`.

---

## 23. MA Form 1: the 4% surtax ignores Schedule B and D income, the No Tax Status test omits gains, and table rows are priced at income plus 25 (findings MA-OTS-SCHEDB-SURTAX-NOTAX, MA-OTS-TABLE-INCOME-PLUS-25)

**Status: draft, not sent.** Mike sends.

**Releases:** OpenTaxSolver2024_22.06, OpenTaxSolver2025_23.06 (MA_1)
**Files:** `src/taxsolve_MA_1_2024.c`, `src/taxsolve_MA_1_2025.c` (surtax test on
`L[19]`; No Tax Status worksheet `ws[5] = L[20]`, no capital component)

Four separate findings. The first is ours, not OTS's.

**(a) Not an OTS defect: our missing Schedule B calculation (case O).** The
record's case O is Single, wages $4,000 and $9,000 of gross interest. The Form 1
line 19 instructions apply exemptions in excess of line 17 against interest, so
Schedule B line 36 is $706 and the Schedule B total carried to Form 1 line 20 is
$8,294. OTS line 20 takes that completed Schedule B amount, and we fed it the
gross $9,000. Entering $9,000 in the 2025 raw form gives tax $451. Entering
$8,294 gives $416. That $451 is our error and is not reported upstream. tenforty
refuses the domain (Single, Head of Household or joint, exemptions exceeding
other income) until the mapping layer computes Schedule B.

**(b) Residual table discrepancy, explained by (d).** With the completed amount
entered ($8,294), OTS returns $416 where the published tax table row (2025
instructions, 8,250 to 8,300) gives $414. The mechanism in (d) accounts for it:
5% x (8,294 + 25) = 415.95, against 5% x (8,250 + 25) = 413.75 for the row.

**(c) Native surtax and No Tax Status defects, independently demonstrable.**
Reproducible from the raw form without our mapping:

- The program tests the surtax on `L[19]` alone. The 2024 and 2025 Form 1 and
  Schedule 4% Surtax take Form 1 line 19 plus Schedule B line 37 plus Schedule D
  line 21 above $1,053,750 (2024) or $1,083,150 (2025). 2025 Married/Joint,
  wages $1,000,000 and a $200,000 short-term gain (line 23a), record case N2: the
  derivation gives total tax $70,702, OTS reports $66,460 (no surtax).
- The No Tax Status worksheet takes line 20 but hardcodes its capital component
  to zero, although the DOR AGI worksheet counts Schedule B and D gains. Single,
  wages $7,000 with $10,000 of long-term gain (Schedule D tax $500 on line 24):
  the official AGI is $17,000, above the $8,000 No Tax Status threshold, yet OTS
  computes AGI $7,000 and sets line 28 to $0.

**(d) Table rows below $24,000 are priced at income plus 25 (finding
MA-OTS-TABLE-INCOME-PLUS-25), confirmed.** `ComputeTax` in both releases is

```c
if (taxableIncome < 24000.0)
  return (int)(taxrate * (taxableIncome + 25.0) + 0.5);
```

(in our amalgamation `src/tenforty/otslib_from2024/ots_amalgamation_from2024.cpp:8699` for 2024
and `:22039` for 2025). The published table prices a $50 row at 5% of its
midpoint, which is the row's lower bound plus 25. OTS adds 25 to the actual
income instead, so within a row its tax rises with income by 5% x (income -
lower bound), up to $2.50 across a row, before whole-dollar rounding. Reproducer
in the supported domain, 2024 and 2025 Single: wages $7,000 plus interest
$10,000 gives line 21 $12,064 and line 28 $604, matching the published row
(over $12,050, not over $12,100: $604; 2024 instructions p.36, 2025 p.38).
Interest $10,030 gives line 21 $12,094, the same row, and OTS reports $606.
Recorded as a strict signature in `tests/ma_form1_ots_income_test.py`. Possible
fix: price the row's midpoint, for example from `floor((income-eps)/50)*50 + 25`.
Not patched locally: it changes a computed figure.

We may be misreading how the form is meant to be fed, so we offer (c)
tentatively; (d) is confirmed from the source. Not patched locally. tenforty refuses capital gains on MA 2024 and
2025 and the Schedule B domains above, and records cases F, G, N2 and O as strict
xfails in `tests/ma_form1_ots_income_test.py`.

---

## 24. CA 540 uses the Tax Rate Schedule at exactly $100,000 of taxable income (finding CA-OTS-SCHEDULE-AT-100K)

**Status: draft, not sent.** Mike sends.

**Releases:** OpenTaxSolver2018_16.06 through OpenTaxSolver2025_23.06 (CA_540)
**Files:** `TaxRateFunction` at `src/taxsolve_CA_540_2018.c:144` (the same
test at `:144`-`:148` in every release through 2025), and the line 31 box at
`taxsolve_CA_540_2023.c:1536`, `_2024.c:1546`, `_2025.c:1493`.

```c
 if (income < 100000.0)   /* Quantize to match tax-table exactly. */
  {
   if (income < 99951.0)
    { ... }
   else x = 99975.0;
   tx = (int)(TaxRateFormula( x, status ));
  }
 else
  tx = TaxRateFormula( income, status );
```

The Form 540 booklet says "If your taxable income on line 19 is $100,000 or
less, use the tax table" (2023-2025 booklets, line 31 instructions), and the
table's last row is $99,951 to $100,000. The `else x = 99975.0` branch is
already there for that row, but the outer `< 100000.0` sends $100,000 itself to
the rate schedule, as does `if (L[19] < 100000.00)` for the line 31 box.

**Minimal reproducer:** 2024 Single, wages $105,540 (standard deduction $5,540,
line 19 $100,000). The 2024 table row gives $5,840, less the $149 exemption
credit: $5,691. OTS reports $5,693. 2023 (wages $105,363): table $5,951 less
$144 = $5,807; OTS $5,809. 2025 (wages $105,706): table $5,736 less $153 =
$5,583; OTS $5,586.

**Possible fix:** `income <= 100000.0` and `L[19] <= 100000.00`.

Offered tentatively: the effect is a few dollars at a single income. Not
patched locally. Recorded as strict xfails in `tests/parity/backend_parity_test.py`
and as parity signature CA-OTS-SCHEDULE-AT-100K.

---

## 25. 2025 OH IT 1040 allows the $1,900 exemption at Ohio MAGI of $750,000 or more (finding OH-OTS-2025-EXEMPTION-750K)

**Status: draft, not sent.** Mike sends.

**Release:** OpenTaxSolver2025_23.06 (OH_IT1040)
**File:** `src/taxsolve_OH_IT1040_2025.c:299-305`

```c
 if (L[3] <= 40000.0)			/* Updated for 2025. */
  exemption_amnt = 2400.0;
 else
 if (L[3] <= 80000.0)
  exemption_amnt = 2150.0;
 else
  exemption_amnt = 1900.0;
```

The 2025 IT 1040 instructions' line 4 table (booklet p. 16) has a fourth row:
"$750,000 or greater ... $0". As written, every return above $80,000 keeps
$1,900 per exemption.

**Minimal reproducer:** 2025 Single, wages $750,000, one exemption, no business
income. The form gives line 4 $0, line 5 $750,000, and tax $2,394.32 plus
3.125% of the excess over $100,000 = $22,706.82 ($22,707). OTS reports line 5
$748,100 and tax $22,647.44.

**Possible fix:** an `else if (L[3] < 750000.0) exemption_amnt = 1900.0; else
exemption_amnt = 0.0;` branch. (The table is keyed to Ohio MAGI, which adds the
business income deduction back; `L[3]` equals it only without business
income.)

Not patched locally. Recorded as a strict xfail in
`tests/ots_oh_va_upstream_defects_test.py`; tenforty reports
`oh.ots.exemption.allowed_at_750000` on 2025 OTS returns whose income can reach
$750,000.

---

## 26. VA 760 reports the next bracket at exactly $3,000, $5,000 and $17,000 (finding VA-OTS-BRACKET-AT-KNOT)

**Status: draft, not sent.** Mike sends.

**Releases:** OpenTaxSolver2018_16.06 through OpenTaxSolver2025_23.06 (VA_760)
**Files:** `Report_bracket_info`, `src/taxsolve_VA_760_2024.c:52-54` (`:52` in
every release through 2024, `:55` in 2025)

```c
 if (income < 3000.0) rate = 0.02;  else
 if (income < 5000.0) rate = 0.03;  else
 if (income < 17000.0) rate = 0.05; else  rate = 0.0575;
```

The Form 760 Tax Rate Schedule (2023-2025 instructions, p. 34) reads "Not over
$3,000" 2%, "over $3,000 but not over $5,000" 3%, and so on, so taxable income
of exactly $3,000, $5,000 or $17,000 is in the lower row. The tax itself is
unaffected (`TaxRateFunction` is continuous at each knot); only the bracket line
is.

**Minimal reproducer:** 2025 Single, wages $26,680 (standard deduction $8,750,
one $930 exemption, line 15 $17,000): OTS says "You are in the 5.8% marginal
tax bracket"; the schedule row is 5%.

**Possible fix:** `<=` in the three tests. `Report_bracket_info` in CA_540 uses
the same `<` form, so if this is a slip it may be one there too.

Offered tentatively: if the line is meant to report the rate on the next
dollar, it is right as it stands. Not patched locally. Recorded as strict xfails
in `tests/ots_oh_va_upstream_defects_test.py`.

---

## 27. Feature request: NC D-400 has no input for a married-filing-separately spouse who itemizes (finding NC-OTS-MFS-SPOUSE-ITEMIZES)

**Status: draft, not sent.** Mike sends.

**Kind: missing input, a feature request, not a defect in the tax logic.**
OTS computes correctly for the case its input can express (the spouse does
not itemize); it has no way to be told the other case. CA_540 and NY_IT201
lack the same input and are reported only on tenforty's side, with no
upstream entry (review decision, 2026-12-19).

**Releases:** OpenTaxSolver2024_22.06 and OpenTaxSolver2025_23.06 (NC_D400)
**Files:** `src/taxsolve_NC_D400_2025.c`, the filing-status `switch` and line 11

The married-filing-separately `case` sets `stdded = 12750.0`
(`/* NC std Married/sep deduction. */`), and line 11 then takes
`if (L[11] < stdded) L[11] = stdded;`.

The D-401 Standard Deduction Chart (2024 and 2025 instructions, p. 14) lists
married filing separately twice: $12,750 "If spouse does not claim itemized
deductions" and 0 "If spouse claims itemized deductions". It adds "If you are
not eligible for the federal standard deduction, your N.C. standard deduction
is ZERO", which a separate filer is when the spouse itemizes federally. The
input file has no line for either, so every separate return gets $12,750.

**Minimal reproducer:** 2025 married filing separately, wages $60,000, spouse
itemizes, filer with no deductions: line 11 should be 0 and line 14 $60,000
(tax $2,550). OTS gives line 11 $12,750, line 14 $47,250 and tax $2,008.13.

**Suggested addition:** an input line, for example "Spouse itemizes (Y/N)",
that sets `stdded = 0` in the married-filing-separately case.

Offered tentatively: this is probably a deliberate simplification. Not patched
locally. No strict xfail is possible, because no OTS input states the
condition; tenforty reports it on every OTS NC married-filing-separately
return as `nc.d400.line_11.ots_separate_standard_deduction`, and the graph
backend computes both cases (tenforty-nbkr).

---

## 28. NY IT-201 household credit: federal AGI on a row's ceiling gets the next row's credit (finding NY-OTS-HOUSEHOLD-CREDIT-BOUNDARY)

**Status: draft, not sent.** Mike sends.

**Releases:** OpenTaxSolver2018_16.06 through OpenTaxSolver2025_23.06 (NY_IT201)
**Files:** the line 40 block after `/* Household credit. */`,
`src/taxsolve_NY_IT201_2025.c:1539-1567` (`:1540-1568` in 2024; the same
comparisons in every release from 2018)

```c
 if (status==SINGLE)
  {
   if (L[19] <  5000.0) L[40] = 75.0; else
   if (L[19] <  6000.0) L[40] = 60.0; else
   if (L[19] <  7000.0) L[40] = 50.0; else
   if (L[19] < 20000.0) L[40] = 45.0; else
   if (L[19] < 25000.0) L[40] = 40.0; else
   if (L[19] < 28000.0) L[40] = 20.0; else  L[40] = 0.0;
  }
```

The household credit tables in the IT-201 instructions (2025 IT-201-I, p. 12,
New York State household credit tables 1, 2 and 3; the 2018-2024 booklets
print the same rows) are headed "If your federal adjusted gross income (see
Note 1) is over: but not over", with rows such as "7,000 ... 20,000 ... 45" and
"20,000 ... 25,000 ... 40" in table 1. As we read them, federal AGI of exactly
$20,000 is "not over" $20,000, so it stays in the $45 row. The `<` tests move
it to the next row. The table 2 and table 3 branches just below use the same
`<` against the same ceilings ($5,000, $6,000, $7,000, $20,000, $22,000,
$25,000, $28,000 and $32,000).

We checked line 40 a dollar under, on, and a dollar over every ceiling of
tables 1, 2 and 3, in every release from 2018 to 2025: on the ceiling it
always matched the dollar-over value. The effect is confined to those exact
whole-dollar AGIs. There the credit is the next row's, so the difference is
that row step, which depends on the table and the household size: $5 for a
single filer at $20,000 ($45 against $40), $30 for a joint household of three
at $32,000 ($30 against nothing), and, from the printed table 3, $3 for a
separate household of two at $20,000 ($38 against $35). The tax difference is at most the credit
step and is zero when both credits cover the remaining tax.

**Minimal reproducer:** 2025 Single, wages $20,000, no other entries. Line 38
is $12,000, line 39 $501 (tax table row 12,000-12,050). OTS reports line 40
= $40 and line 46 = $461; table 1 gives $45 and $456. At $25,000 OTS gives $20
against $40 (line 46 $752 against $732), and at $28,000 nothing against $20
($937 against $917). Joint, wages $32,000, `Exemptions 2`: OTS line 40 = $0,
table 2 column 2 gives $25 (line 46 $639 against $614). 2024 gives the same
figures.

**Possible fix:** `<=` in each of the comparisons in the three branches, for
example `if (L[19] <= 20000.0) L[40] = 45.0; else`. The New York City block
(line 48) appears to use `<` against its own "but not over" ceilings in the
same way; we have not verified it, since we do not run or compute city tax.

Offered tentatively: we may be missing a reason for the strict test. Not
patched locally: it changes a computed figure. Recorded as strict xfails in
`tests/parity/backend_parity_test.py` and as parity signature
NY-OTS-HOUSEHOLD-CREDIT-BOUNDARY.

## 29. NY IT-201 household credit table 3: the separate-return amounts step by a fixed amount per person, not the printed rounded figures (finding NY-OTS-HOUSEHOLD-CREDIT-TABLE-3)

**Status: draft, not sent.** Mike sends.

**Releases:** OpenTaxSolver2018_16.06 through OpenTaxSolver2025_23.06 (NY_IT201)
**Files:** the married-filing-separately branch of the line 40 block after
`/* Household credit. */`, `src/taxsolve_NY_IT201_2025.c:1560-1567`
(`:1561-1568` in 2024; the same text in every release from 2018)

```c
    if (L[19] <  5000.0) L[40] = 45.0 + 8.0 * (Exemptions-1); else
    if (L[19] <  6000.0) L[40] = 37.5 + 8.0 * (Exemptions-1); else
    if (L[19] <  7000.0) L[40] = 32.5 + 8.0 * (Exemptions-1); else
    if (L[19] < 20000.0) L[40] = 30.0 + 8.0 * (Exemptions-1); else
    if (L[19] < 22000.0) L[40] = 30.0 + 5.0 * (Exemptions-1); else
    if (L[19] < 25000.0) L[40] = 25.0 + 5.0 * (Exemptions-1); else
    if (L[19] < 28000.0) L[40] = 20.0 + 3.0 * (Exemptions-1); else
    if (L[19] < 32000.0) L[40] = 10.0 + 3.0 * (Exemptions-1); else  L[40] = 0.0;
```

New York State household credit table 3, "Filing status ③ only (Married
filing separate return)" (2025 IT-201-I, p. 12; the 2018-2024 booklets print
the same cells), with Note 5 on p. 13, "The credit amounts have been rounded",
and Note 3, "For each individual over 7, add the amount in this column to the
column 7 amount":

| Over | but not over | 1 | 2 | 3 | 4 | 5 | 6 | 7 | over 7 |
|---|---|---|---|---|---|---|---|---|---|
| $ (see Note 2) | $5,000 | $45 | 53 | 60 | 68 | 75 | 83 | 90 | 8 |
| 5,000 | 6,000 | 38 | 45 | 53 | 60 | 68 | 75 | 83 | 8 |
| 6,000 | 7,000 | 33 | 40 | 48 | 55 | 63 | 70 | 78 | 8 |
| 7,000 | 20,000 | 30 | 38 | 45 | 53 | 60 | 68 | 75 | 8 |
| 20,000 | 22,000 | 30 | 35 | 40 | 45 | 50 | 55 | 60 | 5 |
| 22,000 | 25,000 | 25 | 30 | 35 | 40 | 45 | 50 | 55 | 5 |
| 25,000 | 28,000 | 20 | 23 | 25 | 28 | 30 | 33 | 35 | 3 |
| 28,000 | 32,000 | 10 | 13 | 15 | 18 | 20 | 23 | 25 | 3 |

As we read it, each cell is table 2's amount halved and rounded on its own,
so the steps alternate (45, 53, 60, 68: +8, +7, +8, ...). The code instead
adds the rounded over-7 step for every person from column 1, and keeps the
unrounded $37.50 and $32.50 in two rows. With `Exemptions` as the column (as
the table 2 branch reads it), OTS matches the printed table in the $20,000-
$25,000 rows and in column 2 of the $45, $30, $20 and $10 rows, and gives more
everywhere else:

| Row | 2 | 3 | 4 | 5 | 6 | 7 | each over 7 |
|---|---|---|---|---|---|---|---|
| up to $5,000 | 53 | 61 v 60 | 69 v 68 | 77 v 75 | 85 v 83 | 93 v 90 | +3 |
| $5,000-6,000 | 45.50 v 45 | 53.50 v 53 | 61.50 v 60 | 69.50 v 68 | 77.50 v 75 | 85.50 v 83 | +2.50 |
| $6,000-7,000 | 40.50 v 40 | 48.50 v 48 | 56.50 v 55 | 64.50 v 63 | 72.50 v 70 | 80.50 v 78 | +2.50 |
| $7,000-20,000 | 38 | 46 v 45 | 54 v 53 | 62 v 60 | 70 v 68 | 78 v 75 | +3 |
| $25,000-28,000 | 23 | 26 v 25 | 29 v 28 | 32 v 30 | 35 v 33 | 38 v 35 | +3 |
| $28,000-32,000 | 13 | 16 v 15 | 19 v 18 | 22 v 20 | 25 v 23 | 28 v 25 | +3 |

(OTS first, printed second; a single figure means they agree.) We checked
line 40 at every column from 1 to 9 in a federal AGI inside each row, clear of
its ceilings, in every release from 2018 to 2025, and got the code's formula
each time.

**Minimal reproducer:** 2025 married filing separately, wages $13,000,
`Exemptions 5`, no other entries. Line 38 is $5,000, line 39 $201 (tax table
row 5,000-5,050). OTS reports line 40 = $62 and line 46 = $139; table 3 gives
$60 and $141. Wages $26,500, `Exemptions 7`: $38 against $35 (line 46 $816
against $819). Wages $5,500, `Exemptions 2`: $45.50 against $45. 2024 gives
the same figures.

**Possible fix:** a lookup of the printed cells, for example

```c
static const double sep_credit[8][8] = {   /* columns 1-7, then each over 7 */
  {45, 53, 60, 68, 75, 83, 90, 8}, {38, 45, 53, 60, 68, 75, 83, 8},
  {33, 40, 48, 55, 63, 70, 78, 8}, {30, 38, 45, 53, 60, 68, 75, 8},
  {30, 35, 40, 45, 50, 55, 60, 5}, {25, 30, 35, 40, 45, 50, 55, 5},
  {20, 23, 25, 28, 30, 33, 35, 3}, {10, 13, 15, 18, 20, 23, 25, 3} };
```

with column 7 plus the last entry for each person over seven, or equivalently
rounding half of the table 2 amount for columns 1-7 and adding the rounded
over-7 step after column 7.

Offered tentatively: we may be missing a reason for the formula. Not patched
locally: it changes a computed figure. Recorded as strict xfails in
`tests/parity/backend_parity_test.py`, one per differing cell and year, with
passing controls on the cells that agree, and as raw-form signature
NY-OTS-HOUSEHOLD-CREDIT-TABLE-3. Report 28 covers the `<`
comparisons in the same block.

We noticed, without verifying beyond reading the source, that the New York
City table 6 branch for line 48 (`13.0 * Exemptions`, `8.0 * Exemptions`)
has the same pattern: the 2018-2025 booklets print 13, 25, 38, 50, 63, 75, 88
and 8, 15, 23, 30, 38, 45, 53 in those rows.

*Local note (not for sending):* the known-defect signature is raw-form
only: `RAW_FORM_SIGNATURES` in `tests/parity/state_parity_policy.py` gives the
exact OTS-minus-printed line 40 delta per cell (OTS's source expression less
the printed cell) for `evaluate_form` returns, and grants typed parity
returns nothing. The typed OTS map never sets `Exemptions` (MAP-NY-EXEMPTIONS,
tenforty-r91.5) and cannot pass the spouse's federal AGI, so no typed parity
case reaches a table 3 cell. OTS also keys table 3 on the filer's own
`L[19]`, where Note 4 adds the spouse's federal AGI; like report 27, that is a
missing input, not raised here.

---

## 30. Schedule D Tax Worksheet and Form 6251 Part III with 28% rate gain or unrecaptured section 1250 gain

**Status: draft, not sent.** Mike sends.

**Releases:** OpenTaxSolver2018_16.06 through OpenTaxSolver2025_23.06 (US_1040)
**Files:** `sched_D_tax_worksheet()` in `src/taxsolve_US_1040_YYYY.c`
(2018 :1017, 2019 :1056, 2020 :1075, 2022 :1390, 2025 :1436) and the Form 6251
Part III block (2020 :375-388; the same `amtws[35]` test at :383 in 2018 and
:391 in 2025).

Found while adding 28% rate gain (Schedule D line 18) and unrecaptured section
1250 gain (line 19) to tenforty. The expected figures are an independent
hand derivation from the IRS Schedule D instructions (Schedule D Tax
Worksheet) and the Form 6251 instructions (Part III), 496 returns over
2018-2025, kept as `tests/fixtures/special-rate-gains/cases.csv`. As we read
the source and the forms:

1. **Form 6251 lines 35-37 are never computed (every release with line 19).**
   The block is guarded by `if (amtws[35] != 0.0)`, and `amtws[35]` is still
   zero there, so the 25% tax on unrecaptured section 1250 gain is dropped from
   line 38. The form's condition is "If line 14 is zero or blank, skip lines
   35 through 37"; we think the test was meant to be `amtws[14] != 0.0`.
   Reproducer: 2020 Single, wages $150,000, long-term gain $50,000, all of
   it unrecaptured section 1250 gain, ISO spread $250,000 (Form 6251 line 2i).
   OTS line 11 (AMT) is $12,500 below the form's figure: 25% of the $50,000
   that line 36 should hold. 2021, 2024 and 2025 give the same $12,500.
2. **2022-2025: lines 33-43 of the worksheet run only when line 1 equals line
   32** (`if (absolutev( ws[1] - ws[32] ) < 0.01)`, 2022 :1445). The worksheet
   says "If lines 1 and 32 are the same, skip lines 33 through 43". With the
   test reversed, the 20%, 25% and 28% taxes are left out of line 45. Reproducer:
   2022 Single, wages $700,000, long-term gain $100,000, all 28% rate gain:
   OTS regular tax is $28,000 below the worksheet's (the 28% tax on line 42).
   2023, 2024 and 2025 give the same $28,000.
3. **2019: line 1 reads wages** (`ws[1] = L[1];`, :1062) where the worksheet
   says Form 1040 line 11b, and line 45 (`ws[45] = ws[31] + ws[34] + ws[40] +
   ws[43] + ws[44];`, :1135) adds lines 31, 34, 40 and 43, which are gain
   amounts, instead of the taxes on lines 29, 32, 38 and 41. 2019 Single,
   wages $700,000, long-term gain $100,000, all 28% rate gain: OTS regular tax
   is $23,486 below the worksheet's.
4. **2018: the worksheet follows the 2017 layout** (for example line 19 is
   `largerof( ws[17], ws[18] )`, :1048), without the 2018 lines that tax 28% rate
   gain at ordinary rates up to the top of the 24% bracket. 2018 Single, wages
   $162,000, long-term gain $100,000, all 28% rate gain: OTS regular tax is
   $300 above the worksheet's.

Not part of this report: `Do_SDTW` is set once a worksheet runs and never
cleared, which matters only when one process computes many returns. That is
report 33. It no longer reaches a tenforty result: the binding restores
OTS's file-scope variables before every native call (tenforty-pc3e). On the
one 28% rate gain return a year that tenforty's tests run for 2020 and 2021,
OTS matches the worksheet.

Offered tentatively: we may be misreading the source. Not patched locally: it
changes computed figures. tenforty refuses both inputs on OTS in every year
(28% rate gain in 2020 and 2021 because it has not been enabled, not for a
defect above), and records each defect as a strict xfail in
`tests/special_rate_gains_fixture_test.py` (`test_ots_special_rate_gain_defect`).

---

## 31. 2024 joint 37% bracket starts at $731,201; should be $731,200

**Status: draft, not sent.** Mike sends. Could go with report 1 (same table).

**Release:** OpenTaxSolver2024_22.06 (US_1040)
**File:** `src/taxsolve_US_1040_2024.c:82`, the `brkpt` row for married
filing jointly (qualifying surviving spouse uses the same row):

```c
		{ 0.0,  23200.0,  94300.0, 201050.0, 383900.0, 487450.0, 731201.0, 9e19 },  /* Married, filing jointly. */
```

The 2024 Tax Computation Worksheet (Form 1040 instructions p. 76, section
B) starts the 37% rate at $731,200. With $731,201, `TaxRateFormula` taxes
the dollar between them at 35%, so tax on any joint amount above $731,200 is
$0.02 low.

**Reproducer:** 2024 married filing jointly, wages $1,000,000, long-term gain
$100,000. QDCGTW line 5 is $970,800; line 22 is 970,800 x 0.37 - 73,874.50 =
$285,321.50, and line 25 is $305,321.50. OTS gives $305,321.48.

**Possible fix:** `731200.0`.

Offered tentatively. Not patched locally: it changes a computed figure.
Recorded as a strict xfail in `tests/special_rate_gains_fixture_test.py`
(`2024-mfj-f_control-high`, regular and total tax pinned at -$0.02).

---

## 32. Social Security worksheet: no way to enter a married-filing-separately filer who lived with the spouse (finding OTS-SS-MFS-LIVED-WITH)

**Status: draft, not sent.** Mike sends.

**Releases:** OpenTaxSolver2024_22.06 and OpenTaxSolver2025_23.06 (US_1040)
**Files:** `SocSec_Worksheet()` in `src/taxsolve_US_1040_2024.c` and
`src/taxsolve_US_1040_2025.c`

```c
 if (status == MARRIED_FILING_JOINTLY)
  ws[8] = 32000.0;
 else
  ws[8] = 25000.0;
 ...
 if (status == MARRIED_FILING_JOINTLY)
  ws[10] = 12000.0;
 else
  ws[10] = 9000.0;
```

The Social Security Benefits Worksheet (Form 1040 instructions, 2024 and 2025
p.32) gives $25,000 on line 8 and $9,000 on line 10 to a married-filing-
separately filer only if they "lived apart from your spouse for all of" the
year. One who lived with the spouse "at any time" skips lines 8 through 15,
multiplies line 7 by 85% and enters the result on line 16; Pub. 915 calls this
a base amount of zero.

This is missing support, not a wrong result on inputs OTS can express. As far
as we can see, no input states whether a separate filer lived with the spouse
at any time during the year, and every separate return takes the lived-apart
amounts, which are right for a filer who did live apart all year. The 2025
`CkSepLivedApart` line is a different fact: its comment reads "If status is MFS
or HoH, and lived apart for last 6-months?", the six-month test for being
considered unmarried, so it cannot carry the worksheet's all-year condition
either way (a filer who lived apart for the last six months may still have
lived with the spouse earlier in the year).

**Example (Pub. 915 Example 4, 2024 and 2025):** married filing separately,
lived with the spouse during the year, benefits $4,000, other income $8,000.
The published worksheet gives line 6b $3,400 (85% of $10,000 is $8,500; 85% of
benefits is $3,400; the smaller). Entered in OTS, the only expressible return
is a separate filer, which OTS computes as lived apart: $10,000 is under the
$25,000 base, so line 6b is 0.

**Suggested addition:** a separate yes/no input, "lived with spouse at any
time during the year", that for a separate filer sets line 16 to 85% of line
7 and skips lines 8 through 15.

Offered tentatively, as a feature request: this may be a deliberate
simplification, since the lived-with case is uncommon. Not patched locally.
No strict xfail or known-defect signature is recorded, because no OTS input
states the condition, so there is no computation on expressible inputs to
witness (as for report 27): tenforty refuses such a
return on OTS (`UnsupportedInputError`, "upstream OTS report 32") and the graph
backend computes both cases. tenforty does not use OTS for Social Security
before 2024, so earlier releases were not examined.

---

## 33. US 1040: `Do_SDTW` and other file-scope worksheet state carry from one return to the next in one process (finding OTS-1040-FILE-SCOPE-STATE)

**Status: draft, not sent.** Mike sends.

**Releases:** OpenTaxSolver2018_16.06 through OpenTaxSolver2025_23.06 (every
tracked release)
**File:** `src/taxsolve_US_1040_2019.c:65, 999-1006, 1793-1806` (the same
code is at `taxsolve_US_1040_2018.c:60, 960-967, 1768-1776` and
`taxsolve_US_1040_2025.c:71, 1379-1386, 2627-2635`)

This only matters to a host that calls a program's `main` more than once in
one process. OTS run as shipped, one return per process, is not affected, so
this may well be outside what OTS means to support. We mention it because the
effect on the second return is large and silent, and the change looks small.

```c
int Do_SchedD=No, Do_QDCGTW=No, Do_SDTW=No;
...
        if ((SchedD[18] == 0.0) && (SchedD[19] == 0.0))
	 { /*yes*/
	  Do_QDCGTW = Yes;
	 } /*yes*/
	else
	 { /*no*/
	  Do_SDTW = Yes;
	  Do_QDCGTW = No;
	 } /*no*/
...
   if ((!Do_SDTW) && (!Do_QDCGTW) && ((L3a > 0.0) || (Sched1[13] > 0.0) || ((SchedD[15] > 0.0) && (SchedD[16] > 0.0)) ))
    Do_QDCGTW = Yes;
   if (Do_QDCGTW)
    { ... capgains_qualdividends_worksheets( status ); }
   else
   if (Do_SDTW)
    { ... sched_D_tax_worksheet( status ); }
```

The three flags are file-scope and start at `No`. `main` zeroes the line
arrays (`L`, `SchedD`, `ws_sched_D`, `amtws` and the rest) but, as far as we
can see, never assigns `No` to the flags. Once a return with 28%-rate gain or
unrecaptured section 1250 gain sets `Do_SDTW`, it stays set for every later
return in that process. A later return with no such gain then:

- runs `sched_D_tax_worksheet` even with no capital gains at all, when
  `Do_QDCGTW` is not set for it, and takes its line 12a from that worksheet
  over zeroed Schedule D lines; or
- runs the Qualified Dividends and Capital Gain Tax Worksheet as it should,
  but takes the `Do_SDTW` branches of Form 6251 Part III
  (`amtws[15] = smallerof( amtws[13] + amtws[14], ws_sched_D[10] )` with
  `ws_sched_D[10]` zero), which overstates the AMT.

**Reproducer.** We compiled the unmodified release source as C with `main`
renamed, and called it for two input files in one process:

```c
int ots_1040_main(int argc, char *argv[]);
int main(int argc, char **argv) {
  for (int i = 1; i < argc; i++) {
    char *args[] = {"ots", argv[i], 0};
    if (ots_1040_main(2, args) != 0) return 1;
  }
  return 0;
}
```

```
cc -w -c -Dmain=ots_1040_main taxsolve_US_1040_2019.c -o ots.o
cc -w driver.c ots.o -o harness -lm
./harness first.txt second.txt
```

`first.txt` is the 2019 template with `Status Single`, `D13 100000;` and
`Collectibles 100000;`. With these second returns (2019, Single, one
dependent line left at the template default):

| Second return | Alone | After `first.txt` |
|---|---|---|
| `L1 80000;`, no gains | L12a 10,780.00, L16 10,780.00 | "Doing 'Schedule D Tax Worksheet'", L12a 13,464.00, L16 13,464.00 |
| `L1 42200;` and one long-term sale of 100,000 at zero basis | Form 6251 line 11 0.00, L16 17,002.75 | Form 6251 line 11 1,327.25, L16 18,330.00 |

The 2018 program built the same way gives, for `L1 42000;` and the same sale,
Form 6251 line 11 0.00 alone and 1,519.00 after its `first.txt`; total tax
17,123.00 and 18,642.00. We have not run a released OTS binary this way, and
could not, since each is one return per process.

**Other state of the same kind.** Reading the same program, these also look
to be set by one return and not put back by the next. We saw the first change
a later return's figures and have not found a figure the others change:

- `Do_SchedD`: after any return with a Schedule D entry, a later return with
  none prints the whole Schedule D block (all 0.00), and
  `capgains_qualdividends_worksheets` takes its line 3 from the zeroed
  Schedule D instead of `Sched1[13]`. In the 2019 build above, `L1 80000;`
  with `S1_13 20000;` gives worksheet line 3 20,000.00 and L12a 4,408.75
  alone, and line 3 0.00 and L12a 6,380.00 after the 42,200 return with the
  long-term sale.
- `Do_QDCGTW`, `qcgws6`, `qcgws7`: left from an earlier return's worksheet;
  Form 6251 Part III reads `qcgws6` and `qcgws7`.
- `total_sales`, and `over65` in the years that have it (report 15 covers the
  2025 pair `over65you` / `over65spouse`).

**Possible fix:** assign the initial values at the top of `main`, beside the
loop that zeroes the line arrays, for example
`Do_SchedD = Do_QDCGTW = Do_SDTW = No;  qcgws6 = qcgws7 = 0.0;`. Low
priority, since a standalone run is not affected; offered in case embedding
matters to you.

*Local note (not for sending):* the vendored source is
unchanged and nothing here is patched. tenforty's Cython binding copies every
file-scope variable of the program and of its year's routines back to its
initializer before each native call (`_restore_fresh_process_state`,
tenforty-pc3e), so no tenforty result depends on this. The binding restore is
permanent, not a workaround waiting on this report: it holds for every OTS
program, whatever upstream changes. `tests/ots_fresh_process_state_test.py`
has the sequences above as fresh-process comparisons.

---

## Pending adjudication — do not send

These are disagreements between OTS and PSL Tax-Calculator found by the
differential, where we have not yet worked through the IRS form to decide which
side is wrong. Each needs that adjudication first; if OTS is at fault it gets a
numbered report above, a strict-xfail and a known-defect signature. None is a
claim about OTS yet.

| Bead | Case | Observed |
|---|---|---|
| `tenforty-ifa0` (OTS half) | 2025 Single; SE $212, short-term capital loss −$231,428, ISO $200,000, itemized $1,039 | OTS total tax $28,967.15 vs $28,098.98 from both Tax-Calculator and the graph backend: $868.17 higher, $489.52 beyond the known-defect signature allowances. |
| `tenforty-w4m7` | 2024 HoH; ISO $200,000, itemized, SSTB QBI | OTS AMT $31 beyond tolerance. Form 6251 / 8995-A to check. Possibly the medical half of report 19 (OTS lower by 26% of 7.5% of a negative AGI); not yet checked. |
| `tenforty-kji5` | 2025 MFS; wages $111,988, ordinary dividends $4,943 (qualified $2,471.50), SE $1,119 | OTS income tax $17,180.72 vs Tax-Calculator $17,183.85: $3.13 lower, past the $2 tolerance; the graph backend passes. QDCG worksheet / Tax Table rounding to check. |
| `tenforty-04c` | 2024 HoH; wages $98,094, ordinary = qualified dividends $29,711 | OTS income tax $14,574.65 vs Tax-Calculator $14,578.33: $3.68 lower, $1.68 past the $2 tolerance. Same family as kji5. |

Not upstream, and so not listed: mapping-layer findings in our own OTS input
maps (for example `tenforty-r91.5`, NY exemptions; `tenforty-r91.6`, the OR
spouse exemption; the MA_1 map passing only wages; the CA_540 map never
entering line 62, `tenforty-s48h.108`; PA_40 and VA_760 statuses the forms do
not have, `tenforty-r91.9`). Those are tenforty's to fix.
