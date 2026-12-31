# Indiana income tax for 2025

For full-year residents. Start with `tf.guide(year=2025)` for federal inputs. Pass these additional facts together in `tf.state_facts.IN(...)`.

## What to ask

Ask a few relevant questions at a time. Leave out names and identifying numbers. Check missing facts before using a default.

- Were you a full-year Indiana resident? On a joint return, confirm this for both spouses. Which county did each of you live in on January 1, 2025? Stop for part-year residents or different counties. Look up the code offline with `tf.guide(year=2025, state="IN").county_code("Hamilton")`. (`county_code`)
- With dependents, how many children qualify for the additional exemption? How many for the first time? Give both counts, including zero. (`additional_exemption_children`, `first_time_additional_exemption_children`)
- If `tax_exempt_interest` is nonzero, how much does Indiana tax? Check Schedule 1 line 3. (`taxable_exempt_interest`)
- If `schedule_1_income` is nonzero, how much does Indiana tax after Schedule 2 deductions? (`taxable_other_income`)
- Did you rent or own your principal home? Check eligible payments on Schedule 2 lines 1 and 2. If you did both, enter both amounts. (`rent_paid`, `property_tax_paid`)

## Defaults to check

- Missing housing payments give no deduction. Supplying either payment clears the reminder for both.
- For required amounts, enter zero only if you know the answer is zero.

## What the estimate covers

- `state_total_tax` adds state and county tax on IT-40 lines 8 and 9 before credits.
- The estimate uses one county. It cannot handle spouses living in different counties on January 1.
- **additional_exemption_children** (whole number, at least 0). Dependent children who qualify for the Schedule 3 line 3 additional exemption: your child, stepchild, foster child or child under your legal guardianship, under 19 at year end or a full-time student under 24 (Schedule IN-DEP Box E) IN returns with dependents need the number of children who qualify for the additional exemption. Check when nonzero: num_dependents. Defaults to zero when optional. Source — https://forms.in.gov/Download.aspx?id=16915
- **county_code** (whole number, at least 0). Indiana county tax (Form IT-40 line 9, Schedule CT-40) is part of state_total_tax and is owed by nearly every Indiana resident, at 0.5% to 3% of Indiana AGI (line 7) depending on the county. Pass the two-digit code, 1 to 92, of the Indiana county where the primary filer lived on January 1 of the tax year, from the county rate chart on the back of Schedule CT-40 (https://forms.in.gov/Download.aspx?id=16337 for 2024, https://forms.in.gov/Download.aspx?id=16902 for 2025; codes run alphabetically from 1 Adams to 92 Whitley, for example Allen is 2, Hamilton 29, Lake 45, Marion 49 and St. Joseph 71; docs/states/IN.md lists them all). 0 is valid: the filer lived outside Indiana on January 1 (code 00, for example military stationed elsewhere), and line 9 is then 0. Codes 94 to 99 on the chart name states for the county where you worked and are refused. On a joint return both spouses are taxed at this county's rate; a spouse who lived in a different county on January 1 (CT-40 column B) is not supported. Required for Single, Married/Joint, Married/Sep, Head_of_House, Widow(er). No default. Source — https://forms.in.gov/Download.aspx?id=16902
- **first_time_additional_exemption_children** (whole number, at least 0). Of those children, how many are claimed for the additional exemption for the first time (Schedule IN-DEP Box F), which doubles it for that year IN returns with dependents need the number of children claimed for the additional exemption for the first time. Check when nonzero: num_dependents. Defaults to zero when optional. Source — https://forms.in.gov/Download.aspx?id=16915
- **property_tax_paid** (dollar amount, at least 0). Indiana property tax paid during the year on the filer's principal place of residence, less any part deducted on federal Schedule C, E or F. Schedule 2 line 2 deducts the lesser of this and $2,500 ($1,250 married filing separately). Leave it out (or 0) when claiming the Lake County residential income tax credit. Nonnegative; 0 is valid. Absent, no homeowner's deduction is taken and that is reported unless rent_paid is given.  Defaults to zero when optional. Source — https://forms.in.gov/Download.aspx?id=16933
- **rent_paid** (dollar amount, at least 0). Rent paid during the year on the filer's Indiana principal place of residence, where the rented property was subject to Indiana property tax (not government-owned, nonprofit, student or cooperative housing). Schedule 2 line 1 deducts the lesser of this and $3,000 ($1,500 married filing separately). Nonnegative; 0 is valid. Absent, no renter's deduction is taken and that is reported unless property_tax_paid is given.  Defaults to zero when optional. Source — https://forms.in.gov/Download.aspx?id=16933
- **taxable_exempt_interest** (dollar amount, at least 0). The part of tax_exempt_interest (federal Form 1040 line 2a) that Indiana taxes: interest on direct obligations of states other than Indiana and their political subdivisions acquired after December 31, 2011, added back on Schedule 1 line 3. Interest on Indiana obligations, on obligations acquired before 2012, and on obligations of Puerto Rico, Guam, the Virgin Islands and American Samoa stays exempt. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which obligations paid it. Nonnegative, at most tax_exempt_interest; 0 is valid. Nonzero tax_exempt_interest requires the part Indiana taxes: interest on other states' and their localities' obligations acquired after 2011 is added back (Schedule 1 line 3), which the federal amount does not identify. Check when nonzero: tax_exempt_interest. Defaults to zero when optional. Source — https://forms.in.gov/Download.aspx?id=16932
- **taxable_other_income** (dollar amount, at least 0). The part of schedule_1_income (federal Schedule 1 other income) that Indiana taxes, nonnegative, at most a positive schedule_1_income; 0 is valid. The rest of a positive schedule_1_income is deducted on Schedule 2: the state tax refund reported on federal Schedule 1 line 1 (line 3), taxable Social Security (line 5) and railroad retirement benefits (line 6), and the nontaxable part of unemployment compensation from the Unemployment Compensation Worksheet (line 10). Required whenever schedule_1_income is nonzero, because the federal aggregate does not say how Indiana treats it. Nonzero schedule_1_income requires the part Indiana taxes: state tax refunds, taxable Social Security and railroad retirement benefits, and part of unemployment compensation are deducted (Schedule 2 lines 3, 5, 6 and 10), which the federal aggregate does not identify. Check when nonzero: schedule_1_income. Defaults to zero when optional. Source — https://forms.in.gov/Download.aspx?id=16933

## Try a sample return

```python
import tenforty as tf

result = tf.evaluate_return(
    year=2025,
    state="IN",
    state_facts=tf.state_facts.IN(county_code=49),  # Marion County
    filing_status="Single",
    w2_income=60_000,
)
print(result.state_total_tax)
for note in result.assumptions:
    print(note.text)
```

## Official sources

- [IT-40](https://forms.in.gov/Download.aspx?id=16914)
- [CT-40 county codes](https://forms.in.gov/Download.aspx?id=16902)
- [IT-40 instructions](https://forms.in.gov/Download.aspx?id=16915)
- [Schedule 1](https://forms.in.gov/Download.aspx?id=16932)
- [Schedule 2](https://forms.in.gov/Download.aspx?id=16933)
