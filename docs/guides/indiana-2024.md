# Indiana income tax for 2024

For full-year residents. Start with `tf.guide(year=2024)` for federal inputs. Pass these additional facts together in `tf.state_facts.IN(...)`.

## What to ask

Ask a few relevant questions at a time. Leave out names and identifying numbers. Check missing facts before using a default.

- Were you a full-year Indiana resident? On a joint return, confirm this for both spouses. Which county did each of you live in on January 1, 2024? Stop for part-year residents or different counties. Look up the code offline with `tf.guide(year=2024, state="IN").county_code("Hamilton")`. (`county_code`)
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

## Try a sample return

```python
import tenforty as tf

result = tf.evaluate_return(
    year=2024,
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

- [IT-40](https://forms.in.gov/Download.aspx?id=16344)
- [CT-40 county codes](https://forms.in.gov/Download.aspx?id=16337)
- [IT-40 instructions](https://forms.in.gov/Download.aspx?id=16379)
- [Schedule 1](https://forms.in.gov/Download.aspx?id=16352)
- [Schedule 2](https://forms.in.gov/Download.aspx?id=16353)
