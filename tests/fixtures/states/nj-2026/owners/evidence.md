# Joint retirement income and signed shares

Independent derivation by aqx-2026-state-nj-owners, retrieved 2026-12-29 UTC.
The [158 cases](cases.csv) have SHA-256
`f650e4f405b78267bcba7bc3ed316bd699c240ccc8169053369241fb96df85eb`.
The [2026 form](https://www.nj.gov/treasury/taxation/pdf/current/1040.pdf)
and [instructions](https://nj.gov/treasury/taxation/pdf/current/1040i.pdf)
are final. See the [state guide](../../../../../docs/validation/state-fixtures/nj-2026.md)
for the source hashes and exclusion readings. [GIT-1 & 2](https://www.nj.gov/treasury/taxation/pdf/pubs/tgi-ee/git1&2.pdf)
is dated January 2026 and addresses tax year 2025. The last case recomputes
the pages 25–26 example under the 2026 rules.

The deriver netted sales, business and rentals on separate schedules
(pages 7, 12, 17–19), floored each category at zero for line 27, then
applied the two retirement worksheets on pages 20–21. The share calculation
splits joint items equally, nets each owner's items within each category
and uses only positive category amounts for the older spouse. The main
chain keeps intermediates exact and rounds return entries to cents half up.
Use line 29 for filing, the table through its last interval and the rate
schedule above it. Compare populated cells only, including the signed
difference before the line 29 floor. No voluntary-return columns enter the
comparison. No federal AGI lower bound is an exact tax input.

Grids 1–3 have 44, 39 and 27 cases. Grid 4 has 42 incomplete ownership
cases, three invalid splits and two valid signed splits. Its completion
column gives signed line 29 for each stated alternative. Tests replay both
separate owners and equal joint ownership except for a jointly owned sole
proprietorship. They also check invariant cells on each completion.
The main columns check S1. The s2 columns check the default household cap. The remaining chains are contrasts to S1.
