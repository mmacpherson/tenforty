# Single W-2 admission in 2026

Independent derivation by Claude from the IRS publications below, retrieved
2026-12-24 UTC. The tests probe each endpoint and the adjacent cents.
All three checks depend on the household facts in [the wage cases](evidence.md).

| Amount | Accepted interval | Reason |
|---|---|---|
| Box 1 | At least $19,540 | With no qualifying child, the nonjoint EIC column stops here. See the starred cell in the [EIC Table](https://www.irs.gov/pub/irs-pdf/p1040.pdf) and the completed phaseout in [Rev. Proc. 2025-32 §4.06(1)](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf). |
| Box 1 | At most $90,100 | [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf) lines 1a and 1b subtract the basic deduction. Line 2a adds it back. Without other adjustments or preferences, line 4 equals wages. The Single exemption on line 5 covers the entire amount, leaving no AMT under line 6. |
| Box 5 | $0 to $200,000 inclusive | With no additional tips or wages on [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf) lines 2 and 3, line 4 equals box 5. Line 6 is zero through the Single threshold on line 5. Self-employment and railroad compensation are excluded. |

The upper wage bound limits this test. Higher wages alone do not establish
AMT liability. The arithmetic relies on the printed form. The 2026 AMT
instructions remain unverified. The filer must explicitly establish the
ordinary tax method while the main instructions are in draft.

## Source digests

| Document | URL | SHA-256 |
|---|---|---|
| Form 1040 (2026) | https://www.irs.gov/pub/irs-pdf/f1040.pdf | b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef |
| Publication 1040 (2026) | https://www.irs.gov/pub/irs-pdf/p1040.pdf | c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9 |
| Form 6251 (2026) | https://www.irs.gov/pub/irs-pdf/f6251.pdf | e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c |
| Form 8959 (2026) | https://www.irs.gov/pub/irs-pdf/f8959.pdf | ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe |
| Rev. Proc. 2025-32 | https://www.irs.gov/pub/irs-drop/rp-25-32.pdf | e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b |
