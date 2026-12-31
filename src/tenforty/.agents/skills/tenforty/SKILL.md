---
name: tenforty
description: Estimate US federal and state income tax or compare household scenarios with the installed tenforty Python library. Use for questions about a return, a proposed change or a tax estimate.
---

# Estimate and compare

```python
import tenforty as tf

print(tf.guide(year=2025, state="OH"))
print(tf.check(year=2025, state="OH", w2_income=60_000))
print(tf.evaluate_return(year=2025, state="OH", w2_income=60_000))
```

1. Ask about residency first, then year, state and the decision. Explain
   where the calculation runs. Leave out names, addresses and identifying
   numbers. Stop if the return is outside scope. Never switch year or state.
2. After `import tenforty as tf`, print `tf.guide()` for coverage and
   `tf.guide(year, state)` for the interview. Use `.field(name)` for details
   and `.full()` for sources. Ask a few relevant questions at a time.
   Show how answers map to inputs. Distinguish unknown amounts from zero.
3. Print `tf.check(**inputs)`. Resolve blockers and check again.
   Ask about the gaps in the guide's limitations that could apply.
   Never recode income to simulate missing rules.
4. Print `tf.evaluate_return(**inputs)` and explain omissions, assumptions
   and uncertainty before quoting the totals. Compare scenarios changing
   only the requested inputs. Distinguish liability from a refund or balance.
   Give a direction only where the coverage page gives one.
   https://github.com/mmacpherson/tenforty/blob/main/docs/coverage.md
