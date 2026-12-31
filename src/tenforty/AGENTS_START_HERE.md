# Start with the household’s tax year and state

Use the offline guide to check coverage. Never silently change the year,
state, filing status or backend to get an answer. The default year is 2025.
Every 2026 result is provisional. Ask for relevant facts without collecting
names, addresses or taxpayer numbers.

This example estimates an Ohio resident’s return. Replace the sample
facts with the household’s answers.

```python
import tenforty as tf

print(tf.guide())
print(tf.guide(year=2025))
print(tf.guide(year=2025, state="OH"))
facts = dict(year=2025, state="OH", w2_income=60_000)
review = tf.check(**facts)
if review.ok:
    result = tf.evaluate_return(**facts)
    print(result.total_tax)
    for record in result.assumptions:
        print(record.text)
else:
    for problem in review.problems:
        print(problem.input, problem.code, problem.message, problem.how_to_fix)
```

Ask for missing facts and check again. New answers can reveal more
requirements. Explain the assumptions, omissions and any unknown amounts
before comparing results. A missing figure is different from zero.

For more examples see `.agents/skills/tenforty/SKILL.md` beside this file.
