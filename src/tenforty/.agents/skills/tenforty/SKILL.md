---
name: tenforty
description: Estimate US federal and state income tax or compare household scenarios with the installed tenforty Python library. Use for questions about a return, a proposed change or a tax estimate.
---

# Estimate and compare

1. Ask for the tax year, jurisdiction and decision. Explain where the calculation
   runs and who can see the conversation. Request only relevant facts. Leave
   out identifying numbers, names and addresses.
2. Read the installed version's checklist with `import tenforty as tf` and
   `print(tf.guide(year=year))`. For a state, also try
   `print(tf.guide(year=year, state=state))`. If a guide is missing, inspect
   `help(tf.evaluate_return)` and `tf.state_facts.available(state, year)`.
   Respect unsupported returns. Never silently change the year or jurisdiction.
3. Ask the relevant questions in ordinary language. Check eligibility, defaults
   and scope before entering values. Distinguish missing facts from zero.
   Show the household how its answers map to inputs. Flag unresolved facts.
   Ask whether any item the guide says is left out applies, such as
   retirement income, unemployment, adjustments, Schedule 3 credits or the
   listed situations. A federal return with one is not refused, so when one
   applies, tell the household it is left out of the estimate and in which
   direction that can move the result; docs/coverage.md gives each effect.
4. Run `tf.evaluate_return` for the baseline. For a comparison, change only
   the relevant inputs and rerun. If the library refuses a return, explain
   what is missing. If you cannot execute it, say so and offer reproducible
   code. Never present an unexecuted estimate as a result.
5. Show federal, state and combined totals, the differences and both sets of
   `result.assumptions`. Tie explanations to fields or controlled reruns.
   Label inferences and exclusions. Distinguish estimated tax from a balance
   due or refund. Explain that the estimate is for planning and does not
   constitute a filing or tax advice. Share the calls so the household can
   check the calculation.
