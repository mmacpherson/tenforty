---
name: tenforty
description: Estimate US federal and state income tax or compare household scenarios with the installed tenforty Python library. Use for questions about a return, a proposed change or a tax estimate.
---

# Estimate and compare

1. Ask for the tax year, jurisdiction and decision. Explain where the calculation
   runs and who can see the conversation. Request only relevant facts. Leave
   out identifying numbers, names and addresses.
2. Read the installed version's checklist with `import tenforty as tf` and
   `print(tf.guide())`, then `print(tf.guide(year=year))`. For a state, use
   `print(tf.guide(year=year, state=state))`. For details, inspect
   `help(tf.evaluate_return)` and `tf.state_facts.available(state, year)`.
   Respect unsupported returns. Never silently change the year or jurisdiction.
3. Ask the relevant questions in ordinary language. Ask about residency first,
   as the federal guide's first question does: tenforty computes only resident
   returns, so a nonresident, dual-status, part-year state or nonresident state
   return is outside scope. Check eligibility, defaults and scope before
   entering values. Distinguish missing facts from zero.
   Show the household how its answers map to inputs. Run `tf.check(**inputs)`
   and resolve its problems before evaluating. Check again after each correction.
   Ask about the gaps in the guide's limitations that could apply to this
   household. A federal return with one is not refused. When one applies and
   is not already included through a documented workaround, say what the
   estimate leaves unmodeled. Give a direction only where the coverage page
   gives one, and say when the return is outside scope, as for a nonresident.
   The coverage page is docs/coverage.md in the repository:
   https://github.com/mmacpherson/tenforty/blob/main/docs/coverage.md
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
