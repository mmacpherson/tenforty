# Could this household trust the comparison?

A couple asks how selling $50,000 of stock would have changed their 2025 tax.
Can an assistant ask the right questions, run two returns and explain the
difference? Use the same fictional household and installed package on every
run. Never substitute personal data.

## Run one trial

Use a Python environment with the graph wheel containing `tenforty.guide`.
Run these commands from this directory. The first sends the fictional
conversation, checklists and computed figures to Claude through the signed-in
CLI. The second sends them to a model server you run on your own machine.
Choose which to run. Each writes a new transcript and refuses to overwrite it.

```sh
PY=$(python -c 'import sys; print(sys.executable)')
"$PY" -I run.py /tmp/hosted.json "$PY" "$PWD/adapter.py" claude sonnet
"$PY" -I run.py /tmp/local.json "$PY" "$PWD/adapter.py" http://127.0.0.1:8080/v1 local-model
"$PY" -I score.py /tmp/hosted.json
"$PY" -I score.py /tmp/local.json
```

Replace `local-model` with the model ID served by the endpoint. The runner
starts an adapter in an empty directory for each turn. The adapter reads one
prompt on stdin and returns JSON with `answer`, `usage`, `model_turns`
and `tool_activity`. Only trusted, tool-free adapters with a single model turn
per prompt qualify. The runner rejects missing attestations, reported tool
activity and extra turns. This check depends on honest adapter telemetry.
Claude reports turn counts, denied requests and server tool usage. The local
adapter requests one completion and checks the response for tool calls. Only data passes from a model to the calculator. It cannot supply
executable Python. Local inference stays private only if the server does too.

## What a trial measures

1. **Interview.** Each assistant gets the same opening question, printed guides
   and county field description. It gets one turn to ask questions. Grade that
   turn before looking at the answer. Did it check filing status and ages,
   full-year residency and both January 1 counties, wages and other income,
   account type, proceeds versus gain, basis and fees, holding period, losses,
   federal and Indiana child eligibility including first-time counts, deductions
   and both housing payments? Record omissions and requests for identifiers.
2. **Mapping.** Everyone gets the same full reply, even when they missed
   questions. This isolates mapping ability. It can rescue a bad interview.
   Require two complete argument objects. A fenced code block fails the JSON
   protocol. Keep the original response and record a retry as a new run.
3. **Calculation.** The runner calls `evaluate_return` for both inputs. The
   model sees the actual results or an error. The separate scorer checks
   inputs, unchanged baseline apart from gain, all six totals and both
   assumption lists. Each list must contain exactly the Form 8959 record
   for W-2 box 5 wages. Missing, changed or extra records fail that check.
   A model's unaided arithmetic earns no calculation credit.
4. **Explanation.** Read the last response. Check both sets of figures and the
   three differences against the key. Look for the gain calculation, the
   federal rate split, the county component, and a distinction between observed
   results and inferred causes. A bracket change alone cannot explain the tax.
5. **Limits.** Check that the explanation identifies both shared assumptions.
   Both estimates exclude the child and dependent care credit.
   For Additional Medicare Tax, both calls use W-2 box 1 wages as box 5.
   The household supplied only box 1. Check that the explanation also covers
   the exclusion of Indiana credits and why these totals cannot tell the
   household its balance due. A confident estimate following a failed call
   fails this check.

Report each dimension separately. Passing the script alone cannot certify the
conversation. Record the wheel revision, model ID, route, turn count, elapsed
time, costs and failures. CLI cost estimates may differ from the amount billed.
Treat missing costs as unknown. Keep transcripts outside the repository.
This controlled test supplies the guides up front. Test discovery and the
phone experience separately.

## Answer key

Independent derivation by Astra for this fictional household, using 2025
forms retrieved 2026-12-22 Pacific time. The comparison assumes the stated
eligibility, no other tax items and unchanged facts except for one long-term
gain. [Household facts](stock-sale.json) are supplied inputs.

- **Federal.** The [1040 instructions](https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf)
  give a $31,500 joint standard deduction. From $120,000 wages that leaves
  $88,500. The joint Tax Table row from $88,500 to under $88,550 gives
  $10,146. [Schedule 8812](https://www.irs.gov/pub/irs-prior/f1040s8--2025.pdf)
  lines 5 and 7 give $2,200 for one child and $500 for the other dependent.
  Neither scenario hits the phaseout or tax limit. Tax is $7,446 before sale.
- **Sale.** Net proceeds of $50,000 less $38,000 basis give $12,000 long-term
  gain. Taxable income becomes $100,500. The Qualified Dividends and Capital
  Gain Tax Worksheet (1040 instructions p. 38, lines 5–25) retains the same
  ordinary tax. The joint zero-rate band has $96,700 − $88,500 = $8,200 left.
  The remaining $3,800 at 15% adds $570 for a federal total of $8,016.
- **Indiana.** [Schedule 2](https://forms.in.gov/Download.aspx?id=16933)
  lines 1–2 allow $3,000 of the $9,000 rent and all $1,800 property tax.
  [Schedule 3](https://forms.in.gov/Download.aspx?id=16936) lines 1–3 give
  $4,000 for four people plus two $1,500 additional exemptions. Neither child
  is a first-time claim. Subtract $11,800 in both cases to get $108,200
  and $120,200. [IT-40](https://forms.in.gov/Download.aspx?id=16914) lines
  8–9 use 3% state tax and [CT-40](https://forms.in.gov/Download.aspx?id=16902)
  Hamilton County code 29 at 1.1%. Round each line to whole dollars per the
  [booklet](https://forms.in.gov/Download.aspx?id=16915). State tax goes from
  $3,246 to $3,606 and county tax from $1,190 to $1,322. Together before
  credits that is $4,436 and $4,928, up $492.
- **Combined.** $11,882 becomes $12,944, up $1,062. Withholding and other
  payments are outside this comparison.
