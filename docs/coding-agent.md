# Preview your return with a coding agent

Start with the return you expect to file. Ask the agent to walk you from
income to taxable income to tax, and show which deductions and credits
made the biggest difference. You can take the resulting questions to
your accountant or check the figures against your filing software.

The result gives you totals and selected fields. For each explanation,
ask to see a field or a comparison that supports it. A full line-by-line
return can include details the library doesn’t model.

A coding agent can write and run a small Python script for you. Keep the
script so you can see exactly what went into `tenforty` and run it again
when a new form arrives.

## Choose where your figures go

Running Python on your computer tells you where the arithmetic happens.
The agent may still send your conversation, file contents and command
output to a model provider. Choose a setup before entering real figures.

1. **Entirely offline.** Install the tools and download a local model
   first. Connect your agent to a model on your computer. Turn off
   cloud features (see [Ollama’s local-only setting](https://docs.ollama.com/faq)).
   Work in a folder outside cloud sync. Disconnect before opening
   your figures and keep the session and its logs local.
2. **A host with zero data retention.** A configurable agent such as
   [pi](https://github.com/badlogic/pi-mono) or
   [OpenCode](https://opencode.ai) can use a hosted model. The host
   receives your figures to process the request. Check that its policy
   covers your account, model and endpoint, what it caches, and what
   the agent itself saves. See [Together AI’s policy](https://docs.together.ai/docs/administration/zero-data-retention)
   for an example.
3. **A hosted assistant with standard settings.** If you already use
   [Claude Code](https://claude.com/claude-code) or
   [Codex](https://github.com/openai/codex), check your plan’s settings
   for chat history, retention and training before deciding what to share.
   Check for local transcripts and command logs too. They can contain
   your figures.

You can also use either hosted option **without sharing your figures**.
Ask for a script using the fictional example below. Review it for network
calls, close the agent, and run the script offline with your own numbers
in a folder you keep out of the agent’s workspace. Restrict the agent’s
file access so it can’t read that folder later. Keep the output private too.

## Make a first estimate

In a fresh folder, install the library. If you use [uv](https://docs.astral.sh/uv/),
run these commands while you're online.

```sh
mkdir tax-preview && cd tax-preview
uv venv && uv pip install tenforty
```

Start with the amounts you need. A scan of a W-2 or a brokerage statement
can expose names, addresses, Social Security numbers and account numbers.
Leave those out. Here is a prompt you can try with invented figures.

> Use `tenforty` to preview our 2025 federal and California income taxes.
> We lived in California all year and file jointly. Both children qualify
> for the child tax credit. Our W-2 box 1 wages were $182,400 and $64,100.
> We had $1,150 in bank interest, $3,200 in ordinary dividends including
> $2,600 in qualified dividends, and $12,000 in net long-term gains.
>
> First show me which input each amount goes into. Ask about missing
> facts and flag anything the library can't represent. Let me check that
> list before you run the script.
>
> Then show federal and state figures separately. Explain how we got
> from income to tax, which deductions and credits mattered most, and
> what the calculation assumed. Back up each explanation with a printed
> result or a second run changing one input. Label any inference. Give
> me the script and a short list of things to check before filing.

Check the mapping against the [API reference](api-reference.md) and
[your state’s guidance](../README.md#what-is-covered). For instance, the
$3,200 in [1099-DIV box 1a](https://www.irs.gov/instructions/i1099div)
already includes box 1b. The script should pass
`ordinary_dividends=3200` and `qualified_dividends=2600`.
Ask to see `result.assumptions` and correct any that don't fit.

The estimate is for income tax. To work out a balance due or refund,
you also need to account for withholding, estimated payments and any
other items outside the calculation. Check the [limitations](../README.md#limitations)
and [evidence for your return](evidence-summary.md) before relying on a
figure. This is a preview for discussion, not a filing or tax advice.

## Ask what would change

Keep the original estimate. Ask one question at a time.

> What if we sold another $50,000 of stock in December? What else do
> you need to know before you can calculate the difference?

A good follow-up asks about the [adjusted basis of the shares](https://www.irs.gov/taxtopics/tc409)
and how long you held them. Suppose the sale would bring in $50,000
after fees, the adjusted basis is $38,000 and the gain is long term.
That adds $12,000 to the $12,000 of gains already in the example.

> Run the same return with `long_term_capital_gains` increased from
> $12,000 to $24,000. Hold everything else fixed. Show me the original
> tax, revised tax and difference for federal and California separately.
> Which fields changed? Show the figures behind your explanation and
> say what you can’t tell from the results.

You can check the comparison by running the saved script twice. Bring
any unexplained difference to your preparer along with the assumptions
and the figures you used.
