# Previewing your own return with a coding agent

The most practical way to use `tenforty` on your own taxes today is to let a
coding agent drive it, such as [Claude Code](https://claude.com/claude-code),
[Codex](https://github.com/openai/codex), or an open-source agent like
[pi](https://github.com/badlogic/pi-mono) or [OpenCode](https://opencode.ai).
You describe your situation in plain language, and the agent maps your
figures onto `tenforty`'s inputs, runs the return, and answers follow-up
questions by changing inputs and re-running.

How much to trust the result depends on what your return contains. The
[evidence summary](evidence-summary.md) says, for each kind of return,
what is checked against independent published values and
what is only checked for agreement between the backends, against snapshots, or
by property tests. Tax-Calculator serves as an independent federal model
([differential audit](taxcalc-differential-audit.md)). It's still a
**preview**, not a filing: nothing is guaranteed, and the usual way it goes wrong is a figure from
your documents that the agent maps to the wrong input or that `tenforty`
doesn't model (see the [API reference](api-reference.md) and
[limitations](../README.md#limitations)). It's well suited to "what will I owe,
and why?" and "what happens if I sell this stock in December?" before you file
with your usual software or preparer, and to cross-checking that software
afterwards.

**1. Decide where your data goes.** Your return is about as sensitive as
personal data gets, and everything you tell the agent is sent to whichever
model provider it uses. That's a choice worth making deliberately, and it's
yours to make:

- If you use a hosted agent from Anthropic, OpenAI, or another provider, read
  that provider's data-retention and training policies for the plan you're on.
- Open-source agents such as pi and OpenCode can point at other endpoints,
  including inference providers that offer zero data retention, such as
  [DeepInfra](https://docs.deepinfra.com/account/data-privacy) or
  [Together AI](https://docs.together.ai/docs/zero-data-retention). Check
  their current terms yourself.
- For the most privacy, run a model locally with a tool like
  [llama.cpp](https://github.com/ggml-org/llama.cpp),
  [Ollama](https://ollama.com), or [LM Studio](https://lmstudio.ai), so nothing
  leaves your machine.

**2. Consider giving it numbers, not documents.** Transcribing the figures you
need (W-2 box 1, 1099-INT and 1099-DIV totals, net short- and long-term gains,
and so on) shares far less than scans that carry your SSN and account numbers.

**3. Work in a scratch directory** and let the agent install `tenforty` there:

```sh
mkdir tax-preview && cd tax-preview
uv venv && uv pip install tenforty
```

**4. Ask, and ask for the mapping back.** For example:

> Use the `tenforty` Python package (read its README and docs/api-reference.md for the inputs) to
> estimate my 2025 federal and California taxes. Married filing jointly, two
> kids. W-2 box 1: $182,400 and $64,100. 1099-INT: $1,150. 1099-DIV: $3,200
> ordinary, $2,600 qualified. Long-term gains: $12,000. Before running anything,
> show me how you mapped each of my figures to a `tenforty` input, and list
> anything I gave you that `tenforty` can't represent.

The last instruction matters most. A figure the agent silently drops, or puts
in the wrong input, is the most likely way to get a confidently wrong answer.
One common trap: `ordinary_dividends` is the *total* (1099-DIV box 1a) and
already includes `qualified_dividends` (box 1b).

Once the baseline matches your expectations, the follow-ups are where the
package earns its keep: sweeps over a gain you
haven't realized yet, or how close you are to AMT.
