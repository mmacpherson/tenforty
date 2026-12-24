# Preview your taxes with an AI assistant

Start with the return you expect to file. Ask which deductions and credits
matter most, then change one thing and compare. Take the questions that
remain to your accountant or check them against your filing software.

Already use a terminal agent? [Start in your terminal](#use-a-terminal-agent).
For a quick look without installing anything, [try the browser example](#try-a-sample-return).

## Use a desktop app

An assistant can set up tenforty and run it for you. Start with an empty
folder called **Tax Preview**. Leave personal files out of it. Even when
the calculation runs on your computer, a hosted assistant may send file
contents and results to its provider. [Choose where your figures go](#choose-where-your-figures-go)
before using real amounts.

Open the folder in one of these apps. You may need a paid plan, permission
to install packages or a separate Python installation.

- [Claude Desktop](https://code.claude.com/docs/en/desktop-quickstart) — select **Code** and start a local session.
- [ChatGPT Desktop](https://learn.chatgpt.com/docs/app) — select **Codex** and open a local project.
- [Google Antigravity](https://antigravity.google/docs/get-started/) — open a project in the desktop app and select a Gemini model.

Try this first with fictional figures.

> Work only in this folder. Check for Python, create an isolated environment
> and install tenforty from PyPI. Ask me before installing system software.
> Save a script and run it for a single filer in 2025 with $75,000 in wages,
> federal only. Run it again adding $12,000 in long-term capital gains.
> Show the installed version, the inputs and the actual output of both runs.
> Compare the two federal tax amounts. If setup fails, stop and tell me
> what’s missing. Don’t estimate the answer yourself.

Check that the app ran the script and that only the gain changed between
runs. If setup stalls, [try the same example in your browser](#try-a-sample-return).
If it works, try the [household example](#run-a-python-script) next.

## Use a terminal agent

Start Pi, OpenCode, [Claude Code](https://code.claude.com/docs/en/cli-reference),
[Codex](https://developers.openai.com/codex/cli/) or
[Google Antigravity CLI](https://antigravity.google/docs/cheatsheet/) (`agy`)
in an empty folder and paste the [sample request](#use-a-desktop-app).
The agent runs tenforty on your computer. Where your prompts and results go
depends on the agent, model, provider and account settings. Available
options vary by agent.

- **Local model.** Connect [Pi](https://docs.pi.dev/latest/models) or
  [OpenCode](https://opencode.ai/docs/models/) to Ollama or LM Studio.
  [Test the saved script offline](#work-offline) before using real amounts.
- **Zero data retention.** A provider still receives your prompts.
  [Check the provider’s settings](#use-a-zero-retention-host) for the
  account and model you plan to use.
- **Your usual hosted model.** Check the provider’s privacy settings and
  what your agent saves locally. You can keep personal amounts out of
  chat by asking for a script that uses fictional figures.

## Choose where your figures go

The calculator runs in your browser. What you paste into a hosted chat
goes to the provider. Start with sample data and leave names, account
numbers and Social Security numbers out of the conversation.

### Work offline

For the browser example, try a local chat app such as
[LM Studio](https://lmstudio.ai/docs/app/offline) or Ollama.
You’ll need enough memory and disk space for the model.

1. Download a local model in LM Studio or follow the
   [Ollama quickstart](https://docs.ollama.com/quickstart). In Ollama, turn off cloud features
   using [Ollama’s local-only setting](https://docs.ollama.com/faq).
2. Open the [calculator](https://mmacpherson.github.io/tenforty/#calculator), choose
   the tax year and wait for the first estimate. Keep this tab open.
3. Disconnect from the network. Test both the calculation and the local
   chat with the [sample below](#try-a-sample-return) before using your
   figures. If either needs a connection, stop and check the setup.
   Keep transcripts out of cloud sync and close the calculator tab
   before reconnecting.

For a terminal agent, install tenforty and save the script while online
using fictional amounts. Disconnect, then ask the agent to rerun it with
a different wage. Check that it can show the new output offline.

### Use a zero-retention host

With Pi, one setup to try is [a custom provider in `models.json`](https://docs.pi.dev/latest/models)
using [Together AI’s compatible endpoint](https://docs.together.ai/docs/inference/sdk-integrations).
For OpenCode, follow [Together’s setup guide](https://docs.together.ai/docs/how-to-use-opencode).
Choose a model that supports tool calls. Keep the API key out of prompts
and scripts. Expect usage charges.

Check [Together’s retention policy](https://docs.together.ai/docs/administration/zero-data-retention)
and confirm **Prompt storage** is off for your organization. Together can
cache intermediate computations for up to 24 hours. Your agent may also
save transcripts locally. Test the [sample request](#use-a-desktop-app)
with fictional amounts before deciding what to share.

### Use Claude, ChatGPT or Gemini

**Skills needed** — opening two browser tabs and copying a few numbers.

1. Open the [calculator](https://mmacpherson.github.io/tenforty/#calculator) in one
   tab. In another, start a new chat in [Claude](https://claude.ai/),
   [ChatGPT](https://chatgpt.com/) or [Gemini](https://gemini.google.com/).
2. Follow the [sample below](#try-a-sample-return). The calculator runs
   `tenforty`, so the chat app doesn't need to install anything.
3. Before using real amounts, check your plan’s history, training and
   retention settings. You can keep the real figures in the calculator
   and ask general questions in chat using made-up amounts.

Some chats can run Python. [Claude’s code execution guide](https://support.claude.com/en/articles/12111783-create-and-edit-files-with-claude)
explains when packages can be installed. [ChatGPT’s data analysis environment](https://help.openai.com/en/articles/8437071-data-analysis-with-chatgpt)
restricts network access. [Gemini can export Python to Colab](https://support.google.com/gemini/answer/14184041)
where available. If you ask a chat app to run `tenforty`, ask
to see the executed code and output. If it can't import the package,
use the calculator.

## Try a sample return

1. In the [calculator](https://mmacpherson.github.io/tenforty/#calculator), choose
   **2025**, **Single** and **Federal only**. Set **Wages and salary** to
   **75000** and leave other income at zero.
2. Find **Estimated tax results** and **How it adds up**. Copy the
   estimated total tax, federal adjusted gross income and federal taxable
   income. Avoid **Copy share link** for personal returns. That link
   includes your inputs.
3. Paste the three labels and amounts into your assistant with this prompt.

> This is a fictional 2025 federal return for a single person with $75,000
> in wages. Walk me through the difference between wages, adjusted gross
> income and taxable income. Which differences can you explain from these
> figures alone? Tell me what you would need to check.

Now change **Long-term capital gain or loss** from **0** to **12000**.
Copy the same three results again and ask this follow-up.

> Only the long-term gain changed. Show the two estimates side by side.
> How much did estimated tax change? Separate what the figures show from
> what you’re inferring about the tax rules.

The estimate is for income tax. Withholding and payments also matter
when working out a refund or balance due. Check [what the calculator
covers](browser-calculator-contract.md) before using your own figures.

## Run a Python script

For more inputs, such as qualifying children, or to repeat a comparison,
use the Python library. A coding agent such as [Claude Code](https://claude.com/claude-code)
or [Codex](https://github.com/openai/codex) can write and run the script.
Keep it so you can check the inputs and run it again when a new form arrives.
A hosted agent may send file contents and command output to its provider
even when Python runs locally. Check local transcripts and logs too.

You can ask a hosted assistant to write the script with fictional data.
Review it for network calls, close the assistant and run the script
offline with real numbers. Restrict the assistant’s access to the folder
and keep the output private.

In a terminal, [install uv](https://docs.astral.sh/uv/getting-started/installation/)
and run these commands while you're online.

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

Save the script in that folder as `preview.py`. Run it with
`uv run --no-sync python preview.py`.

Check the mapping against the [API reference](api-reference.md) and
[your state’s guidance](../README.md#what-is-covered). For instance, the
$3,200 in [1099-DIV box 1a](https://www.irs.gov/instructions/i1099div)
already includes box 1b. The script should pass
`ordinary_dividends=3200` and `qualified_dividends=2600`.
Ask to see `result.assumptions` and correct any that don't fit.

The estimate is for income tax. To work out a balance due or refund,
you also need to account for withholding, estimated payments and any
other items outside the calculation. Check the [limitations](../README.md#limitations),
[what tenforty leaves out](coverage.md)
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
