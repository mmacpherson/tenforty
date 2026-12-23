"""Send a single synthetic prompt to a model with no tools."""

import json
import subprocess
import sys
import urllib.request


def local(url, model, prompt):
    """Use a local OpenAI-compatible endpoint."""
    payload = {
        "model": model,
        "messages": [{"role": "user", "content": prompt}],
        "temperature": 0,
        "max_tokens": 4096,
    }
    request = urllib.request.Request(
        url.rstrip("/") + "/chat/completions",
        data=json.dumps(payload).encode(),
        headers={"Content-Type": "application/json"},
    )
    with urllib.request.urlopen(request, timeout=270) as response:
        data = json.load(response)
    message = data["choices"][0]["message"]
    return {
        "model_turns": len(data["choices"]),
        "tool_activity": bool(
            message.get("tool_calls") or message.get("function_call")
        ),
        "answer": message["content"],
        "usage": {
            "model": data["model"],
            "route": "local",
            "cost_usd": None,
            **data["usage"],
        },
    }


def hosted(model, prompt):
    """Use the Claude CLI with an empty tool list and no session persistence."""
    result = subprocess.run(
        [
            "claude",
            "-p",
            "--model",
            model,
            "--tools",
            "",
            "--strict-mcp-config",
            "--setting-sources",
            "",
            "--no-session-persistence",
            "--system-prompt",
            "Respond to the supplied text.",
            "--output-format",
            "json",
        ],
        input=prompt,
        text=True,
        capture_output=True,
        timeout=270,
        check=True,
    )
    data = json.loads(result.stdout)
    if data["is_error"]:
        raise RuntimeError("Claude returned an error")
    return {
        "model_turns": data["num_turns"],
        "tool_activity": bool(
            data.get("permission_denials")
            or any(data["usage"]["server_tool_use"].values())
        ),
        "answer": data["result"],
        "usage": {
            "route": "hosted",
            "model": list(data["modelUsage"]),
            "estimated_usd": data.get("total_cost_usd"),
            **data["usage"],
        },
    }


if __name__ == "__main__":
    route, model = sys.argv[1:]
    prompt = sys.stdin.read()
    print(
        json.dumps(
            hosted(model, prompt) if route == "claude" else local(route, model, prompt)
        )
    )
