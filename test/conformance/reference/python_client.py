#!/usr/bin/env python3
"""Reference conformance client for the core Python SDK (python/ in this repo).

Implements every scenario in test/conformance/README.md. Run it through the runner:

    node test/conformance/run.mjs --scenario all -- python test/conformance/reference/python_client.py

Negative controls (the runner must report FAIL for these):

    --negative no-tool-handler  declare encrypt_string without a handler, so nothing answers the
                                runtime's external_tool.requested event; the turn never ends and
                                this client waits forever, like a broken SDK would
    --negative no-tool          do not declare encrypt_string at all
"""

from __future__ import annotations

import argparse
import asyncio
import json
import os
import sys
import traceback
from typing import Any

from copilot import CopilotClient, RuntimeConnection
from copilot.rpc import PermissionDecisionApproveOnce, PermissionDecisionReject
from copilot.session_events import (
    AssistantMessageData,
    SessionErrorData,
    SessionIdleData,
    ToolExecutionProgressData,
)
from copilot.tools import Tool, ToolInvocation, ToolResult

MODEL = "claude-sonnet-4.5"
TOOL_NAME = "encrypt_string"
TOOL_DESCRIPTION = "Encrypts a string"
TOOL_PARAMETERS = {
    "type": "object",
    "properties": {"input": {"type": "string", "description": "String to encrypt"}},
    "required": ["input"],
}
TOOL_RESULT = "HELLO"
TOOL_PROMPT = "Use encrypt_string to encrypt this string: Hello"
PROGRESS_MESSAGE = "encrypting"
ASK_USER_PROMPT = (
    "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. "
    "Wait for my response before continuing."
)
ASK_USER_ANSWER = "Option A"
SCENARIOS = ("tools", "permission-reject", "tool-progress", "ask-user")


def empty_result(scenario: str) -> dict[str, Any]:
    return {
        "scenario": scenario,
        "toolCalls": [],
        "permissionRequests": [],
        "progressMessages": [],
        "userInputRequests": [],
        "finalMessage": "",
        "error": None,
    }


async def run(scenario: str, negative: str | None, result: dict[str, Any]) -> None:
    cli_path = os.environ["COPILOT_CLI_PATH"]
    work_dir = os.environ["CONFORMANCE_WORK_DIR"]
    # Report our own timeout before the runner's per-scenario limit kills us.
    wait_seconds = max(10.0, float(os.environ.get("CONFORMANCE_TIMEOUT_SECONDS", "180")) - 20.0)

    async def encrypt_string(invocation: ToolInvocation) -> ToolResult:
        arguments = invocation.arguments
        if isinstance(arguments, str):
            arguments = json.loads(arguments)
        result["toolCalls"].append({"name": invocation.tool_name, "arguments": arguments})
        if scenario == "tool-progress":
            # The SDK's progress API is best-effort; it must not fail the call on old runtimes.
            await invocation.report_progress(PROGRESS_MESSAGE)
        return ToolResult(text_result_for_llm=TOOL_RESULT, result_type="success")

    def on_permission_request(request: Any, invocation: Any) -> Any:
        result["permissionRequests"].append({"kind": request.kind})
        if scenario == "permission-reject":
            return PermissionDecisionReject()
        return PermissionDecisionApproveOnce()

    async def on_user_input_request(request: Any, invocation: Any) -> dict[str, Any]:
        result["userInputRequests"].append({"question": request["question"]})
        return {"answer": ASK_USER_ANSWER, "wasFreeform": False}

    # Spawn the CLI over stdio with the inherited environment (the runner's proxy settings,
    # fake tokens and isolated COPILOT_HOME); no explicit token is needed.
    client = CopilotClient(
        mode="coding-agent",
        runtime=RuntimeConnection.for_spawned_stdio(path=cli_path, working_directory=work_dir),
    )
    await client.start()
    try:
        options: dict[str, Any] = {
            "model": MODEL,
            "working_directory": work_dir,
            "permissions": {"on_request": on_permission_request},
        }
        if scenario == "ask-user":
            options["interaction"] = {"on_user_input_request": on_user_input_request}
        elif negative != "no-tool":
            handler = None if negative == "no-tool-handler" else encrypt_string
            options["tools"] = {
                "definitions": [
                    Tool(
                        name=TOOL_NAME,
                        description=TOOL_DESCRIPTION,
                        parameters=TOOL_PARAMETERS,
                        handler=handler,
                    )
                ]
            }
        session = await client.create_session(**options)

        done = asyncio.Event()
        last_message = ""
        sent = False

        def on_event(event: Any) -> None:
            nonlocal last_message
            if event.agent_id:
                return  # sub-agent events never end the main turn
            data = event.data
            if isinstance(data, AssistantMessageData):
                last_message = data.content or ""
            elif isinstance(data, ToolExecutionProgressData):
                result["progressMessages"].append(data.progress_message)
            elif isinstance(data, SessionErrorData):
                if result["error"] is None:
                    result["error"] = f"session.error: {data.message}"
            elif isinstance(data, SessionIdleData) and sent:
                done.set()

        session.on(on_event)
        sent = True
        await session.send(ASK_USER_PROMPT if scenario == "ask-user" else TOOL_PROMPT)
        if negative == "no-tool-handler":
            await done.wait()
        else:
            try:
                await asyncio.wait_for(done.wait(), wait_seconds)
            except asyncio.TimeoutError:
                result["error"] = result["error"] or f"timed out after {wait_seconds:.0f}s waiting for session.idle"
        result["finalMessage"] = last_message
        await session.disconnect()
    finally:
        try:
            await asyncio.wait_for(client.stop(), 30)
        except BaseException:  # noqa: BLE001 - always fall back to a hard stop
            await client.force_stop()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--negative", choices=["no-tool-handler", "no-tool"], help="run a negative control")
    args = parser.parse_args()

    scenario = os.environ.get("CONFORMANCE_SCENARIO", "")
    result = empty_result(scenario)
    if scenario not in SCENARIOS:
        result["error"] = f"unknown scenario {scenario!r}; expected one of {', '.join(SCENARIOS)}"
    else:
        try:
            asyncio.run(run(scenario, args.negative, result))
        except BaseException as e:  # noqa: BLE001 - every failure must still produce a result line
            traceback.print_exc(file=sys.stderr)
            result["error"] = result["error"] or f"{type(e).__name__}: {e}"
    sys.stdout.write("CONFORMANCE_RESULT " + json.dumps(result, separators=(",", ":")) + "\n")
    sys.stdout.flush()
    return 0


if __name__ == "__main__":
    sys.exit(main())
