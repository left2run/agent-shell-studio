"""Local scripted ACP agent for the Studio prelude and screenshots.

Usage: shot_agent.py MODE, where MODE decides how each prompt ends:
  done        finish the turn normally
  working     keep streaming and never finish (the agent looks busy)
  permission  ask for permission and wait (the agent needs attention)
"""

import json
import sys
import time

TEST_COMMAND = "python3 -m unittest discover -s tests"

REPLY = f"""I traced the failure to the token refresh path. `refresh_session` reads
the expiry before the lock is held, so two concurrent requests can both decide
the token is stale and race to rotate it.

The change moves the expiry check inside the lock. The second caller sees
the renewed token and skips rotation.

The regression test starts two callers together and checks that the store
rotates the token once. You can inspect the diff in Magit or run the test
from this checkout with `{TEST_COMMAND}`."""


def send(message):
    print(json.dumps({"jsonrpc": "2.0", **message}), flush=True)


def update(session, payload):
    send({"method": "session/update", "params": {"sessionId": session, "update": payload}})


def tool(session, ident, title, kind, command=None, status="completed"):
    payload = {"sessionUpdate": "tool_call", "toolCallId": ident, "title": title,
               "kind": kind, "status": status}
    if command:
        payload["rawInput"] = {"command": command, "description": title}
    update(session, payload)


def respond(session, mode, turn):
    tag = f"t{turn}"
    update(session, {"sessionUpdate": "agent_thought_chunk",
                     "content": {"type": "text", "text": "Reading the session module first."}})
    tool(session, f"{tag}-read", "Read src/auth/session.py", "read")
    tool(session, f"{tag}-grep", "Search for refresh_session", "search", "rg -n refresh_session src")
    if mode == "working":
        tool(session, f"{tag}-test", "Run the test suite", "execute", TEST_COMMAND, status="in_progress")
        update(session, {"sessionUpdate": "agent_message_chunk",
                         "content": {"type": "text", "text": "Running the full suite to confirm the race…"}})
        return None
    tool(session, f"{tag}-edit", "Edit src/auth/session.py", "edit")
    if mode == "permission":
        send({"jsonrpc": "2.0", "id": 9000 + turn, "method": "session/request_permission",
              "params": {"sessionId": session,
                         "toolCall": {"toolCallId": f"{tag}-push", "title": "git push origin fix/refresh-race",
                                      "kind": "execute",
                                      "rawInput": {"command": "git push origin fix/refresh-race"}},
                         "options": [{"optionId": "once", "name": "Allow", "kind": "allow_once"},
                                     {"optionId": "always", "name": "Always allow", "kind": "allow_always"},
                                     {"optionId": "reject", "name": "Reject", "kind": "reject_once"}]}})
        return None
    tool(session, f"{tag}-test", "Run the test suite", "execute", TEST_COMMAND)
    for chunk in REPLY.split(" "):
        update(session, {"sessionUpdate": "agent_message_chunk",
                         "content": {"type": "text", "text": chunk + " "}})
    return {"stopReason": "end_turn"}


def main():
    mode, = sys.argv[1:]
    created = 0
    turn = 0
    for line in sys.stdin:
        request = json.loads(line)
        if "id" not in request or "method" not in request:
            continue  # notifications and replies to our permission requests
        method = request["method"]
        params = request.get("params", {})
        result = {}
        if method == "initialize":
            result = {"protocolVersion": 1, "authMethods": [], "agentCapabilities": {
                "loadSession": True, "sessionCapabilities": {"resume": {}, "list": {}}}}
        elif method == "session/list":
            result = {"sessions": []}
        elif method == "session/new":
            created += 1
            result = {"sessionId": f"shot-{mode}-{created}"}
        elif method == "session/prompt":
            turn += 1
            time.sleep(0.05)
            result = respond(params["sessionId"], mode, turn)
            if result is None:
                continue  # never answer: the turn stays open
        send({"id": request["id"], "result": result})


if __name__ == "__main__":
    main()
