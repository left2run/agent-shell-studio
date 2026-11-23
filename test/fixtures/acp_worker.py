"""Minimal local ACP peer for Studio's integration tests; no agent account or network."""

import json
import os
import signal
import sys
import time


def main():
    trace, = sys.argv[1:]
    created = 0
    attachment = None
    if os.path.isfile("hold-on-stop"):
        signal.signal(signal.SIGTERM, signal.SIG_IGN)
    for line in sys.stdin:
        request = json.loads(line)
        if "id" not in request:
            continue
        method = request["method"]
        params = request.get("params", {})
        if method in ("session/load", "session/resume"):
            while os.path.isfile("hold-resume"):
                time.sleep(0.01)
        if method in ("session/load", "session/resume") and os.path.isfile("reject-resume"):
            print(json.dumps({"jsonrpc": "2.0", "id": request["id"], "error": {
                "code": -32001, "message": "Session unavailable"}}), flush=True)
            continue
        if method == "initialize" and os.path.isfile("fail-initialize"):
            print(json.dumps({"jsonrpc": "2.0", "id": request["id"], "error": {
                "code": -32603, "message": "Fixture temporarily unavailable"}}), flush=True)
            continue
        result = {}
        if method == "initialize":
            result = {"protocolVersion": 1, "authMethods": [], "agentCapabilities": {
                "loadSession": True, "sessionCapabilities": {"resume": {}, "list": {}}}}
        elif method == "session/list":
            while os.path.isfile("hold-list"):
                time.sleep(0.01)
            sessions = []
            if os.path.isfile("offer-latest"):
                sessions.append({"sessionId": "fixture-latest", "cwd": os.getcwd(),
                                 "updatedAt": "2026-01-01T00:00:00Z"})
            result = {"sessions": sessions}
        elif method == "session/new":
            created += 1
            attachment = str(os.getpid()) if created == 1 else f"{os.getpid()}-{created}"
            if os.path.isfile("hold-new") and created == 1:
                with open("published-id", "w", encoding="utf-8") as f:
                    f.write(attachment)
                while os.path.isfile("hold-new"):
                    time.sleep(0.01)
            result = {"sessionId": attachment}
        elif method in ("session/load", "session/resume"):
            attachment = params["sessionId"]
        elif method == "session/prompt":
            if os.path.isfile("published-id") and attachment != params["sessionId"]:
                raise ValueError("Prompt does not belong to this worker")
            if os.path.isfile("request-permission"):
                print(json.dumps({"jsonrpc": "2.0", "id": 42, "method": "session/request_permission",
                                  "params": {"sessionId": params["sessionId"],
                                             "toolCall": {"toolCallId": "read", "title": "Read", "kind": "read"},
                                             "options": [{"optionId": "once", "name": "Allow",
                                                          "kind": "allow_once"}]}}), flush=True)
                continue
            result = {"stopReason": "end_turn"}
        with open(trace, "a", encoding="utf-8") as log:
            print(json.dumps({"method": method, "pid": os.getpid(), "directory": os.getcwd(),
                              "cwd": params.get("cwd"), "session": params.get("sessionId"),
                              "text": "".join(item.get("text", "") for item in params.get("prompt", []))}), file=log)
        print(json.dumps({"jsonrpc": "2.0", "id": request["id"], "result": result}), flush=True)
        if method in ("session/load", "session/resume") and os.path.isfile("exit-on-resume"):
            time.sleep(0.025)
            return


if __name__ == "__main__":
    main()
