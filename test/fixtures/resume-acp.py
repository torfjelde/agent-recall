#!/usr/bin/env python3
"""Local ACP peer for resume qualification; never executes user tasks."""

import json
import sys
import time


def send(**message):
    print(json.dumps(dict(jsonrpc="2.0", **message)), flush=True)


def options(value="low"):
    return [{"id": "effort", "name": "Effort", "category": "thought_level",
             "type": "select", "currentValue": value,
             "options": [{"value": level, "name": level}
                         for level in ("low", "high")]}]


mode, log_path = sys.argv[1:]
for line in sys.stdin:
    request = json.loads(line)
    with open(log_path, "a", encoding="utf-8") as log:
        log.write(json.dumps(request) + "\n")
    if "id" not in request:
        continue
    method = request.get("method")
    if method == "initialize":
        if mode == "stalled":
            continue
        if mode == "init-error":
            send(id=request["id"], error={"code": -32000, "message": "Fixture init failure"})
            continue
        result = {"protocolVersion": 1, "authMethods": [],
                  "agentInfo": {"name": "recall-resume-fixture", "version": "1"},
                  "agentCapabilities": {"loadSession": mode != "unsupported"}}
        if mode not in ("unsupported", "load", "empty-load"):
            result["agentCapabilities"]["sessionCapabilities"] = {"resume": {}}
    elif method in ("session/resume", "session/load", "session/new"):
        if mode == "missing" and method != "session/new":
            send(id=request["id"], error={"code": -32000, "message": "Session unavailable"})
            continue
        if mode == "slow":
            time.sleep(0.08)
        session_id = request.get("params", {}).get("sessionId", "fallback-native-id")
        if method == "session/load" and mode != "empty-load":
            for kind, text in (("user_message_chunk", "OLD USER PROMPT"),
                               ("agent_message_chunk", "OLD AGENT RESPONSE")):
                send(method="session/update", params={
                    "sessionId": session_id,
                    "update": {"sessionUpdate": kind,
                               "content": {"type": "text", "text": text}}})
        result = {"sessionId": session_id,
                  "models": {"currentModelId": "model-a", "availableModels": [
                      {"modelId": name, "name": name} for name in ("model-a", "model-b")]},
                  "modes": {"currentModeId": "ask", "availableModes": [
                      {"id": name, "name": name} for name in ("ask", "auto")]},
                  "configOptions": options()}
    elif method == "session/set_config_option":
        result = {"configOptions": options(request["params"]["value"])}
    elif method == "session/prompt":
        raise AssertionError("Resume must never submit a user task")
    elif method == "session/list":
        result = {"sessions": []}
    else:
        result = {}
    send(id=request["id"], result=result)
