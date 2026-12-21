#!/usr/bin/env python3
"""Deterministic fake ACP (Agent Client Protocol) stdio server for ERT tests."""

import json
import sys
import time


def send(obj):
    sys.stdout.write(json.dumps(obj, separators=(",", ":")) + "\n")
    sys.stdout.flush()


def read_msg():
    line = sys.stdin.readline()
    if not line:
        return None
    line = line.strip()
    if not line:
        return None
    return json.loads(line)


def main():
    next_server_id = 1000
    session_counter = 0
    last_mcp_servers = []

    while True:
        msg = read_msg()
        if msg is None:
            break
        method = msg.get("method")
        req_id = msg.get("id")
        params = msg.get("params") or {}

        if method == "initialize":
            send({
                "jsonrpc": "2.0",
                "id": req_id,
                "result": {
                    "protocolVersion": 1,
                    "agentCapabilities": {"loadSession": True},
                    "agentInfo": {"name": "fake-acp", "version": "1.0.0"},
                },
            })
        elif method == "session/new":
            session_counter += 1
            sid = f"acp-sess-{session_counter}"
            last_mcp_servers = params.get("mcpServers") or []
            send({
                "jsonrpc": "2.0",
                "id": req_id,
                "result": {"sessionId": sid},
            })
        elif method == "session/load":
            sid = params.get("sessionId", "acp-loaded")
            send({
                "jsonrpc": "2.0",
                "id": req_id,
                "result": {"sessionId": sid},
            })
        elif method == "session/prompt":
            sid = params.get("sessionId", "acp-sess-1")
            prompt_blocks = params.get("prompt") or []
            text = "".join(b.get("text", "") for b in prompt_blocks if isinstance(b, dict))

            if text == "MCP_INFO":
                names = [s.get("name") for s in last_mcp_servers]
                urls = [s.get("url") for s in last_mcp_servers]
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "agent_message_chunk",
                            "content": {
                                "type": "text",
                                "text": json.dumps({"names": names, "urls": urls}),
                            },
                        },
                    },
                })
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text.startswith("PERM:"):
                next_server_id += 1
                pid = next_server_id
                send({
                    "jsonrpc": "2.0",
                    "id": pid,
                    "method": "session/request_permission",
                    "params": {
                        "sessionId": sid,
                        "toolCall": {
                            "toolCallId": "tc-perm",
                            "title": "Run shell command",
                            "kind": "execute",
                            "rawInput": {"command": text[5:]},
                        },
                        "options": [
                            {"optionId": "allow-once", "name": "Allow once", "kind": "allow_once"},
                            {"optionId": "reject-once", "name": "Reject", "kind": "reject_once"},
                        ],
                    },
                })
                resp = read_msg()
                outcome = (resp or {}).get("result", {}).get("outcome", {})
                chosen = outcome.get("optionId", outcome.get("outcome", "unknown"))
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "agent_message_chunk",
                            "content": {"type": "text", "text": f"perm:{chosen}"},
                        },
                    },
                })
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text.startswith("READ:"):
                path = text[5:]
                next_server_id += 1
                pid = next_server_id
                send({
                    "jsonrpc": "2.0",
                    "id": pid,
                    "method": "fs/read_text_file",
                    "params": {"sessionId": sid, "path": path},
                })
                resp = read_msg() or {}
                if "error" in resp:
                    reply = f"err:{resp['error'].get('message', '')}"
                else:
                    reply = f"read:{resp.get('result', {}).get('content', '')}"
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "agent_message_chunk",
                            "content": {"type": "text", "text": reply},
                        },
                    },
                })
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text.startswith("WRITE:"):
                path, content = text[6:].split("::", 1)
                next_server_id += 1
                pid = next_server_id
                send({
                    "jsonrpc": "2.0",
                    "id": pid,
                    "method": "fs/write_text_file",
                    "params": {"sessionId": sid, "path": path, "content": content},
                })
                resp = read_msg() or {}
                reply = "err" if "error" in resp else "wrote:ok"
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "agent_message_chunk",
                            "content": {"type": "text", "text": reply},
                        },
                    },
                })
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text == "HANG":
                # Deliberately do not respond to test client-side RPC timeout.
                pass
            elif text == "SLOW_CANCEL":
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "tool_call",
                            "toolCallId": "tc-slow",
                            "title": "Waiting",
                            "status": "in_progress",
                        },
                    },
                })
                # Wait for session/cancel notification.
                next_msg = read_msg()
                if next_msg and next_msg.get("method") == "session/cancel":
                    send({
                        "jsonrpc": "2.0",
                        "method": "session/update",
                        "params": {
                            "sessionId": sid,
                            "update": {
                                "sessionUpdate": "agent_message_chunk",
                                "content": {"type": "text", "text": "cancelled-ok"},
                            },
                        },
                    })
                    send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "cancelled"}})
            else:
                # Normal streaming turn with thought, tool_call, tool_call_update, and 2 text chunks.
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "agent_thought_chunk",
                            "content": {"type": "text", "text": "thinking..."},
                        },
                    },
                })
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "tool_call",
                            "toolCallId": "tc-1",
                            "title": "Inspect file",
                            "kind": "read",
                            "status": "in_progress",
                            "rawInput": {"path": "README.org"},
                        },
                    },
                })
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "tool_call_update",
                            "toolCallId": "tc-1",
                            "title": "Inspect file",
                            "status": "completed",
                        },
                    },
                })
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "agent_message_chunk",
                            "content": {"type": "text", "text": "echo:"},
                        },
                    },
                })
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "agent_message_chunk",
                            "content": {"type": "text", "text": text},
                        },
                    },
                })
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
        elif method == "session/cancel":
            pass
        elif req_id is not None:
            send({
                "jsonrpc": "2.0",
                "id": req_id,
                "error": {"code": -32601, "message": f"Unknown method {method}"},
            })


if __name__ == "__main__":
    main()
