# A2A

English | [中文](a2a.zh.md)

## Scope

This document fixes `eutopia-protocol-a2a`: how another agent reaches this one, and what the
adapter must supply for it to. It does not define the Agent-to-Agent protocol's own messages —
those are the specification's — and it does not decide who may call, which is
[Access](https://github.com/Astra-Lab-Group/eutopia-security).

## What A2A asks for

**A2A is a server other agents call, not a client that drives a session.**

| A2A operation | Host operation |
|:--|:--|
| Task submitted | `ensure-session`, then `prompt` |
| Task cancelled | `cancel` |
| Task listed | `list-sessions` |
| Agent card | Read from the adapter's own static description |

**A task is a session.** One task maps to one harness session through the same mapping every
other protocol uses, so a caller that reconnects resumes its own task rather than starting a
second one.

## What the adapter supplies

| Member | Value |
|:--|:--|
| `id` | `a2a` |
| `handshake` | The agent card: name, capabilities, skill list |
| `on-prompt` | Resolves at the task's terminal state |
| `on-cancel` | Ends the task; the record keeps what it had |

**The adapter publishes the card and nothing else about itself.** Capability discovery reads
the card; the harness's own capabilities are a property of the deployment, not of this protocol.

## What this adapter does not do

| Not this adapter's | Whose |
|:--|:--|
| Carrying tokens and events | The session's surface |
| Deciding who may call | `eutopia-access` |
| Deciding what a task means | The session |
| Starting a child agent | `eutopia-subagent` |

## What this adapter guarantees

| Guarantee | Consequence |
|:--|:--|
| A task is a session | One mapping, one history, one place to look |
| A reconnect resumes the same task | One caller, one task, however many connections |
| The card is published, not derived | A caller knows what it is calling before it calls |
| The adapter performs no protocol's work beyond translation | The host stays free of A2A |
