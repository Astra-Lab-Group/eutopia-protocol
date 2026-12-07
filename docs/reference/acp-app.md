# ACP app

English | [中文](acp-app.zh.md)

## Scope

This document fixes `eutopia-acp-app`: the bundle that turns an instance into something an ACP
client can drive. It does not define the protocol — that is [ACP](acp.md) — and it does not
decide what a session may do, which is [Permission](https://github.com/Astra-Lab-Group/eutopia-execution/blob/master/docs/reference/permission.md).

## What the bundle is

**A bundle is a group of rows an entry surface needs.** The ACP app is the rows that make one
deployment reachable over ACP and nothing else.

| It contains | Why |
|:--|:--|
| The protocol host | So a session has an address |
| The ACP adapter | So the address speaks ACP |
| The access row | So a connection is a question with an answer |
| The surface rows an ACP client needs | So a prompt has somewhere to land |

**A bundle is not a role.** Which role the deployment holds — orchestrator, guardian, executor —
is a property of its own identity, not of the bundle it was assembled from. Two deployments with
the same bundle may hold different roles.

## What the bundle does not decide

| Not the bundle's | Whose |
|:--|:--|
| What the instance is called | The instance's own identity |
| What role it holds | The policy file |
| Which model it uses | The configuration |
| Whether a connection is permitted | `eutopia-access` |

## What this bundle guarantees

| Guarantee | Consequence |
|:--|:--|
| One bundle reaches one protocol | A deployment reachable over ACP says so in what it ships |
| A bundle is not a role | The same assembly serves deployments that differ in what they are |
| The access row ships with it | A reachable deployment answers the question of who may reach it |
