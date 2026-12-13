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

## The bundle as a value

| Operation | Input | Output |
|:--|:--|:--|
| `acp-app-bundle` | — | The bundle |
| `bundle-rows` | A bundle | Its rows, by the names this document uses |
| `bundle-without` | A bundle, a row name | The bundle with that row removed |
| `assemble-bundle!` | A bundle | An assembled instance, or a refusal |
| `make-instance` | A bundle, a role | An instance |
| `instance-role`, `instance-bundle` | An instance | Its role, its bundle |

**A capability the bundle declares is a precondition of assembling it.** A bundle without the
access row refuses to assemble, because a reachable deployment answers the question of who may
reach it; assembling one without that row would produce an instance that cannot answer.

**A role belongs to the instance, not to the bundle.** Two instances made from one bundle carry
different roles, and neither changes the bundle.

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
