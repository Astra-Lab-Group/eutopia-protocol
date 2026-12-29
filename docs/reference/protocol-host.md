# Protocol host

English | [中文](protocol-host.zh.md)

## Scope

This document fixes `eutopia-protocol-host`: the operations an external party may perform on a
session, the mapping that makes them addressable, and the contract an adapter implements to
translate its protocol into those operations. It does not define any adapter's wire format —
that is each adapter's own — and it does not move the data plane: tokens, events and projections
reach the caller through the session's own surface, not through this host.

## Two planes

**Control and data travel different paths, and the split is the point.**

| Plane | Content | Path |
|:--|:--|:--|
| Control | Create, resume, close, prompt, cancel, select a model | This host |
| Data | Token stream, session events, projections, attachments | The session's own surface |

**A UI client attaches to the control plane directly; it is not an adapter.** Adapters serve
external protocols and external platforms only, so a browser and a remote agent do not compete
for the same code path.

## The operations

| Operation | Input | Output | Rule |
|:--|:--|:--|:--|
| `ensure-session` | Protocol, external session id, optional first prompt | Internal session id | Resumes when the key is mapped, creates otherwise |
| `prompt` | Session id, content, options | A turn result | Resolves at the turn's terminal state |
| `list-sessions` | Protocol, optional `all` | Session summaries | The caller's own protocol by default |
| `close-session` | Internal session id | Terminal state | History is kept |
| `cancel` | Session id | Terminal state | A separate path from `prompt` |
| `delete-session` | Key | Mapping dropped, artefacts removed | Idempotent on an unknown key |
| `rewind` | Key, the entry id of the user input being acted on, and the new text | The new and the previous session ids | The caller's key now maps to the branch; the old session is kept as archived |
| `select-model` | Session id, provider, model, optional reasoning effort | Confirmation | Reasoning is optional; the deployment default is used when it is omitted. The choice is recorded on the session's mapping row and the session's later turns use it |

**The host owns one durable mapping.**

| Field | Meaning |
|:--|:--|
| Protocol and external session id | The key the caller uses |
| Internal session id | What the harness knows |
| Creation time, last activity | What `list-sessions` reports |

**The mapping lives outside the upstream session schema.** A restart restores it without
touching an upstream format, so a protocol's own session representation is never the place a
harness fact is stored.

**On disk the mapping is a file under the deployment's home**, `mapping.scm`, when the
deployment has a home (see [Program](https://github.com/Astra-Lab-Group/eutopia/blob/master/docs/reference/program.md)
§Where a deployment's data lives): every write is flushed and a fresh host on the same file
starts from it. Without a file it is a store in memory, which a restart does not keep.

**A resume does not inherit a model.** An upstream that resumes a session carries no model
selection, so the host supplies the composition's default. A session created through the host
carries the model it was created with.

## What the host needs from a session

**A session backend is the harness's session surface, and the host is a client of it.** The
host opens no runtime of its own: it creates, addresses and closes what the backend owns, and
the data plane stays there. The interface has seven operations and no more — a backend that
offered a wire format would be an adapter, which is a different thing.

**The source the backend wraps is on the context as `sessions`.** The program
provides it there after the assembly (see
[Program](https://github.com/Astra-Lab-Group/eutopia/blob/master/docs/reference/program.md)):
`open`, `prompt`, `live?` and `close`. The host reads it by key and does not import the
harness — which is what keeps one host usable by any protocol.


| Operation | Input | Output |
|:--|:--|:--|
| `open` | An optional model selection | A session id |
| `live?` | A session id | Whether the session exists |
| `prompt` | A session id, content, options | A turn result |
| `cancel` | A session id | Terminal state |
| `close` | A session id | Terminal state |
| `delete` | A session id | Unspecified |
| `select-model` | A session id, provider, model, optional reasoning effort | Unspecified |

**A turn result is a value, not a stream.** It carries the turn's terminal state and arrives
whole; a token stream is a different value, carried by the data plane, and the host never
produces one. That distinction is what makes `prompt` a control operation.

**A session summary is a mapping row.** `list-sessions` reports the external key, the internal
session id, the creation time and the last activity — the fields the mapping holds, because it
is the mapping being listed, not the session. A session that has selected a model carries that
selection in its summary; one that has made no choice carries none, and the deployment's
default is in force.

**The mapping is the host's; the session is the backend's.** The host stores which external
key names which session id, asks the backend whether that id is still live, and creates a new
one when it is not. It never reads the session's own storage, so a backend that kept its
sessions elsewhere would work unchanged.

**A session identifier carries the model selection it was created with.** A resume carries
the deployment's default instead, and that default has no provider: nothing chose one for it.
`session-model-selection` reads it, so a caller can tell the two apart.

**The host offers a prompt hook for observing the paths.** `set-prompt-hook!` replaces what
`prompt` does. It exists so that a caller can prove `cancel` does not travel through `prompt`,
and it is not a place to implement a prompt.

**A resume supplies the model selection the deployment configured**, because an upstream
resume carries none. A session the host created keeps the selection it was created with.

## The adapter contract

**An adapter translates a protocol into these operations; it does not implement them.**

| Member | Purpose |
|:--|:--|
| `id` | The adapter's identity, equal to the plugin id |
| `apply(host)` | Registration; receives the host handle |
| `on-prompt`, `on-cancel`, `on-list`, `on-close` | Translate protocol events into host calls |
| `handshake` | The static fields the protocol's handshake requires |

**An adapter registers under a name and is selected by it.** Two adapters may be mounted at once,
because they translate different protocols rather than competing for the same one.

**The host performs no protocol's work.** It knows a mapping, an operation and a result; what a
byte on the wire means is the adapter's to say.

## What this component does not do

| Not the host's | Whose |
|:--|:--|
| Speaking a protocol | The adapter |
| Carrying tokens and events | The session's surface |
| Deciding who may connect | `eutopia-access` |
| Retaining a session past its history | A policy plugin built on `close-session` |

## What this component guarantees

| Guarantee | Consequence |
|:--|:--|
| One mapping, made once | A restart restores it without an upstream format |
| Control and data are separate paths | A UI client is not an adapter |
| A resume supplies the composition's default model | An upstream that carries none still gets one |
| Deletion is idempotent | A sweeper can call it without checking first |
| The host performs no protocol's work | One adapter cannot leak into another |
