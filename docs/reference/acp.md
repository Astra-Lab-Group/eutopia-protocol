# ACP

English | [中文](acp.zh.md)

## Scope

This document fixes `eutopia-protocol-acp`: how the Agent Client Protocol reaches a session, and
what the adapter must supply for it to do so. It does not define the protocol's own messages —
those are the specification's — and it does not decide who may connect, which is
[Access](https://github.com/Astra-Lab-Group/eutopia-security).

## What ACP asks for

**ACP drives a session the way a client drives a program: it starts one, sends it work, and reads
what comes back.**

| ACP operation | Host operation |
|:--|:--|
| Session start | `ensure-session` with the client's own session key |
| User turn | `prompt` |
| Cancellation | `cancel` |
| Session end | `close-session` |

**The mapping is what makes an ACP session addressable across a reconnect.** A client that
disconnects and returns resumes the same harness session rather than opening a second one,
because its key is already mapped.

## The wire

**JSON-RPC 2.0 over stdio, one message per line.** The method names are ACP's, and the mapping
in the table above is total: every method names a host operation and no method does anything
else.

| Method | Parameters | Result |
|:--|:--|:--|
| `session/start` | The client's session key | The session id |
| `session/prompt` | The session id, the turn's text | The turn's terminal state |
| `session/cancel` | The session id | The terminal state after the cancel |
| `session/close` | The session id | The terminal state |
| `session/list` | — | The session summaries |
| `session/request` | The kind and the payload | The client's answer (server → client, then back) |

**The server also pushes `session/update` notifications.** They carry no `id`, because the
client does not reply to one: a notification per text delta the turn produces, and
one carrying the terminating marker when the turn ends. The transport writes them on the same
stream as replies, so a client reads one line at a time and tells them apart by the presence of
an `id`.

**The server also sends `session/request`: a blocking round trip.** It carries an `id`,
the method `session/request`, and a kind (`approval` or `question`) with the payload the
client renders. The server waits for the client's answer; that session does not advance
meanwhile. An answer for another id is not taken as this request's answer, and a closed input
ends the read rather than hanging.

| Member | Value |
|:--|:--|
| `acp-request` | Sends a request over one connection and blocks for its answer |
| `acp-request-open` | Writes the request and returns the id the client answers |
| `acp-request-read` | Reads one answer for an id from the connection |
| `make-acp-hub`, `hub-attach!`, `hub-detach!`, `hub-request` | One process's attached connections, and a request several of them may answer |

**A request may be answered by any attached connection that was sent it.** A hub records
the connections attached to a session; `hub-request` writes a `session/request` to each of
them at once and waits for the first answer (session-ownership.md). A connection that cannot
show the request declines; every recipient declining or disconnecting settles it as
unanswered, and a connection that attaches later is not a recipient.

**A question is not an approval.** `approval` names an operation and its consequence, and
the answers are the options `eutopia-approval` offers; `question` asks the human something a
tool cannot decide. Both travel through the same request, and the kind says which.

**The transport offers the writer; the deployment calls it.** `acp-notifier` takes a
connection's output and returns the procedure a deployment's event sink calls with one event. The
binding is the deployment's, because the sink belongs to the harness and this layer is the
harness's client; the encoding is the transport's, because the connection is.

**The notification is the turn's, carried by this transport.** The control path answers a
method; the data path is the turn's own stream, and what this adapter does is put it on the
wire without changing what it says.

**The reply carries no token stream.** A method answers with its result or with a JSON-RPC
error; tokens travel on the turn's own stream, which this transport does not carry.

**A connection is a writer, not the session's owner.** Each connection's adapter holds its
own name, so a prompt or a cancel from a second connection while another connection's turn
is running is refused — as a JSON-RPC error carrying `session-not-owned` and the holder's
name in `data` — rather than admitted (session-ownership.md). A client branches on that
code; it does not parse the sentence.

## What the adapter supplies

| Member | Value |
|:--|:--|
| `id` | `acp` |
| `handshake` | The capabilities and instructions the protocol requires |
| `on-prompt` | Resolves at the turn's terminal state, not at the first token |
| `on-cancel` | Ends the turn; the record keeps what it had |

**ACP is a control-plane protocol.** It does not receive the token stream; a client that wants
tokens reads them from the turn's own stream, which is where they belong.

## What this adapter does not do

| Not this adapter's | Whose |
|:--|:--|
| Carrying tokens and events | The turn's stream |
| Deciding who may connect | `eutopia-access` |
| Deciding what a prompt means | The session |
| Starting a child agent | `eutopia-subagent` |

## What this adapter guarantees

| Guarantee | Consequence |
|:--|:--|
| A reconnect resumes the same session | One client, one session, however many connections |
| A turn resolves at its terminal state | A result is a result, not a fragment of one |
| Cancellation leaves the record | What happened before a cancel is not lost |
| The adapter performs no protocol's work beyond translation | The host stays free of ACP |
