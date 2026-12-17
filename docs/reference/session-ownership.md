# Session ownership

English | [中文](session-ownership.zh.md)

## Scope

This document fixes who may act on a session when more than one connection is attached to it:
who may observe, who may write, and how a second writer is refused. It does not define the
wire format of any protocol — that is each adapter's own — and it does not decide which
identity a session belongs to, which is the access row's question.

## One session has one writer

**Attaching is not writing.** Any number of connections may attach to the same session and
receive its event stream. A connection becomes the session's writer when it starts a turn:
one `prompt`, one `cancel`, one answer to a `session/request` it was sent.

**The form a deployment runs in is not its claim on a session.** A surface that is open does
not hold the session; an idle session has no writer, so whichever connection asks first gets
the turn and none of the others is refused for having been open.

**A writer is held for a turn, not for a connection.** The claim begins when a turn is
admitted and ends when the turn reaches its terminal state, is cancelled, or the connection
that holds it goes away. A connection that stays attached after its turn is over holds
nothing.

| Action | Requires | When another writer holds the session |
|:--|:--|:--|
| attach, receive the event stream | nothing | allowed — any number of observers |
| answer a `session/request` sent to the connection | nothing beyond being attached | allowed — see below |
| `queue` a message | nothing — it is the next turn, not this one | allowed; it waits in the session's inbox |
| `steer`, `inject`, `interrupt`, `cancel` | the turn claim | refused, with the holder named |
| take the session over | an explicit act | the holder is demoted to observer and told |

**Only `queue` crosses a claim.** It does not touch the running turn: the message is
enqueued and becomes the next turn when the current one ends. `steer`, `inject`,
`interrupt` and `cancel` all act on the turn in flight, so they need the claim. A queued
message is taken in arrival order and the next turn is admitted under the claim of the
connection that queued it.

**Answering a request needs no claim.** A `session/request` the host sent to the attached
connections may be answered by any of them that was sent it. A connection that cannot show
the request declines rather than answering; a request every recipient declined, or whose
recipients all disconnected, is settled as unanswered — it is not re-sent to a connection
that attached later. A request the host addressed to one connection is answered only by
that connection.

## The claim, and what a refusal says

**The claim is runtime state and is not part of the session record.** It is not a dialogue
line: a record replayed later contains no claim state, and a claim whose connection ended is
simply gone.

**A refusal names the holder and the time it started.** A client that cannot write shows who
has the session and since when, so its user can see that another window has it rather than
being told that the session is broken. The refusal is distinguishable from every other
failure — a client branches on it rather than parsing a sentence.

**A claim that cannot be proven free is not free.** If the state that records claims cannot be
read, a second writer is refused rather than admitted: "cannot tell who holds this" and
"nobody holds this" call for different answers, and collapsing the second into the first is
how two writers end up sharing one session.

**A holder that is provably gone is not a holder.** A claim whose connection ended is
released; a claim that may be stale is taken over only when its holder cannot be shown to be
alive.

## What the host owns

The host owns the claim state, beside its mapping and outside the session's own store: it is
the party that admits a turn, so it is the party that can say whether a second writer would
interleave with the first. An adapter translates its protocol's messages into the host's
operations and does not invent a second notion of ownership.

**Observers see what the writer's turn produced.** Every attached connection receives the same
event stream; there is no filtering that gives one attached connection a different view of
the same turn.

## What this does not cover

- Which clients may attach at all — that is access's question, and it is answered before a
  session is reached.
- How a message is handled once it is admitted — queue, steer, interrupt or inject. That
  is [Input modes](input-modes.md), and it is the writer's own choice within its turn,
  which is why it is a different question.
- How the host learns that a connection ended; that is the transport's business.

## The contract in one sentence

One session has one writer at a time, a writer is held for a turn, observers are many, and
a second writer is refused with the holder named — never silently interleaved.
