# Input modes

English | [中文](input-modes.zh.md)

## Scope

This document fixes how a message is handled once it has been admitted: whether it becomes
a turn of its own or joins the running turn at its next step. It does not decide who may
send — that is [Session ownership](session-ownership.md) — and it does not define the loop's
steps, which is the loop's own contract.

## What a mode answers

**Ownership answers "who may write"; a mode answers "what happens when they do".** A writer
holds the session for one turn; within that turn, the mode it sends is how its message
enters the loop. The two are independent: a mode is never a way around a claim, and a claim
never chooses a mode.

| Mode | A message | When it takes effect |
|:--|:--|:--|
| `queue` | a turn of its own, after the current one | when the running turn ends |
| `steer` | joins the turn that is running | at the turn's next step boundary |
| `interrupt` | cancels the running turn, then sends its message | at once; queued work is kept |

**The three modes exist only while a turn is running.** Each presupposes a turn to follow,
steer or interrupt; with no turn running none of them is available, and a message is sent the
ordinary way — it starts a turn of its own. A surface that offers a mode the state does not
support is offering a message the loop will refuse.

**`queue` is the ordinary way to send a message.** A turn per message, in the order they
were sent, after the turn you already have. This is what a prompt is when the session is
idle, and what a message becomes when it arrives mid-turn without a mode saying otherwise.

**`steer` joins the turn instead of waiting for it.** The loop takes the message at its next
step boundary — the boundary between one step and the next, not a preemption of the step in
flight. A step that is refused leaves a steering message parked until the next wake;
cancellation or disposal may discard it.

**`interrupt` ends the turn, and the interrupting message follows it.** Queued work is kept
and resumes in the order it was sent once the loop settles; it is not thrown away by a
cancel. The interrupt itself is not a message — the message it carries waits and is sent as
the one that follows the stop. A mode is not an ownership change: interrupting ends *this*
turn, not the writer's claim on the session.

## What a mode is not

**A mode is not a priority.** There is no "urgent but queued" and no "queue after steer":
a mode says what a message does, not how much it matters.

**A mode is not a claim.** Sending `steer` on a session another connection holds is refused
like any other write; the mode does not open a second writer's path in. `queue` is the one
exception: it acts on the next turn, not this one, so it needs no claim and waits in the
session's inbox.

**A mode is not stored as part of the message.** It is a property of how the message was
sent, and the record holds the message that resulted — a queued message that became a turn
is indistinguishable, in the record, from one that was its own turn from the start.

## What this does not cover

- Who may send — [Session ownership](session-ownership.md).
- How a turn is composed of steps — the loop's own contract.
- Ordering across several connections: a writer is one connection at a time, so the order
  of its messages is its own.

## The contract in one sentence

`queue` makes a message a turn of its own after the current one, `steer` joins the running
turn at its next step boundary, `interrupt` ends the turn and sends its message after the
stop — and all three exist only while a turn runs.
