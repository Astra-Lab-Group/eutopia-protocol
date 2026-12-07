# Working agreement

Read this before changing anything in this repository. It states what must stay true, not how to
do a task.

## What this repository is

Handing work to another agent, and knowing which instances exist to hand it to. Two components.

The design this implements is [Eutopia's architecture](https://github.com/Astra-Lab-Group/eutopia).

## Hard rules

1. **A provider is a value of `config`, not a component.** `spawn`, `fork` and `acp` implement one
   interface; what differs is what the child inherits.
2. **`fork` seeds from completed turns only.** A seed carrying the parent's current turn contains
   an unbalanced tool call and does not replay.
3. **Reclamation is the creating effect's revert.** A parent does not call a shutdown method; the
   cascade ends its children.
4. **A role in the constellation is a record, not a permission.** Whether an instance may do
   something lives in the policy file.
5. **The registry delivers nothing.** Reaching an endpoint is the protocol's work.
6. **`master` receives nothing but merges.** Work on `feature/<topic>`, merge into `development`,
   reach `master` through a pull request.
7. **No private topology in committed content.**

## Document rules

- Type first: reference states *what*, explanation states *why*, how-to states *steps*.
- Each document has a scope section stating what it fixes and at what granularity.
- Links, never copies. Mermaid for diagrams.

## Commits

- Signed; the identity is in `AGENTS.local.md`.
- The message states what became true, not what was edited.
