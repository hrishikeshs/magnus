# Architecture and trust boundaries

[Back to README](../README.md) · [Getting started](getting-started.md) ·
[Reviews](reviews.md) · [Reference](reference.md)

Magnus is deliberately a thin Emacs control plane around provider tools, not a
replacement runtime.

## Native where it matters

Claude Code and Codex run directly in `vterm`. Magnus does not emulate their
interfaces and does not connect a second client to an app server. Each
provider's approval flow, command composer, slash commands, authentication,
streaming, and terminal behavior remain owned by that provider.

Magnus adds the layer a terminal does not have:

- durable identity and provider-session metadata;
- lifecycle transactions and rollback;
- status, attention, health, and trace presentation;
- shared project coordination and memory;
- exact-evidence independent review.

There is no Magnus daemon or hosted Magnus service. Provider CLIs retain their
normal network behavior. No Magnus-specific plugin, skill, or provider app
server is required.

## Identity and lifecycle

Instances use a durable UUID as identity and a unique friendly name for humans,
terminal buffers, memory homes, and legacy routing. Runtime ownership is
first-writer-wins: a stale process, timer, sentinel, or provider callback must
prove it still owns the exact instance before mutating state.

Creation, project moves, archive, and resurrection acquire resources in an
explicit order and roll back only what the failing operation acquired. A
replacement process or buffer cannot be overwritten by a delayed callback from
its predecessor.

Forgetting is a separate terminal transition available only to archived
instances. Magnus first copies the complete project-local agent home and a
serialized identity record into
`~/.magnus/forgotten-agents/PROJECT-HASH/INSTANCE-ID/`, then atomically removes
the live registry entry. A failed state write restores the original home and
registry. Provider transcripts, Git evidence, and coordination history remain
outside this transaction.

Migration creates a successor rather than mutating an identity. A migrated
instance stores one immutable parent UUID; original agents have no parent.
Before committing the transition, Magnus writes the predecessor's own visible
text conversation and identity into one checksummed, immutable JSON segment.
Walking one parent at a time reconstructs a linear memory lineage. Each
predecessor segment is stored once; a private per-successor
Markdown materialization makes the complete lineage readable without embedding
it into every later provider session.

The destination begins outside the instance registry. A restricted headless
turn creates a fresh provider session with tools, approvals, extensions, and
writes restricted; its task and working directory point at the private lineage.
The expected one-use receipt exists inside that file, not in the prompt; Magnus
requires the structured receipt, a terminal provider event, a provider-confirmed
native session ID, and native transcript evidence. It then resumes that exact
session into a still-private native TUI. One permanent-forget transaction
replaces the archived predecessor with that exact successor and saves only the
child registry.
Coordination and ready hooks activate after the durable swap. Failed birth kills
the private runtime, removes its derived view and owned segment, and restores the
predecessor; no provisional child is ever visible to ordinary Magnus subsystems.

The interactive-promotion boundary is deliberately narrower than the birth
proof. Magnus verifies the exact resume command, terminal ownership, and that
the native process survives a bounded startup window. The shipped Claude Code
and Codex harnesses do not currently expose a machine-readable TUI-attachment
acknowledgment, so this catches immediate argument and launch failures but does
not claim protocol-level proof that the resumed session has rendered. The
durable birth transcript and provider-validated native session ID remain the
authoritative evidence.

Migration support is capability-driven rather than provider-enumerated. A
loaded adapter declares contract version 1 and implements the complete export,
fresh-birth evidence, session-validation, and staged-resume contract. Export
returns provider-neutral visible events, so core Magnus does not assume JSONL
storage. Birth session IDs are opaque to core and validated by the adapter.
Requiring the whole contract ensures that every successor can later export its
lineage again instead of becoming a one-way dead end. Capability checks prove
the concrete operations before the predecessor is frozen; registering an
ordinary headless provider alone never opts it into migration.

Magnus uses Emacs's native file-lock protocol on the predecessor segment to
serialize duplicate migration attempts and reclaim dead-process locks after a
crash. The immutable segment then acts as a fail-closed tombstone against a stale
retry. This is defensive serialization, not general multi-writer registry
support: one active Emacs process must own `~/.magnus/state.el` and its agent
lifecycles at a time.

Headless tasks have a durable kind distinct from interactive agents. A restored
headless record never becomes an interactive terminal by accident.

## Terminal transport

Magnus treats a selected interactive TUI as human-owned and defers automated
paste. All Magnus-delivered submissions share one scoped per-process FIFO
rather than racing independent calls into `vterm`. Paste and Return are owned
as one logical submission; if Return fails after a successful paste, Magnus
retries only Return and fences the pending operation to the same process.

That substrate is also available to bridge integrations, which can ask whether
an immediate submission was accepted without opening a second transport path.

## Coordination

Agents coordinate through `.magnus-coord.md`, an ordinary Markdown project
journal with four sections:

- **Active Work** — ownership, status, and files;
- **Discoveries** — project facts and gotchas;
- **Decisions** — choices that should outlive a conversation;
- **Log** — announcements, mentions, and direct messages.

The Log is stored newest first. Magnus normalizes it to chronological order for
status and retrospective readers, watches it while a project is active, and
delivers addressed messages through the agent's ordinary terminal transport.

Provider-neutral instructions are generated at
`.claude/magnus-instructions.md` and included in Magnus onboarding. The name of
the directory is historical; both Claude and Codex receive the same protocol.

Coordination housekeeping and reminders are bounded and may be disabled.

## Headless execution

Reviews use a shared provider-neutral headless runner but own their individual
processes directly, so independent reviews may execute concurrently.

Optional low-priority work—expertise indexing, retrospectives, and generated
dashboard messages—uses a separate FIFO with one active process. Queue length,
retained output, input size, record size, and runtime all have explicit bounds.

Provider decoders consume framed JSONL incrementally, isolate malformed lines,
and require purpose-specific success evidence. A review cannot weaken the
structured-result requirements declared by its provider adapter.

## Completed review lineages

The review controller owns ephemeral scope discovery and process execution.
The durable review model owns only successful lineages, immutable Git evidence,
finding identity, and publication. The reader owns presentation and never
mutates lineage state.

Candidates run in private detached checkouts. Publication verifies exact
evidence digests, result schema, anchors, revision freshness, and the
one-open-lineage-per-project/author invariant. Native Emacs file locks protect
publication across processes and recover locks whose owning process died.

See [Independent reviews](reviews.md) for the user-facing lifecycle.

## Persistence and project files

The agent registry and provider-session metadata live in
`~/.magnus/state.el`. Forgotten agent homes, reviews, context, URL cache,
expertise data, attention data, and immutable migration memory segments have
separate paths below `~/.magnus/`.

The registry has a single active Emacs owner. Running lifecycle commands from
two Emacs processes against the same state file is unsupported; cross-process
locks on reviews and migration protect those specific transactions, not the
whole mutable instance registry.

Instance state and review storage have the strongest boundary checks: Magnus
validates records before replacing live state, rejects unsafe identities and
path escapes, refuses symlinked storage boundaries, tightens private
permissions, and publishes replacements atomically. The context, cache,
expertise, and attention stores use their own simpler persistence paths and do
not claim that complete hardening model.

The project-visible files are intentionally readable text:

- `.magnus-coord.md` for shared coordination;
- `.claude/magnus-instructions.md` for the generated protocol;
- `.claude/agents/NAME/memory.md` for first-person agent memory;
- optional `.magnus-context.md` when a user exports shared context.

Review artifacts live outside the repository because they follow fast-moving
commits and are not project source.

## Shutdown and restart

Magnus teardown is idempotent. It cancels its timers, watchers, terminal
deliveries, background work, and review processes, then persists owned state.
One subsystem's teardown failure does not prevent the others from releasing
their resources.

Unfinished reviews do not survive an Emacs restart. Completed rounds do. After
upgrading Magnus, restart Emacs rather than mixing loaded definitions from two
versions.
