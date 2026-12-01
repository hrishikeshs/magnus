# Magnus release notes

## 0.2.0

Magnus 0.2.0 turns the original Claude-oriented instance manager into a
provider-neutral, resource-bounded agent workspace.

### Highlights

- Migrate a portable text conversation into a newly named agent backed by any
  loaded provider adapter implementing the versioned migration contract.
  Claude Code and Codex support ship with Magnus; custom Gemini and internal
  harness adapters are discovered dynamically. Each migrated identity has
  exactly one immutable memory parent; repeated migrations form a linear
  ancestry whose canonical conversation segments are stored once.
- Run Claude Code and Codex side by side in their native `vterm` TUIs, with
  shared durable identity, onboarding, memory, and lifecycle behavior.
- Request headless reviews from either provider over exact committed Git
  ranges. Successful rounds open in a folding Magit-style diff, and the same
  reviewer identity and provider session continue across follow-up rounds.
  Every successful result remains in the canonical finding lineage; failed
  session resumption can retry the retained candidate in a fresh session.
- Coordinate agents through the shared `.magnus-coord.md` project journal.
  Reviews use the author's ordinary provider conversation instead of adding a
  second protocol to that journal.
- Diagnose provider CLIs, libraries, Git, durable storage, and coordination
  state with `M-x magnus-doctor`.

### Behavioral changes

- Renaming is now archived-only and transactional: Magnus moves the agent's
  memory home together with its unique registry name or rolls both back.
  Project moves and resurrection likewise roll registry and process state back
  if provider startup fails.
- Fresh Claude sessions use an exact `--session-id` on current CLIs. Older CLIs
  retain unique-delta discovery, but fresh launches are serialized per physical
  project within an Emacs session until that legacy capture resolves.
- Startup does not replay old conversational chatter or unfinished review
  execution. Completed review lineages remain available; pending author
  queries and reviewer processes are intentionally disposable. A manually
  terminated headless task is `stopped`, while a normal nonzero process exit is
  `errored`.
- `C` opens the shared coordination journal, and manual `g` polls watched
  projects for ordinary coordination messages.
- Away/back lifecycle notices are coalesced per agent until its terminal can
  accept them; contradictory undelivered transitions disappear without
  affecting append-only peer messages.
- AI-generated dashboard fortunes are now opt-in; static messages remain the
  default.
- `magnus-onboarding-user-instructions` can replace only Claude Code's
  user-facing response guidance for new provider sessions while Magnus retains
  generated identity, memory, coordination, summon, and authorization context.
  Codex and third-party providers keep Magnus's standard response guidance.
- Interactive Claude onboarding is now the positional first turn of the native
  TUI launch instead of a delayed terminal paste, so immediate user input and
  coordination messages cannot overtake it.
- Archive resurrection and process restart now resume the existing Claude or
  Codex conversation without injecting another onboarding turn.
- Agent names are immutable after creation; use a new agent for a new identity.
- `M` migrates the selected agent's portable conversation memory into a fresh
  identity. The predecessor is permanently retired after successful startup
  and cannot be resurrected; failed births leave it authoritative.
- Archived agent and review rows are summarized by default and can be revealed
  with `U` in the status buffer.
- Reviews, Coordination, and Archived agents headings support buffer-local
  folding with `TAB` or `RET`, preserved across status refreshes.
- `K` forgets one archived agent and `? !` forgets all of them. Magnus removes
  their resumable working identities while retaining complete memory homes and
  metadata under `~/.magnus/forgotten-agents/`.

### Resource hardening

- Independent reviews own their headless provider processes directly, may run
  concurrently, and time out abandoned provider runs independently.
- Expertise indexing, retrospectives, and optional dashboard generations share
  one low-priority FIFO with a single active process and bounded queue, output,
  and timeout settings; expertise indexing also bounds memory input.
- Headless provider parsing bounds stderr, JSONL records, and retained errors;
  trace viewing uses bounded disk chunks, records, initial entries, and buffer
  lines.
- Coordination-log housekeeping remains bounded.
- CI covers Emacs 28.1, 29.4, and 30.2.

The coordination protocol is supplied through ordinary onboarding and
`.claude/magnus-instructions.md`; no Magnus plugin or agent skill is required.
