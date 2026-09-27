# Self-knowledge and storage

A run has four places it can reach outside its own context, and the
distinction between them is the part worth internalizing:

| Place | Lifetime | Written by | Purpose |
| --- | --- | --- | --- |
| Session transcript | Permanent, per session | The system | What already happened, in full |
| Scratch space | Days, per session | The model | Somewhere to put things down |
| Memory | Long term, decays | The model, reviewed by the user | What is most worth remembering now |
| Notes | Permanent, global | The model | What should outlive the session |
| Knowledge | Until it is unmounted | The user | Material that was written outside the run |

All four are named in the system prompt. A capability the model is not
told about does not exist as far as a run is concerned.

Memory and notes are different sizes of the same intention. Memory is the
small one: compact, scoped, and the only one that forgets, by losing
priority rather than by deletion, so a long-forgotten item is still
reachable through an exhaustive search. Notes are the large one: topical,
categorised, indexed, and never decayed, so they are read on demand
instead of being carried.

## The session transcript

Every session is a JSONL file under `che-session-directory`, one entry
per line, named for the session id. It holds the complete record —
including turns that were summarized out of the context and intermediate
work that was never sent to the model at all.

This matters because the context a run sees is not the conversation. It
is a compacted view of it. Without knowing the full record exists, a run
that has lost the early part of a conversation will ask again or guess.

### What an entry carries

```json
{
  "role": "assistant",
  "content": "...",
  "timestamp": "2026-08-25T22:14:03",
  "toolCalls": [...],
  "metadata": {"turn": 3, "step": 2, "category": "ai-progress", "work": "tool-call"}
}
```

Tool results are separate `role: "tool"` records whose metadata carries the
matching tool-call identifier. They are never bundled into assistant records.

The `metadata` stamps are what make the file searchable, and they are
written by the transcript model rather than added for this purpose. See
[the transcript model decision](../.agents/20-reference/decisions/0006-typed-transcript-and-step-budget.md).

### Reading it back

The `session_log` tool filters the file. Filters compose:

| Filter | Selects |
| --- | --- |
| `turn` | One exchange |
| `category` | `user`, `ai-progress`, `ai-final`, `command-reply`, `shell-output`, `system-detail` |
| `work` | `thinking`, `tool-call`, `tool-result`, `message` |
| `role` | `user`, `assistant`, `tool`, `system` |
| `since` / `until` | A time range |
| `text` | A literal content match |
| `limit` | How much comes back, defaulting to `che-session-log-default-limit` |

Results are grouped by turn, not ordered by time. A question, the steps
that answered it and the final answer are one unit of meaning; a
time-ordered list interleaves them with everything else that happened,
which is what makes a raw transcript unreadable. A run asking "what did I
conclude about X" wants the turn.

Entry content is excerpted at `che-session-log-content-max-chars`. A
lookup exists to spend less context than carrying everything, so it needs
a ceiling of its own — a tool result can be enormous.

## Scratch space

`che-scratch-directory` holds one directory per session. It is writable
by the file tools, which is why the scratch root is in
`che-files-allowed-directories`: describing a writable path in the
prompt while the tools refuse it produces a run that keeps retrying and
cannot explain why it fails.

Per session rather than shared, for two reasons. Two runs both writing
the obvious file name do not collide, and a session's leftovers can be
identified and removed as a unit.

It is scratch space and it is deleted. `che-scratch-max-age-days`
defaults to 7; pruning happens when a session opens, which is when the
answer is cheap to compute and nothing is mid-write. The session being
opened is always spared, so a long-running session cannot lose the
directory it is working in. Set the variable to nil to keep everything,
accepting that the directory then only grows.

Writing something down and re-reading the part that matters costs far
less context than carrying it through every request, so the prompt says
so explicitly.

## Memory

`che-memory-file` is the file the user curates. It states what the
assistant should do, it is authoritative, and nothing else writes it.

`che-memory-directory` holds the structured items: one claim each, with a
scope, an importance, a confidence, a decay class, a recall count and a
source. Strength is derived from those fields and the current time, never
stored, so the same facts always produce the same ordering.

Forgetting is a demotion. An item that stops being recalled loses priority
until it stops entering the prompt, and it stays in the document: the
recall tool's exhaustive mode returns it with the reason it was not
surfaced. Nothing ages anything out of the file, no background job runs,
and deletion is a deliberate user action.

The two recall modes exist because one mode cannot do both jobs. The
ordinary one reinforces what it returns, at most once per item per
interaction. The exhaustive one reports everything, including archived and
expired items, and reinforces nothing, so searching the whole store cannot
undo forgetting.

## Notes

`che-notes-directory` holds one Markdown file per note under one
category, plus a derived index. This is what makes the tool better the
more it is used: a constraint discovered the hard way, a technique that
generalizes, an approach that failed and why.

The files are the truth. The index is a cache that can be deleted and
rebuilt, it carries no timestamp so that rebuilding it over unchanged
notes writes the same bytes, and a rebuild never writes a note.

### The header is one JSON comment

A note's first line may carry its machine-readable fields:

```markdown
<!-- che-note: {"title":"...","kind":"lesson","topics":["build"],"created":"...","updated":"...","sources":[]} -->
```

A note without that line is still a note: the title comes from the first
non-empty line, the kind is `note`, and topics and sources are empty. A
header that exists and is wrong is reported as invalid with its reason
rather than repaired, and an invalid note stays readable by path while
staying out of the prompt index.

`kind` is one of `note`, `lesson`, `experience`, `reference`, `entity`,
`concept`, `source`, `comparison` or `synthesis`.

### General knowledge only

The store is global, and that cuts both ways. A note is visible in every
future session, including work for entirely unrelated parties, so it must
be knowledge that stays true away from the work that produced it.

The prompt asks for the technique rather than the case. "A tool's
parameters arrive positionally, so an implementation reading a keyword
list mis-binds silently" belongs here. "Service X on host Y needs flag Z"
does not — it is useless elsewhere and it carries information out of the
project it came from. Project and repository names, paths, hostnames,
internal identifiers and credentials are out.

The bar is deliberately high, and the prompt says to prefer writing
nothing: a small store of durable observations is worth more than a large
one that has to be distrusted. Start conservative and see whether the
notes that do get written turn out to be worth reading.

One class is refused mechanically rather than by judgement: anything that
looks like a credential is rejected by the same secret fence the memory
layer uses.

### When anything is recorded

The program has two states, and recording belongs to one of them.

When it is not started, a knowledge source can be installed: session open
validates the declarations once, and an explicit reload validates them again.

While it is working, memory and notes are written: the running model records with
`memory_write` and `note_write`, and you record or correct with `/memory` and
`/notes`.  There is no third state in which something waits in the background, so
nothing here runs on a timer, on an idle hook or after a run has finished.

One distinction survives that design: a claim the run was told (or verified) is
recorded as `user`, and a claim it concluded is recorded as `inferred`.  Both are
recallable and exhaustively findable, but an `inferred` item stays out of the
resident block — the part of memory every request carries — until you accept it
with `/memory accept <id>` or `c` in the memory view.  Accepting changes where the
claim came from, not what it says.

## Notes

`che-notes-directory` holds one Markdown file per note under one
category, plus a derived index. This is what makes the tool better the
more it is used: a constraint discovered the hard way, a technique that
generalizes, an approach that failed and why.

The files are the truth. The index is a cache that can be deleted and
rebuilt, it carries no timestamp so that rebuilding it over unchanged
notes writes the same bytes, and a rebuild never writes a note.

### The header is one JSON comment

A note's first line may carry its machine-readable fields:

```markdown
<!-- che-note: {"title":"...","kind":"lesson","topics":["build"],"created":"...","updated":"...","sources":[]} -->
```

A note without that line is still a note: the title comes from the first
non-empty line, the kind is `note`, and topics and sources are empty. A
header that exists and is wrong is reported as invalid with its reason
rather than repaired, and an invalid note stays readable by path while
staying out of the prompt index.

`kind` is one of `note`, `lesson`, `experience`, `reference`, `entity`,
`concept`, `source`, `comparison` or `synthesis`.

### General knowledge only

The store is global, and that cuts both ways. A note is visible in every
future session, including work for entirely unrelated parties, so it must
be knowledge that stays true away from the work that produced it.

The prompt asks for the technique rather than the case. "A tool's
parameters arrive positionally, so an implementation reading a keyword
list mis-binds silently" belongs here. "Service X on host Y needs flag Z"
does not — it is useless elsewhere and it carries information out of the
project it came from. Project and repository names, paths, hostnames,
internal identifiers and credentials are out.

The bar is deliberately high, and the prompt says to prefer writing
nothing: a small store of durable observations is worth more than a large
one that has to be distrusted. Start conservative and see whether the
notes that do get written turn out to be worth reading.

One class is refused mechanically rather than by judgement: anything that
looks like a credential is rejected by the same secret fence the memory
layer uses.

### What a run may write by itself

Automatic capture is off by default.  When it is on, a completed run gets one
bounded pass at its end: one message to the session's own model, no tools, a
digest of the last few messages, and at most three candidates that may only carry
a claim, a scope, an importance and a decay class.  A candidate that is malformed,
too long, secret-looking, a duplicate of something already kept, or one past
capacity is refused with its reason, and every pass publishes what it created and
what it refused.

What such a pass writes is deliberately weak: an `inferred` item at importance
0.5 with the `ephemeral` class and an expiry, so it has to earn its place by being
recalled.  It is recallable and exhaustively findable, but it never enters the
resident block, because that block is the part of memory every request carries and
it is reserved for claims a person has accepted.  Accepting one is a single
action: `/memory accept <id>`, or `c` in the memory view.  Accepting changes where
the claim came from, not what it says or when it was made.

## Notes

Both are written from a session, and they are not the same thing. Memory
is compact, scoped and authoritative-reviewed; notes are long, global and
evidence. Keeping them apart matters because the trust differs: a memory
item is a claim the run decided to keep, and a note is a record that may
be stale or wrong. Merging memory into a note is an explicit action, and
it archives the items rather than deleting them.

### Why the prompt carries an index

The store grows with use, and anything injected into every request must
not. So the prompt lists each note as one line — category, slug, title,
topics, kind and size — and bodies are read on demand with `note_read`.

Injecting the whole store would put a monotonically growing block into the
fixed region of the context and slowly starve the working space — exactly
the failure [the context budget](context-budget.md) exists to prevent. The
index is capped at `che-notes-index-max-lines` lines and
`che-notes-index-max-chars` characters, and the number of notes left out
is written into the block itself.

### Tools

| Tool | Does |
| --- | --- |
| `note_read` | Read one note by category and slug |
| `note_write` | Create a note, append a section, or replace one body |
| `note_search` | Find notes by indexed fields, then by body text |
| `note_list` | List the index, optionally for one category |

Append exists because a note earns its value by being corrected and
extended. A run that can only replace will either clobber what it did not
write or start a near-duplicate note.

## Knowledge

Knowledge is the only one of the five a run did not produce. It is material prepared
outside the run — a book, an article, a tutorial, documentation, reference code — and it is
mounted read-only.

A source is a directory with three reserved names: `knowledge.json`, an optional
`index.jsonl` and an entry page. The manifest declares the source's id, revision, kinds,
topics, licence, entry page and index; each index line is one page with its path, title,
topics and summary. Material formats are a closed list, because a reader that cannot tell
what it is looking at should say so rather than guess.

### Mounting is a user act

Declarations live in `~/.che/knowledge/sources.json`, which is yours and only yours. A
project's configuration can never mount a source into a session, which is stronger than
proving a project was trusted and much easier to check.

Each source is validated on its own. A path that resolves outside the source root is
refused, an unparsable index line is a validation failure rather than a line to skip, and a
source that fails is reported with the step that failed while the others mount anyway. The
catalog caches by digest, so an unchanged source is reused and a changed one is validated
again — nothing here expires by age.

### Tools and the prompt

| Tool | Does |
| --- | --- |
| `knowledge_list` | Mounted sources, and why anything else was refused |
| `knowledge_search` | Search the sources that declare an index, naming the ones that do not |
| `knowledge_read` | Read one page; the reply starts with the citation to keep |

The prompt carries one line per source and never a page body. A note written from a page
records `knowledge:<id>@<revision>:<path>` in its sources, and when the mounted revision
changes, the note is reported stale rather than rewritten: which version of the material a
note was written against is the note's business.

`/knowledge` exposes the same surface from the chat buffer, and
`M-x che-knowledge-view-open` shows mounted sources, refusals and stale references in one
list — which is usually what someone needs when a search comes back empty.

`/notes ingest <source>` creates a note from a mounted source with its citation and page
map, then asks the run, as a recorded turn, to distil it. The distillation is the model's
work; what the command guarantees is that the citation is there from the beginning.

## Fitting the prompt share

The full storage block runs to a few hundred tokens. Against a 128K
window that is a tenth of the system prompt share and not worth
discussing. Against an 8K window it is larger than the entire share.

So the block is measured against the share it actually lands in and
shortened when it does not fit, rather than tuned per window:

| Window | System prompt share | Block | Form |
| --- | --- | --- | --- |
| 8K | 278 | 88 | Short |
| 32K | 1,114 | 627 | Full |
| 128K | 4,456 | 627 | Full |

The short form keeps the paths and tool names and drops the reasoning.
That is the right thing to lose: explaining at length why a run should
consult its transcript is worthless if doing so crowds out the
conversation it was meant to recover, and a block trimmed down to advice
is worse than no block — the run still pays for it and still cannot find
the file.

## Inspecting it

- `M-x che-context-budget-panel` — where these blocks land in the budget
- `M-x che-notes-open` — the notes as a directory
- `M-x che-knowledge-view-open` — mounted sources, refusals and stale notes
- `M-x che-notes-view-open` — the notes as a filterable list
- `M-x che-memory-view-open` — memory with tiers, strength and omissions
- `M-x che-context-view-open` — each user and assistant request and response as folded JSON. Folds start closed; the first open pretty-prints that body and leaves point on its header
- `M-x che-edit-memory` — the user-curated memory file, which is separate
