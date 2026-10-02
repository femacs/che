# 059: Ordered Asynchronous Session Persistence

Status: accepted design; detached storage engine verified; production activation pending

## Scope And Activation

Spec068 replaces the closed job inventory and full journal-read/transfer contract.
Its sole owned read-journal operation governs restoration and all read consumers;
summary-only read behavior is not the replacement production design. The remaining
write, retirement, exact serialized CAS and effect contracts below stay binding.

This is the replacement write design for Specs 009/039: Session mutations use
one ordered asynchronous writer, and executable contexts retain full result
references instead of repeated inline strings. Request admission, messages,
intervention transitions, normalized responses, naming, model state, compaction
and explicit save must all join the same Session write order.

Activation is one coordinated change across writers, readers of committed
state, event publication, pause/restart, viewer/export and their tests. An unused
worker component may be developed independently; it is not product activation.
There is no synchronous fallback, second authoritative writer, schema guessing,
mutable integrity cache or implicit replay. Current production still uses the
previous implementation; this document does not claim that it is asynchronous.
Unaffected approval, capability, Task/Run identity and effect contracts remain.

Existing journals are never rewritten or deleted to enable this design. Before
native activation, inventory executable pending/paused work and reconcile all
owned writer handles. Preserve incompatible records as evidence; reject their
executable attachment explicitly rather than silently migrating or replaying.
Transcript reading is distinct from permission to execute a recovered context.

## One Write Owner And Committed Authority

One registered writer owns each canonical Session journal path. Its identity
includes the Session, runtime instance and an opaque unique ownership token. Only
the controller derives targets from that registered Session root. Neither model
arguments nor worker acknowledgements may select a filesystem path.

A mutation computes a detached candidate against the last committed revision.
The writer queues immutable jobs in order. A pending candidate is not published
as committed Session/Task/Run state and cannot authorize an effect. Later jobs
may be prepared against an explicitly owned candidate chain, but cannot overtake
its predecessor. Queue backpressure is explicit; never silently drop a message,
transition or normalized response. A queue is not an approval or second run state.

Successful commit publishes the candidate, then its existing lifecycle event,
then its eligible continuation exactly once. Observer requests are applied
against the now committed revision. In particular an observer pause must still
be materialized at the same safe boundary before tool/model continuation. Hold
remains armed until the before-model-request boundary; stop cannot be undone by
a late writer callback. Staged input remains editable until canonical admission.

All entrypoints join this order, including asynchronous title/model callbacks,
CLI, background work, explicit save and compaction. A detached caller receives
an async result handle; it cannot synchronously wait on the UI thread. The
registry rejects another runtime's live ownership, rather than appending beside
it. Ownership is not inferred from a stale lock file or PID alone.

Once close is requested, that owner is unavailable for reuse even while its
worker is still starting. Normal reopen waits for the exact old owner's close
acknowledgement and registration release; no queued write is accepted through
an owner already committed to closing. Interrupted ownership still requires
the separate reconciliation and retirement contracts below.

### Engine Construction Boundary

The detached engine API opens an owner, submits the four closed job kinds,
inspects bounded health, cancels a job suffix and closes its owned worker.
It is initially unused by Session mutation APIs; activation still requires the
whole coordinated change above. Its callbacks report transport/storage outcome,
not Task/Run completion or permission to dispatch an external effect.

The worker atomically claims `.writers/<sessionId>/` below the Session store.
A private, digest-protected receipt holds owner runtime/token/worker PID and the
single current/last job's identity, kind, input size/hash, pre-write observation
and storage outcome. This is bounded storage ownership/reconciliation evidence,
not another Run machine or transcript. A foreign or stale receipt is refused,
never stolen because its PID appears dead. Graceful idle close removes only its
matching owner receipt. Interrupted ownership remains for explicit reconciliation.
Queued cancellation invalidates that job and its successors; a committed
predecessor remains committed. Native activation requires reconciliation of
interrupted receipts as well as existing executable work.

### Read-Only Uncertain-Write Reconciliation

An explicit controller inspection may start a separately owned batch reader for
an indeterminate job. This is lifecycle inspection, not a fifth data job or a
replacement write owner. It requires the original owned worker handle to be
terminal and verifies the private receipt against the captured Session, runtime,
owner token, worker PID and exact job kind/id/input size/hash/Run. A PID that is
currently live, missing/changed receipt, symlink or foreign identity is conflict;
dead PID alone grants no ownership. The reader never creates a directory, writes,
removes the receipt, steals the lease or resumes a queue.

Inspection returns bounded `written`, `not-written`, `partial`, `conflict` or
`read-unconfirmed` observations. Written verifies the exact target size/hash;
append also verifies the pre-write observed inode/tail and exact appended range,
including an inserted missing newline. Not-written requires an unchanged
pre-write observation and a received rather than committed receipt. Partial
means a short append after the unchanged observed prefix, not permission to
truncate or replay it. Atomic replace/result mismatches are conflicts. Resolved
reads have no write result to reconstruct and stay read-unconfirmed. These are
storage observations, not proof of unrelated journal-prefix integrity, approval,
Task/Run completion, a successful original callback or permission to replay.

Receipt and file observations are checked again after reading to refuse changes
during inspection. The inspection has its own positive deadline, cancellation,
process/pipe/timer cleanup and once-only callback. Its timeout does not classify
the original write. Original callbacks remain terminal, the Session queue stays
frozen and receipts remain private evidence after any inspection outcome.
Lease release, candidate adoption and restart activation require their separate
coordinated authority; an observation alone never performs them.

### Captured Owner Retirement

A registered terminal owner may be explicitly retired only from its latest
successful read-only inspection with written/not-written/read-unconfirmed outcome.
The inspection supplies the exact receipt file digest. Partial/conflict outcomes
cannot release ownership. Retirement rechecks the original identity/job, receipt
digest and current target classification in its own bounded batch process.
It atomically renames the old lease to private
`.writer-receipts/<sessionId>/<receiptDigest>/`, preserving the receipt and any
interrupted temporary evidence. It never overwrites an existing archive, deletes
journal/result data, replays a write, publishes a Session candidate or resumes a
Task/Run. A successful retirement only closes/removes that captured transport
owner; opening a new owner remains an explicit separate action with normal
physical ownership checks.

Retirement exit/timeout/cancel without acknowledgement leaves ownership unknown
and the controller frozen. An explicit read-only retirement check verifies the
exact archived receipt, or the unchanged original lease with no archive, to
report retired/not-retired/conflict. It never retries the rename. A new foreign
live lease cannot be stolen; an old archived receipt proves only that old owner
retired, not that the current journal or a new owner may be adopted. Close/unload
clean only owned inspection/retirement processes. Original job callbacks stay
terminal and interrupted evidence remains retained.

This captured-runtime authority cannot substitute for cold restart admission.
Candidate adoption needs its independently validated committed Session baseline,
exact Task/Run/profile context, CAS and observer boundary. Current mutation-before-
save callers must jointly become detached commit candidates; no existing mutable
Session is presumed committed because storage retirement succeeded.

Messages receive a fixed timestamp at construction. Serialization refuses an
explicitly missing timestamp and never substitutes the current clock: crossing
a clock tick cannot change the bytes of an unchanged message or its candidate.

## Worker And Credit Protocol

The owned worker is a separate batch Emacs process with no tool, model, UI,
credential or arbitrary code-evaluation capabilities. Blocking filesystem work
occurs there. Production startup and cleanup use bounded process handles.
The closed job kinds are `append-jsonl`, `replace-jsonl`, `put-result`,
`resolve-results` and `read-journal`. The first two validate complete journal
records; put commits exact result bytes atomically at their content-addressed
target; resolve returns verified result bytes; read returns the full verified
projection through the Spec068 owned transfer and publication contract. Unknown
kinds or paths outside the registered ownership root fail before I/O. The append-only feasibility worker does not implement the
remaining kinds or the Spec068 restoration contract.

Only one frame is in flight per worker. A frame is at most 4096 bytes; payload
chunks are at most 2048 bytes before base64 encoding. The worker consumes a
frame before returning credit, preventing pipe backlog from moving an unbounded
send wait to the UI thread. Filters parse bounded scalar acknowledgements and
send at most one successor frame; no spin, process wait, sleep or disk I/O.

Acknowledgements bind worker ownership, job identity, sequence and expected
protocol phase. Receipt of the last data chunk is **not** commit. The separate
commit acknowledgement follows complete shape/size/digest validation and the
actual write. Unknown fields, wrong process/token/job/sequence/phase, oversized
frames or duplicate acknowledgement effects fail closed. Private payloads,
paths, environment and exception bodies never enter diagnostic acknowledgements.
Explicit result reads use separately typed, credit-limited data frames on the
owned pipe, never diagnostic acknowledgements. Each side accumulates into an
owned buffer with bounded chunks, not repeated full-prefix string concatenation.

The worker accumulates one bounded job and performs one append at commit, not
one filesystem write per chunk. It repairs a missing newline before appending,
preserving last-complete-state recovery. Explicit replace jobs use the existing
temporary-file/rename rule. Job and queue byte quotas are explicit admission
limits; oversized work is refused before effects, never truncated for recovery.
Defaults are one active job per Session, 32 MiB per job, and at most eight
pending jobs totaling 8 MiB. Limits are controller policy, not model parameters.
The owning scheduler gates admission before producing work that cannot fit;
backpressure must preserve staged input and already running external attempts.

A job has a positive controller-owned deadline (default 30 seconds), independent
of provider request timeout. Expiry stops only the owned worker and enters
indeterminate reconciliation; it does not imply that no bytes were written.
Bounded status projects queued/receiving/awaiting-commit/indeterminate, job id,
elapsed time and byte/sequence counters. These are storage health observations,
not new Run states. Slow storage must be visible rather than an unexplained stall.

Bind `write-region-inhibit-fsync` to nil in commit writes; the observed batch
default is t. Commit means the owned write/sync operation returned successfully,
not merely that bytes reached a pipe or a process exited. This is the declared
process-crash recovery boundary. Parent-directory sync and platform power-loss
guarantees are separate, currently unaccepted claims.

## Full Tool-Result References

`executionContext.toolResults` is an ordered vector of nil or descriptors. Every
descriptor has exactly `sessionId`, `runId`, `sha256`, `bytes`. Identity matches
the sealed outer context. SHA-256 is 64 lowercase hex characters; bytes is a
nonnegative integer. Encoding is exact UTF-8, preserving NUL, Unicode and trailing
whitespace. Digest sealing includes every descriptor and its order.

Payloads are privately stored below the owning Session result directory, by
content hash. Directories are 0700, files 0600. Deduplication is within a Session;
descriptor ownership remains Run-specific. No shared global attachment store or
mutable validity cache substitutes for this contract. A new payload commits
before any referencing Session checkpoint; absent payloads cannot be recreated
by rerunning a completed tool.

New completed results are stored once at their producer. Subsequent checkpoints
reuse immutable descriptors while still applying normal detached CAS and exact
context validation. Live aggregate/final result APIs retain full strings. Tool
messages keep their independently bounded model/UI projection; they are not
full-result storage. Nil, empty string, order and duplicate results remain distinct.

Restart resolves payloads in the owned worker, verifies owner/size/hash/encoding,
and restores full results before dispatch. Missing, changed, foreign or excessive
payloads block attachment before tools/model requests. Context introspection
shows bounded descriptors; full inspection is an explicit async read. Exports
package referenced payloads or report incomplete export, without silently
exporting only truncated messages. Deletion and quota reclamation require owning
Session authority and cannot collect reachable paused/recoverable work. No
automatic migration of inline executable result arrays is introduced.

## Failure, Cancellation And Uncertain Commit

Explicit write failure leaves dependent continuations closed. Owned cancellation
cleans the worker and its timers/pipes, reports once and prevents later success
publication. It never signals or restarts the user's graphical Emacs process.
A known committed predecessor remains committed if a successor is cancelled.

Exit, client timeout or a missing acknowledgement is `indeterminate`, not success
or proof of no write. Freeze that Session's queue and reconcile the exact pending
job against journal/payload evidence before proceeding. There is no automatic
append retry or tool/model replay. Last complete journal state remains authority;
torn tails are repaired before a later admitted write. Foreign writer changes
are conflicts, not an opportunity to guess which in-memory candidate won.

On restart, resolve intervention/tool attempts using Spec 039's idempotency and
postcondition rules. A storage acknowledgement cannot prove an external effect
completed. Recover completed result order without tool replay, and preserve
ambiguous non-idempotent attempts as requiring attention.

## Evidence And Remaining Acceptance

The standalone credit-based append probe writes 110027 bytes while the child
injects 250 ms delay. Parent timers continue, and the test effect occurs only
after commit acknowledgement. Failure, cancellation, foreign-token, wrong-phase
and lost-ack scenarios exercise closed continuation and once-only cleanup. The
worker cannot spawn a tool. This proves native IPC feasibility, not production
integration, a GUI latency target, power-loss safety or the full reference design.

The detached engine implements all four job kinds with native process tests.
Its actual delayed atomic write leaves parent timers responsive; actual written
bytes with a deliberately lost acknowledgement remain indeterminate. The owner
lease and bounded receipt preserve unresolved storage evidence. No production
Session caller uses this engine yet. Explicit read-only uncertain-write inspection
now verifies captured terminal owners. Explicit captured-owner retirement archives
exact evidence without replay; committed candidate adoption/restart attachment
and all activation surfaces remain pending.

Production acceptance still requires:

1. All journal writers and lifecycle events join the same owner and write order;
   delayed commit proves no early publication/effect and observer pause still wins.
2. Full-result producer, immutable refs, worker resolve, viewer/export/retention
   pass lossless Unicode/NUL/nil/empty/duplicate and missing/tampered/foreign tests.
3. Actual torn append, write failure, queue backpressure, cancellation and lost
   acknowledgement reconcile without duplicate writes or external effects.
4. Real interrupted mixed tool batches restart with original Task/Run/profile
   identity, exact completed result order and zero completed-tool replay.
5. UI/CLI/background/naming/model/compaction/explicit save integration passes the
   affected gates and final canonical suite on a frozen candidate.
6. Useful native workload measures timer lateness, exclusive callbacks, input,
   GC/allocation and storage. No completed business task is replayed solely for a
   benchmark. Synchronous Session readers and manual shell waits remain separate
   performance work; this write design alone cannot establish whole-UI acceptance.
