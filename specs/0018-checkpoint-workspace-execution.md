# Checkpoint, Workspace And Execution Runtime

Status: active; M22.3 workspace convergence complete, execution convergence active; a declared write outside the workspace is recorded, not refused, 2026-09-17
Date: 2026-09-08
Roadmap: M6
Decision: 0024

## Goal

Make code work recoverable across restart, isolate optional sessions from the
source checkout and route local processes through one exact execution contract
without confusing durable records with live operating-system state.

## Checkpoint Contract

The unversioned `che-checkpoint` record contains:

- checkpoint, session and Turn IDs;
- reason, status and timestamps;
- conversation head message ID;
- frozen workspace id, kind, root and optional Git observation;
- owned file entries with original state and last runtime-written digest;
- lifecycle boundaries and coverage limitations.

Every accepted user Turn creates a checkpoint before its message enters the
session. Direct file tools capture every resolved target before the first write.
One checkpoint keeps the first original snapshot for a path even when later
tool calls edit it again, while the post-write digest advances after each
successful call.

Snapshots live outside session JSONL. Session events carry IDs, counts and
decisions, not copied file bodies. Checkpoint records and snapshots are
revision-controlled and reloadable from `che-checkpoint-directory`.

## Ownership Boundary And Declared Writes

A checkpoint owns exactly the paths inside its frozen workspace root. That is a
statement about what the runtime can restore and attribute, not a permission the
runtime grants or withholds.

A call may declare the paths it will write. Those declarations are capture
instructions, not requests for permission, so a declared path outside the
workspace root is never a refusal:

- paths inside the root are captured before the call as owned entries;
- paths outside the root are recorded on the checkpoint as an `unowned-write`
  coverage limitation naming the exact path, and the call still runs.

The record keeps the gap visible instead of trading the model's task for a
capability the checkpoint never had. Rollback and coverage reporting list every
`unowned-write` path so a restored workspace cannot silently claim to have
covered changes it never observed.

Integrity checks inside the checkpoint module stay strict: an entry path that
does not round-trip through the workspace root, or an absolute path where a
relative entry path is required, remains a hard error. Only a model-declared
write target is downgraded from refusal to recorded limitation.

## Recovery Rules

Code rollback:

1. validate checkpoint ownership and workspace identity;
2. compare each current owned path with its last runtime-written state;
3. refuse external drift unless force was explicitly requested;
4. restore original bytes, absence, executable mode or symbolic link;
5. verify the restored state and append the rollback attempt.

Conversation rollback creates a sibling branch at the saved conversation head.
The source session is immutable. Combined rollback performs code first, then
conversation, so a failed file safety check cannot create a misleading branch.

Code rollback never changes the Git index, branch, HEAD or unowned paths. Git
status captured at checkpoint time is observational. Changes made by shell
commands, terminal processes, ignored files, declared `unowned-write` targets or
programs outside direct file tools are reported as partial coverage, each named
path included.

## Workspace Contract

Startup reconciliation observes the durable workspace registry by Session ID.
It must not load cold Sessions or open their writers. Session publication requires
an explicitly supplied owning Session after ordered storage admission.

The unversioned `che-workspace` record makes `che-workspace` the sole owner of
Agent-visible worktree operations. There is no migration, fallback or dual
write. One inspection samples the durable registry, filesystem and one
`git worktree list --porcelain` result and returns a stable observation revision
with exactly one state:

```text
absent | owned-active | foreign-active | missing-path |
stale-registration | dirty | releasing | released | needs-attention
```

The closed operation set is `inspect`, `create`, `attach-owned`, `release` and
`reconcile`. Every mutation presents the exact prior observation revision;
attach and release also present the exact workspace id. Stale observations and
foreign ownership fail before effects. There is no generic adopt-and-delete
operation.

Creation requires an `absent` or `released` session workspace. An occupied
session returns `status=refused`, `errorType=che-workspace-occupied` and the
current immutable observation, including its source repository, workspace id
and revision. It never silently replaces, releases or discards the existing
workspace. This is a lifecycle refusal, not an unclassified tool error.

Worktree creation records:

- owner session ID;
- source repository and owned path;
- detached base revision;
- created, reconciled and released timestamps;
- the complete observed lifecycle state and last verified postconditions.

The source checkout is never cleaned or rewritten. A worktree begins from an
explicit commit, so source working-tree changes remain protected in place.
Session working directory and code project root move together to the owned
worktree. Normal release requires a clean owned worktree; forced release must be
requested explicitly. Ownership is verified against both the durable record
and Git's registered worktree list before removal. Release is idempotent for
`absent` and `released`; success is recorded only when both the path and Git
registration are absent. A persisted `releasing` record may finish a partial
release without repeating completed effects, while ambiguous stale state is
reported and left untouched.

The normal programming capability pack exposes this contract through one
`vcs_workspace` tool. Preparation derives an exact `workspace.<operation>`
authorization proposal, resource set and dynamic effect class before approval.
Checkpoint creation freezes the managed workspace id and root; later capture or
rollback refuses a replaced or released identity. Checkout checkpoints use a
deterministic identity derived from their canonical root.

## Programming delegation

Programming profiles include an on-demand `delegation` capability containing
only the existing in-process subagent run, list, status and cancel tools. It is
not initially advertised; activation exposes it under the profile's declared
authority. External command-array subagent tools are excluded. Capability
activation is called alone because it changes the next request's frozen menu.

`subagent_run` accepts optional `working_directory`. Validate an explicit path
against the caller's existing file scope and require an existing directory before
child admission. An omitted path uses the parent Session's directory. The child
sets its own directory before profile/context selection; it does not inherit the
parent's workspace record, ownership, permission receipts or authorization store.
This selects read/context scope, not write authority and not worktree creation.
The existing workspace protocol still establishes any child-owned writable tree.
Directory selection adds no synchronous repository scan or worktree creation.
Cancellation, depth, profile limits and parent-scoped durable outcomes remain
unchanged. Multi-repository work can use distinct child Sessions without
replacing an occupied parent workspace.

## Execution Contract

The unversioned `che-execution-request` contains an ID, backend, argv,
directory, environment, correlation IDs, idempotency, timeout, policy,
canonical roots, network rules and metadata.
Allowed idempotency classes are:

- `read-only`: no durable external effect is expected;
- `idempotent`: repeating the same request is declared safe;
- `non-idempotent`: repetition may duplicate an effect.

Each start creates a numbered durable attempt. The local backend owns an Emacs
process and updates the attempt exactly once. On restart, a running attempt
becomes `unknown-after-restart`; it is not restarted. Retry is always explicit, and a
non-idempotent retry requires renewed permission.

Recovery records when ownership loss was observed in the record's updated
timestamp. It does not invent a process end timestamp or exit code. The latest
attempt must exist and still be running before this transition; malformed
record/attempt pairs refuse before replacing the current registry. Already
recorded terminal outcomes remain unchanged. `interrupted` denotes an observed
backend interruption, not an inference from missing process ownership.
The existing execution-interrupted event reports recovery with the explicit
unknown status; it is not evidence that an external effect was undone.

Execution initialization is once per runtime scope: the exact records registry,
backend registry and expanded storage-directory identity. A repeated initialize
in that scope returns the current count without reading/replacing records or
re-registering backends. First initialization may restore only an empty registry;
a different or uninitialized scope with existing records refuses before disk
read or registry mutation. Successful restoration alone marks the scope initialized.
A failed restore leaves it uninitialized. Explicit restoration is not a connection
operation and must never be inferred from reconnect or missing process state.

Native process readiness is distinct from request admission. `che-execution-start`
returns the logical record; adapters needing a process subscribe through its
transient `:on-start` callback, invoked exactly once with record and native handle
after backend creation and execution-started publication. Callback values are
not durable. Callback exceptions must not misclassify a live backend as a failed
start or erase ownership. Adapters capture handles from this notification, not
from an assumption that every returned record already has a native process.

Terminal persistence/publication failure suppresses the consumer success sentinel,
notifies on-error once and retains a transient settlement-error fence. Automatic
or explicit retry in the same runtime refuses an unconfirmed settlement. Cancellation
always closes its captured owned native handle even if persistence fails. Failure
after native creation also closes that handle before reporting start rejection.
Transient callback options are retained only while an attempt owns its lifecycle.

Transient :on-error(record, reason) reports an unconfirmed or failed execution
attempt once per numbered attempt; it does not prove an external effect was undone.
Callback errors cannot alter the execution outcome. Every asynchronous consumer
must settle or fail owned work from this notification, without needing a native
handle or waiting for a nonexistent sentinel. Synchronous start rejection still
signals its original error; consumers fence duplicate outer catches.
Background/external tasks retain their logical execution record before native
notification, so cancellation closes owned admission even without a process.
REPL publishes idle/start only on current execution-id readiness, never merely
because admission returned. Old callbacks cannot publish a replacement generation.

Background process tasks attach their native process only on readiness; a
cancelled/terminal task rejects a late notification by cancelling the owned
execution rather than restoring running state. External subprocess agents also
send request input and EOF only on readiness. A late notification cannot revive
a terminal external agent; input-send errors settle it once and cancel its owned
execution. These adapters do not infer readiness from returned-record handles.
Pending admission cancellation before backend effects follows the canonical
persistence contract below.

Stdio extension clients own an execution record and connection generation before
native readiness. Their asynchronous connect handshake starts only from the
current generation's on-start notification. Stop cancels the owned execution
and invalidates that generation; delayed readiness, output or exit from an older
generation cannot attach a handle, start discovery or stop a replacement client.
Each pending connect settles at most once. Cancellation of an owning connect
releases its stdio execution; a non-owning connect cannot stop another connection.

Typed pipelines chain native readiness downstream to upstream. A stage cannot
forward bytes until its downstream handle has been received, and initial stdin
is sent only after stage zero readiness. Returned records are captured separately
from native handles. Cancellation settles once, suppresses unstarted upstream
admission, closes owned pipes and cancels known executions; a late readiness
notification cannot resume the pipeline. Repeated terminal notifications cannot
decrement completion twice. Deferred persistence admission follows
the full execution cancellation and acknowledgement contract below.

### Canonical incremental execution persistence

The execution record storage engine accepts only one bounded record body per
commit, correlated by a fresh writer token, monotonic sequence and SHA256 digest.
A native batch worker performs filesystem operations; the producer performs no
history scan or filesystem write when submitting a transition. Each record is
stored atomically under records/<SHA256(record-id)>.json, with private permissions
and fsync enabled before rename. File sync is not proof of directory durability
under power loss. An exclusive writer lease prohibits competing writers.

The writer lease contains an exact owner manifest: token, worker/parent PIDs,
sequence, record id, digest and phase. The worker publishes intent before received
and committed metadata after atomic record replacement. A new cold owner may
retire a retained lease only after positive local liveness-inspection availability,
both previous PIDs absent, exact manifest validation and reconciliation against
record bytes. A claimed committed digest must match disk; corrupt or live owners
refuse untouched. Receiving/ready uncertainty is preserved in an owned archived
lease with a bounded reconciliation receipt. No record body is replayed. A frozen
in-process owner is not automatically replaced. Closed leases are atomically
archived before close acknowledgement, preserving identity evidence without an
empty-lease crash window. Cold reconciliation holds an exclusive reconciliation
lock across validation and retirement; a pre-existing lock is never removed by a
competing worker, and ambiguous ownership refuses admission.

Startup/readiness, received data, successful worker exit and close are not commit
acknowledgements. Only an exact token/sequence/digest committed reply settles a
write. Ordered bounded admission retains at most one active write. Timeout,
protocol error, broken transport or uncertain exit freezes the owner, preserves
its lease, fails unsent work without sending it and reports the sent write unknown.
No automatic replay, worker replacement, retained-lease deletion or format guess
is permitted. Explicit close drains admitted writes and releases the lease only
after a closed acknowledgement; abort preserves uncertainty. Callback errors
cannot change storage outcomes or prevent other queued callbacks from settling.

Execution transitions use this single per-record storage path. The aggregate
records.json representation is not accepted or rewritten; noncanonical history is
preserved and explicitly refused, without migration, dual writes or format guessing.
Cold restore reads and validates canonical bounded hash-named records before replacing
the registry. Cold history parsing is still synchronous; ordinary transitions never
scan history or write files in the Emacs event loop.

Start returns a logical running record with transient pending admission. It creates
no backend until the exact pre-effect running snapshot is committed. Pending admission
is live and cancellable: cancellation invalidates backend admission immediately and
orders a canceled snapshot after the pending write. Terminal state and completion
callbacks are published only after the exact terminal snapshot commit. Native exit,
stdout and received frames alone do not confirm terminal state. Callbacks arriving
during cancellation attach to its pending settlement, rather than racing it into a
failed result. Callbacks from a prior numbered attempt cannot mutate a new attempt. Caller-owned mutable request fields are copied at admission. Storage root,
durability selection and inherited process environment are frozen at admission;
intervening dynamic bindings cannot redirect terminal storage or change spawn inputs.
Environment values remain transient and are never serialized.

A failed or unknown transition clears pending continuations, reports on-error once,
retains an unconfirmed settlement fence and refuses retry; no effect replay occurs.
Owned native cancellation remains immediate even when terminal storage is pending or
fails. Known terminal transitions release transient callback closures. Recovery marks
stale running state unknown without inventing exit evidence, then stores that record
asynchronously; recovery events follow commit and failures remain fenced. Direct reload
cannot replace records while native effects or persistence continuations are owned.

Explicit asynchronous close drains pending terminal writes, but refuses while backend
admission or native effects are live. Emacs exit aborts only owned storage workers,
preserving retained leases and uncertainty instead of waiting in the UI. Exclusive
ownership spans the whole runtime, including idle periods between record writes.
The explicit auto-save-disabled mode is non-durable and does not silently replace
a failing persistent owner. Consumers must use on-start/on-error and logical ownership.

This is the sole current execution contract, with explicit environment and
process-tree cleanup requirements. Inexact records are rejected without field
defaults, migration or dual writes.

Supported adapters cover shell tools, background process tasks, external
subagents, stdio extension clients and code test processes. Model transport
processes remain in the Model Runtime because they implement request transport,
not task execution.

Background task submission constructs its execution request while the exact
call's approval, live Session and execution correlation are still bound. The
scheduler closure owns that request until dispatch; delayed dispatch does not
resolve approval again from an ambient Session or reload the transcript. It
freezes argv, directory, environment, policy and correlation, without retaining
a live Session in durable task data. Request construction precedes task publication.
Restart still interrupts recorded running work and never replays this closure.

## Lifecycle Events

The runtime publishes correlated events for:

- checkpoint creation, capture, boundary update and rollback;
- workspace creation, reconciliation and release;
- execution start, finish, interruption and refused retry.

Events preserve session, Turn, task and parent correlation where available.
Payloads are bounded summaries and never contain snapshot bodies or complete
process output.

## Native UI

The chat surface provides commands to list checkpoints, create an explicit
checkpoint, roll back code, roll back conversation, perform combined rollback,
enable a worktree, inspect workspace state and release an owned worktree.
Recovery results redraw or switch the current chat buffer only after the core
operation succeeds.

## Acceptance

- pre-existing dirty files survive a later owned-file rollback;
- new, changed, deleted, binary and executable files restore correctly;
- equal-path external drift blocks rollback unless force is explicit;
- conversation rollback creates a branch and does not truncate history;
- canonical checkpoint and workspace records survive restart without loading
  alternate record shapes;
- repeated inspection of unchanged state returns the same observation revision;
- create preparation freezes the canonical repository and exact base commit;
- projected execution binds ownership to the durable state session;
- failed ownership persistence rolls back the newly created worktree;
- stale observation and foreign workspace mutations fail before effects;
- external path and registration loss are reported as distinct states, and an
  unregistered lookalike directory at the old path has no checkpoint authority;
- partial release is retryable and final success proves both postconditions;
- dirty worktree cleanup refuses by default and forced cleanup is audited;
- startup interrupts stale attempts without creating a process;
- non-idempotent retry fails without renewed permission;
- local execution preserves cancellation and correlation;
- no recovery path uses destructive repository reset or claims OS isolation;
- the offline canonical suite passes with no unexpected result.

## Verification

The original M6 canonical offline suite passed 1484/1484 with zero unexpected
results. M22.3 workspace convergence adds a focused state matrix for stable
observations, stale-revision refusal, foreign ownership, missing paths, stale
registration, dirty refusal, partial-release retry, idempotent release and
checkpoint identity binding. Current canonical results are recorded in
`docs/PROJECT_STATUS.md` and supersede this historical baseline.
Focused coverage proves owned rollback with pre-existing dirty work, drift
refusal and explicit force, new/deleted/binary/executable restoration,
conversation branching, restart reconciliation, dirty worktree cleanup,
interrupted execution recovery, retry permission, cancellation ordering and
session/Turn/task correlation. Regression tests also prove that a failed new
Turn cannot mutate the prior Turn's checkpoint, a symbolic link is restored as
the owned object, and a forged relative path cannot escape the workspace.

All touched Lisp files pass `check-parens` and byte compilation with only the
repository's established warnings. Static scans show that execution
adapters no longer create private processes and that recovery code contains no
destructive repository reset path. No background service was started.

## Run Intervention Recovery

Spec 039 uses execution attempts as facts. A pause never changes a running attempt
to cancelled and never starts a retry. Completed attempts persist their result
before the pause boundary becomes visible. On application restart, an attempt that
was still `running` becomes `unknown-after-restart`, replacing the weaker assumption
that every missing terminal event is merely interrupted.

Recovery first reconciles observable postconditions. Read-only work can be repeated
after scope validation; idempotent work can repeat only when the postcondition is
not already satisfied; non-idempotent or ambiguous work requires explicit human
reconciliation and renewed permission. Tool-batch call order, attempt identity and
evidence links survive the transition.

Full command output remains in bounded execution artifacts. Session wire and pause
records keep summaries and ids, so long-running commands do not duplicate logs or
make restart state unbounded.

## Durable Sub-agent Status

Sub-agent status and listing use the canonical runtime Task registry as the sole
status/result authority. The volatile sub-agent registry holds transport handles
and optional log observations; it does not decide whether a historical result
exists. Completed result summaries remain readable after that registry is lost.
Only subagent-kind Tasks are exposed, scoped to the calling parent Session.
Stored lifecycle status is distinct from a `live` observation: running records
without an owned active Agent/process are not evidence of live work. Reading a
status never reconstructs a child, loads its transcript or replays effects.
Listing returns a newest-first page with items, total, offset, limit and hasMore.
Defaults are offset0 and limit10; limits are1through50 and offsets nonnegative.
Timestamp ties use descending Task id for deterministic ordering. Only this
page's descriptions are projected. String summary previews contain at most768
characters, with summaryAvailable/summaryTruncated flags; structured summaries
remain available through the exact-id status operation rather than being copied
into every list. Full status results and stored Task outcomes are unchanged.
Task store admission precedes these tools through normal tracked Run admission;
these tools do not invent a new journal reader or recovery authority.

## Live Lifecycle Session Ownership

Lifecycle publication may receive its producer-owned live Session as an
explicit argument. Its ID must match the event envelope before publication.
Only synchronous handlers in that publication scope can access the object;
nested publication without an explicit owner must not inherit it. Tool
approval supplies its existing Session; checkpoint observation uses that object
instead of reloading the transcript. No ambient buffer Session or global Session
cache is consulted. Detached events without a live owner retain the explicit
Session-ID lookup. Wire projection never includes the live object.

A background adapter's asynchronous completion/failure callback may explicitly
supply the Session it captured at submission. Task transition validates its ID
before any mutation and supplies it only to the resulting event publication.
The callback never discovers an owner from the current buffer or another call.

Sub-agent adapters supply their captured parent Session to runtime Task start
and terminal transitions. The Task belongs to that parent, not the isolated
child Session. Completion must not reload the parent journal merely to publish
its checkpoint boundary; failure and repeated closeout obey the same contract.

Foreground Agent admission, attachment and error transitions supply their captured
Session, as do both closing and terminal Task transitions. The checkpoint boundary must use this exact
object rather than reload the transcript. Detached closeout still uses the
Session-ID lookup; event scope, durable Task fields and wire projection are
unchanged. Repeated terminal closeout does not publish another boundary.
Detached callbacks without an owner continue to use the Session-ID lookup.
The live object is not a durable Task field or a global Session cache; a late
callback cannot change an already terminal outcome or emit a second boundary.

Work-tool cancellation supplies the caller-owned Session explicitly. A foreign
Session is refused before process, cancellation-token, child or Task mutations.
Tree cancellation carries that live owner only to children with the same Session
ID; cross-Session children remain detached publications with explicit ID lookup.
Parent cancellation policy and idempotent terminal handling remain unchanged.
