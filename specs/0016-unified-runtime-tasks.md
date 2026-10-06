# Unified Runtime Tasks

Status: implemented; canonical outcome contract complete
Date: 2026-09-08
Roadmap: M4
Decision: 0022

## Goal

Give every foreground run, background process, workflow and delegated agent a
single durable identity, state machine, cancellation contract and native
inspection surface. Durable intent must remain separate from live execution
objects so restart recovery never pretends a stale process is still running.

## Contract

The task contract owns schedulable lifecycle and parent/child work identity. It
does not own the ordered TODO steps inside a task; those belong to the
revision-controlled `che-work-plan` projection defined by Spec 022. A task can
exist without a plan, while governed coding actions may require one.

### UI Observer Ownership

Runtime lifecycle observers project only into initialized chat buffers with an
explicit buffer-local Session and an input marker owned by that same buffer.
An ambient or dynamically bound Session in a headless caller is not a UI
attachment. Transport, parser, temporary and uninitialized buffers must remain
byte-for-byte unchanged during publication. An initialized chat for the matching
Session still updates; a different Session does not. The same destination rule
applies to status and work-shelf observers. This clarifies local projection
ownership without activating the distributed runtime in Spec033 or changing
execution/persistence authority.

### Work Identity Is Not Session Identity

A Task is the smallest independently manageable work unit. It owns an
objective, scope, lifecycle, completion criteria, result and evidence. A
Session owns durable interaction and context: conversation records,
configuration, inputs, attachments, approvals and references to work. A chat
buffer is only one Session projection.

One Session may own several Tasks. A Task may span several Runs, and controlled
delegation or transfer may continue that Task through another Session without
redefining its objective. Run termination, Session closure, plan completion and
final-looking assistant prose never imply Task completion. The terminal Task
outcome remains an evidence-backed decision under this contract.

A Run is one admitted execution cycle. A Step is one model decision cycle and
the complete Tool Batch produced by its accepted response. A Step may contain
several Model Calls when transport retry is required, and a Tool Batch may
contain several Tool Calls. The canonical human-facing definitions and examples
are in [`docs/concepts.md`](../docs/concepts.md).

The unversioned `che-task` record owns:

- stable task and parent ids;
- canonical state and terminal timestamps;
- session, source and task kind;
- priority and read/write resource declarations;
- bounded payload, result, error and checkpoint data;
- explicit child cancellation policy;
- attempt count and adapter metadata.

The state graph is:

```text
queued -> running -> waiting -> running
                  -> waiting-approval -> running
                  -> needs-attention -> running
                  -> closing -> completed | partial | blocked | failed | cancelled
queued | running | waiting | waiting-approval | needs-attention
       -> partial | blocked | failed | cancelled
running -> completed
```

`closing` is a durable nonterminal boundary after the Agent runtime has ended
and before composed project closure has been reconciled. It is not completion
and it does not reserve a scheduler slot. Only `running` may enter `closing`,
and `closing` may enter exactly one terminal outcome.

Terminal states cannot change. Repeating the same terminal outcome is safe and
emits no second terminal event. Terminal task outcomes are exactly `completed`,
`partial`, `blocked`, `failed` and `cancelled`. Domain adapters map their own
status vocabulary explicitly before entering this contract. No historical task
status alias is accepted.

## Persistence And Recovery

The unified registry is atomically replaced at `~/.che/tasks/tasks.json`.
Live runners, callbacks, process handles, buffers and cancellation tokens are
excluded from JSON. `restartPolicy` is a reserved runtime-owned metadata key
whose only explicit value is `attach`; absence means ordinary owner-loss
handling. A persisted `running` task with `restartPolicy=attach` loads as
`needs-attention`, reserves no scheduler capacity and cannot execute until its
adapter validates and attaches the same durable run. Successful attachment moves
that same Task back to `running`. Attachment failure restores
`needs-attention`; it cannot create a replacement Task or duplicate an effect.

Every other persisted `running` Task, and every persisted `closing` Task, loads
as `partial` with an explicit lost-runtime-owner reason. A Task interrupted in
`closing` retains its composed closeout identity and intended execution outcome
so safe postconditions can be reconciled independently; it is never resurrected
as executable work.

Any noncanonical pre-release unified registry is discarded and atomically
rebuilt in the one current format; no version envelope, migration reader,
missing-field default or status alias remains. Current background and workflow
stores remain independent domain authorities whose adapters publish an explicit
unified-task projection.

## Composed Closure

Consumers must preserve the distinction between normal Run termination and
Task completion. The CLI projects the terminal event's Task identity/outcome
and returns failure for a non-completed or unknown tracked Task, even when the
Run completed. It never reloads a Session or infers completion from final text;
Spec058 defines the output and exit contract.


Every session-backed Agent task creates a closeout record before execution. The
record binds one session, task, run, optional plan and optional workspace to an
ordered declaration of remote, integration, workspace and local postconditions.
Each condition is independently `pending`, `satisfied`, `failed` or `skipped`,
with a required flag, bounded evidence and exactly one retry policy:

- `observe` may only inspect the external postcondition;
- `idempotent` observes before any retry, performs one declared effect only when
  absent, then observes again;
- `never` refuses execution after the original attempt.

The built-in Agent conditions are runtime termination, terminal plan state and
settled task-owned requirements. Callers may declare additional postconditions,
but task finalization never invents or executes remote merge, integration,
workspace release or local cleanup. Required conditions all satisfied produce
`completed`; any required failure produces `partial`; otherwise the closeout is
`active`. A successful Agent result is downgraded to a partial task while any
required closeout condition remains unresolved.

The optional declared Plan ID remains immutable across later Plan creation.
The built-in terminal-plan condition validates that declaration and observes
every retained Plan owned by the Task, not only the admission snapshot. Each
applicable Plan must be completed, or cancelled for a cancellation outcome.
An older completed Plan cannot cover newer unfinished work. The condition records
one bounded namespaced digest of Task scope and the sorted Plan IDs/revisions,
with bounded summary details; foreign Tasks' Plans are excluded. This
does not mutate Plan ownership, grant effects, execute Plan transitions or relax
the rejection of a missing or foreign declared binding.

Closeout snapshots are append-only per session under the session state root.
Mutations hold the stream file lock and compare the expected revision before
append. Exact retries are idempotent; identity reuse with another declaration,
stale revisions and evidence rewrites after satisfaction fail closed. Only an
unterminated malformed tail may be ignored as a torn append; malformed complete
or interior records fail closed. After restart, an
explicit reconciliation may settle local requirements only when the persisted
intended Agent outcome was successful and every other required postcondition is
already satisfied. Historical task outcome remains unchanged.

## Scheduling

Each scheduler admission owns a transient runner token and the exact registry/task
object identity. Completion, failure, attention callbacks and synchronous runner
returns may publish only while that same admission remains current and running.
Resuming attention through a new queued admission replaces the token; old callbacks
cannot complete, fail or suspend the resumed task. Replacing a non-running registry
entry likewise invalidates old object callbacks. Waiting-to-running continuation of
the same live attempt preserves its token. Tokens are never serialized. Duplicate
submission refuses before changing the registered task's status, runner or
cancellation adapter. Admission
requires queued state and rechecks ownership after running publication, so reentrant
cancellation cannot launch the runner afterward. This changes no terminal states,
attempt counting, child policies or durable field shape.

Scheduler-owned queued tasks run up to `che-task-max-parallel`. A resource is
`(:key TEXT :mode read|write)`. Two tasks conflict when keys match and either
mode is write. Selection is deterministic by descending priority and stable id.

Cancellation tokens call registered callbacks once. Parent cancellation
recursively cancels children by default; adapters may instead declare detach or
wait. A terminal transition schedules the next eligible queued task.

## Adapters

- The real chat UI tracks one foreground agent task per send.
- Background commands retain their established summaries and logs while their
  process lifecycle is owned by the unified scheduler.
- Workflows explicitly map running, approval, paused, completed and cancelled states,
  including a bounded checkpoint.
- In-process and external subagents use their subagent id as task id and attach
  to the active parent task.
- Existing subagent domain events remain available beside common task events.
- Native model-facing `subagent_run` starts the child and immediately returns its
  durable parent-scoped adapter Task observation. Completion is not implied by
  successful admission. The parent may continue independent work; it requests
  `subagent_await(id, timeout_ms)` only when it needs the child's outcome.
- Native await uses the existing durable timer owner/run/revision contract. It
  suspends only the requesting Agent Task, never the Emacs event loop or child.
  Timeout returns the current observation; cancelling a waiter does not cancel
  the child. Target termination resumes once after its Task outcome is stored.
- Completed and partial native Task outcomes both retain their summary. Status
  remains authoritative: a partial summary never certifies completed work.
  Status/await read the stored outcome, not the child's transcript.
- Existing trusted callback API callbacks remain end-of-child callbacks; the
  model-facing tool admission callback is independent and settles exactly once.
  In-flight tool calls are not released or restarted by a source update.

## Native Views

`M-x che-task-view-open` opens a compact tree with state, kind, child count and
updated time. `RET` opens a read-only detail projection. `k` cancels through the
owning adapter, `r` resumes recoverable work and `g` refreshes. Workflow actions
load the owning session so restart-time actions update both durable projections.

## Acceptance

- terminal outcomes are exclusive and emitted once;
- Agent termination and composed closure are independently persisted;
- no undeclared remote or cleanup effect runs during task finalization;
- retry observes first, refuses non-idempotent effects and preserves immutable
  satisfied evidence;
- cancellation follows explicit parent and adapter policy;
- non-conflicting tasks run in parallel while writes serialize;
- noncanonical pre-release registries rebuild cleanly without shape guessing;
- foreground, workflow, process and subagent work appear in one tree;
- no live execution object is serialized.

## Executable Behavior Scenarios

### Background Work Does Not Block The Agent

Given an Agent in session A and a permitted bounded command, when the Agent
calls `work_task_start`, then it receives a durable task identity before the
process reaches a terminal state and may continue its model loop. When the
process finishes, the adapter invokes its completion hook once, the unified
task and process projections agree on the terminal outcome, and session A can
read bounded output through `work_task_output`.

### Background Evidence Is Session Scoped

Given a task owned by session A, when session B calls `work_task_output` with
the observed task ID, then the operation fails without returning any output.
Session A's wire contains correlated task and execution lifecycle events;
session B receives neither those event bodies nor the task log path.

### Agent Observes A Completed Background Result

Given a multi-step Agent response, when one step starts a background command
and a later step reads its result, then the final assistant response can use
the returned output without blocking the first tool call until completion.
The end-to-end test must exercise the registered tools through the normal
Agent/tool-caller path, not by calling the process adapter directly.

## Structured Output Observation

`work_task_output` and capability-specific projections such as
`programming_task_output` return one structured observation. The observation
contains `id`, `status`, `terminal`, `exitCode`, `output`, `offset`,
`nextOffset`, `totalBytes`, `truncated`, `startedAt` and `endedAt`.
Public task observations preserve JSON value types: `exitCode` is an integer
or null while no exit is observed; optional `startedAt`/`endedAt` are strings or
null. They must never serialize absent scalar values as empty arrays. Internal
process state may use nil, but the result projection translates it explicitly.

`task_output` is always immediate. Waiting is a separate asynchronous
`task_await(task_id, timeout_ms)` operation. The runtime converts the relative
timeout to a durable deadline, moves only the owning Agent task to `waiting`,
releases its scheduler slot and resumes the same run from one committed timer
event when the target becomes terminal or the deadline fires. No model request,
sleep loop, `accept-process-output` loop or `sit-for` loop is used while the task
is suspended. Starting a delay-only command such as `sleep 30` as a background
task remains refused.

The resumed observation adds `awaitStatus`, `timerId`, `timerEventId` and
`deadlineMs`. Await ownership is bound to session, task, run and run revision;
a canceled, terminal or superseded owner cannot be resumed by a late callback.
Typed callback timers use the same durable event and revision contract but
return immediately instead of entering `waiting`.

`offset` and `nextOffset` are byte offsets. A caller continues a truncated read
with the exact `nextOffset` returned by the prior observation. The adapter must
not split a UTF-8 code point, must reject offsets beyond the current log, and
must never load an unbounded log merely to return one page.

Lifecycle fields are authoritative. In particular, an empty `output` has no
lifecycle meaning: `terminal=false` may be a quiet running process, while
`terminal=true`, `status="succeeded"` and `exitCode=0` is a completed quiet
process. An Agent must not poll repeatedly or rerun an unchanged command solely
because `output` is empty. A terminal observation is sufficient to continue the
verification and completion flow even when the process wrote no bytes.

The task owner Session is checked before any bytes are returned. The result
does not expose a log path, process handle or other capability that lets the
caller bypass that ownership boundary.

## Multi-Call Response And Scheduling

A single model response may return multiple tool calls. The runtime collects all
complete calls into one durable batch before execution. Stable response order is
preserved in call ids and result projection even when independent read-only calls
run concurrently.

The scheduler may overlap only calls whose declared effects and resources do not
conflict. Writes, unknown effects and dependent calls are serialized. No caller may
assume “one model step equals one tool call.” Partial/truncated calls execute zero
effects, as required by Spec 038.

Spec 039 adds an intervention gate to the batch pump. Once pause is pending, no
planned call may start; already-running calls drain and persist their individual
attempt outcomes. Restart reconciliation uses Spec 018 idempotency and never turns a
missing terminal event into an unconditional retry.

Acceptance includes a response containing at least two independent reads and two
conflicting writes, deterministic launch/result ordering, pause between scheduler
waves and restart after one completed and one ambiguous attempt.

### Evidence-backed Goal unblocking

A model may report a blocked Goal and must also have a native operation to clear
that blocker after obtaining evidence. `programming_goal_unblock` accepts the
current goal_id, observed revision, bounded message describing why the recorded
unblock condition is met, and a nonempty native array of known session Evidence
IDs. It atomically transitions only blocked -> active, records the explanation
and evidence, clears the blocker, and advances one revision. The original Goal
contract, satisfied criteria and prior evidence are preserved. This operation
records the model's interpretation of known evidence; it does not mechanically
prove the prose unblock condition or satisfy a success criterion.

Paused Goals remain operator-controlled. Active, paused, terminal, stale, foreign
or unknown-evidence requests perform no Goal mutation. The model receives no
pause/resume/replace/clear operation. Unblocking is internal state bookkeeping,
not tool approval, capability expansion or a request to start work. Normal plan,
run and external effect admission remains unchanged. Its tool-menu changes must
be declared in the capability transition owner and installed at a response
boundary; it does not trigger a model request by itself.
