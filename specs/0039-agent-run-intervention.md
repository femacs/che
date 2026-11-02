# Agent Run Intervention

Status: active; M23.1-M23.5 durable state, gates, reconciliation, controls and executable restart attachment delivered
Date: 2026-09-07
Roadmap: M23
Depends on: Specs 009, 016, 018, 022, 027 and 038

## Goal

Let a person pause, hold, resume or stop a multi-step Agent run without losing
the exact continuation point, silently dispatching queued work or confusing a
safe scheduling boundary with process cancellation.

This is one persistent intervention state machine with four user operations.
`pause` and `hold` are not independent implementations:

- **pause** requests the earliest safe persisted boundary;
- **hold** arms the boundary immediately before the next model request, giving
  the person time to append a direction without racing the Agent;
- **resume** removes the gate and continues from the recorded continuation;
- **stop** terminates the run and, where supported, cancels active transport or
  processes.

Goal lifecycle pause remains separate. Pausing one run does not pause its Goal,
and resuming a Goal does not implicitly resume a paused run.

## Delivery State

M23.1 establishes the provider-neutral durable control record in
`che-run-intervention`. Session metadata owns one authoritative record per run;
strict schema validation refuses unknown representations, compare-and-swap
revisions serialize control changes, operation and boundary ids make retries
idempotent, and bounded lifecycle events distinguish requested operations from
reached execution boundaries. Restart normalization converts only unsafe active
states into explicit paused, held or stopped reconciliation states. Active
records cannot be evicted by terminal history.

M23.2 connects that owner to the Agent loop. Completed model responses are
normalized and persisted before parsing; parsing reaches a second gate before
effects; the scheduler drains only already-started calls and gates every later
tool wave; and `hold` stops before the next model request without consuming
pending incorporation. Normal completion closes its intervention record instead of
leaving an active record behind. The process-local continuation is always a
projection of the durable boundary and never a second pause state.

M23.3 stores the ordered tool batch under that same record before execution.
Every call retains its identity, argument digest, conservative idempotency class,
status, bounded model-visible result and optional execution identity. Session load
automatically converts unresolved `running` calls to
`unknown-after-restart`. Read-only and declared-idempotent calls require an
observed absent postcondition before retry; non-idempotent calls additionally
require renewed authorization. Continuation reconstruction returns unknown calls
as reconciliation work, never as executable pending calls. Completed batches stay
available as audit evidence and may be replaced only by a later persisted response.

M23.4 exposes `/pause`, `/hold`, `/resume` and `/stop` plus matching interactive
Emacs commands through the same durable operations. The Run work-shelf provider
projects state, phase, elapsed time, boundary, tool status, restart classification
and a direct force-stop action without moving point. `/cancel` aliases force stop
only for an active Agent run and retains direct request cancellation otherwise.
Every accepted control is also a durable localized system-detail record.

Force stop cancels the current model transport and controllable tool handles before
closing the run, and late callbacks cannot schedule later effects. Cancellation
handles return structured outcomes. A failed or unavailable cancellation remains
an unresolved operation, keeps its tool call nonterminal and classifies the record
as `effect-reconciliation-required`; it is never rewritten as successful
cancellation.

M23.5 seals a bounded, digest-verified execution context under the durable record.
It contains the exact message projection, step and turn counters, phase, directory
identity, safe request options, accumulated response/tool state, pending response
reference, Goal and work-plan revisions, pending model switch, capability
snapshot, file read set, progress breaker and failure breaker. Raw transport
bodies, callbacks, credentials and process handles are excluded.
Sealing and verification normalize the complete context once per operation;
nested message-sequence validators consume those normalized entries directly
and must not normalize each entry again;
the digest consumes that normalized value directly. The digest bytes, object
order and tamper rejection remain unchanged. No mutable validity cache or
skipped integrity check may replace verification. Internal typed-record cloning copies
each nested mutable tool batch and execution context once, then validates the
complete detached record. Encoding and decoding remain persistence boundaries,
not intermediate cloning operations. Recursive object-entry normalization
uses shared callbacks rather than constructing a closure per nested object,
including when the source is loaded without compiled artifacts. Canonical key
order, JSON sentinel values, detached containers and digest bytes stay unchanged.

An execution-context refresh first validates the expected revision and both
record and proposed context integrity. A context with the same validated normalized
content digest returns the detached current record without incrementing its revision,
changing its timestamp,
or writing a Session state. Changed contexts retain one revision and one publication.
Stale revisions and invalid contexts remain refusals even for an apparent duplicate;
this rule does not suppress lifecycle or execution-boundary transitions.

`che-agent-attach` accepts only a paused or held record whose session, run, task,
provider, concrete model and resolved profile still match. It reconstructs one of
the explicit actions `dispatch-model`, `parse-response`, `execute-effects`,
`continue-tool-batch` or `prepare-next-request` and reattaches the original task
and run identities. A completed tool result remains in its original index and is
never replayed. An unresolved effect keeps attachment blocked until reconciliation
makes the continuation executable. The chat UI attaches lazily when the person
issues resume or stop after reopening a buffer; a merely loaded record is still
labelled `Unattached` until that explicit operation establishes the live runtime.
The remaining M23 closure item is the clean `append` naming replacement.

## State Contract

A run has exactly one intervention state:

```text
running | pause-pending | paused | hold-pending | held | stopping | stopped | closed
```

`pause-pending` and `hold-pending` mean that an atomic operation is already in
flight and may finish, but the scheduler may not start work beyond the requested
boundary. `paused` and `held` are durable, restart-equivalent states. `stopping`
is destructive control of the run rather than a resumable boundary. `stopped`
is the explicit stop terminal state; `closed` records ordinary completed,
stopped-by-runtime, error or cancelled outcomes without occupying active
retention.

Every transition is compare-and-swap against run id and revision. Duplicate
commands are idempotent and every accepted or refused transition emits one
bounded session event. Agent incorporation and follow-up APIs require typed
Message records whose durable projection has a nonempty bounded ID, a supported
role and string content. Invalid types or invalid durable message shapes fail
before changing any queue, emitting
an admission event, refreshing a budget or persisting execution context; valid
messages keep the same incorporation and follow-up semantics.

Every live record also names its owning Emacs runtime instance. Loading the same
session again inside that process is observation, not restart. Restart
normalization runs only when the persisted owner differs from the current
instance, preventing another buffer from turning live work into an unknown
attempt merely by reading the session.

## Safe Boundaries

### Model Request In Flight

A pause does not cancel an active model request. Streaming may continue in the
live tail. When transport completes, the runtime persists the response identity,
finish reason, normalized content, reasoning and reconstructed tool-call bytes,
then enters `paused` before parsing or effects.

Stopping from this boundary terminates the run without parsing or invoking tools.
Resuming parses the persisted response exactly as an uninterrupted run would.
Restart does not change the outcome because the transport result is durable before
the paused transition is visible.

### Response Parsed Before Effects

The normalized response is authoritative. A completed parse may additionally
persist a versioned proposed-effect plan and digest. Resume reuses that plan only
when its parser/schema/capability digests still match; otherwise it deterministically
rebuilds the projection from the normalized response before any effect. A stale
capability snapshot blocks with an explicit result instead of guessing.

### Tool Calls In Flight

One model response may contain zero, one or many tool calls. They form one durable
tool batch with stable call order and per-call status:

```text
planned | running | succeeded | failed | cancelled | unknown-after-restart
```

After pause is requested, already-started calls may finish, but the scheduler must
start no pending call and no later batch. Independent calls that were launched
concurrently are all considered in flight. Their results are persisted before the
run reaches `paused`.

The UI exposes each in-flight operation and its process/task identity. Killing one
is a separate explicit cancel operation; pause itself never kills it.

On application restart, a durable `running` call becomes
`unknown-after-restart`. The runtime reconciles its observable postcondition before
retry:

- read-only work may be repeated after capability and scope validation;
- idempotent work may be repeated only when its postcondition is not already true;
- non-idempotent or externally ambiguous work enters `needs-attention` and requires
  an explicit reconcile or renewed authorized retry.

No unfinished call is blindly repeated merely because its final event is missing.

### Before The Next Model Request

Tool results, admission changes, context revision and the next-step continuation
are persisted before the scheduler reaches this boundary. Pause enters `paused`;
an armed hold enters `held`. Resume starts the next request from those facts.

While held, the queue does not drain automatically. The three exits are:

1. send an append continuation, which atomically admits the message and resumes;
2. resume without a message;
3. stop the run.

## Persistence And Retention

`che-run-intervention` stores run/session/turn/task/Goal/plan ids, state and
revision, request time, requested operation, reached phase and boundary, response
or effect-plan references, the complete bounded tool batch, next action, the
underlying continuation action, terminal outcome and restart classification.
The tool batch is strict and digest-protected. It stores stable order, call id,
tool name, argument digest, idempotency, status, execution id, bounded result,
restart disposition and transition times. Full process output does not enter this
record.

Pending normalized responses live in strict session metadata until
their assistant/tool transcript messages are committed. They contain response
identity, finish reason, content, reasoning and normalized tool calls, but never
raw request or response bodies. Native tool calls are stored with the response;
tool calls parsed from textual MDP are added exactly once after parsing and
before the effects gate. A conflicting parsed list is rejected. The session wire
remains an audit projection and does not carry message bodies merely to support
pause.
Full process output belongs to execution/task artifacts and is referenced by id.
Raw diagnostic chunks are opt-in, size-bounded and subject to session retention and
quota. Pause never creates an unbounded second transcript.

The executable context is strict and digest-protected. Capability definitions and
facts are normalized through the same JSON value shape used by session storage,
so a restart cannot create false drift from alist/vector or inherited approval
representations. Empty objects, arrays, null and false retain distinct JSON types
through sealing and Session persistence. Capability digests distinguish an empty
object from null, and restored tool definitions must match both the frozen menu
and per-tool schema digests. Damaged snapshots are rejected, never reconstructed
by guessing a schema or silently using the live menu for an attached Run.
The capability snapshot records effective approval authority and
the historical approval enable gate separately, while credential facts remain
non-secret. Invalid shapes, changed digests, identity drift and unknown actions
fail attachment before any request or tool effect.

## Commands And UI

The public commands are `/pause`, `/hold`, `/resume` and `/stop`, with matching
interactive Emacs commands. They are control operations, not transcript user
messages and not ordinary requirement admission.

The input work shelf adds a Run provider whenever a run is nonterminal. Its summary
shows state, phase and elapsed time. Details show the safe boundary, in-flight tool
calls, pending count, restart risk and available controls. It never steals point or
turns `RET` into a selection action.

The transcript receives one localized system-detail record for each transition.
Status remains visible after restart and does not rely on the echo area.

### Force-Stop Control

While a run is nonterminal, the Run shelf summary exposes a direct localized
force-stop button in addition to `/stop` and the interactive Emacs command. All
three invoke the same compare-and-swap stop operation; the button is not a second
cancellation path.

The action is immediately available without expanding the shelf, never owns the
text cursor and never changes `RET`. It uses a clear stop icon plus accessible
label/tooltip, becomes disabled in `stopping`, and disappears only after the
terminal state is durably projected. No modal confirmation is inserted: the
explicitly labelled control is itself the force-stop action.

Force stop cancels the active model transport and controllable owned processes,
starts no further tool or model work, persists partial output and per-operation
terminal/unknown state, and leaves queued or staged user input governed by their
own contracts. Failure to cancel an operation is shown as a partial stop with the
remaining operation identity, never as successful termination.

## Acceptance

- pausing during a model request lets transport finish, persists its response and
  performs zero parsing or tool calls until resume;
- restart at that boundary produces the same parsed result and call order as an
  uninterrupted control run;
- pausing a mixed parallel/serial multi-call batch drains only already-started
  calls and starts zero later calls;
- killing an in-flight process is possible but never caused by pause;
- restart changes unresolved running attempts to `unknown-after-restart`, and a
  non-idempotent attempt is never automatically repeated;
- restart attachment preserves the original task/run identity, parses a persisted
  response without another request, and dispatches an interrupted in-flight model
  request exactly once;
- a real Task-registry reload moves the attachable running Task to
  `needs-attention`; validated attachment returns the same Task to `running`, while
  failed attachment leaves it recoverable and starts no request or effect;
- a restarted multi-tool batch retains completed results in order and executes
  only its planned remainder; unresolved effects make attachment unavailable;
- execution context, capability snapshot, progress breaker, failure breaker and
  file read set survive session JSON roundtrip, while digest tampering and
  provider/model/profile drift are rejected before execution;
- hold always lands before the next model request, blocks queue draining and accepts
  exactly the three defined exits;
- append from hold is admitted once, resumes once and preserves message identity;
- Goal pause and run pause cannot mutate each other's state;
- repeated control commands are idempotent and auditable;
- retained intervention data obeys configured size and age quotas;
- deterministic replay covers every phase boundary, restart boundary and command
  race before a focused live-model acceptance run;
- the force-stop button, `/stop` and the interactive command produce the same
  operation/event identity, prevent all later work and expose partial cancellation;
- 1,000 Run-provider refreshes neither move point nor make the force-stop control
  unavailable while the run remains nonterminal.


## Ordered Asynchronous Write Successor

Spec 059 (`0059-ordered-asynchronous-session-persistence.md`) defines the accepted
replacement write owner, commit acknowledgement and full-result descriptor
contract. Production activation is pending and must jointly replace all writers,
event/continuation ordering, restart and viewer/export/retention surfaces. This
Spec's implemented status describes the current runtime, not completed Spec 059
acceptance. No timer-based fire-and-forget persistence, guessed inline/reference
formats, integrity bypass or deletion of useful pending work is authorized.

## Controls During Owned Publication

A live control arriving during an owned publication verification is a bounded
runtime intent, not a durable acceptance and not a second writer. Pause/hold/resume
return `pending-publication` while awaiting admission; their committed continuation
remains the only acceptance notification. Consecutive duplicate pending requests for the same
Run operation return nil; an intervening opposite operation is not coalesced. The intent captures the exact registered store, Session
and Run identity and inherits the current verification's deadline and refusal.
At most64 intents may attach to one publication; overflow refuses explicitly.
No polling timer, restarted deadline or model request is introduced.

After exact ACK, verification and live adoption, pending controls are admitted in
arrival order *before* the predecessor's ordinary continuation. Each control uses
the then-current owned preparation head and ordinary revision/CAS rules. Normal
safe-boundary logic waits for these new control records before model/tool effects.
Admission failure closes the dependent continuation; publication refusal/close
settles pending intents as storage failures exactly once. Cancelled/obsolete intents
are inert. Neither an intent nor a physical ACK is published control acceptance.

Force-stop immediately fences the runtime as closing and cancels its owned work
once. It then admits stopping, per-call cancellation and the terminal record through
the ordered storage chain. A busy verification defers this durable work; it does
not turn a legitimate wait into a terminal error. Runtime completion and stopped
notifications remain gated by the terminal record's successful publication. A failed
publication reports error/unknown storage outcome instead of claiming stopped.
Terminal persistence from other finish paths follows the same deferred boundary.
Late transport/tool callbacks cannot replace closing or stopped with another state.

Completed model results use this owned boundary before producing usage metadata
or response checkpoints. A busy publication is a wait, not a transport error.
The callback captures a detached complete payload and the original request and
step identities once. After publication, admission rechecks those identities and
the Run's open state, then uses the current owned predecessor to seal the ordinary
usage/response candidates. No already-sealed candidate is rebuilt. Until their
normal publication succeeds, no response parsing or tool effect is admitted.
Refusal, owner closure, changed identity or terminal fencing closes the held
continuation; late callbacks are inert. Waiting does not issue another model
request, poll, restart a deadline or grant uncommitted Session effect authority.

These intents are transient closures and never enter the journal, restart context
or provider request. Cold restoration still relies exclusively on committed Run,
Task, source receipts and revisions. No automatic restart or replay follows a
refused/unknown control publication.
