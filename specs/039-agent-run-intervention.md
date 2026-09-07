# Agent Run Intervention

Status: planned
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

## State Contract

A run has exactly one intervention state:

```text
running | pause-pending | paused | hold-pending | held | stopping | stopped
```

`pause-pending` and `hold-pending` mean that an atomic operation is already in
flight and may finish, but the scheduler may not start work beyond the requested
boundary. `paused` and `held` are durable, restart-equivalent states. `stopping`
is destructive control of the run rather than a resumable boundary.

Every transition is compare-and-swap against run id and revision. Duplicate
commands are idempotent and every accepted or refused transition emits one
bounded session event.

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

`chat-run-intervention` stores run/session/turn/task/Goal/plan ids, state and
revision, request time, requested operation, reached phase and boundary, response
or effect-plan references, tool-batch identity, per-call status, next action and
restart classification.

Normalized responses and bounded tool-result summaries remain in the session wire.
Full process output belongs to execution/task artifacts and is referenced by id.
Raw diagnostic chunks are opt-in, size-bounded and subject to session retention and
quota. Pause never creates an unbounded second transcript.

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
- hold always lands before the next model request, blocks queue draining and accepts
  exactly the three defined exits;
- append from hold is admitted once, resumes once and preserves message identity;
- Goal pause and run pause cannot mutate each other's state;
- repeated control commands are idempotent and auditable;
- retained intervention data obeys configured size and age quotas;
- deterministic replay covers every phase boundary, restart boundary and command
  race before a focused live-model acceptance run.
- the force-stop button, `/stop` and the interactive command produce the same
  operation/event identity, prevent all later work and expose partial cancellation;
- 1,000 Run-provider refreshes neither move point nor make the force-stop control
  unavailable while the run remains nonterminal.
