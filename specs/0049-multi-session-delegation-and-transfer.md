# Multi-Session Delegation And Transfer

Status: accepted design; implementation deferred until P1 acceptance
Date: 2026-09-07
Priority: P3
Depends on: Specs 016, 021, 027, 033, 034, 039, 043 and 045

## Goal

Let independently owned sessions discover and communicate under policy, delegate
bounded work to child sessions, return structured results, and transfer or split
unfinished work across Agent tools and machines without merging transcripts,
duplicating authority or losing the exact continuation point.

This Spec composes existing owners. It does not create another session, message,
Goal, plan, task, context, workspace or evidence store, and it does not authorize
implementation before P1 conversation-driven coding readiness is accepted.

The already implemented in-process native adapter is governed by Spec016,
including immediate Task admission, explicit asynchronous await and durable
summary outcomes. That local adapter does not implement the deferred cross-tool
transfer and unrelated-session discovery protocol defined here.

## Existing Building Blocks

- Spec 027 owns guarded discovery, pair channels, relations, roles and recall;
- Spec 033 owns runtime placement, fencing, headless execution and remote transport;
- Spec 034 owns dynamic collaborative groups, channels and assignments;
- Spec 045 owns message relations, session lineage and explicit merge/split views;
- Goal, work plan/TODO, runtime task, context and workspace owners remain unchanged.

The missing composition is a single delegation and transfer contract spanning
these owners, especially when the current Agent tool fails or exhausts budget.

## Discovery And Communication

Every Agent receives a bounded capability projection stating that it is governed
by the application and may request session discovery. Discovery returns metadata
only, requires the Spec 027 guard for unrelated sessions, and grants neither
content access nor permission to send.

Authorized sessions exchange typed messages through pair or group channels.
Delivery is durable, idempotent and ordered per channel. A received message is
data until the recipient explicitly admits it; it cannot become an instruction,
change a Goal or start a tool merely by arriving.

## Child-Session Delegation

Any configured Agent tool may request `session-delegate` through the same public
operation. The caller names the parent session, source input, Goal revision,
work-plan item, task objective, completion contract, allowed resources, context
selection, budget, preferred capabilities and result channel. The operation is
tool-neutral: authorization and schema validation, not vendor-specific code,
decide whether a child may be created.

The child is a normal session with a stable identity and explicit parent relation.
It receives selected context-fragment IDs/revisions and bounded source references,
never a hidden concatenation of the parent transcript. It returns a typed result,
evidence references, changed-resource manifest, unresolved work and its recoverable
session identity through the declared channel.

## Continuation Capsule

Every delegated or transferable task can materialize an immutable continuation
capsule containing:

- source session, Agent tool/runtime, Goal, plan item and task revisions;
- admitted user-input IDs and selected context/snapshot references;
- observed and changed resource identities, checkpoint and workspace state;
- completed tool operations, verification evidence and known failed attempts;
- remaining work, blockers, uncertainty and the exact safe continuation boundary;
- budget consumed/remaining, stop reason, capability requirements and digest.

The capsule references large or sensitive bodies through authorized content IDs.
It is not a new context store and cannot grant more authority than the source task.

On model failure, tool failure, unavailable capability, context exhaustion, token
budget exhaustion or runtime loss, the current attempt first records a truthful
terminal or paused state and closes ambiguous effects. A user or governed scheduler
may then bind the capsule to another compatible Agent tool, child session or runtime.
The successor starts a new attempt from the recorded boundary; it never pretends
to be the failed attempt or blindly repeats an unknown non-idempotent effect.

## Relationship-Based Authorization

Relationship policy narrows discovery friction but never grants transitive access:

| Relation | Default metadata | Default content | Default mutation |
|---|---|---|---|
| parent to child | delegation and status | selected capsule/result references | cancel delegated task, accept/reject result |
| child to parent | parent/result-channel identity | delegated context and return contract | return result or request clarification |
| siblings | relation and bounded availability | none until channel authorization | message/propose only through an authorized channel |
| unrelated | none beyond guard-approved catalog fields | separately authorized bounded read | separately authorized send/delegate/transfer |

No relation grants arbitrary transcript, file, process, network, approval or secret
access. Every discovery, read, send, delegate, transfer and result-admission action
has its own capability decision and audit event.

## Context And Task Transfer

Context migration transfers a versioned selection manifest plus references, not a
flattened prompt or complete transcript. The receiver rebuilds through Spec 021,
records omitted/unavailable fragments and cannot activate until required digests
and authority are verified.

Task transfer is a fenced ownership transition. The source reaches a persisted
safe boundary, releases mutation ownership and records a continuation capsule;
only then may the destination admit a successor attempt. Exactly one attempt owns
each mutating resource at a time.

Task split creates distinct child tasks with explicit scopes, dependencies,
acceptance and merge policy. Shared read access is explicit; overlapping mutation
sets are rejected or serialized. Parent completion aggregates accepted child
evidence and unresolved work rather than trusting a child completion statement.

Local and cross-machine operations use identical semantics. The message network
transports discovery requests, channel messages, capsule/content references,
transfer proposals, acknowledgements and results; Spec 033 lease fencing remains
the execution authority. Disconnect leaves an observable pending/unknown state and
never creates a second owner.

## Public Operations

- `session-discover`, guarded and paginated;
- `session-channel-send`, `session-channel-read` and `session-channel-ack`;
- `session-delegate`, `session-delegation-inspect` and `session-result-return`;
- `session-continuation-capsule-create` and bounded inspect;
- `session-task-transfer-propose`, accept, reject, cancel and reconcile;
- `session-task-split`, inspect children and aggregate accepted results.

All mutations take an expected revision or idempotency key and emit bounded events.
Agent-facing tools and native UI commands invoke these same operations.

## Implementation Sequence

1. Freeze delegation, capsule, transfer and split schemas plus relation policy.
2. Implement deterministic local parent/child delegation over Spec 027 channels.
3. Add failure/budget-exhaustion capsule creation and successor-attempt handoff.
4. Add fenced local task transfer and resource-disjoint task splitting.
5. Compose group assignment/result aggregation without copying member state.
6. Carry the same protocol over Spec 033 authenticated remote transport.
7. Run privacy, authority, retry, partition, failure and long-context evaluations.

## Acceptance

- three local sessions exchange messages and return one delegated result without
  transcript merging or duplicate admission;
- unrelated discovery, content read and send are denied independently and reveal
  no hidden metadata or bytes;
- parent, child and sibling policies expose only their declared relation scopes;
- model failure and token-budget exhaustion each produce one complete continuation
  capsule that a different configured Agent tool resumes without lost requirements;
- an unknown non-idempotent operation is never replayed during handoff;
- one task transfer has exactly one mutation owner before, during and after commit;
- a three-way task split rejects overlapping write scopes and aggregates only
  evidence-backed accepted child results;
- the same transfer survives remote disconnect/reconnect with idempotent channel
  delivery and lease fencing;
- context migration reports missing or stale fragments and never widens authority;
- canonical and dedicated deterministic suites pass with zero unexpected results.

## Deferred Work

- implementing this design before P1 acceptance;
- automatic organization-wide discovery or unsolicited delegation;
- unrestricted transcript federation;
- automatic transfer of ambiguous live processes or non-idempotent effects;
- treating a transport connection or shared project path as authorization.
