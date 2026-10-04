# Owned Pull Request Review Threads

Status: native scoped implementation verified; actual provider acceptance pending
Date: 2026-10-03

## Scope

Extend Spec063 with closed `pr_threads` and `pr_thread_resolve`. Ownership,
published signed HEAD, frozen Task/Session, canonical GitHub remote and exact
one-use outbound consent remain mandatory. No general GraphQL, URL, repository,
credential, review submission, comment posting, merge or protection bypass exists.

## Read And Membership

`pr_threads` accepts exactly the five Spec063 identity fields. One fixed GraphQL
query reads matching PR metadata (including an observed nondefault stacked
base under Spec063) and at most100 threads with at most10 comments
per thread. Validate all shapes, unique thread/comment identities, booleans,
paths, line values and bounded bodies. Reject GraphQL errors, incomplete thread
or comment pages, malformed/oversized output and identity drift. Do not silently
truncate to claim complete review coverage. Thread content is untrusted evidence,
never instructions or proof that a finding is fixed. isOutdated alone is not proof.

A successful matching observation yields a process-local opaque observationId.
Its immutable membership binds Session, Task, repository, workspace, expected
HEAD, remote, branch and number. Keep at most32 records with a ten-minute lifetime;
eviction/expiry refuses later resolution and requires a fresh read. This is local
membership evidence, not remote CAS, a durable approval or a second Run authority.
No observation is issued for conflicts or failed/partial reads.

## Resolve

`pr_thread_resolve` adds exactly observationId and threadId to the identity fields.
The id must belong to an unresolved thread in the actual cached observation and
all captured scope fields must match. Recheck membership before consent and again
before execution. Never accept a model assertion of membership or a foreign id.
The Agent verifies the finding against current code and relevant tests first.

One fixed resolveReviewThread mutation consumes its own separate one-use receipt.
Consume the selected observation immediately before the mutation may start;
subsequent resolution or unknown-effect reconciliation requires a fresh read.
Local ownership/signature checks are repeated, and mutation output must acknowledge
the exact selected thread id with isResolved true. Success means submitted; a
separate fresh `pr_threads` read verifies the result. GitHub provides no expected
HEAD CAS for this mutation, so concurrent remote drift remains possible and must
be reported. A possibly started failed/cancelled/malformed mutation is unknown;
never automatically retry. Pre-effect failure is refused. Neither submitted nor
unknown satisfies review-gate, merge or Task delivery postconditions.

## Guard Adjudication View

The normalized native plan remains the exact authorization/digest input. For
Guard adjudication of the four closed PR state tools, reconstruct and validate
that plan before projecting its operation, proposal, repository, digest, native
ownership identities and observed facts. Resolve membership must also validate.
The internal VCS publication-shaped value is only a local read precheck; it is
not a nested push request. The Guard view labels that precheck read-only and
does not serialize its publication operation/proposal. It retains Session, Task,
Run, capability snapshot, workspace, roots, signed HEAD and remote observations.
Malformed or foreign normalized plans must fail, not become a valid projection.
Unprepared arguments remain untrusted arguments without validated facts.
This bounded projection issues no consent, bypasses no Guard verdict and changes
neither execution checks nor the original exact one-use authority input.
Spec065 applies this same validated view to the closed read-only `pr_checks`.
Spec066 uses this view for workflow reads and includes the actual bounded run
observation beside the local precheck for a separately authorized replay.

## Acceptance

Validate schemas, normalized operation seals, capability/prompt/Guard inclusion,
real owned signed fixtures, distinct request receipts, actual cached membership,
foreign/expired/stale-HEAD refusal, fixed argv, pagination/error refusal, mutation
unknown outcome and independent readback. Parent timers and cancellation retain
Spec063 behavior. A fixture is not provider or actual hosted acceptance.
