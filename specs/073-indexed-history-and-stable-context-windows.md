# Indexed History And Stable Context Windows

Status: planned; construction contract, not active runtime behavior
Date: 2026-10-06

## Scope and existing behavior

This defines the next replacement for history duplication in executable Run
checkpoints and transient per-request trimming. It does not activate a second
history store alongside the current Session writer. Specs059/068 retain ownership,
ACK, source verification, unknown-write reconciliation and restoration authority
until a complete cutover implements this contract. Spec051 retains durable
summary anchors and a recent tail. Native Session Agent preparation now waits
for summary publication and captures the retained user anchor so new input does
not drop it from the prefix. Explicit manual/no-Session views can still use a
transient bounded window. These delivered pieces do not establish the complete
manifest-bound stable epoch contract below. Executable message sequences already
reference canonical messages; not every remaining checkpoint is a full transcript.

Nested state-delta reuse already reduces repeated physical writes. It neither
makes full-view copying bounded nor guarantees message bodies appear only once
across transcript and executable checkpoints. Those remain construction work.

## One immutable history authority

Finalized user, assistant and tool messages have immutable record IDs, sequence,
role, turn/exchange identity, content and provenance. Each finalized payload is
appended once. Same-ID/same-digest redelivery is deduplicated by the writer; a
same-ID/different-payload attempt refuses. Edits create a new linked record rather
than silently changing history. Streaming fragments are transient assembly, or
explicit opt-in diagnostic events, never repeated full canonical messages.

The owning Session history directory contains ordered segments and a committed
manifest. Initial construction targets at most1000 records or64MiB per segment,
whichever comes first, with the existing bounded individual-record limit. A
single large output cannot escape the byte limit through a count-only policy;
owned output artifacts may be referenced, not repeatedly copied into checkpoints.
Closed segments are immutable. The manifest identifies exact sequence ranges,
digests and committed head. Rollovers and manifest publication share one ordered
owner and commit acknowledgement; a process exit is not a commit. Uncertain
rollovers are reconciled before further effects, never replayed speculatively.

Run/Task checkpoints retain message IDs, summary IDs, window anchors and outcome
references instead of embedding historical payloads. The same stable manifest
must resolve them during cold restoration before executable authority is granted.
Missing, foreign, changed or ambiguous references refuse. All forensic evidence
is retained. Old data is never guessed, migrated or deleted by this feature.

## Stable append-only request epochs

A window epoch captures the fixed prepared instruction/tool prefix, summary
record, history manifest identity, covered-through anchor and the first retained
whole exchange. Within that epoch, normal requests append newly finalized
messages to the same ordered prefix. They do not move the start, regenerate the
summary, renumber historical messages or inject changing timestamp/status text
ahead of history. New user input alone never causes a slide.

Only approaching the validated model input budget, explicit manual compaction,
or a real instruction/model/tool capability change can end an epoch. A changed
capability requires explicit new request provenance, not stale schema reuse in
the name of cache efficiency. A boundary can invalidate the cache once; the new
epoch then accumulates messages until its next boundary.

Selection uses the actual provider/model window, output reserve, fixed tools and
instructions, receipt-calibrated token estimates and a final wire budget check.
Record count is a retention cap, not a token budget. Trigger and post-slide
targets have hysteresis: the new summary plus retained tail must leave meaningful
working capacity. Initial construction uses the existing75% trigger and targets
no more than50% of usable input after a slide, subject to mandatory content. The
numbers are configuration, not claims of optimality for every provider.

The current exact user request and latest complete assistant/tool exchange are
mandatory. Optional recent exchanges have both count and token caps. Parallel
tool calls and every matching reply are indivisible; never drop one reply or
truncate a protocol member to fit. A very large optional exchange is indexed
instead of included. Mandatory content that cannot fit refuses explicitly and
requires a bounded artifact/reference path; it is not silently summarized away.

Summaries cover the older prefix exclusively; retained recent exchanges follow
chronologically and are not repeatedly summarized. A local deterministic digest
states its fidelity and exact covered range. It preserves structured goal,
constraints, decisions, outcomes and pending work when those records exist; it
does not invent semantic understanding from snippets. Optional model summaries
have explicit purpose, budget, actual usage and cancellation, never a Guard or
hidden second judge. Failure retains the acknowledged local digest, without a
retry loop. Publishing a summary and new epoch is one ordered acknowledged
transition; later effects await that transition.

## Recall without loading all history

Every epoch has one stable bounded archive locator: owning Session ID, manifest
identity, record range, summary coverage and named search/read capabilities.
The model is told omitted history exists and how to retrieve it; it is not told
the summary is lossless. The locator stays unchanged within the epoch.

Native history search/read accept structured JSON, captured owner and bounded
range/query/limit. They return record IDs, roles, provenance, small snippets and
continuation cursors. Read hydrates only selected records under a byte/token cap.
Workers perform segment I/O and index work asynchronously, with cancellation,
timeouts and backpressure; the UI never scans or decodes the full archive.
Indexes are derived and rebuildable, never a second history authority. Search
cannot grant cross-Session or filesystem scope. Recalled tool/data content keeps
its lower authority; historical text cannot become a new system instruction.

## Logs and cost

Runtime logs record event ID, Run/Task/Step, window epoch, selected record IDs,
summary/manifest references, tool outcome and token receipt IDs. They do not
repeat the full request, history or execution context at each checkpoint.
Opt-in request diagnostics must be separately bounded and labeled. Provider usage
is grouped by purpose and actual key suffix/digest; cache read remains a subset
of input. Compaction, productive work and review costs stay distinguishable.

## Construction and proof

1. Keep the delivered nested journal fix; profile remaining producer copies.
2. Implement immutable segmented history and owned bounded recall, with original
   message/run restoration parity and rollover/unknown-ACK/cancellation tests.
3. Replace checkpoint payload copies with owned history references and hydrate
   them in the sole cold reader. No effect may run on an unresolved reference.
4. Activate stable request epochs through canonical UI/CLI/Agent preparation;
   retire per-request transient sliding rather than retaining parallel policies.

Required evidence: repeated ordinary append preserves byte-identical prepared
prefixes; one threshold crossing creates exactly one epoch; many later appends
do not slide; oversized optional history is omitted with recall, tool exchanges
remain complete, newest instructions survive, post-slide budget has headroom,
and cold restore yields the original ordered history. Tampered indexes, duplicate
IDs, rollover failure, lost ACK, source drift and cancelled late callbacks refuse
without effects. Native timer responsiveness and GUI rendering latency are
separate measured gates. Provider cache receipts, not prefix identity alone,
prove real cache hits. Local fixtures alone do not prove programming productivity.
