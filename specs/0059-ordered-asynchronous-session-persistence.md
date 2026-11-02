# 059: Ordered Asynchronous Session Persistence

Status: accepted design; detached storage engine verified; production activation pending

## Scope And Activation

Spec068 replaces the closed job inventory and full journal-read/transfer contract.
Its sole owned read-journal operation governs restoration and all read consumers;
summary-only read behavior is not the replacement production design. The remaining
write, retirement, exact serialized CAS and effect contracts below stay binding.

### Owned Byte Preparation Reservations

A journal submission may reserve its existing store queue/revision/handle before
producing bytes. Its call-time SEALED and INTENT are detached before returning;
the store invokes the registered internal preparation with only those owned values
and a once-only byte completion. This is preparation data, never publication or
effect authority. Ready submissions use the same dispatcher and cannot cross an
unfinished reservation. Preparation completes under an explicit positive deadline
at most120seconds, checked again after cleanup/digest computation even if its timer
has not run. Queue membership and current owner are rechecked at that boundary.
Cleanup is registered before inline completion and runs once before dispatch.
Invalid bytes, changed staged revision, cleanup error, deadline, cancellation or
owner closure settle the undispatched reservation and dependent suffix without
writing or effect replay. Late callbacks cannot revive a closed reservation.
Cancelled active writes and physical ACK/publication retain their existing rules.

This lifecycle does not make a synchronous factory or caller snapshot bounded.
Callers must still implement bounded projection/encoding and preserve complete
call-time snapshots and queued derivation. No model caller activation or latency
acceptance follows from reservation tests alone. Existing source-format and exact
sealed/publication checks remain binding; no alternate encoder or writer is added.

### Changed Model Preparation Integration

Changed model prepare/request/activate reserve the same store transaction before
whole-history encoding. Call-time candidate Session, complete logical view, baseline
view and queued predecessor view are detached without JSON encoding. A provisional
seal has complete identity/revision/records but no digest or effect authority.
Under the preparation owner, privately immutable candidate/predecessor-plus-delta
streams must match exactly before writer dispatch. Consumed private predecessor
records are released from the completed seal; independent actual predecessor
verification after ACK is retained. Private baseline and payload
encoding use bounded pull cursors and once-only owned timers; chunk lists are joined
once, not repeatedly concatenated. Final payload digest and sealed/live publication
checkers are constructed before byte completion reaches the store. Failure/cancel
closes only this operation and dependent reservations, without writer dispatch.

This replaces only changed-model synchronous preflight encoding/refusal: the
reservation may exist while byte validation is pending, but a writer job may not.
Ordinary immediate seal callers keep their validation contract. Complete queued
Session/view snapshots remain available to later choices; no-op returns nil without
history work. Source changes after return are excluded from submitted bytes and
still cause exact live publication refusal. Actual committed predecessor verification
remains independent after ACK. Private immutable comparison composition can feed
owned pull cursors; mutable caller records or synchronous borrowed projections cannot.
Call-time copying/projection, final chunk joining, hashing and observer copies remain
synchronous primitives requiring measured latency acceptance. No hard2ms/GUI or
whole-product acceptance follows from this integration alone.

### Live Serialized Publication Comparison

Private JSONL encoding uses the same exact bounded token projection as comparison.
Its pull cursor exposes at most one UTF8 fragment of at most6144bytes, stops while
that fragment is unconsumed, and resumes only after the owning consumer takes it.
Short JSON tokens coalesce within one existing node/time slice. Accumulated
output never exceeds6144bytes; a token that would overflow the batch is deferred
until its predecessor is consumed. Slices flush partial batches before yielding.
Byte order, newline completion and exact comparisons are independent of these
fragment boundaries. Error/cancel discards both buffered output and owned work.
Pull encoders coalesce output until the6144byte bound, the current node/time
slice ends, or the record stream completes. Scalar input substrings remain bounded
at1024characters; output batching does not enlarge that primitive or authorize
another slice before the consumer drains the outstanding fragment.
It neither assembles a whole-history string nor writes files or authorizes a job.
Inputs are privately captured and immutable. Quota/error/cancel discards cursor
references and unconsumed output; completion means all fragments were consumed,
not a storage ACK. Consumer scheduling, deadline, owned transport and publication
remain separate contracts. Comparator timers cannot drive an undrained encoder.
These primitives alone do not replace synchronous producer/publication encoding.
Two privately owned record streams may be compared fragment by fragment with
independent fragment boundaries. Both must finish, including JSONL newlines;
a matching prefix alone is insufficient. The comparison retains at most one
fragment per side and releases both cursors on conflict, refusal or cancellation.
Its equality result still requires source-stability and owner/publication checks.

Sealed records and predecessor views may use the same bounded private graph
capture without Session-field exclusions or implicit normalization. The owning
caller retains and rechecks its current authoritative roots, including replaced
roots, structural edits, in-place strings and formerly empty objects. Captured
snapshots remain independent of both sources. Stream equality is insufficient
when either source changed during capture or comparison. Capture refusal and
cancellation drop private references; capture or equality never grants adoption
or restores historical authorization. The final structural recheck remains
synchronous and requires separate workload latency acceptance.

Model-state publication joins the owned publication-check gate: after physical
ACK, capture the live persistent graph in bounded slices, project private records
and compare their exact UTF8 JSONL bytes against the preparation baseline. Before
reporting verified, atomically recheck the live graph against that capture and
the timestamp formatting environment to refuse drift during sliced comparison.
Only the store may then adopt and
release continuation. Cancellation/timeout closes the verifier's own timer and
private cursors; it grants no replay authority over the already committed write.
This replaces the model adoption callback's full synchronous JSON encoding.
The independent sealed-candidate validation joins the same owned gate below.
The final structural/string-cohort
recheck is synchronous and requires measured latency acceptance; preparation and
observer copying remain separate unaccepted costs. No GUI activation is implied.

### Sealed Candidate Publication Verification

Retained physical acknowledgements remain FIFO across the gap between a
publication completing and its scheduled drain callback. New arrivals join that
queue until its owned drain takes them; they cannot bypass a retained predecessor.
Duplicate arrivals do not reorder or duplicate publication. Frozen/closing stores
preserve known physical outcomes while keeping effects closed. A genuine unretained
predecessor overtake or mismatched digest still freezes storage, and its originating
reason is retained on the failed handle for diagnostics.

Every Session sealed commit joins the store-owned asynchronous publication gate.
Its private submission bytes must match the sealed digest before submission;
an independently retained digest also detects changes before post-ACK capture.
After physical ACK, bounded capture freezes the entire seal without exclusions
and the authoritative committed predecessor when append composition requires it.
Compare private JSONL against exact submission bytes, then compare the complete
sealed view with the complete predecessor-plus-delta view as two byte streams.
Up to512 primitive steps share a soft2ms owner slice, including capture,
comparison and fragment ranges; each encoder retains one fragment of backpressure.
A slow step ends the slice; allocation/GC can overrun
the soft budget and requires native measurement.

The optional caller live check follows sealed comparison under the same deadline.
Both cleanups must be registered before inline completion reaches the store;
all registered cleanups run even if one fails, with publication refused. The final
publish callback takes an independent verified snapshot once and synchronously
rechecks both current source roots after cleanup, before adoption or observers.
It does not regenerate whole JSON. Cleanup revokes cursors and verification timers;
the private final-check handoff expires on the next event-loop turn if the store
does not consume it synchronously, including caller refusal or owner revocation.
Expiration-scheduling failure drops the handoff and refuses publication.
Message append, metadata update and summary mutations join the same optional
live persistent-graph checker as model selection. Their adoption callbacks only
install confirmed fields, after exact private JSONL comparison and final capture/
format-environment checks. No callback regenerates complete live history JSON.
Queued successors retain the exact owned predecessor baseline; late history drift
refuses publication and downstream continuation even when disk commit succeeded.
Observed Session copies remain detached from committed authority. Preparation,
observer copying and remaining producer/caller checks are separate costs and cannot
be inferred nonblocking from this sealed-publisher change. No GUI activation or
production acceptance follows from native component gates.

This is the replacement write design for Specs 009/039: Session mutations use
one ordered asynchronous writer, and executable contexts retain full result
references instead of repeated inline strings. Request admission, messages,
intervention transitions, normalized responses, naming, model state, compaction
and explicit save must all join the same Session write order.

Naming joins this order: the name and naming ownership publish atomically after
ACK. An automatic title request persists a unique attempt marker before model
dispatch; a queued manual name supersedes that marker. Duplicate or obsolete
responses cannot publish a title, and UI naming callbacks run only after ACK.
A refused marker never dispatches a model request. Title generation remains
bounded and separately attributed as `session-title` work.

Explicit root/work-directory switches commit their metadata before presentation
or shell-state changes. Working-directory ACK precedes directory-stack departure,
push/pop consumption and success output; refusal retains all of them. Pending
directory changes do not authorize shell execution using an ambiguous directory.
Session creation's detached topology and historical cold producers remain separate
closure obligations, not an excuse to mutate a live directory before ACK.

Ordinary metadata and name candidates reserve detached logical records, then use
the existing bounded preparation reservation for predecessor comparison, baseline
encoding and payload encoding. They must not synchronously encode the entire
Session at admission. Live-source CAS still compares the original frozen baseline
before publication. Snapshot copying and final graph checks remain separate costs;
this encoding change alone does not prove bounded full-graph admission latency.

Tool-target painting stages recent/preferred targets and code focus atomically
from the owned preparation head. It must never mutate the live Session while a
candidate verifies. Publication waiting uses settlement events; buffer/Session,
root/id and a monotonically increasing paint generation fence deferred updates.
Identical input or identical prepared fields do not create a second write.

Explicit save confirms the latest owned preparation head by a state append; it
must not rewrite history from an older live Session while messages are queued.
Explicit clear reserves a full replacement from that same head. Messages, leaf
and compaction summaries reset only after confirmed publication; refusal preserves
live history and its UI. The existing user's clear confirmation remains separate
from write ACK. Identity, configuration and Task/Run metadata stay auditable.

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

## UI User-Turn Commit Chain

An admitted user turn keeps its captured Input/Requirement identities and model
route across asynchronous callbacks. UI owns one transient pending-turn identity
while model activation and canonical transcript append commit. This pending turn
counts as occupied ingress; later messages queue as independent future work,
since no executing Run exists to incorporate into yet. It is not another durable
Run state machine. Only the matching original Session/buffer may release request
preparation after both confirmations. A revoked pending identity, closed/switched
buffer or storage publication failure dispatches no transport. Cancellation closes
that UI dispatch gate without claiming that pending disk writes were cancelled.
An ingress observation in a different Session revokes the old transient identity.
A model no-op against queued state joins the exact predecessor handle; only a
successful publication with a matching live active target releases its dependent
caller. Staged state or a disk-only commit never grants dispatch authority.
The independent Input/Requirement ledgers retain their separate authoritative
contracts and still require an asynchronous I/O design; Session state is not a
duplicate replacement for those ledgers. A staged send clears only its captured
stage identities through a metadata transaction after transcript ACK, retaining
later drafts from the exact owned predecessor. Request preparation remains fenced
until stage-clear ACK; cancellation fences dispatch while owned writes may settle.
Successor Run UI ingress uses that same original-Session transient fence. It
captures messages, source Input identities, one source Run, one reserved successor
Run identity and the selected model route. Admission metadata commits first,
then ordered canonical transcript messages, then model activation/publication (or
an exact predecessor join for a no-op). Only successful confirmation of every
stage may settle Input/Requirement outcomes and start request preparation.
The Input/Requirement ledgers retain their independent contracts and synchronous
I/O limitation stated above; this Session chain does not replace those ledgers.

An identical pending successor invocation is idempotent; changed messages or a
different batch cannot replace the frozen ingress. Cancellation, Session switch
and buffer closure revoke dispatch even if owned writes later commit. Refusal or
unknown publication starts no Run and preserves durable recovery evidence; a
request-start failure is reported and never silently retried. A canonical
transcript no-op still joins pending model/predecessor publication before dispatch.
The reserved admission is cleared only through an owned metadata transaction,
derived from the current owned head and matched by successor Run identity; cleanup
cannot remove a newer queued admission or publish a live removal before ACK.
Other stage mutation producers and successor consumers still require coordinated
integration and acceptance; these scoped native gates do not prove GUI readiness.

## Immutable Journal Header

The replacement header schema is exactly type, id and createdAt. Session name,
active provider and active model belong exclusively to mutable state records.
Appending a name or model transaction must not regenerate a different header
or require rewriting existing transcript bytes. Both parent and native worker
use the same strict schema; mutable header fields from the prior design refuse.
Existing journals remain preserved evidence and are never rewritten or silently
migrated. This replaces the header shape used by the prior Specs009/039 storage
implementation only inside the coordinated Spec059 activation.

## Model Selection Publication

Model prepare, request and activate return an owned storage handle, or nil for
an unchanged candidate. Their optional committed continuation receives the
prepared target, new pending operation, or consumed operation respectively.
Preparation runs against the writer's detached predecessor, so queued choices
cannot overwrite one another by consulting stale live metadata. Active provider,
active model and prepared/pending metadata publish atomically after ACK with a
live-view comparison. No candidate changes a running transport or authorizes a
request before confirmation. Late activation only consumes its matching operation;
a newer prepared choice and pending identity survive. UI scheduling, cancellation
of superseded switches, status and send dispatch must use confirmed continuation
state. Storage failure invokes no committed callback and starts no model request.
Model no-op detection operates only on a detached bounded projection of active
provider/model and prepared/pending selection state from the exact owned head.
This temporary projection is preparation data, never a durable Session or effect
authority. An unchanged operation must not clone, serialize or encode transcript
history. A changed selection is applied to a detached complete candidate and
retains the existing full-view composition and live publication checks. This
optimization does not establish bounded changed-transaction cost or asynchronous
restore. A no-change return grants no new authority; callers may proceed only
from the already committed matching state. Reader/request consumers are part of the same
coordinated activation, not a compatibility fallback.

## One Write Owner And Committed Authority

One registered writer owns each canonical Session journal path. Its identity
includes the Session, runtime instance and an opaque unique ownership token. Only
the controller derives targets from that registered Session root. Neither model
arguments nor worker acknowledgements may select a filesystem path.

A mutation computes a detached candidate against the last committed revision.
The writer queues immutable jobs in order. A pending candidate is not published
as committed Session/Task/Run state and cannot authorize an effect. Later jobs
may be prepared against an explicitly owned candidate chain, but cannot overtake
its predecessor. Preparation uses the last queued journal candidate of the same registered,
unfrozen owner when one exists. Its Session identity and exact chain revision
must agree. The next mutation clones that sealed Session and extends its sealed
view; it does not reread the old live Session to reconstruct a predecessor.
Publication still checks the actual committed predecessor after the writer ACK.
The queued view remains preparation input only and never effect authority.

Comparison-only composition may borrow already owned record bodies for one
synchronous serialization boundary, constructing a fresh outer view/list spine
without mutating either input. Borrowed records must not escape into committed
state, observers or asynchronous cursors. Appended records are assembled once,
not by repeatedly copying the historical list. Publication still installs
independently detached committed/observer data; borrowing grants no authority.

Candidate and publication composition compare exact serialized view bytes, not
Lisp object identity. Detached JSON objects retain their object type; copying
a hash table must not cause a byte-identical executable context to be refused.

Queue backpressure is explicit; never silently drop a message,
transition or normalized response. A queue is not an approval or second run state.

Successful commit publishes the candidate, then its existing lifecycle event,
then its eligible continuation exactly once. Observer requests are applied
against the now committed revision. In particular an observer pause must still
be materialized at the same safe boundary before tool/model continuation. Hold
remains armed until the before-model-request boundary; stop cannot be undone by
a late writer callback. Staged input remains editable until canonical admission.

## Ordered Publication Verification

A storage candidate may declare one owned asynchronous `publication-check` after
its exact disk acknowledgement and before live adoption/observer publication.
The verifier receives the immutable acknowledgement, detached handle and one
completion function; it reports exactly `verified` or `refused`. Its return is
not permission. A verifier that owns timers or workers returns one cleanup
function; completion, timeout and cancellation run it once. Inline completion
cannot publish before cleanup registration. Stateless checks may return nil.
The handle remains unsettled while verification runs. Later disk
acknowledgements stay ordered behind that publication, even when the writer has
already physically committed them. New preparation is explicit backpressure
until the live publication fence settles; it cannot derive from stale live state.
No verification result replaces serialized-view, owner, revision or effect checks.

The verifier has one owned deadline (default30seconds, positive and at most120).
Refusal, error, timeout, close or cancelled verification freezes publication and
releases no eligible continuation. Late/duplicate completions cannot publish or
unfreeze the owner. Closing a store cancels its own verification/drain timers;
it never cancels another writer job to revoke an already acknowledged candidate.
Physical commit evidence remains retained independently of live publication.
A handle exposes successful publication separately from physical commit receipt;
neither flag alone grants an external effect. This contract enables bounded
verification integration; it does not claim that existing preparation/publication
code or the GUI is already nonblocking.

Commit notification and effect continuation have separate responsibilities. The
storage staging callback reports publication once without executing an Agent
action. The lifecycle boundary callback supplies the current committed record
after its observer event for every state, including paused, held and stopped.
The Agent caller decides whether a continuation remains eligible and must commit
observer controls at that same boundary first. Returning a staged record or
reporting a committed pause is never permission to dispatch an effect.

Plan Mode enter, submit, approve, reject and cancel replace their synchronous
state-record return with owned handles and optional ACK-only state continuations.
Preparation uses the detached owned head and retains the existing revision,
submitted-Plan revision, feedback and user-approval checks. Metadata/state events
publish after ACK. Stale validation still reports its existing conflict event.
Pending entry closes effect admission; pending approval/cancellation cannot open
it before committed publication. The guard combines restrictive committed and
prepared state without treating a draft as permission. UI commands publish the
confirmed report in their original Session buffer; tools only expose enter and
submit as asynchronous mutations. No Agent tool grants approve/reject/cancel.

Work-plan mutations replace synchronous Plan-record returns with owned handles.
Their private preparation functions run only against a detached owned-head
candidate: no file I/O and no observer publication occur during preparation.
Evidence resolvers retain the canonical caller Session and exact Task scope;
uncommitted candidate metadata is not new evidence authority.
Plan collection/selection and scoped Goal linkage belong to the same metadata
transaction. Lifecycle events are retained in preparation order and published
only after ACK, then the optional continuation receives the detached committed
Plan. Exact unchanged preparation returns nil without callback or extra write.
Plan creation may request first-ready activation in the same candidate, preserving
revision and dependency validation. Tools report result/refresh menus only after
that continuation; cancellation and failure cannot authorize execution. Committed
read APIs remain unchanged. All mutation callers must use the new contract;
there is no synchronous write alternative for plan mutations.

Public Goal mutations use the same owned metadata transaction contract, including
create/select, progress, lifecycle changes, selection clearing, linkage and
needs-attention observations. Return an owned handle, or nil for an exact no-op;
an optional committed continuation receives a detached result Goal, or nil after
clearing selection. Private preparation mutates only detached owned-head metadata,
with no persistence I/O or lifecycle observer publication. Existing scope and
evidence reads retain their contracts. Evidence resolution retains
the canonical caller Session; prepared metadata is not new proof authority.
All scope, revision, deterministic completion and authorization checks remain.
Goal events and UI/tool success publish only after ACK. Failed/cancelled/unknown
publication keeps live state unchanged and cannot continue effects.

Plan-linked Goal preparation remains inside the Plan's single candidate, using
the pure internal preparation method rather than a nested public write. Task
linkage joins the native ordered startup chain. UI commands and native tools
consume handles; a frozen writer or failed attention admission must be reported
without skipping runtime UI cleanup. Duplicate attention against the owned head
adds no revision, job or event. This replaces public synchronous Goal returns and
writes; there is no synchronous alternative or owner-dependent fallback.

This persistence change does not renew exhausted continuation/retry budgets,
change providers, replay existing effects or add model requests. Spec037's finite
transport/Goal policy remains unchanged. Owned Goal caller integration must finish
before claiming durable failure attention or complete /goal recovery.

Agent Plan recovery before capability freezing retains its caller-owned post-recovery
continuation under the existing before-model safe boundary. After Plan ACK it
settles pending observer controls and rechecks committed state/cancellation before
continuing. It must not re-enter the turn through an already committed boundary
ID: exact duplicate admission grants no callback replay. Unchanged recovery adds
no write or durable boundary. This retains the existing capability refresh scope
and grants no new model or tool authority.

Work-target root initialization returns an owned metadata handle, or nil when
an active target already exists or no explicit root is available. It prepares
against the owned head and preserves the Session-root anchor, target capacity,
identity and registry revision rules. Before-change hooks retain their declared
workTargets refresh authority; their queued context writes precede initialization.
Target selection audit and optional target continuation publish only after ACK.
Repeated pending initialization queues no duplicate change or callback. Capability
capture is read-only: the Agent awaits initialization and settles observer controls
at the existing before-model boundary before freezing or dispatching. Neither a
working directory nor a pending target grants new execution authority.

Work-target register, select and remove replace synchronous target returns with
owned handles and optional ACK-only target continuations. Preparation validates
identity, capacity, active-target and open Task/Plan/workspace dependencies against
the detached owned head. Only the three registry fields change; before-change
hooks keep the canonical Session and queue their exact runtime refresh first.
A rejected hook admits no registry change. Audit and target continuation follow
ACK; exact unchanged registration/selection returns nil without replay. UI reports
confirmed mutations in their original live Session buffer and reports storage
failure there. Pending duplicate state is not a committed success report.
Directory-first creation remains a distinct producer pending coordinated activation;
its existing root/working-directory/target atomicity contract is unaffected.

Summary append and identity-metadata updates replace synchronous summary-record
returns with owned handles and ACK-only summary continuations. New Sessions assign
immutable creation/update timestamps at construction. New Messages likewise assign
a fixed timestamp at construction. Serialization never substitutes the current
time for a missing timestamp; an explicitly timestamp-free Message is refused. Summary preparation extends the sealed owned head, retains
message history and all other state, and publishes summaries only after ACK and
live-view CAS. Identity updates preserve summary id/text/coverage and return nil
without callback when unchanged. No read path edits a committed summary in place.
Compaction retains its exact covered-message anchor and committed runtime identity;
compaction/post-compact events follow summary ACK, then the optional record callback.
LLM compaction reports persistence failure, not a successful model-only summary.
Overflow digest and precise-summary consumers retain guarded continuations under
the same before-model safe boundary. They settle observer controls/cancellation
before a summarizer request or retry; commit failure/unknown cannot authorize retry.
A model-summary transport failure may use only the already committed digest.
Request preparation admits at most one automatic summary for a covered prefix;
it cannot loop as if a pending handle were a published summary. An identical
pending automatic prefix is not queued again. Request-only bounded projection
remains transient and subject to the existing final budget gate; the owned chain
confirms summary writes before dependent request dispatch.
Dump I/O, cancellation of the summarizer and all remaining read/UI consumers still
require coordinated activation and separate responsiveness evidence.

Restart normalization replaces its synchronous changed-record return with an
owned handle, or nil when the prepared state needs no normalization. All affected
Run records and removal of an obsolete recovery diagnostic commit atomically.
Recovered events and optional changed-record continuation occur only after ACK;
failed writes publish no restart classification and authorize no attachment,
resume or effect replay. Repeated normalization reads the owned candidate head
and queues no duplicate change. Loading a Session may admit this transaction,
but neither the load return nor an observation handle grants execution authority.

Metadata transactions may atomically replace several keys and remove several
keys in one owned candidate. Each key uses Session's canonical symbol identity;
duplicate canonical keys or replacement/removal overlap refuse before admission.
The transaction prepares against the owned sealed predecessor, copies input
values, and publishes all changes together after ACK and live-view CAS. Failure
publishes none and invokes no continuation. The single-key setter uses this
same transaction mechanism. This primitive grants no plan/tool/restart effect
authority; those callers must await their own committed continuation.

Control requests replace the synchronous Specs009/039 return contract: a newly
admitted request returns its owned asynchronous storage handle, never a staged
Run record. The optional committed continuation receives the current committed
record after publication and the existing transition observer event. Failure,
cancellation or indeterminate storage outcome cannot invoke it. Exact duplicate
operation delivery returns nil, queues no write and never replays a continuation.
Pending duplicates publish no accepted event; the original commit owns that event.
Public Agent pause/hold/resume/stop entrypoints may receive a committed control
continuation. UI acceptance reports originate there, never by comparing the old
live revision immediately after admission. The report itself joins the same
ordered transcript writer. Closing or switching the UI does not move that report
into another Session; rendering happens only after its ACK in the original buffer.
A pending duplicate neither invokes that continuation nor appends another report.
Committed duplicates may report the existing idempotent event. Reused operation
identity with changed operation/context and stale revision still refuse. Queued
controls prepare against the registered owner's sealed predecessor; only committed
state authorizes effects. This changes no approval or execution budget contract.

Safe-boundary admission follows the same asynchronous result contract: new
admission returns its owned storage handle; exact duplicate boundary delivery
returns nil, queues no write and invokes no continuation. A committed duplicate
may emit the existing idempotent boundary event. Reused identity with a changed
phase/boundary still refuses. This replaces the former duplicate Run-record
return while preserving revision, notification identity and effect idempotency.

If an observer admits another control before boundary dispatch, the Agent joins
the last pending journal candidate's publication continuation under the same
registered, unfrozen owner. This join changes only a runtime callback, never
sealed bytes, a revision, an observer handle or a second state machine. The
original continuation runs first; failure or frozen ownership keeps dependent
actions closed. At notification the Agent rechecks pending controls, committed
state, cancellation and its exact retained continuation/boundary identity. A
pending pause, or hold at before-model-request, is materialized at that same safe
boundary in a new revision before dispatch. Hold at an earlier boundary stays
armed and may continue to the before-model boundary. Resume also joins later
controls before dispatch; clearing the owned continuation precedes invocation.

Executable-context setters replace synchronous record returns with owned storage
handles. They validate and prepare against the same owned candidate head, and
notify an optional committed-record continuation only after publication. A Step's
final pre-request context, including incorporated input and frozen capabilities,
must commit before turn-start publication and transport dispatch. The Agent retains
that dispatch continuation under its current safe boundary, then settles observer
controls and cancellation after context ACK. Context updates without a dispatch
continuation still join the write order but cannot start work. This changes no
Run Stage, incorporation point, capability permission or budget semantics.

Mid-run incorporation retains its typed input queue and admission point while
an owned publication verification is pending. Its context save or held-run
resume joins that publication's control admission instead of preparing a new
candidate synchronously. Repeated inputs keep their original queue ordering;
one deferred context admission may capture all currently queued inputs. The
normal next-step boundary still commits the applied inputs before model
transport. Failed verification fences dispatch through the existing control
failure path; it never reports a successful save or resumes the held request.

Initial Run open also returns an owned asynchronous handle. Its detached record
is not live Session authority before ACK, regardless of auto-save preference.
After publication it emits the existing opened event, then notifies the optional
committed-record continuation. Only that continuation may register the runtime,
publish Agent start/profile events and enter the first boundary. Cancellation or
an already settled Run prevents registration and entry. Exact duplicate open
with the same immutable binding returns nil and never replays startup; a changed
Run/Task/turn/goal/plan or supplied context binding refuses, including a pending
open. Context binding compares exact normalized bytes, preserving JSON objects.

Request-budget snapshots join the same asynchronous metadata order. Snapshot
revision preparation reads the owned candidate head; live metadata and its update
event publish only after ACK. A returned draft snapshot is measurement input,
not durable authority. Request messages/options may be prepared while that write
is pending, but actual transport retains an owned boundary continuation until
all pending metadata and observer controls settle. No synchronous auto-save path
is retained for snapshots. This preserves budget measurements and thresholds.

Terminal close and stop completion return owned asynchronous handles and prepare
against the same candidate head, including an unacknowledged stop request. The
optional committed continuation receives terminal authority only after publication
and its existing terminal event. Exact duplicate completion queues no write and
replays neither terminal event nor callback. Changed outcome or stop restart
classification under a reused completion identity refuses. Revision CAS and all
terminal/effect-reconciliation constraints remain unchanged.

Tool-batch planning, call start, execution-identity attachment and terminal call
results use the same owned preparation chain. Their public return is a storage
handle; optional committed continuations receive the published batch or call only
after its existing lifecycle event. Planning cannot dispatch the first call before
ACK. Starting a call cannot dispatch its executor before ACK and observer controls
settle. Result admission retains the scheduler reservation until publication;
only then may the wave advance or report batch completion. Failure closes runtime
effects explicitly; an observation handle never authorizes executor dispatch.
Concurrent call preparations compose in write order while retaining the existing
access-conflict/exclusivity rules. Pure refused calls also settle their durable
result before advancing. Exact unchanged mutations queue no additional write or
notification; callbacks are not replay authority. No synchronous producer remains
for these transitions. This replaces tool producer/caller return ordering, not
idempotency, permissions, checkpoints, result shape or recovery requirements.

Force-stop first fences transport/tool callbacks and requests cancellation of
only owned work. Its stop request, unfinished-tool cancellation and terminal
completion compose in the same candidate chain, including before initial open
ACK. Tool cancellation returns an owned handle, or nil when no eligible calls
remain. It prepares from the owned head, keeps unresolved/unknown calls open and
publishes existing per-call transitions only after ACK. Its optional continuation
receives the committed record and changed call IDs, so counts are observations
of committed cancellation rather than an immediate return. An exact repeat with
no additional eligible calls queues no mutation or notification. Failed admission
must still settle the runtime explicitly; it cannot escape before fencing owned
callbacks or silently leave the Agent waiting. This revises cancellation return
ordering only; idempotency and unresolved-effect constraints remain unchanged.

Parsed textual tool calls join the same owned response order. Updating an empty
response call list returns a storage handle, publishes the validated calls/digest
after ACK and only then reaches the before-effects boundary. Exact duplicates
return nil without a write; conflicting nonempty calls still refuse. This
replaces synchronous set-response-tool-calls return/publication semantics.

Agent transcript publication has one producer. The Agent submits a bounded
ordered batch of assistant/tool Messages from the owned candidate head; it never
mutates the live Session before ACK. Exact identity/content duplicates produce
no second record or event; a conflicting identity refuses the entire batch.
Publication adopts the exact sealed messages, metadata, leaf and update time
through live baseline CAS. Only after ACK does the Agent emit message-appended
and continue response closeout. CLI/UI observers render those events and must
not write them again. Failed publication closes continuation and retains the
pending response for reconciliation. Nonpersistent request-only system notes
remain runtime messages. This replaces the former host-owned transcript writer
and singular caller-mutated append producer; generic sealed record commits remain
available for explicit detached record producers, without implying live adoption.

Every Agent-owned admission observes its storage outcome, including initial
open, boundaries, executable context and budget snapshots/provider usage. These
outcome observers may report failure and close runtime effects, never authorize
transport or tool dispatch. Failed/indeterminate/publication/continuation outcomes
retain the owned operation identity and phase through terminal refusal reporting.
Success effects remain exclusively in committed continuations. A draft budget
snapshot is not an outcome; its optional storage observer receives the settled
handle, without changing measurement/threshold semantics. No failed admission may
leave an active Agent waiting solely because its success callback never ran.

Agent, Task and CLI closure must consume settlement rather than the returned
handle as success. A runtime effect fence closes before terminal admission; one
owned settlement publishes final notifications only after known publication.
Failed and indeterminate storage outcomes close effects without inventing a saved
terminal record or reporting completed. Unknown writes retain reconciliation
evidence. No callback exception may silently abandon the runtime settlement.
A continuation exception after a known publication retains the committed record
and marks the handle with its failure reason, freezes dependent effects and
reports the runtime error; the physical commit is not relabeled as a failed write.

The runtime status `closing` is only an effect fence projecting the owned terminal
operation, not committed Run authority. `done` remains false until its settlement
notification; consumers awaiting done must therefore wait for the actual result.

Terminal Run admission releases its own Session `activeTaskId` in the same sealed
candidate. If the admitted Task registry knows a running parent in that exact
Session, restore that parent; otherwise remove the marker. Do not read Task files
to discover a parent at this boundary. A foreign/successor marker and an untracked
Run's native owner remain untouched. Failed publication cannot change the live
marker. Terminal notifications and CLI exit must not rely on a later cleanup
transaction to establish this state.
Action-admission checks and late model/tool/boundary callbacks treat closing as
ended for dispatch. Runtime ownership remains active until done, so UI consumers
cannot mistake pending terminal settlement for an available replacement runtime. Reentrant finish cannot admit another terminal operation. Failed,
indeterminate or failed-publication settlement reports an error with the storage
status/reason and leaves the committed record unchanged; it never retries effects.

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
predecessor remains committed. Terminal callbacks are released before invoking user
continuations, including failed, cancelled and indeterminate jobs and inspections.
Uncertain input retains scalar size/digest/identity, not the original payload or
callback closure. Reconciliation derives its expected size from that frozen scalar;
releasing memory does not release storage ownership or permit replay. Native
activation requires reconciliation of interrupted receipts as well as existing
executable work.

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
An idle captured owner whose receipt has JSON null `job` is inspected by the
native bounded worker with null jobId/kind/bytes/sha256/runId request fields.
Its distinct `no-job` observation proves no job was accepted by that owner; it
requires the same dead-process, exact identity and stable receipt checks. Only
that observation and digest permit explicit idle-owner archival. A non-null job
never qualifies as idle, and idle archival grants no Session or Run authority.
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
projection and resolved results of the canonical journal through Spec068 and writes nothing. `append-jsonl` and
`replace-jsonl` are the only journal mutation kinds. Unknown kinds or paths
outside the registered ownership root fail before I/O, and a kind absent from
this list is refused by the child as well as by the controller, so the two sides
of the protocol cannot disagree about what is admissible.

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
Journal write validation scans one record at a time, retaining neither a full
text decode nor a split list of all lines. Each journal record is at most8MiB
and must have strict UTF8 and unique object keys at every nesting level, including
escaped spellings of an existing key. Blank records refuse before journal writes.
Use the same worker-only raw membership validator as the owned restoration codec;
no second syntax parser or parent-loop validation scan is introduced.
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

### Native Journal Read And Admission

Spec068 is the authoritative replacement for the sole read-journal operation,
full projection/result transfer, captured source expectation, durable recorded
revision/context, bounded reconstruction, cancellation and atomic publication.
It replaces the former summary-only read result; no alternate reader or mode is
retained. The current detached implementation still returns a summary and is not
accepted as Spec068 restoration. Keep the original source-integrity, refusal,
wrong-owner and once-only regression intent while extending tests to the new
full contract; implementation status never retires those invariants.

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

The Agent's recent completed-result window retains at most eight paired calls
and full returned values. Its checkpoint producer admits each new payload before
the referencing journal candidate, reuses retained immutable descriptors and seals
only descriptors. Private verified-value lookup data is transient, excluded from
Session capture/cloning, released as this window moves and after terminal settlement.
It grants no integrity, publication, restart or permission authority. Full owned
restoration installs verified values without rewriting the sealed descriptor context.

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

Cancelling user ingress revokes request dispatch, not an already committed user
message. Once transcript admission has committed, consumption of its exact staged
draft identities completes even when the buffer no longer owns request ingress.
Only those identities are removed; newer drafts remain. Draft-clear failure keeps
request dispatch closed. The clear acknowledgement never resurrects a cancelled
request. Consumers waiting on this multi-commit transaction wait for its final
observable boundary, not a transient empty writer queue between continuations.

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

### Durable Revision, Restart And Read

A journal mutation writes its own revision into the committed bytes, and adoption
reads that value back.  A revision is never a count of records, a runtime cache or
a validity flag.

A revisioned state record carries the storage context
`state.metadata.sessionStoreContext`, whose integer `revision` is the revision the
mutation produced, beside the identity it was committed under.  `append-jsonl` and
`replace-jsonl` are the two journal mutation kinds.  Each writes exactly the state
record that carries its revision, so a revision is a property of the bytes a
reader sees rather than of the queue that produced it.  `put-result` and
`resolve-results` are payload and read jobs on a separate file: they never carry a
journal revision and never advance one.

Adoption and cold restart derive the committed revision from the revisioned state
records in the canonical committed bytes.  The reader reads the recorded revision
of every committed state record back and requires a strictly increasing chain
across them; the adopted revision is the value recorded in the last committed
state record.  The next mutation claims exactly the successor of that value, and
a candidate whose revision does not succeed the committed chain is refused before
it queues.

The chain is an ordering property only.  It refuses a non-monotone, incomplete or
revision-free chain, and it does not by itself refuse a complete valid prefix or a
journal whose record bodies were rewritten while their revisions and their order
were preserved.  Those cases are refused by the captured expectation described
under the native read operation, and by nothing weaker.  An admission that has
only a monotone chain and no captured expectation is reported `unknown` and is
refused; it is never upgraded to a verified adoption, cached, or inferred from a
worker acknowledgement.

A journal whose state records carry no recorded revision predates this contract.
It is preserved untouched as evidence: its executable attachment is refused
explicitly, and it is never counted, guessed, cached, migrated, rewritten or
replayed.  Reading such a transcript stays separate from permission to continue
its Session.  An incomplete or non-monotone recorded chain is refused the same
way, and the refusal is reported as such rather than degraded to an adoption with
an inferred number.

The committed storage context is the whole recovery authority a restart attaches
to: the owning Session, the Task and Run identity, the profile, the capability
snapshot the run was admitted under and the observer interruption that pause,
hold or stop must survive restart as.  Every field is read back from committed
bytes and validated before use; a missing or malformed field makes that context
unusable rather than partially trusted.  No caller argument, model field, worker
acknowledgement or acknowledgement digest may supply or override one.  A payload
byte range a restart needs is a result reference resolved through the owned
reader, never an inline copy in the journal.

## Evidence And Remaining Acceptance

The standalone credit-based append probe writes 110027 bytes while the child
injects 250 ms delay. Parent timers continue, and the test effect occurs only
after commit acknowledgement. Failure, cancellation, foreign-token, wrong-phase
and lost-ack scenarios exercise closed continuation and once-only cleanup. The
worker cannot spawn a tool. This proves native IPC feasibility, not production
integration, a GUI latency target, power-loss safety or the full reference design.

The detached engine implements all five job kinds with native process tests.
Its actual delayed atomic write leaves parent timers responsive; actual written
bytes with a deliberately lost acknowledgement remain indeterminate. The owner
lease and bounded receipt preserve unresolved storage evidence. Journal admission
is served by the native `read-journal` job: the child reads, parses and hashes the
canonical journal but currently returns only a bounded summary, not the Spec068
full restoration contract. In this existing detached acceptance the parent event loop
performs no full-journal read, JSON parse or hash, and a deliberately delayed read
leaves parent timers responsive with no publication and no effect before the
captured expectation has been compared. No production Session caller uses this
engine yet. Explicit read-only uncertain-write inspection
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
7. Journal admission resolves through the native read; a truncated valid prefix, a
   body-rewritten record and a caller-recomputed digest are each refused, and a
   read that produced no captured expectation is never adopted.

A writer submission owns an in-flight dispatch reservation before entering the
transport. Nested process or timer events must stop at that reservation: they may
neither submit it twice nor dispatch a successor ahead of it. The reservation
binds its real job identity through an admission callback before any frame for
that job can be sent. While the callback is pending, an admitted job blocks writer
dispatch; cancellation received before admission is retained until that identity
can be cancelled without sending. A cancelled admission must not reopen when the
callback returns. Callback failure cancels that admitted job before transport.

Cancelling a reservation captures its dependent suffix before invoking writer
cancellation, because the writer may synchronously settle and remove the first
candidate. Every captured successor is cancelled even if it was not yet handed to
the writer. The dispatcher rechecks owner, publication and candidate membership
between submissions after any nested event. Admission is distinct from physical
commit acknowledgement and does not authorize publication or effects.

## Batch CLI lifetime

Batch CLI submits user messages through the owned asynchronous append API,
including journals already established by an asynchronous save. It settles prior
input before assigning the next transcript turn, then waits for ordered input
publication before freezing request messages. Its whole-turn deadline is nil by default; explicit deadlines remain
independent of model and storage operation deadlines. Its1ms batch event pump
must not delay the owned1ms publication scheduler. This pump is forbidden in
the interactive UI. Unwind/deadline/shutdown cleanup cancels only the returned
owned Run, removes its hook, and never produces a successful process exit from
unfinished cleanup. The Agent owns response persistence; CLI observes committed
messages without adding a second writer.

### Runtime authority isolation

Committed revision and predecessor authority are keyed by the normalized storage root and Session identity together. The first admitted owner freezes the Session storage root; later dynamic directory bindings cannot redirect queued publication or pending-intent lookup. Candidate seals carry the same exact store key, and live publication refuses a changed owner identity. The storage root is transient runtime ownership, never journal metadata.

String fragments in the bounded publication encoder use direct canonical string escaping, without allocating an Emacs buffer for every field or fragment. Each input fragment is at most 1024 characters, output remains at most 6144 characters, and exact Emacs JSON control-character and Unicode escaping must remain unchanged. This removes per-fragment buffer lifecycle overhead; slice quotas and consumer backpressure remain mandatory.

Live publication comparison batches at most 64 advances of 64 nodes advances (4096 nodes) within one shared soft 2ms timer slice. Each advance receives only the remaining time budget. Incomplete capture, projection or byte comparison yields to a new owned one-shot timer; slow native primitives may overrun the soft bound and must prevent a second advance. This changes scheduling overhead, never equality, source-stability or ownership requirements.

An execution-context refresh with identical validated digest is a no-op only when its exact idle store has an acknowledged revision and the committed intervention record matches Run, Task and intervention revision. Return nil without a journal write, revision increment or save observer; an optional current-call continuation may use that already committed state. Pending, frozen or unproven predecessor state cannot take this path. Stale revisions and invalid digests are rejected before equality checks. This is a current-state observation, not duplicate tool-effect replay.

Derived Session index updates also resolve journal, wire-size and cache paths
under the admitted Session root. A later dynamic default-directory binding must
not move a successful ACK observer into another store. Unowned construction
continues to use its explicitly bound creation directory; cache confirmation
remains separate from canonical commit authority.

## Plan and message preparation cost

Internal Plan preparation isolates the complete metadata, including Goal links,
and borrows unchanged transcript records for reads. No-op detection compares the
metadata rather than encoding complete Session histories. The owned Session
writer still captures and checks the full source before publication. Message
append and summary mutation baseline/payload encoding use the bounded preparation reservation;
physical ACK cannot bypass live publication. Initial source capture and detached
candidate copying remain separate cost boundaries and are not yet fully bounded.

## Persistent profile configuration

Persistent profile select/clear derive tool configuration from the owned queued
Session head and publish it through bounded state preparation. Existing enabled/
disabled overlays, including explicit empty allowlists, remain intact. Durable
callers receive the actual storage handle and cannot treat its return as immediate
policy activation. Nonpersistent private preparation remains an in-memory operation.
The historical synchronous tool-config setter and other callers are not default-cutover
proof; new asynchronous setters confirm live policy only after exact publication.

## Passive command usage

Command frequency recording cannot mutate live nested metadata or synchronously
save the Session. Durable increments compose from the owned preparation head;
a publishing head settles before the increment is submitted. Each legitimate
command retains its own count, with exact root/id identity and frozen persistence
intent. Accounting errors cannot fail or replay the command already dispatched.
Nonpersistent private preparation stays local. Other UI preference and staged
input producers require their own coordinated migration.

## Context projection and admitted predecessor continuity

Metadata and summary producers read only Run/Task/profile from the exact owned
queued or committed view and detach those context fields. They do not clone all
committed history merely to read identity. This is a projection, not content proof:
full source, composition, revision, ACK and final live checks remain required.

Deferred preparation retains its admitted predecessor witness through publication.
After ACK, the captured current predecessor must compare equal to that witness
using the bounded record-pair comparator before checking candidate composition.
A successor state record cannot hide an intervening predecessor edit. Replacement,
in-place edits and disappearance refuse publication and continuation, while an
already acknowledged physical write remains reported as such. Final source and
current-root checks still run; witness data is released from the verifier and its
returned snapshot only after consumption, refusal or expired handoff.

Clear-history preparation empties messages, leaf and summaries on a private record
shell before deep detachment, avoiding a copy of records it immediately discards.
All retained mutable fields are still detached; the original full history baseline
remains required for live-change refusal. Live history and UI are cleared only
after confirmed publication, and failure/cancellation never adopts that shell.

## Operation-local shared text ownership

Within one detached-copy traversal or private publication capture, repeated
references to the same string object of at least1024 characters may share one
independently owned copy. This uses object identity, never content interning,
and never crosses operations, Sessions or revisions. Short strings remain on
the direct-copy path to avoid identity-table work for small fields.

Capture occurrence and byte limits continue charging every logical occurrence.
The private string witness cohort contains one entry per reused source identity;
a changed shared string between slices refuses capture, and final in-place
mutation checks still compare independent bytes. String identity tables are
released when capture becomes ready or is revoked. This reduces allocation and
repeated witness work, not serialized history size or provider cache/token usage.

### Response checkpoints after queued usage

A completed model response derives its checkpoint from the exact queued Session
predecessor, including a pending provider usage update. The payload producer and
its already sealed journal checkpoint reserve adjacent positions in the same
owned queue before returning to the event loop. The checkpoint may prepare while
the payload is pending; ordered dispatch and publication still require the exact
producer ACK first. Later admitted user input derives from that reserved checkpoint
and queues after it, rather than consuming its baseline during the payload wait.
The owned preparation and publication checker compare the complete expected
predecessor and live state; a normal predecessor publication is not a conflict.
Later unrelated direct live mutations still refuse publication before adoption.
The Agent observes both the result payload producer and the checkpoint handles. A failed or refused operation ends
the Run once, without parsing the response, starting tools or requesting another
model response; committed but unpublished bytes remain reconciliation evidence.

### Completed tools during publication verification

An asynchronous tool may complete while the same Session is verifying another
committed journal operation. Its completed call/result/refusal data is retained
as a detached, once-only handoff tied to that exact publication handle. This is
pending input, not committed result authority. The Agent must not resubmit a
Session candidate or execute the tool again during that verification. Successful
publication allows result admission through the existing ordered writer, whose
own committed continuation governs later effects. Publication failure, owner
revocation, cancellation or terminal Run state closes the handoff. The runtime
keeps pumping events; no synchronous wait is permitted in completion callbacks.

## Incremental Metadata State Records

The logical Session state remains complete. The journal protocol consists of a
full `state` checkpoint and subsequent `state-delta` records; these are distinct
record kinds in one explicit protocol, not alternative guessed formats. Replace
transactions write full checkpoints. Append transactions with an admitted state
predecessor write incremental metadata records. Existing evidence is never
rewritten, migrated or removed.

A `state-delta` contains every normal state field, with type `state-delta`, plus
exactly `baseRevision`, `metadataReuse`, `metadataPatches` and `metadataOrder`.
`metadata` contains newly added or replaced metadata members. The small
`sessionStoreContext` stays complete so its revision is directly observable.
`metadataPatches` contains an ordered array of `{name, patch}` for changed
existing structured members. These names, replaced names and reused names form
three unique disjoint partitions of `metadataOrder`. A patch is exactly one of
`{kind: "reuse"}`, `{kind: "set", value}`, `{kind: "object", members}` or
`{kind: "array", items}`. Object members are ordered `{name, patch}` entries;
array items are patches at the same predecessor indices. A structured node whose
ordered members/items all resolve to unchanged predecessor values collapses to
one reuse patch. Producer hash-table identity is not JSON value identity: detached
objects with identical ordered keys and recursively unchanged values must not
emit a reuse entry for every field. Changed ordering, removed keys/items and new
values retain the explicit structured patch. Reuse requires a
present value at that exact predecessor path, including explicit null. New
paths require set; object/array structure requires the same predecessor type.
Missing members and trailing array items are removed. Unknown keys, duplicate
names, missing reuse paths, wrong container types or depth above 64 refuse. `metadataReuse` is an
array of unchanged member names borrowed from the immediately preceding state.
`metadataOrder` is the complete ordered array of resulting member names. Replaced, patched
and reused names must be unique, disjoint and together equal that ordered set.
Names absent from the ordered set are removed; explicit null values remain real
members. `baseRevision` must equal the preceding state's recorded revision. All
non-metadata state fields remain complete and use the existing closed schema.

The writer derives these records from the same private admitted predecessor and
logical entries used by publication composition. Exact payload verification
recomputes the physical records from the captured seal, and still compares the
full logical candidate against the authoritative predecessor plus logical entries.
A delta is not authority to skip an ACK, source guard or context/revision check.
Readers reject missing predecessors, wrong bases, unknown keys, duplicate names,
missing reuse members and malformed partitions before producing a full state.
Every historical state is validated; only the final complete state is projected
for owned restoration. Header identity, captured source digest and ordered revision
validation are unchanged. Transcript and raw transport records are unchanged.

Nested metadata patches reuse unchanged execution-context bodies while control
fields change, without an external content store or mutable shared authority.
The full logical state and exact sealed payload verification remain unchanged.
Old delta records without metadataPatches are not this revised protocol; they
are retained as evidence and are never migrated or guessed. Large-value comparison
and full-view copying remain separate performance work; smaller journal writes
do not alone prove bounded preparation or GUI responsiveness.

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

These intents are transient closures and never enter the journal, restart context
or provider request. Cold restoration still relies exclusively on committed Run,
Task, source receipts and revisions. No automatic restart or replay follows a
refused/unknown control publication.
