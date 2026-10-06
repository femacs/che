# 068: Owned Full Session Restoration

Status: active; native node codec implemented; owned reader integration pending

## Replacement Boundary

This replaces Spec059's closed job inventory and journal-read result/transfer
contract with one full `read-journal` operation. The closed inventory is exactly
`append-jsonl`, `replace-jsonl`, `put-result`, `resolve-results`, `read-journal`.
There is no summary-only production mode, additional restoration reader, caller
filesystem path, schema guessing, migration or synchronous fallback. Spec059's
write order, exact serialized candidate/publication CAS, commit acknowledgement,
owner retirement and effect boundaries remain binding. Pending detached-engine
summary tests must be replaced together with their implementation; a test passes
only when it asserts this full contract. This is a design, not installed behavior.

The operation serves full Session admission, restart, recovery, viewer/export and
committed-state reading. Transcript presentation grants no executable authority.
Journals outside the current strict schema remain untouched evidence and refuse
attachment; preserving files is independent of reconstructing an executable view.
No model request, tool dispatch or finished-tool replay follows storage completion
alone. Existing Task/Run/profile/capability/control checks remain independent.

## Ownership And Captured Expectation

The registered Session store derives the canonical journal path and holds the
`.writers/<sessionId>/` lease. A request captures Session/runtime/token, registered
process handle, job id, ownership generation and its committed predecessor.
Requests before lease admission, foreign processes/tokens and frozen stores refuse.
Pending writes settle in order before the read; later mutations cannot overtake it.
Model arguments, result frames and file discovery cannot choose another target.

An independently captured baseline contains the exact journal SHA256 and byte
size, recorded revision and full committed context identity. A live runtime binds
its own committed acknowledgement; restart binds a baseline retained outside the
journal by its owned receipt. Recomputing a digest from the requested read is not
an independent baseline. Missing provenance yields unknown, never verified admission.
A committed state records its revision and context in
`metadata.sessionStoreContext`; its revision is read from those committed bytes,
never inferred from record counts or supplied by a callback. Context binds the
Session, Task, Run, profile, capability snapshot and observer interruption.
Every historical record is validated, including replaced state records. Require
one first immutable header (type/id/createdAt), known exact record keys, strict UTF8,
complete JSONL termination, strictly increasing recorded state revisions and valid
Session/Task/Run/profile/capability/observer context. Neither record count nor a
monotone chain substitutes for captured integrity. Valid-prefix truncation and
body mutation with unchanged revisions must conflict with the captured baseline.

Read outcomes retain closed, non-sensitive reasons distinguishing captured byte,
revision and context conflicts, missing durable revisions and a non-increasing
revision chain. Unexpected parse/resource errors remain sanitized refusals; raw
record contents and arbitrary exception text must not enter diagnostic reasons.

The worker must hash the exact byte sequence it validates and refuse changes
throughout its observation. Hashing a second, independently reread file is
insufficient. Native Emacs unibyte-buffer hashing is an available implementation,
with explicit worker memory cost; streaming allocation improvements require their
own proof of identical hashed/validated bytes. The private spool/external digest
experiment is not an accepted production dependency or an automatic fallback.
Memory exhaustion is a refused/indeterminate read, never partial successful restore.

Native object parsing into hash tables must not erase duplicate source keys before
validation. The sole reader checks raw object membership on every historical record,
including objects inside arrays and superseded states. Decode key spellings with
the native scalar JSON parser so escaped and literal spellings of the same key
conflict; scope uniqueness per object. Native full parsing remains the syntax/value
authority, and empty object/array/null distinctions remain unchanged. This worker-only
scan must not run on the parent event loop, create a second journal reader, intern
an instruction vocabulary or reparse all values into an auxiliary object graph.
Record/depth/key/member/work quotas bound this validation; end-to-end read deadline,
worker memory and representative throughput still require actual acceptance.

## Resource Policy And Visible Progress

Read resources are distinct from mutation input/queue quotas. Controller defaults:
4GiB source bytes, 64MiB logical projection bytes, 256MiB node wire bytes,
100000 messages, depth128, 65536 members per individual collection and 1MiB per
individual string. Maximum record input is8MiB. The controller admits positive
limits before work, including a120second total deadline and worker memory policy;
model fields cannot raise them. Exceeding any limit refuses the complete request;
no text truncation, omitted metadata or silently dropped message counts as recovery.
Quotas are configurable controller policy, not claims that every allowed allocation
meets an interactive deadline. Production acceptance measures their worst permitted
allocation/finalization behavior and tightens policy explicitly if necessary.


The native worker memory policy defaults to a4GiB resident budget, frozen at owner
creation independently of source and mutation limits. Obtain RSS in KiB through
local `process-attributes` for the worker's own PID; missing, zero or invalid RSS
refuses the read before source allocation. `memory-info` and virtual address size
are not substitutes for resident usage. Before the full source buffer, require
current RSS plus source bytes plus256MiB reserve to fit that budget. Check RSS
after source allocation, every64historical records, before result resolution and
before/after projection encoding. No whole-source byte copy is added for monitoring.

This is cooperative admission and observation, not an OS-enforced hard limit:
one native read, parse or encoding allocation may overshoot between observations.
Memory failure/refusal yields no successful projection; the existing total deadline
and owned process-exit fences still apply. Worst-case bursts, actual peak RSS and
shared host pressure require separate acceptance. Neither raising source quota nor
repeated progress messages may raise the captured memory budget. No shell resource
wrapper, optional external sampler or silently unmonitored read is introduced.

The owned worker performs disk reading, full-source hashing, historical JSON parsing,
projection validation and referenced-result resolution. Parent filters perform no
file I/O, whole-source hashing or full projection JSON encoding. Progress reports
phase, exact request identity, source/output counters and elapsed time: queued,
reading, validating, transferring, reconstructing and publishing. These are transient
storage observations, not a second durable Run state machine or completion proof.
Cancellation remains available in every phase. Do not infer a stalled worker solely
from unchanged output during a large native read/hash; deadline and exact handle
health decide the next observation, without starting a duplicate reader.

## Projection And Referenced Results

The projection contains the one immutable header, last committed state and every
message in original order with complete metadata/content parts/raw request/raw
response/tool-call fields. Empty object, empty array, null, false, true, Unicode,
NUL and trailing spaces retain their JSON types and values. Recovery derives from
all messages, preserving pending calls and completed result order. Full referenced
results are resolved in the same owned job against content-addressed size/hash/
encoding/owner descriptors; missing, foreign or tampered references refuse admission.
Resolution does not write a payload, replay a tool or mutate the source journal.
Runtime attachment preserves durable descriptor vectors and sealed context
bytes. Build a private occurrence mapping from each converted toolResults vector
to a same-length vector of verified strings/nil, preserving nil slots and duplicate
references. Bind each non-null occurrence to its inherited Run and Session and to
the next resolved result record's four descriptor fields; refuse missing, extra,
misordered or foreign results. Construct and verify one occurrence per advance.
The map is a data lookup, never a cached integrity/publication/permission proof;
consumers receive it only through complete owned reconstruction. Do not re-read
files, replay completed tools, rewrite context digests or mutate durable metadata
just to materialize a result for runtime use.

Viewer/export may stream verified immutable references from this operation, but
cannot substitute truncated text for an absent result or authorize execution.

## Credit-Limited Transfer And Integrity

One4096byte protocol frame is in flight per worker. Data before base64 is at most
2048bytes. Every typed frame binds owner/job identity, monotone sequence and phase;
unknown fields, duplicate/out-of-order frames and foreign callbacks close the request.
Receiver credit acknowledges bounded validation/consumption, not successful adoption.
Credit returns only after the packet is consumed within the owned reconstruction
queue; a slow parent must backpressure the worker rather than build an unbounded pipe.

The read has one manifest, zero or more node packets and exactly one final
read-complete. The manifest's closed fields are source SHA256/bytes, recorded revision,
committed context, header/state/message/unrecorded counts, chain verdict, logical
projection byte count/hash, referenced-result count/bytes, wire bytes/packet count,
wire SHA256 and final packet-chain digest. Manifest identity comes from the typed
frame. Unknown/refused/conflicting input returns its bounded outcome without a
successful projection manifest; unknown data never authorizes publication.

Full-source validation precedes manifest publication. Worker output accounting
includes manifest, node packets and resolved result content; source bytes and wire
bytes use separate quotas. No output is written to a filesystem-selected handover
file. The worker may retain bounded private buffers under admitted memory policy;
all allocation and cleanup costs remain measured acceptance requirements.

Each packet is strict UTF8 JSON: an array of1..64 two-element node events. Opcode
and argument form a closed grammar: record-start/end use the next integer record
index; object-start/array-start declare nonnegative member counts; string-start
declares character and UTF8 byte counts; string-part supplies a bounded string;
matching node ends carry null; value is number/true/false/null only. No arbitrary
code, path evaluation or unbounded interned instruction vocabulary is allowed.
Require exact declared counts, depth and string quotas, one root per record,
string object keys, no duplicate keys, no dangling key, matched ends and contiguous
records. Header then state then messages then resolved-result records is the sole projection
sequence. Each result record has exactly type, descriptor and content; type is
`resolved-result`, descriptor is Spec059's exact sessionId/runId/sha256/bytes
object, and content is the complete UTF8 string. Preserve one record per descriptor
occurrence in original context result order, including repeated empty results;
nil slots remain in the original ordered descriptor vector. No new encoding
or alternate descriptor contract is introduced. The logical projection/hash
covers header, state, messages and these ordered resolved results.

The parent independently hashes each exact packet with native SHA256 over at most
2048bytes. Packet chaining is domain-separated SHA256 over the ASCII prefix `che/read-journal/node-chain/v1` followed by a NUL byte,
previous32byte chain digest, eight-byte unsigned sequence, eight-byte packet length
and32byte packet digest. Initial chain is32zero bytes. The final chain, packet count
and byte count must agree with the manifest/read-complete. This authenticates the
ordered wire against the owned worker manifest without a parent whole-wire hash;
it is distinct from the worker's informational whole-wire SHA256 and does not
replace the captured source SHA256. No mutable validity cache is introduced.
Only read-complete after all bytes/counts/chain agree ends transfer. Process exit,
last chunk, valid prefix or reconstruction before that frame cannot settle success.

## Bounded Reconstruction And Atomic Publication

Filters enqueue one validated bounded packet. A single owned scheduled consumer
processes at most64 events per slice with a2ms soft elapsed budget, yielding before
more work. The budget is not preemption or a hard timing guarantee. Collection
construction must use declared sizes and incremental private insertion, avoiding
whole-collection nreverse/vconcat at the end; strings use counted private segments
and an explicitly bounded allocation/finalization step. Record validation and
message construction, interrupted-call scanning and result attachment must also
be sliced rather than hidden in one finish callback. Strings/members exceeding
accepted allocation limits refuse; changing timers alone does not fix blocking.
Private reconstruction state is unavailable to Session registries and observers.

Native object members may retain a counted wire-order private index as each field
completes. Runtime value conversion advances one node/member at a time without
whole hash-key scans or collection reversal at finish. Closing the codec revokes
its index and unfinished converters. Preserve empty objects/arrays, null, false
and exact strings. Index and converted-value allocation costs require measurement;
this data structure is not Session publication or a cached validity proof.

The private typed builder consumes each verified raw record before returning
its packet credit. Slice message content-part, branch, metadata, tool-argument,
tool-config and summary collections, then scan recovery one message/call per
advance. Preserve repeated pending call IDs and their order; a later assistant
without calls does not reset recovery. Retain resolved result occurrences in wire
order. Completion carries raw projection and private construction separately;
neither is attached to cached admission authority or notifies load observers.
Verify constructed Session identity and message/result counts against the owned
manifest before exposing the complete private read result. Taking a private
construction is not registry publication, live-state CAS or permission to resume.

A projection fingerprint is computed by the owned worker; parent integrity follows
strict reconstruction of the verified packet chain and counts. Do not reserialize
an entire reconstructed Session in the UI solely to compare that fingerprint.
This removes no exact serialized CAS required for live mutation/publication.
Existing mutable historical state cannot be presumed unchanged from a cached hash,
revision number, object equality or pointer identity. Full integration must provide
an exact bounded comparison or sealed immutable composition proof against the
captured committed predecessor. Until that proof exists, replacement of a live
Session cannot be reported as integrated or bypassed through cold-read assumptions.

After verified transfer, reconstruction, result resolution and current ownership/
predecessor checks, publication installs one complete Session and its recorded
revision/context at one event-loop boundary. No partial message list is observable.
Publish once, then notify existing observers once, then independently adjudicate
eligible continuation. Pause/hold/stop and newer ingress remain authoritative;
completion cannot reset them. A callback may not publish into a switched/closed
buffer or detached Session. Cold admission and live replacement are both tested.

## Outcomes, Cancellation And Cleanup

Exactly one result: complete, conflict, unknown, refused, cancelled or indeterminate.
Complete means source expectation, current schema/context, transfer, reconstruction,
resolved results and final ownership/publication fences all passed. It does not
mean Task/Run completed or grant dispatch. Complete without publication is explicitly
identified as a verified detached view, never a live adopted Session. Every other
outcome has no adoptable Session/context and cannot execute a continuation.

Queued cancellation invalidates the read and dependent successors. Cancellation,
deadline or ownership change during transfer/reconstruction revokes the publication
generation first; discard all later frames/consumers. Existing committed writes
remain committed. Read failure never rewrites/deletes source, truncates a journal
or automatically steals a lease. An unresolved owner remains frozen for Spec059
reconciliation. Stop only the exact owned worker when necessary, never a foreign
worker or graphical Emacs. Cleanup cancels owned timers, removes owned handlers,
frees private buffers and settles the handle/callback once. Foreign buffers/timers
and earlier committed data remain unchanged. Ordinary cleanup is separately tested
from process-crash, lost-completion and ownership-retirement behavior.

## Implementation And Acceptance

`che-session-restore-codec.el` implements the native data grammar, bounded packet
hash/ordered chain, declared member/string/depth/wire limits, private reconstruction
and once-only codec finalization. Its batch-only encoder generates node packets
from supplied JSON values. It reads no journal, starts no process, publishes no
Session and grants no admission/effect authority. Source/context/schema validation,
logical projection quota, manifest identity, worker credit/deadline, scheduled
consumption and final live publication remain owning-reader responsibilities;
this isolated component is not production restoration activation.

The retained grouped-node spike proves one complete projection roundtrip and
bounded packet feasibility, not this protocol, revised schema, quotas, admission,
referenced results, live CAS or publication. Its initial batch whole-wire read,
verification full encoding and finish scan cannot enter the production parent path.
Implementation replaces the existing summary-only native reader and all consumers
in one coordinated candidate; no side reader or fallback is permitted.

Required behavior gates before activation:

1. Every historical record, captured source digest/size/revision/context, malformed
   UTF8/JSON, valid-prefix truncation, body mutation and incompatible journal.
2. Full projection and result-reference equivalence, all JSON value distinctions,
   interrupted mixed tools, exact result order and no completed-tool replay.
3. Wrong owner/process/job/sequence/phase/count/chain, corrupt/duplicate/missing
   manifest or completion, packet/depth/string/collection/source/wire quota boundaries.
4. Credit/backpressure and actual delayed read; filters/consumers contain no parent
   I/O, full hash/encode, blocking waits or unsliced recovery/finalization.
5. Cancellation/deadline in every phase, lost completion, stale consumers, changed
   source/predecessor, once-only cleanup and preservation of foreign workers/timers.
6. Cold admission, live serialized-CAS replacement, viewer/export and restart keep
   full content and original Task/Run/control authority; partial views are invisible.
7. Useful retained workload measures total duration, worker/parent peak memory,
   allocation/GC, source/wire storage, observer lateness and input/render behavior.
   Worst permitted node finalization and final publication are included. No completed
   business task is replayed merely for a benchmark. Isolated timer evidence is not
   graphical acceptance. Existing broader failures remain explicit until rerun.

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

A refused live publication retains a bounded diagnostic category on its owned
storage handle: JSON byte mismatch, changed authority, timestamp environment,
changed captured source, or checker phase failure. Byte offsets and phase names
are allowed; source content, expected bytes and credentials are excluded. The
store preserves this category beside its terminal refusal reason. Diagnostics
cannot alter comparison, deadline, adoption, restart or effect authority.

## Publication reference cohorts

The65536 collection bound applies to each source array/record, not the aggregate
string-reference cohort spanning an admitted seal, its predecessor and its
publication Session. A legal seal can contain several independent collections
and multiple owned logical views. Capture charges every string occurrence to
its existing whole-graph node budget and64MiB occurrence-byte budget; the single
string1MiB bound and individual source collection bounds remain unchanged.
Internal reference vectors are bounded by the admitted node count. A second
65536 global string-occurrence limit is not part of this contract: it rejects
legal source graphs while their node, byte and individual collection budgets
still have room. Aliasing cannot avoid occurrence-byte or node accounting, and
late in-place mutation must still refuse publication.

### Message-append continuation admission

`che-session-append-messages-async` delivers the storage acknowledgement value and
its committed handle to a two-argument continuation. Reject a continuation whose
arity cannot accept both arguments before acquiring storage or preparing a
candidate; an invalid ingress callback must not write a message and then freeze
an otherwise healthy foreground Run. Callback failures after valid admission
retain the existing dependent-continuation safety behavior.
