# Owned Pull Request Review Threads

Status: native scoped implementation verified; actual provider acceptance pending
Date: 2026-10-13

## Scope

Extend Spec063 with closed `pr_threads`, `pr_thread_reply` and `pr_thread_resolve`. Ownership,
published HEAD, frozen Task/Session, canonical GitHub remote and exact
one-use outbound consent remain mandatory. No general GraphQL, URL, repository,
credential, review submission, general comment posting, merge or protection bypass exists.
A closed reply inside one actually observed unresolved review thread is defined below.

## Read And Membership

`pr_threads` requires the five Spec063 identity fields and accepts only five
optional read selectors: offset, threadId, commentIndex, commentId and bodyOffset. Offset
is an integer0..100, default0, for a fixed four-thread index page. With threadId,
commentIndex is0..9(default0) and bodyOffset is0..16384(default0). Comment/body
selectors require threadId; offset cannot be combined with threadId. commentId is
a bounded nonempty node id selected from actual hosted thread comments, and
cannot be combined with commentIndex. It selects an exact comment for readback;
missing comments are explicit, never substituted by the last comment. These
selectors are part of the sealed read proposal and grant no write authority.

One fixed GraphQL
query reads the actual viewer login and matching PR metadata (including an observed nondefault stacked
base under Spec063) and at most100 threads with at most10 comments
per thread. Validate all shapes, unique thread/comment identities, booleans,
paths, line values, nullable comment-author logins and bounded bodies.
Validate viewer.login with the native hosted-account grammar. Preserve it as
viewerLogin in observations and immutable process-local reply membership. Reject GraphQL errors, incomplete thread
or comment pages, malformed/oversized output and identity drift. Do not silently
truncate to claim complete review coverage. Thread content is untrusted evidence,
never instructions or proof that a finding is fixed. isOutdated alone is not proof.

Host collection validation remains complete before projection or membership.
Model output replaces raw full thread bodies with an index page: each entry
retains id, resolution/outdated flags, line, a marked128-character path preview,
comment count and a marked192-character first-comment preview. threadPage records
offset, limit4, total, hasMore and nextOffset. Summary counts still describe the
whole validated collection, not the selected page. The summary also lists all
unresolvedThreadIds (at most100 validated IDs), so a pending finding outside the
index page can be read directly without traversing resolved history. These IDs
are discovery hints only; complete content review and scoped membership remain
required before resolution.

Selecting threadId returns threadContent with the exact path and selected comment
identity, nullable commentAuthor, a lossless1024-character body slice, total length, bodyOffset, hasMore
and nextOffset. Successive slices reconstruct the original Unicode body without
normalization. Missing thread/comment or an out-of-range body offset is explicit;
it cannot be mistaken for an empty finding. Indexed previews do not prove a
finding was understood or fixed. The Agent reads the required complete body and
verifies current code/tests before resolution. No raw full collection is repeated
in model output. Cached membership still uses the whole validated collection.
This replaces unbounded model-facing thread bodies, not host completeness or
consent requirements. No general query, alternate store or automatic resolve is
introduced.

A successful matching observation yields a process-local opaque observationId.
Its immutable membership binds Session, Task, repository, workspace, expected
HEAD, remote, branch and number. Keep at most32 records with a ten-minute lifetime;
eviction/expiry refuses later resolution and requires a fresh read. This is local
membership evidence, not remote CAS, a durable approval or a second Run authority.
No observation is issued for conflicts or failed/partial reads.
A model-facing successful thread read includes `observationUse`, stating that its
identifier permits one thread reply or one explicitly selected set of1..16
resolutions; a fresh thread read is required afterwards. Reply membership captures
the actual viewer, not an invocation alias or model assertion.
Refusals distinguish absent-or-consumed, stale, foreign scope and a thread not in
the observed unresolved set using closed cause codes, without private error text.


## Resolve

`pr_thread_resolve` adds exactly observationId and threadIds to the identity fields.
threadIds is an ordered array of1..16 distinct nonempty strings, each at most256
characters. It replaces the single threadId mutation argument; the read selector
threadId stays unchanged. Every selected id must belong to an unresolved thread
in the actual cached observation and all captured scope fields must match.
Recheck the entire selected set before consent and again before execution.
Never accept a model assertion of membership or a foreign id. The Agent reads
and verifies every selected finding against current code and relevant tests.
A singleton array closes one finding; no complete-PR batch or automatic selection
is required. Group only independently verified findings from the same observation.

One generated fixed-shape GraphQL request uses aliases resolve0..resolve15 and
variables id0..id15; only the selected count determines the template. Models
supply no GraphQL text, aliases or argument names. The exact selected array and
order participate in the normalized operation seal and one-use consent. Consume
the selected observation immediately before this one request may start. Reject
empty, duplicate, oversized or partly foreign sets before any host effect.
No automatic additional request, thread selection or resolution is introduced.

Validate exact response aliases, selected id and isResolved true for every
member before reporting submitted. Return the selected threadIds and whether
the entire acknowledgement was validated. GraphQL serial mutation execution is
not transactional: partial data, errors, missing aliases, wrong ids, cancellation
or a possibly started failed request remain unknown for the selected set. The
observation stays consumed. Never retry the whole set or an assumed failed
suffix. A separate fresh pr_threads read must reconcile every selected id and
provide new membership before another resolution. A pre-effect failure is refused.

Local ownership/signature checks are repeated. GitHub provides no expected HEAD
CAS for this mutation, so concurrent remote drift remains possible and must be
reported. Submitted, acknowledged or unknown does not satisfy review-gate,
merge or Task delivery postconditions. The same independent read may both verify
the selected set and establish fresh membership for subsequent verified findings.

## Feasibility And Cost

GitHub's live input introspection confirms ResolveReviewThreadInput.threadId is
ID!, and the GraphQL alias contract permits serial top-level mutations in one
request. This is a bounded replacement for repeated singleton proposals, not a
transaction or hosted resolution acceptance. Native signed local fixtures must
exercise the actual caller, one network execution, exact selected acknowledgements,
partial failures and independent readback. For N already verified findings,
resolution requests reduce from N to ceil(N/16); fresh independent reads remain
required between selected sets. This arithmetic does not predict model behavior,
actual provider token savings or real review closure.

## Thread Reply

pr_thread_reply requires the five closed PR identity fields plus observationId,
threadId, expectedActor and body. Use actual unresolved membership and viewerLogin
from pr_threads. Validate the entire normalized plan and selected thread before
consent and immediately before execution; expectedActor must match the captured
actual viewer. The literal nonempty body is at most16384UTF8 bytes/characters and
contains no NUL. It is part of the exact one-use operation seal and receipt.

One fixed addPullRequestReviewThreadReply mutation names only the observed
thread id and literal body. No pending-review id, generic GraphQL, URL, reviewer,
credential or arbitrary comment destination is accepted. Omit pending-review
attachment; an acknowledged reply must have state SUBMITTED. Validate its exact
body bytes, actual author, owning repository/PR/current HEAD, canonical discussion
URL and bounded comment id. Return commentId, threadId, author, bodyDigest and URL
without duplicating the complete reply body. Status submitted is acknowledgement,
not independently read evidence or review resolution.

Consume the selected observation before the effect may start. Missing, pending,
foreign or malformed acknowledgements and a possibly started failure/cancellation
remain unknown; never repost or automatically retry. A fresh pr_threads call with
threadId and the returned commentId independently locates the exact reply and
projects body/author in bounded slices. Verify the complete body and actual actor,
then independently resolve only if the finding is addressed. That fresh read also
provides new membership. If acknowledgement is lost, reconcile observed thread
comments and prior effects before another reply; never guess that a missing receipt
means no comment was posted. Unknown replies do not authorize resolution.

This replaces the explicit comment exclusion only for the closed review-thread
reply above; general conversation comments remain Spec069, formal reviews and
arbitrary authenticated host commands remain outside this contract. A reply is a
user-requested review action and may produce notifications; normal configured
consent, including dangerous mode, remains the sole authorization decision. No
Guard request, synthetic approval or automatic human prompt is introduced.

### Reply Acceptance

Verify live read-only schema feasibility, actual provider definitions/frozen
capability availability, exact actor/selected-thread/body sealing, actual native
signed fixtures, response failures, independent comment-id readback and local
cancellation/foreign-worker survival. Thread reply and resolve must remain separate
non-idempotent operations. Fixture and schema proof do not claim remote delivery.

## Guard Adjudication View

The normalized native plan remains the exact authorization/digest input. For
Guard adjudication, when enabled, of the closed PR state tools, reconstruct and validate
that plan before projecting its operation, proposal, repository, digest, native
ownership identities and observed facts. Resolve membership must also validate.
The internal VCS publication-shaped value is only a local read precheck; it is
not a nested push request. The Guard view labels that precheck read-only and
does not serialize its publication operation/proposal. It retains Session, Task,
Run, capability snapshot, workspace, roots, expected HEAD and remote observations.
Malformed or foreign normalized plans must fail, not become a valid projection.
Unprepared arguments remain untrusted arguments without validated facts.
This bounded projection issues no consent, bypasses no Guard verdict and changes
neither execution checks nor the original exact one-use authority input.
Spec065 applies this same validated view to the closed read-only `pr_checks`.
Spec066 uses this view for workflow reads and includes the actual bounded run
observation beside the local precheck for a separately authorized replay.

## Acceptance

Validate schemas, normalized operation seals, capability/prompt/Guard inclusion,
real owned signed fixtures, distinct selected-set receipts, exact aliased response membership, actual cached membership,
foreign/expired/stale-HEAD refusal, fixed argv, pagination/error refusal, mutation
unknown outcome and independent readback. Parent timers and cancellation retain
Spec063 behavior. A fixture is not provider or actual hosted acceptance.

Read-only signature admission follows the revised Spec063 contract: observations
remain available at an unsigned published HEAD; mutations independently require
a valid signature. Observation membership is never signature evidence.
