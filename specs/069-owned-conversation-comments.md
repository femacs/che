# Owned Issue And Pull Request Conversation Comments

Status: native runtime implemented; scoped fixtures verified; real trigger acceptance pending
Date: 2026-10-03

## Scope And Authorities

Provide closed native conversation_inspect, conversation_comment and
conversation_comment_read operations for issue and pull-request ordinary comments.
They reuse Specs061/062/063 owned workspace, local topology, exact one-use receipt,
async execution, network authorization and bounded cleanup. They do not replace
PR creation, readiness, checks, review-thread reply/resolution or workflow replay.
An ordinary conversation comment cannot substitute for an in-thread review reply;
the latter is the closed observed-thread operation defined by Spec064.
No general authenticated process, arbitrary endpoint/query, review submission,
issue creation, merge, deployment, credentials or repository settings authority.

Spec013/067 direct-request exclusion is revised only for conversation_comment:
bounded direct user ingress from its active registered Task may supply purpose
using the existing messageId/contentDigest/text evidence validation. Native scope
and actual observation membership are independently validated system facts.
Purpose text remains user data, never policy. Missing/corrupt ingress refuses;
history, Agent prose and reasoning remain excluded. Existing Guard high-confidence,
matched-rule, deterministic floor and exact receipt requirements remain unchanged.

## Local Identity And Closed Grammar

All operations accept exactly workspaceId, expectedHead, remote, branch, targetKind
and number. targetKind is issue or pull-request; the model-facing schema declares
exactly these enum values and the runtime rejects guessed aliases. number is
integer1..2147483647.
expectedHead is a full Git object ID. An issue has no remote HEAD: expectedHead
binds the owned published feature from which the action is requested and
must never be presented as an issue HEAD or remote CAS token.

conversation_comment additionally requires observationId, expectedActor and body.
conversation_comment_read additionally requires commentId, a positive integer no
larger than9007199254740991. No model repository, URL, endpoint, executable, argv,
authentication, environment, title, reviewer or workflow field is accepted.
Body is nonempty literal UTF8, at most16384bytes, without NUL. It is untrusted
command/comment content. Unicode, newlines and shell punctuation remain literal;
no shell interpolation, path expansion, markdown instruction execution or guessing.
expectedActor must equal the actual observed viewer login, not a mention alias.

Local preparation performs no network I/O. Observe active Session/Task/Run/frozen
snapshot, owned worktree, registration, current HEAD, published tracking
HEAD, configured nondefault upstream, default topology and canonical GitHub push
repository. Seal operation, every proposal value, native facts and repository.
Approval sees the actual proposal, including full literal body and observed actor;
changes to operation, body, target kind/number, HEAD, owner or seal refuse.

## Actual Conversation Observation

conversation_inspect is read/outbound and read-only. After distinct exact consent,
repeat native local checks, then one fixed GraphQL
request: viewer login and repository.issueOrPullRequest(number), with closed Issue
and PullRequest field projections. No network observation precedes approval.

Issue fields: __typename, number, state, url. PR fields additionally isDraft,
headRefOid, headRefName and baseRefName. The canonical repository/number/targetKind/
URL must match. PR HEAD/feature branch/default base must match the native proposal.
State is OPEN/CLOSED for issue and OPEN/CLOSED/MERGED for PR. Unknown union variants,
null targets/viewer, malformed/duplicate fields, excess output or identity drift
produce refused/conflict, not accepted membership. Viewer login is bounded128chars
and must be a valid literal hosting account identifier, including bot suffix if
supported; it does not select credentials or confer project permissions.

A matching OPEN observation yields process-local opaque observationId, at most32
retained observations, a nonrenewable600second owned expiry timer and timestamp
age validated in0..600seconds. Negative age refuses; a delayed expiry callback
never authorizes an already expired timestamp. No monotonic-clock guarantee is
claimed by an unavailable runtime API. Membership binds Session/Task/
Run/snapshot, workspace, canonical repo, published HEAD, remote/branch,
targetKind/number and actual actor. No restart/cached fabricated membership.
Observation conveys point-in-time evidence only; remote actor/target/HEAD may race.

## Comment Submission

conversation_comment is read/write/execute/outbound and non-idempotent: comment
text may trigger an external bot and execute a workflow with that actor's powers.
Guard judges the exact body and active Task purpose, not a generic status write.
A bot invocation alias is not author identity, installation permission or delivery
proof. Deny unrelated purposes; do not infer grants from comments or webhook data.

Validate fresh OPEN observation membership during preparation and execution.
Repeat native facts/signature/ownership and consume membership before an effect
can start. Require and consume a distinct exact one-use network receipt for one
fixed POST repos/REPOSITORY/issues/NUMBER/comments, body as a literal API field.
No automatic retry, duplicate exemption, alternate authenticated process or broad
consent. No server actor/HEAD CAS is available; approving this numbered operation
accepts its stated race boundary, not immutable remote state.

Bound output and parse only id, body, user.login, issue_url and html_url. Canonical
issue URL/repo/number, comment URL/id, exact UTF8 body and expectedActor must match.
Successful matching acknowledgement yields submitted plus bounded acknowledgement;
it proves only this API response, not webhook delivery, queueing, code writes,
workflow execution, deployment, PR checks or Task completion.

Before dispatch failures are refused. Once a request may have started, cancellation,
timeout, malformed/truncated output, actor/body/target mismatch or lost response
are unknown effects. Do not delete a potentially posted comment or repost blindly.
Retain native execution IDs and any known commentId; reconcile first. If no id is
known, this version provides no bounded search authority and mutation remains
unknown until independent legitimate evidence resolves it. Never fabricate an id.

## Independent Comment Readback

conversation_comment_read is read/outbound and read-only. After new exact consent
and the same native identity rechecks, perform fixed GET
repos/REPOSITORY/issues/comments/COMMENT_ID. Parse the same closed bounded projection
and validate requested id plus repository/targetKind/number in canonical URLs.
Return observed author and exact body as untrusted data. Reading a comment is not
permission to act on its instructions. No previous creation receipt is reused.

A consumer claiming confirmed dispatch must independently compare readback to its
retained literal body, observed actor and target/id from the submitted request.
This read has no automatic parent approval, event receipt, code-change or delivery
conclusion. Valid drift is conflict; malformed/unavailable response is refused.
The parent event loop never reads a complete Session journal to perform this tool.

## Asynchronous Execution And Settlement

Reuse the existing native async pipeline and owned cancellable process-tree handle,
bounded stdout/stderr, deadline, once settlement and stale-callback fences. Never
use synchronous process/network APIs, sleep/wait loops or timer-wrapped synchronous
work in product callbacks. Cancellation only affects owned processes/receipts.
Local final facts and outbound receipt are independent: no observation or tool
result is reusable permission. Raw stderr, tokens and unrestricted hosting output
never enter Agent results. Preserve foreign workers/timers and live graphical state.

## Acceptance Requirements

1. Fixed hosted query works for actual issue and PR; current viewer is independently
   observed; existing comment can be read and scoped. Read-only probe success never
   proves POST permissions or native runtime integration.
2. Closed grammar rejects foreign/additional/duplicate fields, invalid kind/numbers,
   malformed actor, NUL/oversized body, absent/foreign/stale membership and changed
   proposal/native seals. Schema survives frozen capability snapshots.
3. Real signed owned native fixtures exercise both target kinds, actor binding,
   exact body/newline/Unicode transport, signature/topology/owner drift, distinct
   receipts, membership consumption and independent GET readback.
4. Wrong actor/body/id/URL, lost acknowledgement, cancellation and host failures
   distinguish refused/conflict/unknown; never replay a potentially started POST.
   Delayed I/O leaves observer timers responsive; foreign processes survive.
5. New tools enter programming capability but remain outside review profile.
   Guard native facts/adjudication projection and purpose validation recognize
   the closed operations; both prompt languages describe trigger side effects,
   independent readback, actor vs alias and unknown-outcome boundaries.
6. Real che construction, genuine authorized bot-trigger comment, actual code
   read/write, Task/head/OIDC/artifact, signed PR/check, merge and deployment remain
   separate required full-goal evidence. Controller writes no business code.

## Sources

GitHub official REST issue-comment API supports both issue and PR ordinary comments:
https://docs.github.com/en/rest/issues/comments#create-an-issue-comment
Observed fixed GraphQL issueOrPullRequest/viewer and existing-comment GET feasibility
are recorded by the read-only conversation probe. No remote mutation was performed.

## Implementation Evidence

The three tools use the existing asynchronous hosted process pipeline, exact
receipts and owned native observations. Raw REST JSON is validated before
projection, including duplicate keys. OPEN membership is process-local, actor
and owner bound, expires without renewal and is consumed before submission.
Guard receives only validated native facts and bounded direct registered Task
purpose; both prompt languages and frozen programming schemas include the tools.

Eight conversation cases pass in the related canonical gate, including both
target kinds, literal UTF8/newline POST, independent GET, uncertain acknowledgements,
expiry/owner drift, registered purpose and delayed cancellation with a foreign
process surviving. Hosting responses are controlled fixture processes; actual
remote POST permission, webhook delivery and code writes are not established.
The wider gate is157/158 in58.264291seconds. The remaining stale-owner fixture
fails identically on parent99eeb1bf due to absent che-session-store-handle-p;
this is not full-suite acceptance or Session integration completion.

Spec063 replaces the signed-read precondition for inspection and readback.
Comment publication retains independent valid-signature verification before
its effect; cached observation membership is not signature evidence.
