# 012: Approval Modes And Exact Authorizations

Status: active; exact authorization runtime complete, live qualification pending; `dangerous` widened to unrestricted filesystem reach on 2026-09-17
Owner: che contributors
Roadmap: M22.3

## Goal

Make every tool decision explainable and bind reusable authority to the exact
operation the person reviewed. A remembered decision must never become
authority for a whole tool, command prefix, directory or future task merely
because those calls look similar.

This is a clean pre-1.0 contract. Earlier broad grant records and their storage
format are rejected rather than migrated, interpreted or retained beside the
new format.

## Scope

This specification owns:

- the three approval modes;
- exact operation authorization identity, persistence and consumption;
- the relationship between human decisions, the model guard and the local
  never-allow floor;
- approval lifecycle evidence and request-panel projection;
- separation between Agent authority and the human shell command whitelist.

It does not own file path containment, execution-backend isolation, tool
availability or workspace lifecycle. Those are independent capability
boundaries and cannot be widened by an authorization.

## Modes

The mode vocabulary has one dependency-free authority. Session persistence and
approval execution require that authority directly; neither layer may retain a
private copy, inspect load order, or fall back to another mapping. Unknown and
obsolete names fail closed instead of selecting a nearby mode.

| Mode | Decision owner | Unknown mutating call | Isolation |
|---|---|---|---|
| `manual` | person | ask | local for the exact approved proposal; otherwise retained |
| `guarded` | guard model, then deterministic fallback if unavailable | allow or deny with evidence | local for Guard consent; retained for deterministic rules |
| `dangerous` | explicit operator mode | run without approval, without file containment | unrestricted execution backend and unrestricted filesystem reach |

`dangerous` is the default: no model approval or human approval is requested.
`manual` and `guarded` require an explicit operator selection. A session may explicitly override the global mode;
subsessions inherit the mode but never inherit exact authorizations.

No approval choice may enter `dangerous`. Entering it is a separate explicit
mode change with confirmation and visible state.

### What `dangerous` Removes

`dangerous` means the operator has stopped being protected. It removes the
approval prompt, the command gate and every capability boundary that exists to
keep the run inside a working scope:

- file containment is removed: the allowed roots become the filesystem, and a
  declared write outside the working directory is no longer a route or
  ownership refusal;
- the working directory keeps one role only: it is the entry point for
  relative paths, instruction discovery such as `AGENTS.md`, and the default
  directory of a process. It is not a boundary, a permission scope or a limit on
  which directory a call may reach.

Exactly two things still apply, and neither of them is a question about
permission:

- **credential and secret patterns.** `che-files-deny-patterns` still refuses
  reads and writes of key material, private keys and environment files. This is
  the one retained boundary, and it is retained deliberately: it protects the
  operator's credentials rather than asking the operator's opinion, and a
  `dangerous` session should not be able to exfiltrate them by accident. Removing
  it is a separate explicit design change.
- **tool contracts.** A tool's own contract is not a boundary: a typed process
  still requires an executable and arguments rather than a shell launcher, an
  edit still requires an anchor that matches, and a write still requires the file
  to have been read in this run. These refusals are named with the `contract`
  class of Spec 029 and are unchanged by the mode. Disabled tools likewise stay
  disabled: that is session configuration, not containment.

Provider tool guidance states this observation boundary explicitly: existing
files require a native read in the current Run. Previous transcript reads and
process output cannot establish that observation. A file-not-read refusal calls
for a fresh native read before another dependent edit, not repeated edits or a
process-based rewrite. This describes the existing run-local contract; it does
not change restart adoption, evidence resolution or refusal thresholds.

Containment the operator has explicitly configured elsewhere — a remote or
isolated execution backend, a registered work target used as an entry point, a
Guard scope — keeps its own contract. `dangerous` widens the local filesystem
reach of the local backend; it does not silently rewrite another layer's
configuration.

## Exact Authorization Record

The unversioned authorization record contains exactly these authority-bearing fields:

```text
id
source
session_id
task_id
repository_id
operation
resource_set_digest
command_plan_digest
created_at
expires_at
remaining_uses
decision_evidence_id
```

The runtime and persistent representation contains exactly those fields. An
absent, duplicate, unknown, or malformed field is rejected instead of guessed
or migrated.

### Identity

- `session_id` binds the record to one concrete session.
- `task_id` is the active task id, then parent task id, then the session task
  identity. It is never a wildcard.
- `repository_id` is a SHA-256 identity derived from the canonical frozen
  project root. When no project root exists, the identity remains specific to
  that session and is never a wildcard. A missing session cannot create
  remembered authority.
- `operation` is the normalized typed operation when one exists, otherwise the
  exact tool id.
- `resource_set_digest` hashes the deterministic declared resource accesses.
  File paths remain file paths; directory normalization must not change their
  resource kind.
- `command_plan_digest` hashes the exact canonical tool id and prepared
  arguments, including normalized process plans.
- `decision_evidence_id` points to the permission event that created authority.

Every identity field must match. There is no prefix, subtree, glob, tool-wide,
directory-wide or similarity matching.

### Lifetime

- Session records live only in the session object and are never serialized.
- Persistent records live in `~/.che/authorizations.eld`.
- Session records default to an eight-hour TTL.
- Persistent records default to a twenty-four-hour TTL.
- Both default to 32 future uses.
- Matching requires `expires_at` to be in the future and `remaining_uses` to be
  positive.
- A successful match consumes one use before the side effect starts. The
  updated persistent record is saved atomically; a zero-use record is removed.
- Reauthorizing the same proposal replaces the record in one store. The same
  proposal cannot be stacked across session and persistent stores; an
  ambiguous duplicate state fails closed.
- Expired records are pruned and can never mint authority.

The limits are explicit configuration, not hints. Raising them changes the
amount of authority and therefore must remain visible in review.

### Native asynchronous preparation

A declared native asynchronous preparer may collect fixed read-only observations
before the outer decision, within that tool's validated ownership contract. It
never mutates or performs outbound access. The caller revalidates frozen capability
and identity, effects and scheduler resources before requesting approval of the
final enriched call. No preparer may manufacture consent or reuse another call's
receipt. Cancellation or late completion cannot start approval. Synchronous
prototype execution refuses tools requiring asynchronous preparation.

### Transient Outbound Receipt

An approved call whose prepared effects include `outbound` receives one
runtime-only receipt from the canonical asynchronous approval entry. The
receipt copies the exact session, task, repository, operation, resource-set,
command-plan and decision-evidence identities from the approved proposal. Its
three digests are canonical lowercase SHA-256 values, its lifetime is 60
seconds, and its registry is never serialized.

Names that resolve through mutable local state are insufficient authority on
their own. An outbound VCS proposal includes a secret-safe digest of the
configured remote target set and revalidates it immediately before claiming the
receipt. A changed target fails closed even when the remote name is unchanged.

The receipt is transport for the decision already made, not a second approval
or remembered grant. The execution adapter consumes it before minting one
opaque request-bound network token. The token repeats the exact identity and is
removed before validation, so a mismatch spends it. Request validation and
backend preparation consume the token before process creation; cancellation,
tool-start failure and request-preparation failure explicitly discard any
unconsumed receipt or token. Expired receipts are pruned on issuance.

The same receipt contract applies to explicit host outbound execution:
`local` with `network=true` consumes one receipt and one token, without a second
approval store or nested decision. The token freezes backend, policy, argv and
network intent alongside the exact identities and approved digests. `local` with
`network=false` retains its existing unrestricted host contract; the field does
not assert OS network isolation.

Durable execution metadata may retain the approval receipt id, exact digests
and permission evidence id for correlation. It never retains the receipt object
or network token. Retrying any outbound execution therefore requires a new
outer tool call and decision, but never an inner approval prompt.

### Storage

The persistent file is one unversioned ELD value with an atomic temporary-file
rename. Loading requires the exact current store and record fields and rejects
every other shape. There is no fallback parser and no dual read/write.

Tests always bind a private authorization file and disable persistence unless
the test explicitly verifies disk behavior. Running the suite must not alter a
developer's live authority.

## Decision Flow

Every registered tool declares one canonical permission description:
`sensitivity`, `effects`, and an optional call-specific approval predicate.
There is no parallel tool-ID allowlist or denylist that can disagree with that
description. Sensitivity is one of `public`, `project`, `personal`,
`correspondence`, `credential`, `network`, or `restricted`; effects are a
non-empty unique subset of `read`, `write`, `state`, `execute`, `outbound`, and
`destructive`. Registration rejects missing or unknown permission values,
unknown idempotency classes, and malformed capability-field declarations.
Approval entry points require the complete registered tool and reject bare IDs
or invalid permission metadata.

Typed process tools use their call-specific predicate to require exact approval
when any normalized stage directory or declared resource is outside the current
Session file boundary. Read-only effects do not suppress this requirement. A
contained read-only plan remains automatic; an unresolvable boundary enters
approval rather than acquiring authority. The never-allow floor and normal
manual/Guard decision flow still apply. This predicate neither executes the plan
nor grants filesystem resources.

One prepared call follows this order:

1. Resolve the effective mode and exact operation proposal.
2. Apply the local never-allow floor. It can refuse credential exfiltration,
   destructive roots, force-pushes, path escape and modification of the
   approval mechanism itself before any model request.
3. In `dangerous`, record and allow without an approval prompt.
4. Allow tools that do not require approval.
5. Match and consume an exact authorization.
6. In `guarded`, request a bounded structured verdict or use the documented
   deterministic fallback when the guard is unavailable.
7. In `manual`, ask the person.

The fast path before the mode-specific branch is shared by `manual` and
`guarded`. This keeps shadow samples representative of the calls a guard would
actually receive.

## Human Decisions

The manual prompt exposes only:

| Choice | Effect |
|---|---|
| `allow-once` | allow this call and create no record |
| `allow-session` | create an exact session record |
| `allow-operation` | create an exact persistent record |
| `deny` | refuse and create no authority |

There are no "allow tool", "allow command prefix" or "allow directory" choices.
Remembered choices require a concrete active session. A missing session is an
explicit error, never a shared `session:unbound` authority.

An explicit one-time person decision, a Guard approval and a matching remembered
human authorization override the ordinary command gate for that exact proposal
and preserve host execution semantics for that call. A deterministic rule
decision remains subject to the configured sandbox. `dangerous` applies host
execution semantics to every covered process call in the session.

## Human Shell Separation

The Emacs human shell entry keeps its own command whitelist:

- built-in exact or explicitly prefix-marked patterns;
- user-configured patterns;
- process-local patterns added by the human shell command interface.

That whitelist is not Agent authority, is not written to the authorization
store and is never consulted as an exact operation authorization. Adding a
human shell pattern cannot permit a model tool call.

## Evidence And Visibility

Every approval request and resolution is persisted through the normal session
event stream. The request carries the complete exact identity below. The
resolution correlates to it by `permission_evidence_id` and carries the result,
so the wire does not duplicate the full proposal. Across the lifecycle pair,
the bounded payload includes:

- tool, mode and argument count;
- exact operation;
- repository and task identities;
- resource-set and command-plan digests;
- decision, consent, reason and matched guard rule where applicable;
- authorization id when a record matched.

Creating remembered authority emits `authorization-created` with id,
operation, storage, expiry and remaining uses. The request panel renders that
event. It never renders a broad scope or pattern because neither exists.

The immutable run capability snapshot includes sorted authorization ids and
bounded `(id, expiresAt, remainingUses)` facts. Expiry or use consumption is
therefore observable capability drift at a continuation boundary.

## Interfaces

### `che-authorization.el`

| Interface | Contract |
|---|---|
| `che-authorization-match` | exact live proposal match only |
| `che-authorization-add` | add to explicit `session` or `persistent` storage |
| `che-authorization-consume` | decrement exactly one stored record |
| `che-authorization-revoke` | remove one owned record |
| `che-authorization-issue-receipt` | mint one short-lived exact outbound decision receipt |
| `che-authorization-consume-receipt` | spend one registered receipt before network-token minting |
| `che-authorization-discard-receipt` | revoke an abandoned registered receipt without executing |
| `che-authorization-clear-persistent` | clear only persistent exact records |
| `che-authorization-list` | display live records and bounded lifetime facts |

### `che-approval.el`

| Interface | Contract |
|---|---|
| `che-approval-authorize-async` | canonical asynchronous decision entry; returns consent, reason and optional outbound receipt |
| `che-approval-authorize` | synchronous entry only where asynchronous guard work is impossible |
| `che-approval-effective-mode` | resolve explicit session/global mode |
| `che-approval-rule-authorized` | optional explicit exact-match rule |
| `che-approval-command-consent-p` | true for one-time human, Guard, matching exact human authorization or dangerous consent |
| `che-approval-local-execution-p` | true when the exact call or whole session has explicit host execution authority |

## Acceptance

1. Two identical prepared calls in the same session/task/repository match one
   exact record; changing any identity field does not.
2. A different argument, normalized process plan, resource, task, repository
   or session requires a new decision.
3. Expired and zero-use records never match.
4. A match decrements one use; the final use removes the record.
5. Persistent consumption is atomically reflected on disk.
6. Session records are absent after session reload.
7. Old broad grant files are rejected with `che-authorization-invalid`.
8. Remembered decisions without a session fail explicitly.
9. No interactive action can create tool-wide, prefix or directory authority.
10. Human shell whitelist updates do not change Agent authorizations.
11. The never-allow floor wins over a person, guard or existing authorization
    and costs no model request.
12. Synchronous and asynchronous tool execution use the same authorization
    proposal and lifecycle events.
13. Request-panel events show exact authorization creation and consumption.
14. Capability snapshots change when authorization ids, expiry or remaining
    uses change, and expose no command, path or credential text.
15. The focused approval, guard, request-panel and capability suites pass with
    no write to live `~/.che` state.
16. Only an approved outbound call receives a receipt; cancellation, startup
    error, expiry and one successful claim all leave no reusable receipt.
17. One outer approval enables exactly one matching network execution without a
    second policy decision; request or metadata drift fails closed and spends
    the attempted capability.
18. Durable request and event records retain correlation evidence but contain
    neither the receipt object nor the opaque execution token.
19. A person approval, Guard approval or matching exact human authorization
    executes the covered process proposal with the same cwd, HOME, environment
    and network semantics as a normal host command; deterministic rule approval
    remains isolated.

Live model qualification is required only for the guard's structured verdict
contract. Exact identity, storage, expiry, use count and safety-floor behavior
are deterministic and must not spend model tokens.

## Native Workspace Publication

The closed vcs_publish operations require exact real outer consent even though
native queries and ownership validation succeed. Restricted sensitivity and
non-idempotent classification prevent the automatic read path. A deterministic
rule decision cannot publish. The push runner claims the exact outbound receipt
at entry into its one request token before the caller discards the outer receipt;
subsequent asynchronous local prechecks cannot reuse or mint that authority.
Failure or cancellation revokes an unconsumed token. Native resources are the
exclusive owned workspace and source-repository identities, not a general shared
metadata write root. Spec061 defines the complete mutation/postcondition contract.

## Native Pull Request Creation

Spec062 adds closed pr_publish creation with exact real outer consent, one-use
outbound authority and the existing exclusive owned resources. It uploads only
bounded literal PR metadata to the canonical observed GitHub repository.
General process publication remains unavailable. Local signature and submitted
PR URL are not remote-head or delivery acceptance; independent readback is required.
All preparation and execution remain asynchronous and cancellable.

## Native Review Threads

For the closed PR state tools, Specs064/065 define a validated bounded Guard
adjudication view separating the local read precheck from the outbound operation.
This display is not the authorization proposal: exact consent and one-use receipts
continue to bind the complete original normalized plan and digest. Invalid seals
or membership cannot be projected as validated facts.

Spec064 adds closed pr_threads read and pr_thread_resolve for an explicit set of1..16 actually observed
unresolved threads in the requested review-closure Task. Native membership binds
Session/Task, canonical repository, workspace, signed published HEAD and number.
This is a separate scoped native allow; the general CLI allowance remains read-only.
Guard adjudication, when enabled, precedes issuance of a distinct exact one-use receipt, and native
execution rechecks membership and consumes its observation before an effect can
start. Its exact receipt binds the entire ordered threadIds selection. A partial
set acknowledgement remains unknown; no whole-set or suffix retry is allowed.
A fresh read verifies every selected id after submitted or unknown. Spec064 also permits one pr_thread_reply to an observed unresolved thread,
with the captured viewerLogin as expectedActor and a sealed literal body. It consumes
its observation separately from resolution. A submitted ACK requires independent
pr_threads readback by exact commentId; it does not close the finding. No arbitrary
thread IDs, generic comments, formal reviews, merge, credential changes or protection
bypass are allowed. Configured dangerous consent does not require model adjudication.

Spec066 adds actual workflow-run observation and one replay of a completed
pull_request_target run for the active Task's explicitly verified workflow purpose.
Bound process-local membership binds Session/Task/workspace/repository/PR/HEAD,
run/path/attempt and requires a separate exact one-use receipt. Replay executes
the original actor privileges and workflow side effects; unrelated merge/deploy
purposes remain refused. Submitted or unknown outcomes require fresh readback,
without automatic retry or a claim of remote HEAD/attempt compare-and-swap.

Spec067 separates system-validated native observations from untrusted proposal
values. Only workflow replay may expose its active Task's bounded directly
captured user request for purpose adjudication. The request is data, never Guard
policy; absent/foreign/corrupt evidence cannot establish purpose. General calls
still expose no task text or conversation history. Exact authority is unchanged.

## Signed native integration

Spec061 `vcs_publish integrate` extends the exact native outbound protocol with
signed fast-forward landing to an observed default branch. An explicit old-object
lease, ancestor proof, bounded all-commit signature validation and published
source tracking identity are required before and after exact consent. Existing
owned workspace/repository locks, async cancellation and one-use outbound receipt
remain authoritative. This grants no generic process metadata or policy mutation.
