# Owned Workspace VCS Delivery

Status: scoped native tool and one real supervised delivery verified; whole-product acceptance incomplete
Date: 2026-10-02

## Problem And Replacement Boundary

A linked workspace owns its checkout and index, while its object database and
configured remotes live in shared source metadata. General process writes remain
confined to their existing boundary; declaring that shared directory cannot
silently grant it. Read-only VCS tools remain read-only. This design adds one
closed `vcs_publish` tool, not a shell exception, general metadata write root or
new approval mode. Specs012/013/023/038 must receive the complete corresponding
contracts before the implementation is activated. No pending persistence source
is installed as part of delivery.

## Explicit Feature Publication

Push has two explicit target classifications under the same closed operation.
With complete configured upstream observations, targetRef is that upstreamRef
(including renamed local branches). When both upstream config keys are proven
absent by local Git exit1, targetKind is explicit-feature and targetRef is the
validated proposal branch under refs/heads. Absence is recorded as nil, never
invented as a configured upstream. Partial configuration or any other read error
refuses. No branch or upstream configuration is created or changed by this tool.

Every frozen facts object includes targetKind and targetRef. Commit stores both
as nil. Push observes the configured remote URL digest and known remote default,
rejects a default target in either classification, reobserves all facts after exact
approval and sends the signed expectedHead to targetRef with an ordinary push.
Signature, ownership, receipt, drift, cancellation, non-fast-forward and unknown
effect contracts remain unchanged. This replaces the configured-upstream-only
restriction in this spec and corresponding native-publication clauses elsewhere.

## Closed Operations

`commit` accepts exactly operation, workspaceId, expectedHead, paths and message.
`push` accepts operation, workspaceId, expectedHead, remote, branch and optional
expectedRemoteHead. `integrate` accepts exactly operation, workspaceId,
expectedHead, remote, branch, sourceBranch and expectedRemoteHead.
Unknown, duplicate or operation-inappropriate fields fail. Head is a full Git
object ID; paths are bounded literal repository-relative leaves, not patterns,
options, directories, metadata paths or parent escapes. The message is bounded
literal text, never an argv fragment. Remote is one configured name, never a URL.
Branch is one fully validated branch name, never a refspec or force option.

Synchronous preparation fixes grammar, ownership and scheduler resources. The
native asynchronous preparation hook then obtains fixed read-only Git facts
before the exact outer approval; it never writes or contacts a remote. Final
normalization rejects resource/effect/identity drift.

Preparation freezes Session/Task/target/snapshot/workspace identity, canonical
checkout, source root, gitdir/commondir topology and plan digest. Push also freezes
configured target digest and exact upstream/default-branch facts. The model does
not supply metadata roots, argv, policy, consent or signing arguments. Prepared
plans are reconstructed and compared against the closed grammar before use.

The source root may itself be a linked worktree. Resolve its `.git` marker and
`commondir` through the same bounded native metadata parser used for the owned
checkout. The owned checkout must still name the same canonical common directory,
have its gitdir below that directory's `worktrees/`, and retain its exact backlink.
A `.git` file is not the shared metadata directory. A different source common
directory or changed owned backlink refuses publication.

Guard receives these reconstructed preparation facts in a separate
system-validated publication view; literal paths, message and operation proposal
remain untrusted request data. The view identifies completed read-only ownership,
registration, topology, HEAD and push configuration checks. It explicitly labels
signature verification, exact consent/receipt and execution revalidation as still
pending. No prepared view grants authority or implies a remote effect. Missing
observations do not yield a validated view; malformed seals or changed ownership
refuse before the model adjudication request.

## Authority And Scheduling

Only the active registered workspace owned by this exact Session may mutate.
Spec018 lifecycle states owned-active and dirty both retain active ownership;
publication accepts either while still rechecking topology and registration.
A foreign, released, missing, retargeted or unregistered record fails even under
an unrestricted mode. Native checks use the actual workspace record and frozen
route, not an invented association inferred from a similar path. Preparation
publishes exact repository/workspace scheduler resources, matching the lifecycle
tool's existing resource identity. Mutations acquire an exclusive repository and
workspace scope; unrelated file tools retain their normal path checks.

Every operation requires a real exact outer decision. The specific Guard effect
rule permits this closed native protocol; generic arbitrary Git writes remain
outside it. Deterministic fallback cannot authorize publishing. Refusal, unknown
or missing authority has no effect. Explicit host execution preserves normal
signing and authentication without exposing credential values in plans, logs or
results. No helper may install keys, edit credentials or disable hooks/checks.

## Signed Commit State Machine

All Git work uses asynchronous durable argv execution, with literal pathspecs:

1. Revalidate ownership/topology and exact current HEAD.
2. Require an empty pre-existing index; preserve unrelated staged work by refusing.
3. Stage only the declared leaves. Deletions must name tracked paths. Metadata
   paths and pathspec expansion are rejected before execution.
4. Recheck HEAD, staged path set and nonempty change. Candidate staged paths must
   be a subset of the exact approved set; no additional file may be committed.
5. Execute `git commit -S` with the bounded literal message. Failure stops;
   unsigned fallback, amend, reset and disabled verification are unavailable.
6. Verify the new commit signature, exact parent and committed path set before
   returning its object ID. A postcondition failure cannot authorize publishing.

Partial staging or a created-but-unverified commit remains visible and is not
rolled back or relabelled successful. An index or hook race is not a transaction
that these prechecks eliminate. Native Git locking and the repository scheduler
bound cooperating writers; external effects require postcondition verification.
No source checkout HEAD or index is intentionally changed by a detached workspace
commit. Signing unavailability is a hard failure, not a reason to relax the tool.

## Feature Publication

Push accepts a configured nondefault upstream or an explicit feature target when
both local upstream keys are proven absent. The configured remote HEAD must be
known and differ from targetRef, and its identity is frozen/revalidated. Partial
upstream configuration refuses. Remote or target classification changes invalidate
the plan. Local configuration is an observation, not proof that remote default
metadata can never change; actual service review/protection remains independent.

With a configured upstream, the proposal branch identifies that local branch and
its observed merge ref is the target even if renamed. With explicit-feature,
targetRef is exactly refs/heads plus the validated proposal branch. The facts
retain the actual absent upstream fields; no local config or branch is fabricated.

The exact local HEAD must equal expectedHead and have a verified signature. Push uses `git push --porcelain <remote> <object>:<sealed-targetRef>` by default.
An explicitly supplied `expectedRemoteHead` selects an exact feature replacement:
`--force-with-lease=<sealed-targetRef>:<expectedRemoteHead>`. It must be a full
object ID, is part of the approved proposal/digest, and is never inferred from a
tracking ref. Git atomically rejects a changed or missing remote branch. An all-refused
`stale info` porcelain response is `refused/lease-conflict-refused`; mixed, missing
or inconclusive effect evidence remains unknown. Only
that observed nondefault feature target can be replaced; default integration,
unconditional force, wildcard, deletion, tag and alternate URLs remain excluded.
A refusal remains a refusal; never retry automatically. A user-authorized signed
local rebase may publish with this explicit lease without weakening signature,
workspace ownership, exact consent, or independent remote readback requirements.
This revision replaces only the previous blanket lease prohibition. Git success must be reported separately from remote review,
CI, PR merge, deployment and command programming acceptance.

An outbound operation consumes the existing exact one-use receipt and binds its
Session/Task/resource/command digests to the durable execution. Spec023 host outbound
requests record declared outbound intent while retaining honest unrestricted
backend facts. This cannot silently reuse a restricted-policy token or mint another
approval store. Expired/lost receipt fails before publication. Any additional
network reconciliation needs its own normal outer decision.

## Cancellation, Recovery And UI

Every subprocess is cancellable and has a deadline. Owned host
process-group cleanup uses the measured Darwin pipe capability without UI
event-loop waits; unsupported cleanup fails before subprocess creation. Timers,
filters and callbacks retain only this operation's identity. Cancellation and
late callbacks cannot affect another workspace, attempt or user process.

After uncertain completion, inspect local HEAD/index or exact remote refs through
the normal native query path before replaying any effect. Process exit, timeout
or lost callback is not evidence that no commit/ref update occurred. Reuse the
existing Task/Execution/Session records; no parallel journal or inferred receipt.

Results are bounded JSON with operation, workspaceId, execution IDs, status,
verified object ID or precise failure/unknown phase. They never contain raw
remote URLs, environment values, credential paths or full signer output. Local
upstream config reads exiting1 identify the absent remote/ref field; other
execution states remain distinct. Preparation wrappers retain these closed
causes instead of discarding them or inferring a network failure. Existing
execution lifecycle events provide stage/progress evidence; added events require
wire/UI completeness coverage. No whole-buffer redraw or synchronous Git process
belongs in preparation, callbacks or the production UI path.

## Acceptance Before Exposure

- Native linked workspace commit/signature/parent/path and ordinary feature push.
- Foreign/stale workspace, changed metadata topology, stale HEAD/remote digest,
  invalid fields/pathspec/options and default-branch publication refused.
- Pre-existing unrelated index preserved, staging failure and signing failure
  retain honest partial evidence; no unsigned fallback or automatic rollback.
- Ordinary non-fast-forward failure preserves remote state; exact receipt is
  consumed once and expired/replayed/foreign receipts cannot publish.
- Delayed subprocess, cancellation, private-group cleanup, independent event-loop
  responsiveness and late callback ownership are measured, not timer-only claims.
- Public tool inventory, closed schema, both shipped prompt languages, normalized
  approval/resource facts and snapshot identity all agree before exposure.
- One actual supervised workload signs/pushes its retained verified diff through
  this native tool, then reads exact remote head and CI/review evidence.

The private local probe `tests/spike/20261002-owned-vcs-delivery.py` establishes
Git feasibility only: linked metadata, real signature verification, detached
commit preserving source HEAD/index, ordinary push, unchanged default branch,
non-fast-forward refusal and signing failure without a new HEAD. It does not
accept the tool, network permission, cancellation, GUI or production workload.

## Scoped Real Acceptance

On candidate05750fe1, one actual supervised retained workload completes native
Guard-approved signed commit and ordinary configured feature push. Signature,
exact declared files, unchanged source HEAD/index and independent remote head
agreement are verified. Task/Plan complete; physicalexit0. CI/review status is
read independently and pending/skipped outcomes remain incomplete. See the
native-vcs-live-acceptance stage record; no GUI or whole-product claim.

## Closed HEAD mismatch diagnostics

Local current-HEAD and published tracking-HEAD mismatches retain the existing
refusal, with cause head-changed and the exact observation phase. Their native
validator raises a typed conflict; the asynchronous pipeline must not collapse
it into postcondition-refused. Unclassified validator faults still use the
closed generic cause and never return raw exception or command output. A
classified conflict grants no approval, retry, mutation or target rebinding.

### Ordered Session publication for workspace transitions

Workspace metadata, working directory and project root are one asynchronous
Session transaction. Live metadata remains unchanged until commit acknowledgement
and publication CAS succeed. The workspace tool completes only after this
adoption; its returned observation reflects the adopted state.

Release first commits Session references away from the owned path. Only that
transaction's continuation may remove the worktree; released metadata is then
committed before tool completion. Cancellation or publication conflict before
this acknowledgement must leave the physical path intact. Failed publication
never replays an already executed Git transition. Ownership records remain
available for explicit reconciliation of partial effects.

This contract covers ordered Session storage, not asynchronous Git observation
or lifecycle commands; their remaining synchronous process calls are an open UI
responsiveness limitation.

## Signed fast-forward integration

This revision replaces the blanket default-target exclusion only for the closed
`integrate` operation. Commit and feature push retain their existing boundaries.
Integrate names an already published signed HEAD, a distinct literal sourceBranch,
the observed default branch, and a full exact old default object. The caller must
have explicit user authorization for landing; project checks and review decisions
remain the owning agent's independent obligations. It does not invent approvals,
change repository rules or authorize unsigned hosted rebasing.

Local async preparation freezes targetKind=signed-integration, targetRef=the
literal default ref, absent upstream fields, remote URL digest and defaultRef.
It requires the local published source tracking ref to equal expectedHead, proves
expectedRemoteHead is an ancestor, bounds the new range to 1..256 commits and
verifies every new commit signature (Git G/U accepted; every other status refused).
All preconditions are rerun after exact consent before the one outbound effect.
The target uses an exact old-object lease, so an intervening default update cannot
be overwritten. Ancestry plus this lease permits only a signed fast-forward;
there is no base reset, new merge object, hosted rewrite, or unconditional force.

A source tracking ref is local point-in-time evidence; it is not an atomic hosted
PR-head condition. The owning agent must read current PR/head/checks before and
independently read the remote default, source and PR MERGED state after landing.
Git success alone is not PR merge, CI, review or deployment acceptance. GitHub may
mark a PR merged when its commits become reachable from base; this is verified
by independent hosted state, never simulated with a close command. Repository
rules remain server-enforced; a rejection is not a grant to change policy.

https://docs.github.com/en/pull-requests/reference/pull-request-merges
