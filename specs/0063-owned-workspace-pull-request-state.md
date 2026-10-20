# Owned Workspace Pull Request State

Spec065 adds a separate closed `pr_checks` observation for reviewDecision and
complete bounded current-HEAD check contexts. It preserves this ownership and
receipt protocol without extending `pr_inspect` into check or merge authority.

Status: active; native scoped acceptance verified; real provider acceptance pending
Date: 2026-10-02

## Boundary

Add closed `pr_inspect` and `pr_ready` tools beside Spec062 creation. General
process tools derive file effects from declared paths and cannot accurately model
hosted PR mutations. Never declare fictitious file writes to obtain host access.
No credential copying, global sandbox change, dangerous-mode switch or synchronous
UI request is part of this contract. Spec061/062 ownership and creation stay intact.

## Closed Identity And Admission

Both tools accept exactly workspaceId, expectedHead, remote, branch and number.
Number is a positive integer at most2147483647; expectedHead is a full object ID.
Session-owned active worktree, frozen target, Git registration, current HEAD,
configured published nondefault upstream, remote/default topology and one canonical
GitHub push URL are observed locally before consent. No model repository, URL,
argv, executable, token, environment, reviewer, merge or deployment field exists.
A normalized plan binds operation, complete proposal, native facts and repository.
Changing operation, number, facts, ownership or digest refuses.
Preparation refusals retain a closed diagnostic cause for recognized structural
validation failures: identity-changed, publication-identity-changed,
repository-changed, head-changed, invalid-observation, invalid-push-observation
or conversation-observation-invalid. The latter retains the existing refusal
for absent, stale or foreign conversation membership.
Unrecognized exception text becomes unclassified. Raw exception text, arguments,
credentials and repository output are never returned through this diagnostic.
These codes describe failure only; they grant no admission, retry or authority.

After exact consent, repeat local observations before one cancellable authenticated
host request. Read-only state, thread, check, workflow, merge-status and conversation
observations do not require commit signature verification. This replaces the shared
signed-read precondition in the native observation extensions: a host-generated
unsigned HEAD must remain diagnosable without creating a new commit. Observed
identity, membership or readiness is not evidence of a valid signature. Every
write operation still independently verifies the commit signature before its host
effect; a successful read cannot bypass this requirement. Creation and publication
retain their signed-commit contracts. Every request claims its own existing
one-use receipt and explicitly declares outbound access. No network query occurs
in preparation and no consumed receipt authorizes a second request. All subprocesses
have bounded output, deadlines and private-group cleanup; callbacks never wait.

## Observation

`pr_inspect` is restricted read/outbound and read-only. Fixed `gh pr view NUMBER
--repo REPOSITORY --json number,state,isDraft,headRefOid,headRefName,baseRefName,url`
returns only those bounded structured fields. Repository URL/number, expected HEAD,
feature branch must match. Read-only pr_inspect, pr_threads and pr_checks return
the actual bounded baseRefName, including a nondefault stacked base. Base is
observed metadata, not a grant to retarget, resolve, mark ready or merge. Write
operations retain their separate contracts: ready/thread resolution keep their
default-base constraint; Spec071 merge inspection accepts the observed base of
an ordinary PR, including a nondefault branch, and merge requires its one-use
membership. Host-managed stack membership remains unsupported there. Valid
identity drift in repository, PR number, HEAD or feature branch returns
conflict, not successful inspection. Malformed/oversized output, process failure or
lost/cancelled response provides no accepted observation. The result is a point-in-time
observation, never a CAS token, merge permission or review/CI verdict. Only a matching
OPEN observation with isDraft false verifies readiness at that observation time.

## Conflict Identity Evidence

A valid host response for the exact approved repository URL and PR number may
conflict in HEAD or branch. Read-only pr_inspect, pr_threads, pr_checks and
pr_merge_inspect then return a separate `conflictObservation` containing only
number, state, isDraft, headRefOid, headRefName and baseRefName. This bounded
identity diagnostic preserves the observed MERGED/CLOSED state even when a
feature branch has subsequently advanced. It contains no comments, checks,
workflow data, URL, membership token or accepted observation.

Repository/number mismatch, malformed output and pre-host refusal expose no
conflictObservation. Status remains conflict; observation/observationId remain
null and readinessVerified remains false. No membership is recorded and no
retry, retarget, mutation or completion is authorized. Recovery must reconcile
these facts and submit a fresh request under the existing ownership contract.
This replaces silent omission of all valid same-PR identity facts on conflict,
without widening any read or write admission rule.

## Readiness

`pr_ready` is restricted read/write/outbound and non-idempotent. Fixed `gh pr ready
NUMBER --repo REPOSITORY` changes only the selected PR's draft state. The model must
first inspect that PR successfully at its expected HEAD, then independently inspect
after submission. Readiness has no server expected-head CAS: local ownership and
signature checks cannot prevent concurrent remote drift. The user/Guard approves
the numbered PR operation, not an atomic SHA-conditioned change.

Exit success means submitted, never verified readiness or completed delivery.
Once the request can have started, failure, malformed result, timeout or cancellation
has unknown effect; inspect before another mutation. Pre-effect refusal remains
refused. No automatic retry, merge, reviewer request or protection bypass. Raw stderr,
credentials and arbitrary hosting output never enter tool results. Neither a refusal
nor unknown outcome satisfies a required ready postcondition or permits Task completion.

## Acceptance

Closed grammar and frozen public schemas; both languages' programming prompt; native
capability inclusion and review-profile exclusion. Real signed owned fixture verifies
one outbound request, exact receipt, fixed argv, host backend, consumed authority,
observation identity conflicts, local drift and mutation signature refusal, unknown mutation outcome
and output redaction. Delayed command leaves timers responsive, cancellation cleans
only its owned process tree and fences late callbacks. Actual provider ready/readback,
real review jobs and business end-to-end delivery remain separate acceptance tiers.

Spec064 extends this boundary with scoped complete review-thread observations and
actual-observation membership for one thread resolution; it does not widen the
creation, readiness, merge or general process contract.

## Thread count projection

A successful complete `pr_threads` observation returns `threadSummary` before
long comment bodies, with observed headRefOid, threadCount, resolvedCount and
unresolvedCount. Counts use the unique validated thread collection, including
outdated threads; they do not count repeated transcript copies or substitute
for code verification. Refused/conflicting/incomplete responses produce no
summary. This adds no host request, model call or authority. The complete validated
collection and resolution membership remain unchanged; model-facing index and
comment projections follow the bounded Spec064 read contract.

Current-HEAD and published tracking-HEAD checks also expose head-changed at their
local observation phase before consent/host access. Preparation diagnostics identify
local workspace HEAD versus local published tracking HEAD explicitly, and say
that no hosted PR metadata has been read. This is a typed native
conflict, not a diagnosis of work-target loss. Unclassified validation exceptions
remain closed generic refusals; no raw output is returned or authority added.
