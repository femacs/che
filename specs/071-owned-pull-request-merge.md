# Owned pull request merge

Extend the native programming workspace surface with `pr_merge_inspect`,
`pr_merge` and `pr_merge_status`. Existing creation, ready, threads and checks
retain their separate contracts. All preparation/execution remains asynchronous,
cancellable and bounded through the existing owned native PR pipeline.

Inspection takes workspaceId, expectedHead, remote, branch and number. It reads
the exact canonical repository's REST PR metadata with a fixed JSON projection,
including stack membership. Regular PRs may target an observed nondefault branch;
this alone is not host-managed stack membership. A non-null host stack object is
still refused because its merge can affect other PRs. Exact PR number, repository,
published HEAD and feature branch must match at either default or nondefault base.
Valid identity drift returns conflict with the closed identity-changed reason.
Matching OPEN/non-draft regular PRs produce ten-minute, one-use
membership bound to Session, Task, Run, repository, workspace, HEAD and number.
This is identity evidence, not a declaration that CI or reviews passed.

Merge takes the same fields plus observationId and method (`merge`, `squash`).
Hosted rebase submission is refused before
any outbound effect: the host rewrites commits without preserving their signatures.
This replaces the former three-method submission contract. Status reconciliation
still accepts the documented external `rebase` result for already issued requests.
A repository requiring rebase uses Spec061 native signed fast-forward integration
after local signed rebase and independent current checks/review decisions;
general process commands must not bypass this native refusal. A successful hosted
merge is not proof of the resulting commit signature; inspect that signature
independently before declaring signed delivery complete.
Exact native consent and one-use outbound authority are still required;
dangerous mode uses its existing deterministic consent, never an AI judge by
default. Membership is consumed before the effect. Local ownership, published
tracking HEAD, canonical repository and signature are rechecked. The fixed
GitHub async merge request carries sha=expectedHead, merge_action=default and
bypass_rules=false. No admin bypass, queue bypass, branch deletion, approval,
credential change, commit text, arbitrary URL or automatic mutation retry.
GitHub checks its repository rules when executing the merge, not when accepting
the async request. Remote base identity has no atomic precondition and remains
a point-in-time observation. A base retarget requires renewed inspection.

The response retains bounded documented pending/merged/enqueued/failed details.
Command success is `submitted`, not independent merge verification. Status read
takes the same scope plus the UUID returned by submission, uses only the exact
repository/PR endpoint and validates the pending expected HEAD. It cannot mutate
or grant merge authority. UUIDs remain ordinary owning transcript evidence.
Pending and enqueued are not merged; unknown effects must be reconciled rather
than resubmitted. Independent `pr_inspect` of the exact HEAD and MERGED state is
required before completion. This does not prove deployment or programming E2E.

Provider contract: https://docs.github.com/en/rest/pulls/pulls#merge-a-pull-request-asynchronously
and the current official `pull-request-merge-async-result` OpenAPI component.
The fixed API version is2026-03-10; optional bypass_rules in pending responses
defaults to false, and true is always rejected.

Inspection and status reconciliation follow Spec063 read-only admission: an
unsigned published HEAD remains observable. Merge submission still independently
verifies a valid signature; observation membership cannot bypass that check.
