# Owned Workspace Pull Requests

Status: active; native implementation verified; real provider acceptance pending
Date: 2026-10-02

## Replacement Boundary

Add one closed native `pr_publish` tool for creating a GitHub pull request from
an already published Session-owned feature branch. This extends delivery beyond
Spec061 without changing its commit/push grammar, general process tools, review
profiles, approval modes, storage engine or graphical installation.

## Closed Creation Contract

Exactly workspaceId, expectedHead, remote, branch, base, title, body and draft.
ExpectedHead is a full Git object ID. Workspace ownership, frozen route, native
Git topology, registration, HEAD, configured upstream and nondefault head follow
Spec061. Base must equal the locally observed configured remote default branch;
this observation is not an atomic remote default or branch-head guarantee.
Title is nonempty literal text up to256bytes; body is literal text up to8192bytes;
NUL is refused and draft is an explicit JSON boolean. No argv, URL, attachment,
reviewer, label, project, shell, merge, ready or deployment field is accepted.

Only one canonical github.com push URL may identify the repository: SSH scp
form git@github.com:owner/repo.git or HTTPS without userinfo/query/fragment.
Repo identity is derived from local native observations, never supplied by the
model. Noncanonical, multiple, credential-bearing, enterprise or local remotes
refuse. This initial provider support is explicit, not a guessed fallback.

Native async preparation collects local observations before exact approval.
Execution repeats ownership/topology/head/upstream/default/remote observations,
verifies the signature and refuses drift before effects. Exclusive workspace and
repository resources match native publication. All subprocesses are cancellable,
have a deadline and require measured private-group cleanup. No UI waits.

## Remote Authority And Outcomes

Restricted, non-idempotent read/write/outbound classification requires exact real
outer consent. Claim the existing one-use receipt for one durable host request;
no new receipt store or deterministic allow path. Fixed argv calls `gh pr create`
with explicit repo, head, base, title, body and draft. Explicit head prevents gh
from prompting to push or fork. Never refresh credentials, change config, install
keys, request reviewers or disable repository protections. Only bounded literal
PR description content is uploaded; no file attachment or implicit commit fill.

A successful native command and matching single PR URL mean `submitted`, not
verified remote HEAD, review, CI, merge or deployment. There is no SHA precondition
in gh PR creation; concurrent remote drift must be detected by a separately
approved read of the returned PR, its repository/base/head/SHA/draft and checks.
A failed/timed-out/cancelled effect is unknown: read existing PRs before another
creation. No automatic mutation retry or rollback. Existing-PR refusal is not
absence. Output omits raw stderr, credentials, remote URL and signer text.

## Acceptance

- Closed grammar, ownership, foreign/stale/default/base/remote drift refusal.
- Frozen snapshot/public schema, programming-only capability and accurate prompts.
- Exact receipt consumed once; no missing/fallback/expired/foreign authority effect.
- Native signed fixture plus fake hosting CLI verifies fixed argv and submitted
  semantics; failures and malformed URLs remain unknown, not completed.
- Delayed native process leaves timers responsive, cancels only its process group,
  retains foreign processes, and fences late callbacks.
- Local installed gh help establishes explicit-head no-push/no-fork contract.
  Fixture success is not real provider acceptance: one supervised actual creation
  and independent remote identity/SHA/CI readback remain required.
