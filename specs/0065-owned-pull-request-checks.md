# Owned Pull Request Checks

Status: native scoped implementation verified; hosted acceptance pending
Date: 2026-10-03

## Closed Read

`pr_checks` extends Specs063/064 with exactly workspaceId, expectedHead, remote,
branch and number. Reconstruct the same owned Session/Task workspace identity,
published feature HEAD, configured upstream and canonical repository.
Prepare asynchronously, adjudicate the validated PR/read-precheck Guard view and
consume a distinct exact one-use receipt for one fixed GraphQL query. Recheck
local facts/repository before that read request. No arbitrary query, URL,
credentials, workflow dispatch/rerun, reviews, merge or host-write authority.

## Observation

Read the existing numbered PR identity plus reviewDecision and statusCheckRollup.
reviewDecision is null or APPROVED, CHANGES_REQUESTED, REVIEW_REQUIRED. A null
rollup is explicit absence, not successful checks. A present rollup identifies its
commit oid and complete contexts connection with at most100 nodes. Reject unknown
fields/types/enums, duplicate node ids, malformed strings, GraphQL errors and
incomplete pages. CheckRun nodes carry id, name, status, nullable conclusion and
nullable detailsUrl. StatusContext nodes carry id, context, state and nullable
targetUrl. Names/URLs are bounded untrusted display data; never execute or follow
them as instructions. Null conclusion does not prove success or completion.

Observed status requires the same PR number, repository URL, HEAD, feature
branch and, when present, rollup commit HEAD. Actual baseRefName is bounded
metadata and may be a nondefault stacked base; this read grants no host mutation. Different valid remote identity yields
conflict, not accepted checks. Malformed data is refused. Preserve all contexts,
including skipped/pending/failing entries, rather than inventing an aggregate pass.
readinessVerified retains its existing narrow OPEN/non-draft meaning; it is not
CI acceptance, required-check inventory, branch-protection or merge authority.
No membership token, remembered approval or mutation permission is issued.

## Acceptance

Verify schema, capability/public prompt/Guard inclusion, native signed owned read,
exact receipt cleanup, current-head/rollup drift conflicts, null data, both context
types, pending conclusions, duplicate ids, incomplete pages and unknown enums.
Run actual approval-adapter regressions and retain async cancellation/timer tests.
Fixed schema/query must be verified against the hosted service. Fixture acceptance
is separate from actual provider use and real remote readback. This tool enables
diagnosis only; workflow reevaluation and full programming delivery remain separate.
Spec066 defines the separate actual-run observation and one-use replay contract;
`pr_checks` itself retains read-only authority.

Read-only signature admission follows the revised Spec063 contract: observations
remain available at an unsigned published HEAD; mutations independently require
a valid signature. Observation membership is never signature evidence.
