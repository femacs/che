# Owned Workflow Run Reevaluation

Status: construction; actual hosted acceptance pending
Date: 2026-10-03

## Identity And Read

`pr_workflow_inspect` extends the five Spec063 identity fields with runId and
workflowPath. runId is a positive exact JSON integer; workflowPath is a bounded
literal `.github/workflows/NAME.yml` or `.yaml`, without traversal. One fixed
canonical repository REST GET, with a fixed output projection, observes the run's
id, workflow id/name/path, event, head SHA/branch, status/conclusion, attempt,
repository/head repository and bounded associated PR identities. No supplied URL,
query/program, log/artifact download or credential change is allowed.

Accept observation only when run id/path, canonical repository/head repository,
published expected HEAD/branch and exactly one associated numbered PR
head/base identities match this owned Session/Task scope. Valid identity drift
is conflict, malformed/duplicate/incomplete output refused. The default runBinding=owned-pr accepts only a completed pull_request_target
run for replay. An explicit runBinding=repository instead requires runHead and
runBranch to match the actual same-repository run; runBranch must be the observed
default branch and event must be workflow_run. This supports downstream evaluator
workflows whose own SHA belongs to the default branch. This binding makes no
associated PR, upstream-event, gate-success or readiness claim. The active Task
must independently verify the workflow purpose and its relationship to the goal.
Only a completed matching run yields process-local replay membership.
The scope includes Session/Task/repository/workspace/HEAD/upstream/PR/run/path/runBinding/runHead/runBranch;
bound retention32 and lifetime600seconds. No guessed check id/URL yields authority.

## Replay

`pr_workflow_rerun` adds observationId and expectedAttempt to the same fields.
Require actual scoped membership, exact observed attempt and completed event
before approval and again before execution. The active Task must explicitly
request this workflow replay and verify its intended role from project rules and
workflow source. Guard sees the actual bounded observed workflow identity beside
the validated read-only local precheck. Generic remote CLI permissions stay read-only.
Spec067 defines the system-validated evidence section and directly captured user
request provenance needed for this purpose decision; Task ids alone prove no intent.

One distinct exact one-use receipt authorizes one fixed REST POST to that run's
rerun endpoint, with no debug, dispatch, inputs or environment parameters. Recheck
native ownership/signature/published HEAD/repository, consume membership before
the effect may start and accept only HTTP201 acknowledgement. Success is submitted,
not completed. Possibly started failed/cancelled/malformed output is unknown;
fresh inspect/readback precedes any further decision, never automatic retry.

GitHub replays the original event SHA/ref and original actor privileges. This
executes the observed workflow and its declared side effects; it is not blanket
merge/deploy/comment authority. Refuse unrelated workflow purposes. No remote
HEAD/attempt CAS exists; concurrent remote changes remain a reported limitation.
The caller independently reads current PR checks before replay and afterwards.
workflow_run requested does not fire for reruns; consumers need their actual
in_progress/completed event behavior verified. Replay does not prove a refreshed
gate, human approval, branch-protection acceptance, deployment or full delivery.

## Acceptance

Verify fixed schema/argv, actual signed owned fixtures, HTTP201 and unknown
outcomes, independent readback, scopes/attempts/expiry/duplicate ids/foreign HEAD
refusal, one-use cleanup, consume-before-start and actual approval adapter payload.
Retain measured native cancellation/timer/foreign-process checks. Verify hosted
API and event semantics before construction; fixture results are not actual
provider/remote execution. Never mutate a business repository from the controller.

Read-only signature admission follows Spec063; replay still independently
requires a valid signature before any host effect.
