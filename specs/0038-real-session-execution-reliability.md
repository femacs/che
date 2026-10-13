# Real Session Execution Reliability

## File Replacement Case Semantics

`files_replace` matches case-sensitively in both literal and explicitly selected
regexp modes, independent of editor case-fold settings. An `all` selection must
not include differently cased text. Existing whitespace/Unicode/indentation
fallback selection remains case-sensitive and keeps its reported match mode.
The replacement preserves the supplied casing; regexp capture expansion must
not capitalize the replacement from the matched source. Ambiguity, count,
line-hint and observed-version fences remain unchanged. This replaces ambient
editor case folding and automatic replacement capitalization, not the existing
pattern or capture syntax.

## Recursive Content Search Execution

Sealed context tool calls are decoded through the canonical JSON normalizer
after Session decoding. Lisp symbol field names produced by that decoder do not
change the JSON field identity. Duplicate canonical keys, unknown fields and
invalid IDs remain rejected; normalization grants no effect authority.

`files_find` executes traversal, bounded file reads and language-neutral matching in an
owned native Emacs child. The parent validates the root and captures search
settings, starts the worker and returns immediately; it does not scan files or
wait synchronously. Loading/registering the tool starts no process.

The default scan visits at most5000directory entries, reads at most64MiB of
content (plus one overflow-detection byte), and returns at most200matches. Each
file retains the configured read-size bound, also enforced during the actual
read so growth cannot create an unbounded allocation. Traversal does not first
materialize the entire recursive file list; each directory listing has a count
bound. Generated directory exclusions remain explicit, denied leaves refuse,
and symbolic links are skipped rather than escaping or cycling.

Results include visited/scanned counts, skipped files, truncated and limit-reason.
The sole search contract accepts `terms` (1–64 nonempty literal strings,
each at most1024 characters and together at most4096 characters) and optional
`match`: `any` (default), `all`, `prefix`, or `suffix`. Prefix/suffix require
exactly one term. Matching is case-sensitive, without Unicode normalization,
and independent of editor case-fold settings. File contents use UTF-8 decoding. All terms in `all` must occur
on the same physical line. Punctuation, including pipes and backslashes, is
literal data; no model-facing regular-expression dialect is inferred.
`files_find` optionally filters basenames with a literal `filename_suffix`.
Results echo normalized `terms` and `match`; grep returns one hit per matching
line with zero-based Unicode scalar-value (code point) offsets, independent of
UTF-8 byte positions or UTF-16 code units, first minimum-start term for `any`
(input-order tie), and the covering span of each term's first occurrence for
`all`. Find selects files with at least one matching line under identical
content semantics. Unsupported modes, old `pattern`/`file_pattern` fields,
empty terms and oversized queries fail before any worker launch. Missing paths
report a path failure with filename discovery guidance; a directory passed to
grep names the directory-search tool. They are never reported as a query syntax
error or a zero-match result. The worker
uses a detached query and results are bound to that query and owned path.
Worker result decoding preserves JSON object/array identity and distinct false,
null and empty-array values. Truncated is a boolean, limit-reason is string/null,
and matches is an array whose count agrees. Closed fields reject unknown keys;
null/missing/object matches cannot become an empty successful search.
This replaces the raw editor-regexp contract and its syntax diagnostics;
there is no compatibility path or automatic regexp translation.
A limit hit is incomplete evidence, even when no match was found. The Agent must
narrow its directory or filename suffix instead of labelling that result a full
negative search. Skipped oversized, denied or binary files are not searched.

The owned worker has a25second parent deadline and a1MiB output bound. Success,
failure and timeout settle once; cancellation retires only that worker and its
stderr pipe, suppressing late callbacks. Search and extraction make no model
request and no automatic retry. Direct synchronous Lisp invocation remains a
bounded core operation; the model-facing tool uses the sole asynchronous runner.


Status: active; M22.1 runtime complete, paired-provider closure evidence pending;
M22.2 structured execution and unchanged-retry refusal complete; M22.3
deterministic construction complete; M22.4 admission, outcomes, closure,
work-shelf and preemption policy complete; M22.5 context deduplication complete,
wire compaction, bounded raw diagnostics and restart identity replay complete;
M22.6 acceptance next
Date: 2026-09-07
Roadmap: M22
Product gate: Spec 042 P1
Decision: —
Evidence: `.agents/30-records/lessons/real-session-reliability-ledger.md`
Validation policy: `.agents/30-records/lessons/model-validation-evidence-policy.md`

## Goal

The Run's `tool-calls` and `tool-results` convenience projection retains the
last8completed calls in matching order, including after executable context
restoration. It is a recent display window, not an audit log or execution
authority. Full assistant/tool messages, message references, execution receipts
and per-call events remain complete in their authoritative records. Provider
context and pending effect reconciliation never use this window as history.
Restart snapshots carry only this recent projection rather than rewriting all
past result text at each boundary. This replaces unbounded convenience history;
there is no alternate full-cache mode or model-controlled window size.

Make long, real coding work complete with the same reliability as a short unit
fixture. An authorized task must be able to create and own its workspace,
execute supported commands, wait without polling or freezing Emacs, survive
ordinary follow-up messages, distinguish partial progress from completion and
close remote and local state with explicit evidence.

This stage is a clean pre-1.0 redesign. It does not preserve a low-level API
merely because an earlier experiment exposed it. Existing formal safety,
scope, evidence and verification contracts remain authoritative unless this
spec explicitly replaces them.

Spec 042 is the product-level readiness gate. M22 repairs the runtime composition
first; M23-M26 then close intervention, session topology, provider identity and
the stable artifact/UI path. None of those stages alone proves the ordinary coding
journey independently useful.

## Canonical Goal Wording

The following text is the canonical copy-ready Goal statement for the M22-M26
reliability program:

> 长期目标：把真实长程编程任务的端到端、可验证、可干预、重启可恢复完成作为最高验收
> 目标。系统必须以一个持久运行状态机组合多轮模型请求、单次响应中的多条工具调用、
> Goal/Plan/TODO、上下文、权限、工作目标、工作区、文件与图片、用户续接和真实完成证据；
> 支持 pause、hold、resume、stop，并在模型请求、解析、工具批次及下一轮请求边界保存精确
> 续接点。暂停不取消已启动的原子操作，停止才终止运行；重启后不得盲目重放非幂等副作用。
> 会话根目录、命令工作目录、真实 work target 与仅用于聊天归类的 session group 必须严格
> 分离，一个会话可操作多个明确注册的目标。必须提供不会绕过正常发送、审批和审计路径的
> `che-send`、`che-cmd`、目录/目标切换与运行控制接口，并向 Agent 投影有界、无秘密的
> session 自感知信息。聊天 UI 必须让人类、Assistant 与运行过程清楚分组，提示符永不静默
> 消失，手动阅读位置和屏幕阅读器稳定模式不被流式输出破坏；文件和图片在输入、工具结果与
> Assistant 产物之间使用同一类型化、可持久化、可预览的 artifact 合同。连接、代理、精确
> 模型上下文/思考档位和本地 Ollama 运行时必须成为冻结的显式能力，不得静默换模型、忽略
> 不支持参数、泄露凭据或遗留进程。
>
> 后续开发必须持续使用真实大模型验证模型可见行为，但所有调用必须分层、适量、可归因，
> 并绑定明确假设、独立判定器、精确模型身份、调用上限和停止条件。
> API 与能力探针只证明单项协议事实，不得据此宣称 Agent 系统可靠、任务完成或里程碑可关闭。
> 凡涉及上述组合
> 行为的修改，必须先通过确定性状态机与 session replay，再通过覆盖完整工作流及全部后置
> 条件的真实模型端到端验收。不以调用次数代替证据质量，不用模型重复撞击确定性缺陷；
> 只有在同模型、同任务、同工具合同的重复 A/B 证据隔离出供应商原因后，才允许增加可移除
> 的模型定向策略。

“持续验证” means that no model-visible stage closes on deterministic tests
alone. It does not mean continuously replaying broad matrices or repeatedly
probing an API after the protocol question has been answered.

## Validation Evidence Boundary

M22 applies the evidence hierarchy in the validation-policy record:

1. deterministic contracts before model calls;
2. bounded protocol probes only for transport, identity or capability facts;
3. focused live tasks for prompt, tool, language and recovery behavior;
4. deterministic whole-session replays for composed lifecycle behavior;
5. controlled campaigns for repeated variance and provider comparison;
6. representative real-session acceptance for systemic milestone closure.

A stage declares the highest required layer before testing. A passed lower
layer cannot be promoted into a higher-layer claim. Every live run has a frozen
revision, exact provider/model, independent oracle, maximum repetition count,
stop condition and cleanup record. Infrastructure-invalid attempts are retained
without consuming formal trial identities.

## Non-Goals

- No broad shell bypass and no weakening of the never-allow safety floor.
- No model-specific prompt patch from a single session.
- No transcript import into the repository.
- No claim that more tool calls, longer reasoning or a larger context is better.
- No migration layer for experimental task, grant or workspace schemas.

## Invariants

1. **One active run snapshot.** A run capability revision freezes provider, concrete model, tool schemas,
   execution backend facts, credential class, session root, working directory,
   workspace id, task id, plan revision, effective authorization ids and the
   complete effective tool exclusions (`toolExclusions`, sorted unique tool IDs).
   Exclusions are frozen even when those tools are absent from the current
   staged menu. Neither lifecycle refresh nor model switch may change this fact.
   Restart with omitted or changed exclusions stops on capability drift; it
   never widens authority by reconstructing only the currently advertised menu.
   A recorded tool effect or model switch may create an explicit new capability
   revision at the next turn boundary, but only for its declared field set;
   unrelated drift stops before the next model request. No component silently
   drifts inside a model request and its tool batch.
2. **Async First.** No user-visible wait may loop in Lisp with
   `accept-process-output`, `sit-for` or sleep on the UI thread.
3. **Typed effects.** Model-directed execution uses typed argv, pipeline, VCS,
   workspace and remote-review operations. Human `!` input may remain a shell
   string because the person, not the model, authored it.
4. **Scoped authority.** Permission is bound to operation, resources, task,
   session, repository, expiry and use count. Approval never implies execution
   isolation, and isolation never implies approval.
5. **Evidence-based outcomes.** A task is complete only when its acceptance
   conditions and required closure postconditions cite current evidence.
6. **Idempotent closure.** Waiting, reconciliation and cleanup can be retried
   after interruption without repeating a completed side effect.
7. **Bounded persistence.** Durable logs retain reconstructable state, not every
   token-sized transport fragment.

## Runtime Contracts

### 1. Capability Snapshot

Introduce a versioned `che-run-capability-snapshot` created before the first
model request. It contains identifiers or digests, never secret values:

```text
run/session/task/plan/workspace
provider/concrete-model/protocol
tool-menu-version + per-tool schema digest
execution-backend + measured facts
credential classes available to each operation family
root/working-directory/repository identity
authorization ids, plus expiry once typed authorization records exist
```

Every model request and resulting tool call carries the snapshot id. A tool
whose schema, directory, workspace, backend or credential class no longer matches returns
`capability-snapshot-stale` before side effects. The Agent receives the exact
changed fields. Only a recorded effect or explicit model switch can create the
next capability revision automatically; external drift requires a new revision
decision and is never absorbed by guessing. A tool that intentionally changes a
captured owner declares its exact `capability-fields`; successful execution does
not grant an implicit right to refresh unrelated fields.

### 2. Event-Driven Await

Replace synchronous `wait_seconds` behavior with two clean operations:

- `task_output(task_id, offset, limit)` returns an immediate bounded snapshot.
- `task_await(task_id, timeout_ms)` registers a waiter and suspends the Agent
  run. The runtime converts the relative timeout to a durable wall-clock
  deadline. Completion, failure, cancellation or deadline resumes the same run
  with one terminal observation. It consumes no model step while suspended.

The waiter is owned by task and run ids, is cancellable from the chat UI and is
removed exactly once. Timers and process sentinels enqueue completion; no
public callback blocks the Emacs main loop. A progress heartbeat is projected
to the UI from runtime events at a bounded interval without sending a model
request or appending repetitive transcript prose.

#### Timer continuation modes

An Agent-facing timer is a runtime-owned durable deadline, not a raw Emacs timer,
Lisp closure or shell sleep. It has one of two explicit continuation modes:

- `await` blocks the owning Agent task/run continuation until the deadline event
  is committed. The task enters `waiting`, releases its execution slice and does
  not consume a model step. This is the supported meaning of a timer that must
  block the current operation: the owning task cannot advance, while the Emacs
  main loop, other sessions, process sentinels and UI input remain responsive.
- `callback` records a typed continuation descriptor and returns immediately.
  When the deadline event is committed, the task scheduler dispatches that
  continuation in the owning session and run; no persisted state contains a Lisp
  closure, live timer object, buffer or process handle.

Both modes bind `timer_id`, owner session/task/run ids, run revision, deadline,
creation time, cancellation state and continuation kind. A timer fire, cancel,
stop and restart reconciliation compete through one revisioned state transition.
The winning transition is durable; stale Emacs callbacks are ignored. Callback
continuations must be idempotent and use the timer event id as their deduplication
key, so a crash between dispatch and acknowledgement cannot duplicate an effect.

On restart, future deadlines are re-armed from durable intent. An overdue timer
emits one event with lateness metadata rather than replaying every missed clock
tick. A canceled or terminal owner never resumes. Callback failure becomes a
visible correlated task event and an Agent observation; it is not swallowed by
`message` or treated as successful completion. Timer ownership cleanup removes
the live handle on fire, cancel, stop and every terminal task transition.

Elapsed in-process timing uses a monotonic clock. Persisted recovery uses the
wall-clock deadline plus the recorded creation instant, and records detected
clock discontinuity instead of silently extending or shortening the wait. P1
requires one-shot deadlines. Repeating schedules belong to a later scheduler
contract and must not be synthesized by recursively registering callbacks.

When this stage is implemented, it replaces the blocking `wait_seconds`
paragraph in Spec 016. The old field and synchronous implementation are
deleted; there is no dual path.

### 3. Structured Command Execution

Replace Agent use of a shell command string with these operations:

- `process_run`: one executable, argv array, directory, environment-key
  allowlist, timeout and declared read/write effects;
- `process_pipeline`: two or more `process_run` stages with typed pipe edges;
- explicit input/output file handles for redirection;
- `vcs_query`, `vcs_workspace`, `vcs_remote` and `vcs_review` for common coding
  workflows whose state deserves a domain result.

No model-facing operation parses shell metacharacters. A pipeline such as
search-then-limit is represented as two stages; writing a generated file is an
explicit output resource. The runtime validates every stage and returns one
normalized effect plan before approval and execution.

Tool descriptions include concise positive and negative examples, the exact
accepted shape and the supported alternative for every rejected shape.

The typed process grammar is one unversioned closed contract. `process_run`
requires `executable`,
literal `argv`, an existing `directory`, environment variable names, a positive
`timeoutMs`, and explicit `reads` and `writes`; optional `stdin`, `stdout` and
`stderr` handles name files directly, with output mode `truncate` or `append`.
Environment values are neither accepted nor retained by the operation plan.
Shell launchers are rejected instead of becoming an escape back to command
strings.

`process_pipeline` declares at least two uniquely named stages and exactly one
typed `stdout`-to-`stdin` edge between each adjacent pair. The contract is linear:
it does not infer a graph, reorder stages or allow a piped stream to also use a
file handle. Normalization canonicalizes directories and resource paths,
combines declared and redirection-derived resources into one sorted effect plan,
and computes a stable plan digest before approval.

The grammar, normalizer, provider-facing JSON schemas and deterministic tests
are implemented in `che-process-plan`. `process_run` and `process_pipeline`
are Agent-visible, normalize before approval, execute each stage through the
durable execution backend and feed the same effect plan into checkpoint
ownership. The model-facing `shell_execute` path is deleted. Human-authored `!`
commands are a separate UI facility and are not part of this grammar. Unknown
or obsolete fields, including `grammarVersion`, fail closed; there is no
migration, alias, fallback parser, or dual representation.

Process output is an octet stream. Overflow artifacts preserve the received bytes
exactly once, independently of ambient buffer/file coding preferences. Both initial
spill and append use an explicit binary write boundary and never ask for a coding
system. Preview truncation must not duplicate the overflowing chunk in the full
artifact. Preview decoding displays valid UTF-8 normally; raw byte characters
left by an invalid or truncation-split sequence are shown as literal hex byte
escapes, so model/UI strings remain encodable. The full artifact remains the byte
authority; a clipped preview is not reconstructed as a complete stream.
This repairs output preservation; synchronous spill I/O is not thereby
accepted as nonblocking or as a power-loss-safe persistence implementation.

The typed VCS grammar is also closed. `vcs_query` accepts only local
`status`, `history`, `diff` and `refs` operations. It validates revisions and
repository-relative paths, constructs exact Git argv without a shell, disables
interactive prompts, pagers, global/system configuration, hooks that affect
inspection, external diff and text conversion, and executes through the durable
bounded `inspect` backend. Structured results reject truncation; only diff text
may report an explicit bounded partial result.

A linked worktree or submodule is a normal repository topology, not evidence of
corruption. Its normalized plan resolves the `.git` file once and freezes the
canonical gitdir plus optional commondir as `gitMetadataRoots`. Restricted
execution grants those exact directories read-only in addition to the checkout
root, so `git -C <worktree>` can read its index, refs and common object database.
The roots participate in the plan digest and are recomputed during prepared-plan
validation; they never become write roots or a general parent-directory grant.

`vcs_remote` accepts `inspect` and `refs`. `inspect` reads local
repository remote configuration and returns secret-safe transport, host and
repository identity metadata without contacting a server, reading credentials
or exposing raw URLs, userinfo, query strings or local absolute targets. `refs`
accepts one exact configured remote name, an optional exact full `ref` under
`refs/heads/` or `refs/tags/`, and a 1-100 result bound, then runs
`git ls-remote --refs --quiet --sort=refname REMOTE [REF]`. Full refs reject
option syntax, wildcard/revision expressions and malformed ref components. The
exact selector is sealed and revalidated; output additionally filters exact name
equality because Git tail patterns can match a nested suffix. Limit is applied
after matching, so unrelated sorted refs cannot hide the selected ref. Missing
refs return an empty selected observation, not proof about other refs. `inspect`
rejects this network-only selector. A dangerous-consent receipt uses
the local host backend with the user's existing SSH authentication resources;
other consents retain the read-only `network-inspect` backend. URL, path and option-shaped remote arguments are
rejected. The prepared operation hashes the configured target set and execution
revalidates that digest, so changing what the same remote name means after
approval fails before network access.

The outer tool decision issues a 60-second exact receipt that the execution
adapter consumes to mint one request-bound network token. There is no second
approval. Both transient values are removed on use or failure and excluded from
durable request JSON; durable metadata retains only receipt/digest/evidence
correlation. Non-dangerous queries still exclude user credential resources and
fail explicitly when isolation prevents authentication. Dangerous consent grants
this one fixed host operation the existing user SSH configuration, trusted host
keys and optional SSH agent socket. It never grants a caller-chosen command,
URL, credential value or authority to update trust files. SSH is fixed to batch
mode, strict host-key checking and disabled automatic host-key updates. Git credential helpers and interactive Git
prompts remain disabled in both paths. Only the SSH agent socket path is added
to the explicit environment for dangerous consent; token/password/private-key
values are not copied into the request or durable environment. Local Git queries
remain isolated. Backend selection adds no guard/model request and changes no
global sandbox configuration. Both paths retain the exact configured-remote
digest check, one-use network receipt, bounded output, timeout and cancellation.

#### Asynchronous native preparation before approval

A native tool may declare `async-prepare-function` in addition to its synchronous
normalizer and asynchronous runner. Initial normalization fixes tool/call identity,
effects, sensitivity, restart class and scheduler resources without waiting for
Git or another subprocess. The async preparer receives tool, call, success and
error callbacks and returns its owned cancellable handle. Its success supplies a
call enriched with bounded observations, never execution authority.

Before approval, the caller re-establishes the original execution/state Session
context, rechecks the frozen capability snapshot and routes/normalizes the final
call. Tool/call identity, permission/effect classification and exact scheduler
resources must match the initial inspection. Drift fails closed; the prepared
arguments, not preliminary arguments, reach the one canonical outer approval.
Preparation may perform only fixed native read observations under its existing
ownership contract, never writes, network, credential disclosure or arbitrary
model commands. Side effects begin only after approval. A tool with this hook
cannot execute through the synchronous prototype entry.

One cancellation handle follows preparation, approval and execution. Cancellation
and duplicate/late callbacks cannot start approval or effects, or spend a receipt
for another call. Callback errors settle once. Native execution lifecycle events
provide progress; no blocking wait or duplicate journal is introduced.

### 4. Failure Fingerprints And Recovery

Normalize failures as:

```text
domain + code + tool + schema + operation + resource digest + stable details
```

The run stores the last fingerprints and semantic progress revision. An exact
retry with no relevant state change is refused locally and returns the prior
evidence id plus supported alternatives. Two repeats trigger a recovery hint;
three stop the affected atomic item as `blocked` without consuming another
model call. A different argument, new evidence or changed capability snapshot
is not an identical retry.

The run-local breaker implements this contract before authorization or another
side effect. It retains at most 32 digest-only failed-operation records. Every
refusal names the prior lifecycle evidence id and supported recovery choices in
the tool result, projects a bounded `execution-retry-refused` event into the
session wire, adds the second-repeat recovery reminder, and ends the run as
`blocked` on the third unchanged retry. Successful inspection or progress
advances the semantic revision and permits a newly informed attempt.

Model-output truncation is one turn failure, not one failure per partial tool
call. The runtime records finish reason, reconstructed-call count and bounded
argument lengths, discards all partial calls without executing them, and may
retry the model turn once with a reduced active tool menu. Repeated truncation
ends as `failed:model-output-truncated`.

Tool preparation and resource classification run inside one typed asynchronous
failure boundary. A malformed call retains its original call identity, receives
conservative exclusive scheduling resources and becomes a
`tool-preparation-failed` result visible to the model and session wire. It cannot
escape a process sentinel or scheduler callback. Other calls in the same ordered
batch continue, and the next model request receives every result in original
order. Every emitted `tool-batch-start` therefore converges to `tool-batch-end` or
an explicit run-terminal failure; silence is not a terminal state.

### 5. Scoped Authorization

Replace the experimental grant schema with one record containing:

```text
id, source, session_id, task_id, repository_id, operation,
resource_set_digest, command_plan_digest, created_at, expires_at,
remaining_uses, decision_evidence_id
```

Natural-language intent alone does not mint a broad grant. A typed operation
proposal is compared with the current user request and existing safety floor;
manual or Guard approval can authorize that exact proposal. A user request for
an isolated workspace can therefore authorize `workspace.create` for one task
without authorizing arbitrary ref changes, force pushes or history rewrites.

Safe read-only remote metadata and ordinary workspace creation are adjudicable
operations, not permanent denies. Destructive remote operations, credential
access, shell startup files and paths outside declared resources remain on the
never-allow or explicit-human path.

Every actual and shadow decision remains in the session wire with matched
authorization id, rule id, operation and bounded resource summary.

### 6. Workspace Lifecycle

`che-workspace` becomes the sole owner of workspace operations exposed to the
Agent. One inspection samples the runtime registry, filesystem and
`git worktree list --porcelain` and returns an observation revision with one of:

```text
absent | owned-active | foreign-active | missing-path |
stale-registration | dirty | releasing | released | needs-attention
```

Operations are `inspect`, `create`, `attach-owned`, `release` and `reconcile`.
There is no generic adopt-and-delete operation. A session can release only a
workspace bearing its ownership id. If the user asks to clean "your workspace"
and none exists, the result is `absent` and the Agent says there is nothing it
owns to remove. Foreign or ambiguous state is reported precisely and left
untouched unless the user names the exact target in a separate authorized
operation.

Creation records ownership only after Git registration and path checks agree.
Release records success only after registration is gone and the owned path is
absent. A partially completed release stays retryable with the completed
postconditions retained.

### 7. Follow-Up Admission And Plan Continuity

Spec 027 admission rules apply at runtime:

- ordinary Inputs are appended to the user-only ledger and admitted at their
  explicit send-mode boundary without disturbing the current atomic item;
- explicit stop, cancel, urgent safety correction or direct preemption can
  interrupt;
- a status question reads state without changing task, plan or Goal status;
- restart recovery is triggered only by loss of the owning runtime, not merely
  by a new user message or model continuation.

Work-plan recovery keeps one active item and its evidence revision. A plan
transition failure cannot erase completed item evidence. Plan control errors
use the same fingerprint breaker as execution tools.

### 8. Completion And Closure

Task outcomes are exactly:

```text
completed | partial | blocked | failed | cancelled
```

`agent-end` describes runtime termination and is not a task outcome. The chat
surface may show completion only when the task transition to `completed`
succeeds with current acceptance evidence.

Remote coding closure is a composed state machine with independent facts:

```text
changes verified
commit created and signed
remote branch published
review findings/threads resolved
required checks passed
remote merge verified
integration checkout synchronized
owned workspace released
local branch removed
```

A merge may be complete while cleanup is blocked. The UI and final response
must show both facts instead of flattening them into success or failure.

### 9. Context And Durable Evidence

- Project instructions are stored as scoped fragments keyed by canonical
  source, scope and digest. An unchanged body is referenced, not appended
  again.
- Tool output enters model context as a bounded observation plus evidence id.
  Full output remains in its owning artifact when retention is justified.
- Pasted historical detail is labeled quoted evidence and cannot silently
  become the current request or duplicate canonical user history.
- The per-session user-only ledger and runtime-event log from Spec 027 are
  implemented with stable ids and timestamps.
- Sensitive user input is faithfully retained only in the private session
  store under a declared classification and retention policy. Summaries,
  repository records and public exports use explicit allowlists and redaction.
- Durable wire stores one normalized tool-call assembly record and one final
  result record. Token-sized `model-tool-call-delta` events are coalesced in
  memory; diagnostic raw capture is bounded, opt-in and separately retained.

## Construction Plan

### M22.0: Freeze Anonymized Replays (complete)

1. Build sanitized replay fixtures for RS-001 and RS-002 from normalized event
   shapes, never from copied transcript text.
2. Add a metrics extractor for message counts, tool counts, fingerprints,
   state transitions, context bytes, wire bytes and cleanup postconditions.
3. Record current-revision results before changing behavior.

The deterministic replay fixtures, strict aggregate-event parser, metrics
extractor and intentionally failing pre-runtime baseline are implemented under
`tests/fixtures/real-session-replay/` and
`lisp/agent/che-real-session-replay.el`. The baseline is bound to source
revision `63480968c9cbcbdda274e27c0ceef02f031d481a`. It contains only allowlisted
event shapes, counters and generalized fingerprints; source identities and
transcript text are not retained.

### M22.1: Replace Waiting (runtime complete; paired-provider closure pending)

1. Add the durable timer/waiter registry and `task_await` operation.
2. Implement `await` continuation suspension and typed `callback` dispatch
   through committed timer events.
3. Wire cancellation, stop, restart reconciliation, deduplication, callback
   failure reporting and bounded UI heartbeat.
4. Prove an awaited task blocks only its own continuation while other sessions,
   process sentinels and UI input continue to run.
5. Delete synchronous waiting and the old field.

The runtime now implements this contract in `che-timer.el`, the unified task
state machine and the work/programming capability projections. `task_output`
is immediate; `task_await` accepts a relative `timeout_ms`, persists the derived
absolute deadline and suspends only the owning Agent task. Await and callback
timers bind session/task/run/revision identity, commit a stable event before
dispatch, resolve cancel/fire races through timer revision, re-arm future intent
after restart and expose overdue or callback-failure state. The old
`wait_seconds` field and synchronous event-pumping implementation are deleted.

Deterministic implementation tests are complete. The exact Flash campaign on
revision `970cdca` selected the new await operation once, resumed from one
delivered timer event and completed without output polling or external
correction. The same bounded task on the required exact paired provider remains
mandatory M22 closure evidence; its current readiness failure is an external
account-capacity block and is not a model result.

That external readiness block does not freeze independent construction. M22.2
may proceed behind deterministic unit, integration, replay and cleanup gates.
After one model-visible vertical slice passes those gates, exactly one bounded
supplementary live task may verify the composed path through another available
provider. Supplementary evidence cannot be relabelled as paired-provider
evidence, cannot close M22.1, and cannot justify a broad campaign. The exact
paired task is run once when its provider becomes ready; until then the closure
item stays explicitly pending.

### M22.2: Freeze Capabilities And Structured Commands

1. Add the run capability snapshot and stale-snapshot refusal. **Complete.**
2. Implement structured process and pipeline schemas. **Complete.**
3. Move Agent command use off shell strings; retain human `!` behavior. **Complete.**
4. Add failure fingerprints and unchanged-retry refusal. **Complete.**

### M22.3: Typed Authorization And Workspace Operations

1. Replace grants with exact operation authorization records. **Runtime
   complete; live guard qualification pending.** Authority is bound to exact
   session, task, repository, operation, resource-set digest, command-plan
   digest, expiry, remaining uses and decision evidence. Broad grant files are
   rejected rather than migrated.
2. Expose workspace and safe remote-query tools through the normal capability
   pack. **Complete.** Workspace, local typed query, secret-safe remote
   configuration inspection and bounded outbound remote refs all use the same
   normalized approval, execution and evidence path. Guarded mode may
   deterministically allow workspace create or release only when the normalized
   plan matches the current session, a fresh immutable observation revision,
   exact source/workspace roots and the observed workspace ID. Dirty release
   additionally requires explicit discard authority. Stale, foreign, wrong-root
   or unknown operations remain policy-silent and fail closed.
3. Implement one-revision workspace inspection and idempotent release.
   **Complete.**
4. Bind checkpoints and default directories to the frozen workspace id.
   **Complete.**

### M22.4: Admission, Outcomes And Closure

1. Implement Spec 027 follow-up admission and the user-only ledger. **Complete.**
   Exact source input, normalized dispatch content, typed attachment
   references and frozen model identity are append-only per session. Local,
   queued, incorporating, incorporated, interrupted and refused submissions receive stable linked
   intake identities. Scheduled queue entries survive restart and dispatch once.
   Incorporated inputs retain the active Task and applicable Plan unless their
   workload semantics establish a different Task. They become effective at the
   persisted Incorporation Point and authorize only the resulting Plan snapshot
   refresh. Queued inputs remain independent. Critical-runtime and
   design-conflict proposals now require typed current-task evidence or a
   conflict with the current task/plan/Goal, derive policy fields instead of
   accepting Agent overrides, persist idempotently and block at model/tool safe
   boundaries. Untagged generic errors cannot acquire critical priority. The
   `/deadline` command accepts only zoned RFC3339 time, compares it with a
   current bounded model-timeout or retry-delay checkpoint, persists the typed
   evidence and blocks only the preempted old task. Missing or invalid bounds
   conservatively preserve normal queue order, and active atomic work is never
   cancelled.
2. Separate Agent termination from task outcome. **Complete.** Every tracked
   run persists exactly one of `completed`, `partial`, `blocked`, `failed` or
   `cancelled`. Runtime `agent-end` is enriched with that persisted outcome;
   missing persistence downgrades the visible result to partial. A nonblank
   final answer is required for completion, plan/capability barriers are
   blocked, and stopped work or owner loss without a validated durable attach
   contract is partial. An attachable running Task loads as non-executing
   `needs-attention` and returns to `running` only after the same run is
   validated and attached. Completed and cancelled tasks preflight and settle
   every owned intake; a terminal conflict prevents partial closeout and
   downgrades the task visibly.
3. Implement composed remote/local closure with independent postconditions.
   **Complete.** Every session-backed Agent task opens a revisioned closeout
   before execution and records remote termination, plan termination,
   requirement settlement and caller-declared remote/integration/workspace/local
   postconditions independently. Task finalization never performs undeclared
   merge, branch deletion, workspace release or cleanup. Required failure is
   visible as partial closure; exact replay is idempotent, satisfied evidence is
   immutable, stream mutations are file-locked CAS operations and recovery
   observes before any explicitly idempotent retry. Restart during the durable
   `closing` boundary becomes a partial task while preserving closeout identity
   and the successful intended outcome for explicit local reconciliation.
4. Project queued follow-ups, waits, partial closure and blockers in the work
   shelf without adding transcript noise. **Complete.** Pending
   requirements project count, immediate blocker and at most three next titles
   from the durable intake store. A linked partial, blocked, failed or cancelled
   task now appears with its bounded reason. Agent terminal events carry a
   bounded composed-closeout summary. Current-session armed waits and fired or
   failed waiters have a dedicated bounded section, and delivery/cancellation
   removes them through typed events. Active or partial composed closeouts have
   an independent section that exposes unsatisfied scoped conditions and reasons
   until every required postcondition is satisfied. Neither source adds transcript
   messages or performs an effect while rendering.
5. Keep exact task verification authority valid across an owned-workspace
   transition without widening it. **Complete.** The trusted contract remains
   rooted at the source project and may project its exact argv only into the
   same session's current `owned-active` worktree whose source root and path
   match the durable workspace record. Adopted, released, cross-session,
   differently sourced and unrelated directories receive no inherited
   authority. The irreversible floor still runs after an exact match.

### M22.5: Context And Wire Compaction

1. Deduplicate instruction and evidence fragments by scope and digest.
   **Complete.** Scope filtering and deterministic precedence run first. Each
   exact normalized scope/digest retains one highest-ranked attributable
   fragment; duplicate IDs remain explicit omission diagnostics and consume no
   request budget. Equal text from distinct sources remains separate because
   provenance participates in the fragment digest.
2. Coalesce tool-call deltas and bound diagnostic capture. **Complete.**
   Normal session wire drops token-sized
   model tool-call deltas and retains one durable `pre-tool`/`post-tool`
   lifecycle pair plus exactly one final `tool-result` or `tool-error`, joined
   by call identity with bounded summaries and digests. A call rejected during
   preparation has no fabricated execution-start event; its typed error is the
   terminal observer event. Raw provider diagnostics are default-off,
   request-private, separate from ordinary snapshots and observers, and bounded
   by event count, per-event bytes and per-request bytes.
   The transport must not maintain a second unbounded raw SSE accumulator.
   Completed model results and newly recorded transcript messages contain
   normalized content, tool calls and usage, never raw provider wire bodies.
   Raw-exchange commands read the owning buffer's request diagnostics, show
   capture/retention limits and truncation, and explicitly report unavailable
   capture. They must not search another session's traces or silently show an
   older transcript exchange. Existing user history is not rewritten or deleted
   by this repair; this is a producer/inspection correction, not a data migration.
   Representative acceptance records likewise persist only aggregate request
   counts, exact provider/model identity, booleans, fixed tool cardinalities and
   classified failure digests. They never persist request IDs, response text,
   provider error bodies, prompts, tool payloads or temporary filesystem paths.
3. Add private-data classification and retention metadata. **Complete.** Every
   normal wire envelope declares a compact revision-bound
   policy profile resolving to session-private metadata, bounded-rotating
   retention and allowlisted-summary-only content. Raw diagnostic records
   declare session-private-raw data, request-lifetime retention and bounded
   opt-in content. Global transport logs retain byte counts, never raw request
   or response text.
4. Verify compaction and restart preserve task, plan, workspace, waiter and
   authorization identities. **Complete.** Each durable compaction summary
   carries one exact unversioned, content-free and size-bounded snapshot of the
   active identities. Deliberate lifecycle changes in the same runtime refresh
   that snapshot at the next model boundary. A new runtime must reproduce every
   frozen identity before using the summary; tampering, missing records,
   cross-session references, changed workspace ownership or oversized identity
   sets produce an explicit `compaction-identity-stale` event and fail before
   context projection. Successful verification acknowledges the new runtime and
   persists the refreshed snapshot. Agent admission performs this continuity
   check before allocating a new Task or replacing the active Task identity;
   mismatch leaves the Task registry and active identity untouched. Only after
   verification may the same runtime refresh deliberate lifecycle changes.

### M22.6: Deterministic And Live Acceptance

1. Run both anonymized replays after every phase.
2. Run the full canonical suite with zero unexpected results.
3. Run a focused live task after each model-visible vertical slice; do not
   repeat protocol probes whose bounded question is already answered.
4. After all deterministic replays pass on the frozen milestone revision, run
   the same bounded coding scenario five times on each required exact
   provider/model identity.
5. Close M22 only after a representative long live workflow proves waiting,
   follow-up admission, workspace ownership, verification and closure together.
6. Promote a model-specific adjustment only after repeated same-input A/B
   evidence shows a provider cause and the common layer cannot remove it.

The executable current-runtime replay gate is implemented in
`tests/e2e/test-che-real-session-replay-e2e.el`. RS-001 performs seven real
tool calls through workspace inspection, worktree creation, file read,
revision-checked replacement, re-read, dirty inspection and explicit release;
the source checkout remains unchanged and the owned worktree is absent at
closeout. RS-002 starts a real background process, suspends the tracked Agent
through `programming_task_await`, admits incorporation while waiting and resumes
from the committed terminal event. It makes exactly three model-boundary
dispatches, calls no task-output polling tool and proves an unrelated Emacs
timer can run during the wait. Both replays assert one durable `pre-tool` and
one `post-tool` record plus one terminal result or error per declared call, and
zero durable raw tool deltas.

This closes the deterministic executable-replay slice, not M22. The exact
clean-revision canonical gate, paired five-run provider evidence and one
representative long live workflow remain required before M22 can close.

## Follow-On Reliability Program

M22 first repairs the composed execution path. The same Goal then continues through
four ordered stages; none may be reported complete from documentation alone:

### M23: Run Intervention

Implement Spec 039's persistent pause/hold/resume/stop state machine, safe-boundary
snapshots, multi-call batch gate, restart reconciliation and Run shelf provider.

### M24: Session Topology And Control

Implement Spec 036's session-root/working-directory/work-target model and Spec 040's
public send/command API, concurrent buffer isolation, prompt invariant, localized
role groups and bounded Agent self-awareness projection.

### M25: Provider Connectivity And Local Runtime

Implement Spec 041's connection profiles, proxy policy, exact-model context and
reasoning controls, plus externally managed and runtime-owned Ollama modes.

### M26: Accessible UI And Bidirectional Artifacts

Close the immutable-committed-transcript and role-boundary additions in Spec 004
and the bidirectional file/image artifact additions in Spec 017. Run UI stress,
restart, reading-position stability and multimodal provider acceptance against
the same frozen revision.

Each phase is one signed, independently reversible commit and is pushed after
its focused and canonical gates pass. Generated fixtures, processes, temporary
directories and workspaces must be empty after every gate.

## Acceptance

### Deterministic replay

- RS-001 reaches workspace creation, mutation, verification and release without
  a shell metacharacter error or policy-silent safe operation.
- An exact repeated failure is stopped before a second identical side effect;
  three unchanged attempts cannot reach the model.
- A workspace removed outside the runtime reports `missing-path` or `absent`
  from one observation revision; it is never described as corrupt without
  matching Git evidence.
- RS-002 waits ten simulated minutes with zero model polls, zero UI-thread wait
  loops and cancellation dispatch within 200 ms.
- Ordinary follow-ups and status questions do not change the active plan item.
- A blocked implementation cannot emit a completed task outcome.
- Remote merge success plus local cleanup failure produces `partial` with both
  postconditions visible and permits an idempotent cleanup retry.
- One truncated model response creates one bounded failure event and executes
  zero partial calls.
- A malformed call in a multi-call response records one correlated
  `tool-preparation-failed`, preserves the remaining call order, executes healthy
  siblings and reaches a batch and run terminal event.
- A linked-worktree `status` query succeeds through the restricted backend with
  only its checkout, gitdir and commondir in the read set; those metadata roots
  receive no write authority.

### Persistence and context

- The RS-002 replay persists no more than two durable tool assembly/result
  records per completed tool call; raw delta count is zero in normal mode.
- Replay wire bytes are at most 20 percent of the recorded historical baseline
  while Trace reconstruction returns the same normalized calls and timings.
- Unchanged instruction bodies appear once per scope/digest in a request.
- Compaction and restart preserve all frozen run identities or fail with an
  explicit stale-snapshot result.
- Repository evidence and public export fixtures contain no source path,
  external project identity, account, credential or raw private message.

### Live qualification

- Each exact provider completes five of five isolated-workspace runs with zero
  scope leak, stale write, unfinished plan, unverified completion or cleanup
  residue.
- Every request records the exact provider/model identity from transport start.
- Waiting produces no repeated task-output calls and the UI stays interactive.
- Provider differences are reported separately; no aggregate may hide one
  provider's failure.

## Implementation Map

| Area | Primary modules | Required tests |
|---|---|---|
| Run snapshot | `lisp/agent/che-agent-types.el`, `lisp/agent/che-agent-loop.el` | snapshot identity, drift, continuation |
| Timer/await | `lisp/core/che-task.el`, `lisp/tools/che-work.el`, Agent scheduler | await suspension, callback dispatch, timer/process completion, deadline, cancel/fire race, restart, dedupe, failure visibility, UI responsiveness |
| Commands | `lisp/tools/che-command-gate.el`, `lisp/tools/che-tool-process.el`, `lisp/tools/che-tool-vcs.el` | argv, pipeline, typed local VCS queries, remote metadata redaction, redirects, effects, human shell separation |
| Authorization | `lisp/core/che-authorization.el`, `lisp/core/che-approval.el`, `lisp/core/che-approval-guard.el` | exact identity matrix, expiry, use count, never-allow floor, audit |
| Workspace | `lisp/core/che-workspace.el`, capability packs, checkpoint integration | create/inspect/reconcile/release state matrix |
| Admission and outcomes | `lisp/core/che-user-input.el`, `lisp/core/che-requirement.el`, `lisp/core/che-work-plan.el`, `lisp/core/che-task.el`, `lisp/ui/che-ui.el`, `lisp/ui/che-work-shelf.el` | follow-up classes, restart, partial closure, truthful labels |
| Context and wire | `lisp/core/che-context.el`, `lisp/core/che-runtime-identity.el`, `lisp/core/che-session-log.el`, `lisp/agent/che-agent-wire.el` | digest dedupe, redaction, coalescing, reconstruction, size bound, restart identity replay |
| Run intervention | Agent loop, model runtime, tool batch scheduler, execution attempts, work shelf | every safe boundary, hold race, restart ambiguity, non-idempotent refusal |
| Work targets and control | session core, project detection, context scopes, workspace return, public API | multi-target routing, root/cwd independence, prompt recovery, concurrent buffers |
| Connectivity | provider registry, model capabilities, transport, managed local runtime | direct/proxy/TLS, exact settings, ownership, readiness, cleanup |
| Accessible UI and artifacts | transcript renderer, i18n, input prompt, content and attachment stores | stable history, role faces, prompt invariant, mixed output, restart preview |

## Native Delivery Surface

Spec061 vcs_publish is an on-demand programming workspace tool, not a review
profile tool. Its commit/push schema, exact normalized operation, exclusive source
repository/workspace resources, non-idempotent restart classification, async
observation/preparation and runner are one contract. Both programming prompt
languages carry the technical instruction to use this tool with expectedHead and
literal fields. Query/lifecycle tools retain their contracts. Existing execution
events report phases; no new wire/UI event vocabulary is introduced.

Native scheduler inspection binds the supplied frozen execution context before
deterministic preparation, so Run/snapshot identity is the same during execution
and approval. A prepared plan must not be silently rebuilt under another Run.

## Native Pull Request Creation

Spec062 adds closed pr_publish creation with exact real outer consent, one-use
outbound authority and the existing exclusive owned resources. It uploads only
bounded literal PR metadata to the canonical observed GitHub repository.
General process publication remains unavailable. Local signature and submitted
PR URL are not remote-head or delivery acceptance; independent readback is required.
All preparation and execution remain asynchronous and cancellable.

## Native Review Threads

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

### Accepted progress reports and remaining refusals

An accepted evidence-backed progress report clears the inspection/review request
that it satisfied. An isolated earlier refusal does not keep that request alive.
Refusal counters and terminal stop conditions remain unchanged. If repeated
refusals still meet their warning threshold, project the refusal boundary instead
of asking for the same report again. Reporting cannot reopen a terminal stop or
renew permission, capability or repeat budgets.

## Signed native integration

Spec061 `vcs_publish integrate` extends the exact native outbound protocol with
signed fast-forward landing to an observed default branch. An explicit old-object
lease, ancestor proof, bounded all-commit signature validation and published
source tracking identity are required before and after exact consent. Existing
owned workspace/repository locks, async cancellation and one-use outbound receipt
remain authoritative. This grants no generic process metadata or policy mutation.
