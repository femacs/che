# Phase One Conversational Coding Readiness

Status: implemented; P1 accepted on frozen product revision `989be40` (a historical acceptance record)
Date: 2026-09-07
Priority: P1
Roadmap: M22-M26
Depends on: Specs 004, 009, 010, 017, 018, 021-023, 026-030 and 036-041

## Goal

Make the ordinary conversation-driven coding workflow independently useful on
real projects before expanding the product surface. A user must be able to open
or resume a session, describe work in prose, let the Agent inspect, edit, run,
verify and close the task, intervene without corrupting it, and understand every
partial, blocked or completed outcome from the chat surface alone.

This is a product-readiness gate over existing owners, not another runtime. It
does not duplicate session, Goal, plan, task, workspace, approval, execution,
artifact, event, Trace or Eval state. Specs M22-M26 remain the implementation
contracts; this spec decides when their composition is fit for ordinary use.

Implementation selection must establish the actual Git default branch and current
delivery baseline before editing. A historical candidate or stale checkout is not
proof that work is still missing. Already-delivered candidates are excluded and
another unresolved item may be selected within the existing human scope. Preserve
unrelated user work; use an owned workspace at the verified revision when needed.
Unavailable baseline evidence is an explicit blocker, never a missing-feature claim.

## Current Delivery State

The current program is divided by evidence, not by how long the original Goal
has become:

| Scope | State | Meaning |
|---|---|---|
| M0-M19 | complete | runtime foundation, coding baseline, Goal, work plan/TODO, Plan Mode, isolation, review and product acceptance infrastructure have revision-bound evidence |
| M20 | active | seven-language qualification is not yet closed; it may continue without displacing the P1 foreground |
| M21 | complete | the accepted cross-provider adaptive-reliability stage is closed |
| input work shelf and context-budget | implemented | strict request-boundary snapshot, provider usage revision and point-stable bounded projection have deterministic evidence |
| M22 | complete | deterministic construction and sanitized RS-003 pass; exact DeepSeek passes 5/5 and the representative ordinary-session workflow passes on the repaired frozen revision |
| M23 | complete | persistent state, runtime gates, durable tool reconciliation, controls, executable restart attachment, lazy UI attachment and the clean `append` continuation contract have deterministic evidence |
| M24 | complete | directory-first creation, topology, Context, controls, prompt/buffer invariants, restart-safe target adoption and native settings have deterministic evidence |
| M25 | complete | exact connectivity/model contracts, transport behavior and managed local runtime have deterministic and bounded live evidence |
| M26 | complete | provider-native artifacts, restart-safe preview and stable transcript pass deterministic and real NS graphical gates; P1.5 acceptance is closed |
| M27 Roadmap | accepted design, runtime planned | shared runtime implementation begins only after P1 acceptance |
| Specs 044-049 | mixed | Spec 047 native settings is implemented; discussion, composite sessions, independent computer control and multi-session transfer remain planned or exploratory |

An old target may contain items from several rows. Completion of one row is
never inherited by another, and an implemented primitive is not promoted to an
implemented product workflow merely because its function exists.

## Resolved Historical Target Conflicts

- M9-M19 construction instructions are retained as evidence and lessons, not
  replayed as unfinished actions after their revision-bound acceptance.
- Goal, work plan/TODO and Plan Mode remain distinct accepted concepts. The old
  request to remove Plan Mode is superseded by the current design: Plan Mode is
  a read-only authority state, not another planning document or Goal lifecycle.
- Pre-1.0 contract changes use one clean current representation. Historical
  migration, alias, fallback, shim and dual-read/write language does not govern
  implementation.
- Broad collaboration, distribution, subscription, remote rules, Roadmap,
  settings and computer control requirements remain in their dedicated specs;
  their admission does not make them part of the M22 atomic implementation.

## Canonical Product Goal

The following text is the copy-ready Goal for the P1-P2 product program. It must
remain identical to the active reliability plan:

> 产品优先级目标：第一期先把传统对话式项目开发闭环做到独立、稳定、真实可用。用户必须
> 能在一个普通 chat session 中完成新建或恢复会话、理解项目、读取和修改文件、执行多条
> 工具调用、处理权限与失败、验证结果、持续补充要求、暂停或停止运行以及准确收尾；任何
> 阻塞、部分完成、权限拒绝、模型或工具错误都必须立即、明确、可追溯地呈现。真实代表性
> 项目必须在不依赖其他开发工具补救的情况下端到端完成，并留下可复现的 session、事件、
> 修改、验证和清理证据，才算第一期通过。
>
> 第一期通过后，重点建设 Roadmap 长期目标模式。Roadmap 必须在 Goal、Plan/TODO、runtime
> task 和结构化上下文之上管理跨多轮、跨重启、跨压缩的长期工作，支持里程碑、需求准入、
> 优先级、预算、暂停、恢复、阻塞、重规划和证据化完成；它不得把长期愿望塞进一次模型请求，
> 不得用计划文本冒充执行状态，也不得因为模型轮次结束而宣告目标完成。

## Current P1 Production Goal

The following is the copy-ready Goal for the complete current P1 program. M22 is
its first atomic stage, not its completion boundary. The text must remain
identical to the active reliability plan:

> 当前一期生产目标：完整关闭 P1 的传统对话式编程生产就绪，使用户能够仅在一个普通
> session 中可靠完成项目识别、上下文与规则加载、文件读取修改、多工具调用、验证修复、
> 运行中追加要求、权限处理、暂停恢复、强行终止、准确收尾和重启续接。按 M22 到 M26
> 顺序施工：M22 先以 RS-001/RS-002 确定性 replay 修复 timer/waiter 事件续接、
> capability/effect、workspace、wire 和失败呈现；M23 完成持久干预、直接强停与
> `append` 当前合同；M24
> 完成 session 工作拓扑、Context 详情和用户个性化/通用 Agent 规则设置；M25 固化精确
> provider/model、代理、思考与连接行为；M26 关闭稳定滚动、角色与提示符、Markdown、
> 文件图片和长内容展示。最近实战中发现的只思考无终答、权限拒绝未说明、人工翻页被拉回、
> 角色颜色或提示符丢失、停止不可达、多工具结果丢失及 workspace 清理错误都必须有回归。
> Agent 定时等待必须暂停当前 task 的续接而不阻塞 Emacs 主循环；需要回调的 timer 必须
> 通过持久事件和幂等 continuation 恢复，取消、停止、重启、迟到和回调失败都可追溯。
> 只有相关确定性测试、全量离线测试、精确 DeepSeek `deepseek-flash` 的独立受限 5/5
> 验收和一个无需外部补救的代表性真实项目工作流全部通过，且没有遗留自有资源，P1 才能
> 完成。Kimi `k3-256k` 因当前额度不可用，转为 P1 后的非阻塞跨 provider 对照，不属于本次
> P1 完成门禁。Spec 049 多 Session
> 协同转移与 Roadmap 共享运行时在本目标内只保持设计一致，不进入 P1 实现，也不得打断
> M22 到 M26 的原子施工顺序。

## Ordinary Coding Journey

The P1 journey is one continuous contract:

1. Create or resume the intended session and select an exact provider/model.
2. Resolve session root, working directory and one or more explicit work targets.
3. Load scoped rules and bounded context without losing the current user request.
4. Inspect the project with read-only tools and establish a task, Goal or work
   plan only when the task shape requires one.
5. Execute one response containing zero, one or many typed tool calls without
   losing order, reasoning continuity, approvals or results.
6. Edit only authorized targets, protect observed file versions and maintain an
   attributable changed-file set.
7. Run the project-authoritative formatter, diagnostics, tests or build and feed
   bounded failures into a limited repair loop.
8. Admit append, queue, staged, model-switch and intervention commands according
   to their own state machines without stealing keyboard focus or user input.
9. End as `completed`, `partial`, `blocked`, `failed` or `cancelled`, with current
   evidence and explicit remaining work.
10. Reconcile owned processes, tasks, workspaces and temporary artifacts without
    deleting foreign state or leaving owned residue.

## Readiness Invariants

1. **One visible truth.** Transcript, work shelf and status surfaces project the
   same typed state; no success exists only in an echo-area message.
2. **No silent failure.** Permission denial, unavailable tool, unsupported model
   option, transport failure, missing executable, stale file, dirty workspace or
   cleanup blocker is part of the assistant-visible and user-visible outcome.
3. **No final-thinking stall.** Every terminal model/runtime path produces a
   final outcome or a bounded handoff. A reasoning stream is never the only
   terminal record.
4. **Stable reading and input.** Manual scroll position, screen-reader reading,
   role faces, fold state, draft text and the prompt marker survive streaming,
   replay and redraw.
5. **Exact identity.** Provider, concrete model, capability snapshot, directories,
   target, workspace, task, Goal and plan revisions are frozen per run.
6. **Evidence before completion.** A response sounding finished cannot promote a
   task or Goal without the deterministic acceptance evidence its contract names.
7. **No outside rescue in acceptance.** The formal P1 scenario fails if a person
   must move the task into another development tool to finish ordinary supported
   work.

## Failure Corpus

P1 keeps anonymized, deterministic reproductions for these observed failure
families:

- a run emits reasoning repeatedly but no final answer;
- a requested file is not written because authority is missing and the denial is
  not surfaced as the result;
- streaming drags a manually scrolled window back to the live tail;
- role faces or the input prompt disappear after repeated redraws;
- stop/cancel input is undefined or does not reach the active operation;
- inline Markdown delimiters remain visible or damage adjacent text;
- project root, working directory and owned workspace drift during cleanup;
- checkpoint or persistence shape errors prevent a message from being sent;
- configured model identity differs from the transport-start identity;
- one response carries multiple tool calls and only a prefix is executed or
  persisted.
- active partial prose appears as a committed assistant answer before transport
  or run completion;
- repeated equivalent diagnostics do not converge to a bounded failure and a
  prolonged no-chunk stream exposes no durable terminal outcome;
- user and assistant Markdown bypass different parts of the document renderer;
- high-frequency stream events repeatedly serialize an unchanged full session
  or repaint the same request panel, saturating the editor main thread.

Fixtures preserve normalized event shapes and expected state transitions, never
private transcript text, local paths or external project identities.

## Delivery Slices

### P1.1: Deterministic Runtime Composition

Complete M22: event-driven waits, frozen capabilities, typed effects, exact
authorization, owned workspace reconciliation, truthful outcomes and bounded
wire/context persistence.

### P1.2: Intervention And Admission

Complete M23 and the critical Spec 010 races: pause, hold, resume and stop at
persisted boundaries; a direct force-stop control remains visible and usable;
append, queue and staged input remain distinct; queued editing is a scheduling
fence. Restart must reattach the original task/run, resume only an explicit safe
action and never replay a completed or unknown tool effect. `append` is the only
current name for active-run continuation.

### P1.3: Session Topology And Self-Awareness

Complete M24: session root, working directory, work targets, concurrent buffers,
directory-first anonymous creation, bounded first-turn automatic naming, manual
rename, public send/command APIs, prompt invariants and bounded session-runtime facts.
Add the input-shelf Context summary/detail projection and the native user
personalization/general-rule settings surface without creating new context or
profile owners.

The Context projection reads one durable request-boundary snapshot, labels
estimates and provider reports separately, updates on one typed event and does no
synchronous discovery while rendering. Session topology, public APIs, prompt
hardening, restart-safe target adoption and Spec 047 settings now complete M24.

### P1.4: Exact Provider And Artifact Path

Complete the exact-model and connection portions of M25 plus M26 file/image and
long-text artifact flow. Local managed model launch is not allowed to delay P1
when the required exact DeepSeek path passes; it remains an M25 acceptance item.

### P1.5: Product Acceptance

Run the deterministic corpus, whole-session replay, focused live slices and one
representative project workflow on the same clean revision. Fix deterministic
failures before spending more model calls.

## Verification Failure Evidence

Verification classification describes observations, not inferred edit causality.
A fingerprint present in supplied preflight failures is `pre-existing`; a
fingerprint absent from a nonempty supplied set is `newly-observed`. When no
preflight fingerprints were supplied, classification is `unclassified`: an
empty failure set does not attest that the same checks previously passed.
Neither absence nor a changed fingerprint proves a failure was introduced by
code edits. Missing tools/dependencies, cancellation and deadlines must retain
their original output/status, and must not become a code-regression claim.
Passing steps have no failure classification. This replaces the verification
classifier's `introduced` label; execution status, required-check aggregation,
repair bounds and permission contracts are unchanged.

## Acceptance

- every failure-corpus case has a deterministic regression and passes on the
  acceptance revision;
- canonical unit, integration and E2E tests have zero unexpected results;
- exact DeepSeek `deepseek-flash` completes the bounded coding workflow five of five times
  with exact identity and per-trial reporting;
- one representative project task completes inspect/edit/verify/follow-up/close
  and resource cleanup in one chat session without outside rescue;
- every write is attributable to the session and every required verification is
  current for the final bytes;
- permission and capability refusals are visible in the transcript and wire and
  cannot be mistaken for a successful no-op;
- manual scroll, role faces, fold state, draft and prompt remain stable under a
  1,000-update stress run;
- the same stress run keeps at most one pending live paint, does not duplicate a
  panel refresh and does not save unchanged derived session metadata;
- the direct force-stop control remains reachable throughout a nonterminal run
  and shares one operation/event identity with command-based stop;
- the work shelf reports context usage percentage and bounded details from the
  same typed budget snapshot projected to the Agent;
- personalization and general Agent rules can be configured through Spec 047
  without widening authority or creating a second prompt builder;
- all current command, UI, persistence and test surfaces use `append`/“追加任务”
  for active-run continuation and expose no replaced mode alias;
- an awaited timer suspends only its owning Agent continuation, a callback timer
  resumes through one durable deduplicated event, and fire/cancel/stop/restart
  races plus callback failures remain visible and deterministic;
- no owned process, timer, task waiter, scratch artifact or workspace remains
  after the acceptance gate;
- the acceptance report binds revision, exact models, scenarios, judges, results,
  cleanup evidence and known residual risks.

P1 is not complete because individual APIs work, because a mock scenario passes,
or because the Agent eventually succeeds after a person transfers the task.

The current requirement-by-requirement evidence audit is
`.agents/30-records/logs/audit-2026-09-10-p1-completion.md`. It records M22-M26
construction, the same-revision exact DeepSeek 5/5 campaign, the ordinary public
Session workflow, graphical evidence, cleanup and the final acceptance report.

The first allowed final-campaign attempt is retained in
`.agents/30-records/logs/stage-2026-09-10-stream-request-deadline.md`. A DeepSeek
trial exposed that streaming ignored the frozen request deadline. The common
transport defect invalidated that campaign before any Kimi request; no partial
result may be carried into the required fresh-revision 5/5 sets.

The repaired frozen-revision continuation is retained in
`.agents/30-records/logs/stage-2026-09-10-p1-final-campaign-partial.md`.
DeepSeek has three valid 14/14 passes on unchanged `989be40`; an unrelated
disk-full attempt is excluded, and Kimi has not started. These three passes may
remain in the required set only while the candidate and harness are unchanged.
The remaining third-party requests require explicit current authorization and a
per-trial storage/resource gate. This partial evidence does not close M22 or P1.

After explicit authorization, the user directed the continuation to use only
DeepSeek. Trials 4 and 5 passed on the unchanged frozen revision, so exact
`deepseek/deepseek-v4-flash` is now 5/5 with every trial passing all 14 checks.
The retained evidence is
`.agents/30-records/logs/stage-2026-09-10-p1-deepseek-five-of-five.md`.
No Kimi request was issued and Kimi remains 0/5. At that checkpoint, the
representative real-project workflow and consolidated final cleanup/report
remained open under the then-current two-provider contract.

The representative workflow subsequently passed on the same frozen product
revision through the ordinary public Session surface. One anonymous
directory-first Session accepted an initial natural-language task plus an
active-run `append`, performed twelve tool calls, produced the intended Git diff
and passed all three project tests without outside rescue. The bounded evidence
is `stage-2026-09-10-p1-ordinary-public-session.md`. No third-party API was used.
The user subsequently revised the current P1 contract: unavailable Kimi is an
explicitly deferred, non-blocking cross-provider comparison, not passed evidence.
The final report is
`.agents/30-records/logs/report-2026-09-10-p1-final-acceptance.md`. It binds the
unchanged frozen product and harness to exact DeepSeek 5/5, canonical 2517/2517,
the graphical stress gate, the ordinary public Session workflow and final
resource settlement. P1 is complete under this revised contract. DeepSeek and
the ordinary workflow must not be repeated while the frozen product and exact
harness remain unchanged.
