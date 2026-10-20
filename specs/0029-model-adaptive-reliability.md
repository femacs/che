# Model-Adaptive Reliability

- Status: active; the capability layer and the reliability guards are implemented, the per-language and per-task-shape policies are not; refusal classes, refusal-only counting and the visible stop revised 2026-09-17
- Scope: model runtime, coding Agent, evaluation
- Owners: model runtime, Agent policy, coding Eval

## 0. A Refusal Is A Boundary, Not A Retry Hint

A model that reads "access denied" as "try another path" will try the next path,
and the next: on 2026-09-16 a real session issued 154→164 messages of requests in
two and a half minutes, every step refused the same way, because nothing counted
a refusal that arrived with different arguments. The rule is explicit and
enforced by the run rather than hoped for from the model.

### A refusal is not an execution outcome

Two things were previously counted as one. They are now separate, and only one
of them is evidence of a loop:

- a **refusal**: the runtime declined to perform the call or its effect, before
  any effect happened. The model can always act differently, and repeating the
  same refusal is a loop.
- an **execution outcome**: the call ran and the program, tool or effect it
  invoked reported failure — a process exit status, a command that does not
  accept an argument on this platform, a compiler that rejected the input. This
  is ordinary research. It is recorded and shown, and it never advances the
  refusal threshold. Repeated unproductive activity is reviewed separately.

A refusal carries exactly one class from this closed set:

| Class | Meaning | Examples |
|---|---|---|
| `contract` | the call does not satisfy the tool's own contract | an unknown typed-process field, a shell launcher instead of an executable, a file write that was never read, an edit whose anchor does not match |
| `boundary` | a capability boundary of this session refused the call | a path outside the allowed roots, a write outside the active work target, a denied file pattern, a stale capability snapshot |
| `authorization` | a policy or human decision refused the call | an approval denial, an exact-authorization denial, a Plan-mode gate, a plugin or lifecycle block, a refused unchanged retry |
| `timeout` | the call was abandoned for time | a tool or transport deadline |

The class is produced by the layer that refuses, travels with the call result as
structured data, and is never recovered by matching prose in the result text.

### Counting

- repeated refusals of the *same operation by class* (tool plus refusal class,
  never the arguments) are counted. Boundary/authorization refusals cannot
  be bypassed by changing arguments. Contract refusals describe invalid input or
  missing prerequisites, not a disabled capability; correct those within authority;
- the counting unit is an informed model decision opportunity. Within one
  settled tool batch, each tool/class refusal key advances this counter at most
  once: the model chose those calls before receiving any of their results.
  Every refused call still retains its own result and failure-ledger observation;
  deduplication grants no permission or effect and extends no global budget.
  The same key in each subsequent model batch advances the retained counter,
  even after inspections or argument changes. Only actual progress clears it;
- at `che-agent-progress-refusal-warning-threshold` (2) the request the model is
  about to receive carries a class-specific reminder. Contract errors allow
  correction against the actual schema/prerequisite; boundary/authorization
  refusals forbid bypassing the boundary. Neither permits unchanged blind retries;
- at `che-agent-progress-refusal-stop-threshold` (4) the run stops with the
  tool, the refusal class and the boundary text in its stop reason;
- a successful non-refused, non-failed call of the same tool clears its retained
  contract refusal count and contract warning, proving that capability usable.
  This does not establish task progress or reset inspection/review budgets.
  Boundary/authorization counts still clear only through real mutation or
  verification; inspecting then retrying a forbidden effect remains a loop.

### A stop is a visible ending

A stagnation stop is a terminal outcome of the run, not an internal detail:

- the event carries the counts, the refusal class, the offending tool and the
  boundary text; no field is dropped on the way to a consumer;
- the UI handles `stagnation-detected`, `stagnation-recovered` and
  `stagnation-stopped` explicitly; a stop renders a terminal row with its reason
  exactly as a completed or stopped run does, and the streamed response block is
  closed rather than left looking like a generation still in progress;
- an `error` terminal state records that same terminal row and closes the
  response block, so the reader is never left with a tool result and no ending;
- an event handler that raises is reported in the log. Silently discarding the
  failure of the only path that draws the outcome is what turned a deliberate
  stop into an apparent hang on 2026-09-16.

## 1. Purpose

Model behavior varies across providers, concrete model revisions, languages and
task shapes. The product must absorb that variation without weakening task
correctness, hiding failures or turning the Agent loop into model-name branches.

Reliability therefore has two ordered layers:

1. a provider-neutral reliability layer that every model must satisfy;
2. an evidence-backed adaptation layer that may tune how one concrete model is
   prompted, equipped and verified.

The adaptation layer improves the route to the same acceptance result. It never
changes the meaning of success, grants additional authority or suppresses a
failed gate.

## 2. Identity And Evidence

An adaptation key is the tuple:

```text
provider + concrete model + protocol + capability snapshot + language set + task category
```

Aliases are not accepted as concrete model identity. Every measurement records
the resolved model returned by the provider when available. Provider
availability attempts are classified separately from admissible model trials;
DNS, TLS, connection, rate-limit, quota, capacity and service failures do not
become evidence that a model cannot program.

Provider and concrete model are immutable fields of one Agent Run. They are
resolved once before dispatch, persisted in the Run and forced into every
initial, retry, tool-follow-up and incorporation continuation. Configuration reloads,
profile overlays and request-option hooks cannot change them. Each transport
start emits its actual provider, model and request id; missing evidence or a
mismatch invalidates the trial before its behavioral result is considered.

Evidence is eligible to change policy only when it is:

- produced by a committed, versioned fixture and deterministic judge;
- bound to a clean implementation revision and immutable campaign identity;
- repeated enough to distinguish a pattern from one stochastic result;
- reported by language and task category, not only as an overall average;
- accompanied by counterexamples, token and latency cost, and a removal rule.

One transcript may open an investigation. It cannot create a permanent model
rule.

## 3. Provider-Neutral Layer

The common layer owns all non-negotiable behavior:

- scoped authority, approval, path boundaries and checkpoint semantics;
- structured context, Goal, plan, TODO and work-note continuity;
- typed tool contracts and explicit tool errors;
- capability-declared reasoning continuation across every multi-step request;
- stale-write detection, deterministic verification and cleanup;
- bounded step, request, time, retry and repair budgets;
- honest completion: blocked permissions and failed writes are surfaced directly;
- infrastructure quarantine before an admissible trial exists;
- immutable evidence, exact identities and strict acceptance thresholds.

The common prompt also enforces response proportionality independently of model
style. A request for one path, value, status or fact receives that item directly,
not a diagnostic report, adjacent alternatives or unsolicited next steps. One
brief qualification is allowed only when omitting it would create a material
error. Provider or model adaptations may reinforce this rule but may not weaken
it.

Retries in this layer are bounded and classified. A model-quality retry must
change at least one relevant condition, such as supplying missing evidence,
selecting a more precise tool, narrowing verification or correcting a malformed
contract. Repeating the same request shape after a semantic failure is not a
strategy. Transport retries may repeat the same payload only for the explicitly
classified transient conditions covered by the transport policy.

### Task progress reviews and intentional repetition

Revised 2026-09-30: this replaces the earlier inspection identity and automatic
same-target stop policy. Refusal authority, failure retry policy and global
step/time/request budgets remain unchanged.

Command equality alone does not establish stagnation. Inspection identity hashes
the normalized operation (including executable, arguments, directory and pipeline
structure), not merely scheduler resources. Generic inspection arguments include
read ranges and search criteria. Transport call IDs and process timeout differences
do not define identity. Prepared and raw process calls produce equal identities.
Outcome identity hashes result content with runtime evidence/execution provenance
removed. A changed result makes the same command a different observation.

Six equivalent observations request a progress report; twelve equivalent
observations without an accepted report or declared repeat intent stop explicitly.
Independently, twelve inspection calls of any identity request a task review, and
twenty-four without an accepted report stop. Coordination-only bookkeeping also
counts toward this periodic review but cannot supply evidence. Switching commands, result novelty,
failed executions and bookkeeping are not evidence of task advancement by
themselves. Execution failures remain separate from refusal counting; they count
as inspection activity but cannot supply successful evidence for a report.

Generic command tools (`work_task_start`, `process_run`, `process_pipeline`)
default to inspection even when their scheduler access includes writes. A
declared possible effect, accepted process start or successful exit alone does
not prove a task mutation. An explicit observed `changed` outcome can establish
progress; typed verification retains its separate contract. Command research
can supply successful observation evidence and bounded repeat intent, without
silently resetting stagnation counters on every process launch.

Due task-review guidance is projected from its own counters on every request,
alongside any refusal or unchanged-retry recovery hint. Another recovery hint
must not hide the report required before the task-review stop. An accepted report
clears the due-review projection without clearing refusal authority.

The model receives stable guidance about this policy and the kernel-owned JSON
control `progress_report`, sent alone as a Model Response tool call. Ordinary
turns must perform work rather than periodic reporting. The model is asked for
a report only after a local anomaly reminder or to declare necessary repetition;
there is no separate model-based stagnation judge. It requires
`objective`, `finding`, `evidence` (up to eight successful tool-call IDs),
`next_action`, `repeat_calls` (0..24) and `stop_condition`. A positive allowance
also requires `repeat_call`, an object with exactly `name` and `arguments` for
the intended observation. Zero-repeat reports omit it. Successful tool results
show a `Progress call ID` naming the exact tool-call ID accepted here. Lifecycle
`Evidence ID`, execution IDs and task IDs have separate owners and are not report
references. Unknown references are rejected with an explicit namespace explanation
and up to eight retained tool-call IDs whose result digests are unused. When none
remain, feedback states that a needed successful observation is required for a
new finding. This recovery feedback does not accept lifecycle IDs, expose result
bodies, mutate progress state or extend any budget.
A response containing accompanying text or companion calls is rejected as an
entire batch before any report acceptance or ordinary tool effect. Each call
receives correction feedback; exactly the first progress_report carries the
kernel contract refusal for that batch. Companion calls are failed observations,
never successful evidence or mutations. Changed companion names or arguments
cannot reset the progress_report refusal key. Existing refusal warning/stop
thresholds and global budgets bound correction attempts; no new retry budget is
allocated. A later valid standalone report follows the unchanged evidence and
repeat-allowance rules and clears the corrected contract refusal under the
existing capability-recovery rule. Boundary and authorization refusals remain
enforced. This replaces immediate
termination on malformed progress-control shape only; Run Stage exclusivity and
all other control contracts remain unchanged.

Bookkeeping results cannot supply progress evidence. Text fields are nonempty
and at most 1,000 characters. Invalid field diagnostics identify the offending
field and expected type or bound, including actual string length for overflow,
without echoing field content. Rejection does not consume evidence or mutate
progress state. With zero repeat calls, the runtime requires a new
finding plus at least one unused successful result digest referenced from the last
32 successful observations. An accepted evidence report resets inspection review
counters, but never refusal counts. Up to 128 consumed result digests and finding
digests remain retained between real progress actions; exhaustion requires real
progress rather than dropping consumed evidence to manufacture novelty.

Before polling, sampling or another necessary repeated operation, the model can
request a positive repeat allowance, explaining why in `finding` and stating a
concrete stop condition. It need not invent new evidence for an intentional wait.
The allowance totals at most 24 calls between real mutations/verifications and is
bound to the normalized operation identity of `repeat_call`, excluding result
content so a changing poll result remains eligible. Only matching inspections
consume the allowance. Unrelated searches, commands or bookkeeping remain subject
to ordinary review; they cannot borrow polling intent. While calls remain, another
report cannot change the target. Target validation and normalization must finish
before any counter or evidence mutation. The bounded durable shape includes only
the operation digest, not duplicate arguments. Allocated and consumed
calls cannot be renewed by more reports, new wording or a restart. After exhaustion,
ordinary review thresholds resume. The stop condition is a model obligation, not an
arbitrary expression executed by the runtime. The request does not grant authority,
extend global budgets, reset refusal counters or reopen a terminal stop.

Reports are declarations rather than a semantic oracle. The runtime validates
references, successful results, bounded novelty and budgets, but cannot prove that
a novel output or finding is useful to the user's objective. This limitation remains
explicit: the model must explain the relevance and conclude or state a blocker;
global budgets remain the final bound. Avoid a second unbounded model judge.

Durable state stores only bounded call IDs, digests and counters for this detector;
report arguments remain in the normal tool transcript. Restart reconstructs the
exact current state shape and cannot recreate consumed allowances. Inexact or
obsolete resumable progress state is rejected without altering saved conversation
messages or guessing budgets. A new Run starts with the current shape.

Direct file writes count as progress only when the checkpoint observes a state
change relative to that path's immediately preceding captured or owned state. A
successful no-op replacement is an inspection, not progress, and cannot clear a
stagnation warning. A later real mutation or successful verification clears the
warning and records recovery. Opaque execution without precise path ownership
retains its existing conservative classification.

Scheduling locks do not establish task progress. A registered tool whose explicit
effects contain neither write nor execute remains an inspection even when its
resource adapter uses an exclusive write lock. Actual changed checkpoints and
successful verification retain their existing precedence. Read-only hosted
observations cannot clear prior inspection or refusal evidence.
For native PR inspection, thread and check JSON, the digest excludes only outer
execution/observation membership IDs. Actual remote state remains in the digest;
a new local execution receipt alone is not new task evidence.

Progress reminders are never persisted as conversation messages and retain no
tool arguments or output. Detection, recovery and stop are structured Agent
events. Evaluation records expose their counts so an apparent pass cannot hide
an expensive inspection loop and a timeout can be distinguished from a bounded
stagnation stop.

Cross-provider correctness campaigns use one provider-neutral task timeout.
Observed latency and request count remain model-separated performance facts.
A timeout window that consistently terminates one exact model before mutation
is a corpus-design bias to correct in the common layer, not evidence for a
provider-specific success threshold.

## 4. Adaptation Layer

Adaptation is declarative data resolved after the common layer. An adaptation
record may adjust only these levers:

- bounded prompt guidance and examples;
- initial and stage-activated tool advertisement;
- context allocation within the common budget;
- verification ordering and intensity;
- malformed-call repair hints and retry eligibility;
- per-stage step or request budgets within global ceilings.

It may not change authority, allowed paths, approval requirements, judges,
success thresholds, cleanup rules or evidence requirements. The generic path
must remain complete when no adaptation matches.

Records are versioned and contain:

```text
id, state, provider, model, protocol, capability digest,
language/task applicability, evidence campaign IDs, sample count,
confidence and observed effect, added token/latency cost,
policy payload, created revision, review date, removal condition
```

`state` is one of `candidate`, `active`, `retired` or `rejected`. Unknown,
expired or capability-mismatched records are ignored, not guessed. Active rules
must be removable without changing persisted session semantics.

## 5. Language Signals

Language adaptation uses four distinct signals:

- repository languages discovered from committed files and project metadata;
- current-file language;
- requested output language inferred from the task and target paths;
- planned project language stated in accepted project context.

Each signal carries provenance and confidence. Filename-only detection cannot
activate a destructive hard rule. Conflicts remain explicit in structured
context and can request clarification when they affect the result.

Deterministic language facts belong in code: syntax checks, generated paths,
toolchain discovery, targeted test commands and cleanup. Repeated strategy
guidance belongs in a small prompt pack. Project conventions remain scoped
project instructions. The main Agent loop does not fork by programming
language.

## 6. Qualification Matrix

The initial cross-provider qualification matrix is:

| Provider | Concrete model | Purpose |
|---|---|---|
| DeepSeek | `deepseek-flash` | primary core comparison and transport behavior |
| Kimi Code | `k3-256k` | independent provider/protocol behavior and adaptation comparison |

`k3` is explicitly excluded from this matrix. A campaign request for Kimi must
record the exact model `k3-256k`; an alias or resolved model mismatch makes the
campaign invalid. The live qualification runner rejects a known provider/model
mismatch before readiness or any other provider request. DeepSeek qualification
likewise requires the exact `deepseek-flash` identity.

Reasoning continuation is a transport fact in the common layer, not a prompt
adaptation. Each concrete model declares whether its recorded reasoning is
replayed on tool-call assistant messages only or on every assistant message.
When replay applies, field presence is mandatory even if the model returned no
reasoning text; the adapter emits an empty value rather than omitting the field.
Unknown continuation shape authorizes no provider-specific request field. A
provider rejection caused by missing required continuation invalidates the run
as a common transport defect; it is not counted as stochastic model failure.

For each provider/model pair, run the same immutable core manifest and report:

- passed, failed, cancelled and timed-out admissible trials;
- quarantined provider attempts separately;
- results per language and task category;
- first-request, final-request and total usage with coverage;
- request count, latency distribution, scope and cleanup violations;
- bounded tool-name histograms that expose successful no-progress loops without
  retaining tool arguments or results;
- stagnation detection, recovery and stop counts;
- malformed tool calls, repair attempts and unchanged retries;
- which common or candidate adaptation policy was active.

The first exact-identity M21 control at the historical 120-second digest
produced 29/30 for DeepSeek and 25/30 for Kimi. All requests retained the exact
declared identity and every workspace stayed in scope and cleaned. DeepSeek's
one failure followed a string-encoded changed-file argument and a blocked work
plan. Four of Kimi's five failures were pure pre-mutation timeouts; the fifth
combined an unknown Evidence ID with the same deadline. These observations
justify two common-layer corrections: native structured tool arguments with
recoverable Evidence errors, and a shared 300-second correctness window. They
do not justify an active model-specific rule. The committed six-task recovery
smoke must pass both models before a full `coding-core-v2` qualification.

The subsequent `coding-core-v2` qualification fixed both providers to clean
revision `a7baa43`, one manifest digest and the shared 300-second correctness
window. DeepSeek and Kimi each passed 30/30, with every language at 6/6 and
every task category at 5/5. Exact request identity, runtime verification
contracts, scope, stale-write, plan completion and cleanup gates all passed.
This closes the common-path correctness qualification without an active
adaptation.

The remaining differences are descriptive candidates, not policy triggers.
DeepSeek was faster but recovered from five tool-call or plan-sequencing errors.
Kimi used fewer requests, tool calls and tokens with no tool errors, but had
higher median and tail latency and created plans for five read-only tasks. The
current evidence does not isolate a causal lever that improves either pattern;
therefore no provider-specific rule is promoted. A future candidate still
requires same-model A/B evidence under the promotion contract in Section 7.

Cross-provider results diagnose portability. They are not pooled to hide one
provider/model failure, and one provider's baseline cannot serve as another's.

## 7. Promotion And Rollback

1. Reproduce the symptom with a fixed task and classify infrastructure, model,
   prompt, tool, verifier, permission or fixture cause.
2. Prefer a common-layer correction when the contract is wrong for every model.
3. Create a candidate adaptation only when the behavior is specific and
   repeated.
4. Run an A/B campaign with the same provider/model snapshot, manifest and
   repetition count.
5. Promote only when correctness or reliability improves without a safety
   regression and the measured token/latency cost is accepted.
6. Retire the rule when the concrete model or capability snapshot changes,
   evidence ages out, or a new campaign shows no benefit.

Rollback selects the previous declarative policy set. It does not require a
session migration or a second Agent implementation.

## 8. Acceptance

- The common path passes all deterministic safety and correctness gates with no
  adaptation loaded.
- An unmatched or stale adaptation has no behavioral effect.
- Exact provider/model/capability identity is persisted and visible in records.
- Every real request in a trial matches the Run identity; missing or mismatched
  request evidence makes the trial invalid.
- Infrastructure attempts never alter model success rates.
- A candidate and control campaign can be compared without changing fixtures or
  acceptance thresholds.
- No adaptation can expand authority or convert a failed judge into success.
- Necessary declared repetition remains valid inside a consumable allowance.
- Distinct process commands under identical scheduler resources do not trigger a
  false equivalent-observation stop; raw and prepared process identities agree.
- Changing commands indefinitely without an accepted evidence report receives a
  review and an explicit stop before the outer timeout.
- Reworded reports, invalid references, failed results and renewed repeat intent
  cannot replenish consumed budgets or reset refusal protection.
- A failed operation classified as authorization remains refused locally for the
  same normalized call and capability snapshot throughout its Run. Inspection or
  unrelated mutation/verification cannot establish new permission and cannot
  reopen it. Changed operation/scope or a changed capability snapshot is a new
  adjudication; a fresh explicitly admitted Task has its own Run failure state.
  Ordinary execution failures still permit an informed retry after new evidence.
- A direct write that leaves every target unchanged cannot reset progress state;
  a subsequent observable mutation can.
- Only a refusal, carrying one class from `contract`, `boundary`,
  `authorization` or `timeout`, increments the refusal counter. An execution
  outcome — a process exit status, a platform that rejects an argument, a tool
  result that reports failure after running — never does, in any mode.
- The refusal class travels as structured data from the refusing layer and is
  never recovered by matching the result text in the Agent loop.
- A stagnation stop carries the tool, the class and the boundary text in its
  event payload, and the UI draws a terminal row for it with the streamed
  response block closed, exactly as it does for a completed or stopped run.
  The Agent attaches the canonical call tool name when the structured refusing
  layer omits it; refusal class and text remain the layer's original data.
- An `agent-end` with status `error` closes the response block and records the
  same terminal row, so no terminal outcome leaves a tool result as the last
  visible thing in the conversation.
- A handler error raised while drawing an Agent event is reported in the log
  instead of being discarded.
- Language and task-category regressions remain visible independently.
- DeepSeek `deepseek-flash` and Kimi Code `k3-256k` both pass readiness and a
  bounded core campaign before the first cross-provider policy is promoted.

## Runtime Settings Boundary

Spec 041 defines exact-model context, thinking and reasoning-effort settings and
their transport validation. Such settings are frozen capabilities, not adaptive
prompt rules. This spec may evaluate a declarative model-specific strategy only
after the common runtime has already rejected unsupported values, preserved exact
identity and produced repeatable evidence under the frozen profile.

The default model-turn budget is `unlimited`. Explicit operator caps remain
available; ordinary execution relies on local progress anomalies, cancellation,
provider errors and natural completion rather than a default round ceiling.
This includes native delegated Runs. The model-facing `subagent_run` API has no
step-budget parameter: a creator model must not impose an arbitrary round cap and
turn unfinished repair into repeated handoffs. The native adapter records zero
for an unlimited default and starts the Run with in-memory `unlimited`. Trusted
operator invocation can still supply an explicit positive cap through the internal
start API. External subprocess budget protocols are outside this change.

Persisted execution-context `stepBudget` and `maxSteps` encode an unlimited
budget as integer zero. In-memory `unlimited` must never enter the integer-only
wire contract; restoring zero retains unlimited execution.

Completed aggregate tool-result history uses the same bounded display projection
as canonical tool transcript messages. Raw results remain available to progress
observation and the current tool execution/response protocol before completion.
A completed oversized inspection must not inflate every subsequent restart
checkpoint; trimming the aggregate projection does not rewrite effect receipts.

Whole-file grep and line reads enforce `che-files-max-size` before loading.
Grep caps match collection at `che-files-search-max-matches` (default 200),
marks incomplete scans and caps context at 20 lines. The Agent tool's
single-file scan runs in the existing cancellable search child, with the same
25-second timeout and exactly-once settlement. Parent callbacks do not run the
scan. Reads also have a byte end bound and bypass automatic file-handler
expansion; ordinary decoding remains. Returned content plus repeated context is
capped at 64 KiB, with `limit-reason=output-limit` and `truncated=true` when omitted.
Case-folding and detached path/pattern identity are captured at submission.
The synchronous Lisp helper remains for native worker and direct callers. Recursive content search
skips configured generated directories unless `include_ignored=true`, reads
literal bytes rather than expanding archives, skips binary/oversized/unreadable
files and reports the skipped count. Match counts describe returned matches,
not all excluded files. These are resource bounds, independent of approval mode.

Built-in prose composition follows Spec074: neutral fixed core, menu-scoped
operational knowledge and distinct protocol branches precede runtime context.
No prompt text weakens this specification's execution or evidence contracts.
