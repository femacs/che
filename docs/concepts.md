# Sessions, Tasks, Runs, And Steps

che separates the place where interaction is carried from the work being
performed. This distinction matters because a chat window can outlive one job,
one job can require many execution cycles, and a model retry is not a new job.

This document is the human-facing terminology authority. Specifications define
the exact behavior of individual features; architecture and user guides use the
terms here without redefining them.

## Two Independent Dimensions

### Interaction And Context

A **Session** is a durable interaction and context container. It owns the
conversation record, selected provider and model, working directory, stored
inputs, attachments, approvals, and references to work performed through it.

A Session is usually shown as one chat buffer, but the buffer is only a view.
The same Session may be resumed after closing that buffer, projected in another
UI, or operated by a headless runtime. Session therefore means more than a
window, tab, or buffer.

### Work And Execution

A **Task** is the smallest independently manageable unit of work. It has an
objective, scope, lifecycle, completion criteria, result, and evidence. Tasks,
Runs, Steps, Model Calls, Tool Batches, and Tool Calls belong to the workload
and execution dimension.

These dimensions are related but not nested. A Session may handle several
Tasks. A Task normally has an owning Session, but controlled transfer or
delegation may continue it through another Session without changing what the
Task means.

## Canonical Terms

| Term | Meaning | It is not |
| --- | --- | --- |
| **Session** | Durable interaction, context, configuration, and presentation ownership | A Task, a single request, or merely a buffer |
| **Input** | One explicit user submission with stable identity and time | Automatically a new Task |
| **Goal** | A long-lived completion contract that may organize many Tasks | A Task title or a mutable plan |
| **Requirement** | A condition the relevant Goal or Task must satisfy | An execution step |
| **Task** | Independently manageable work with objective, scope, lifecycle, result, and acceptance | A message, Run, Plan, or TODO line |
| **Subproblem** | A bounded question or work slice inside a Task that gives a Run its immediate objective | Necessarily a separate Task or exactly one Input |
| **Child Task** | Independently tracked work whose result contributes to a parent Task | Every checklist item |
| **Plan** | A revisable proposed path for completing work | The work identity or proof of completion |
| **Run** | One execution cycle admitted from input until completion, failure, interruption, or stop | The whole Task |
| **Step** | One model decision cycle and the Tool Batch produced from its response | One Tool Call or every provider retry |
| **Model Call** | One actual request to one provider endpoint | Necessarily one Step |
| **Model Response** | One provider result accepted by the runtime | Necessarily a final answer |
| **Tool Batch** | The complete ordered tool-call set from one Model Response | A guarantee of serial execution |
| **Tool Call** | One typed request to a registered tool | A model decision cycle |
| **Run Stage** | The semantic phase of a Run, currently `working` or `summary` | A sending mode |
| **Incorporation Point** | The Run boundary at which an Incorporate input becomes effective | A change of input mode |
| **Successor Run** | A later Run opened after the active Run settles | Automatically a new Task |

## Relationship Model

```text
Goal
└── Task
    ├── Requirements
    ├── Plan revisions
    ├── Child Tasks
    └── Runs
        └── Steps
            ├── Model Calls
            └── Tool Batches
                └── Tool Calls

Session ── owns interaction/context and references Goals, Tasks, Runs, and Inputs
```

The vertical tree describes work decomposition. Session is deliberately drawn
beside it: it is the environment through which work is discussed, persisted,
inspected, and controlled. Input is also not a vertical workload container. It
is admitted at a Run boundary: one Input may start a Run, enter an active Run at
a Step, or wait for a Successor Run, while several Inputs may enter as one
ordered batch without losing their identities.

## What Makes Something A Task

Work should become a separate Task when its completion can be judged
independently. A Task should be able to answer all of these questions:

1. What outcome is required?
2. What is inside and outside its scope?
3. What evidence proves completion?
4. What is its current lifecycle state?
5. Can it be paused, resumed, cancelled, transferred, or delegated without
   inventing a second identity?
6. What result should a parent Task, Goal, or user receive?

A Task may span many Runs. A Run ending successfully only means that execution
cycle settled; it does not prove the Task's acceptance criteria. Conversely, a
Task can complete after one Run when that Run produces sufficient evidence.

A Plan answers **how work is expected to proceed**. A Task answers **what work
exists and whether it is complete**. Replacing a Plan does not replace the Task.
A TODO item becomes a Child Task only when it needs its own lifecycle, result,
delegation, recovery, or completion decision.

## Run And Step Boundaries

A Run begins when admitted input starts an execution cycle. It ends only at a
recorded terminal boundary: completed, failed, interrupted, cancelled, or
stopped. Pause and hold preserve a Run rather than creating a new one.

A Run has one immediate Run Objective and normally advances one principal
Subproblem. This is a semantic relationship, not an identity constraint. The
same Subproblem may require another Run after a stop or a changed execution
boundary, and an active Run may accept several Inputs that refine its objective.

A Step begins when the runtime prepares context for one model decision. It may
contain more than one Model Call when transport retry or provider recovery is
needed. Once one response is accepted, all complete tool calls in that response
form its Tool Batch. A batch may contain several Tool Calls, and an effect-aware
scheduler may overlap independent calls while preserving their recorded order.

Use qualified names in design and diagnostics. Write "Run 4", "Step 3", or
"Model Call 2" instead of an unqualified "round", "time", or "step" whose
boundary cannot be determined.

## Incorporate Mode And Task Identity

**Incorporate Mode** is one input mode. It accepts direction while a Run is
active and preserves that mode identity regardless of when the input becomes
effective. It never changes into Queue merely because incorporation is delayed.

This is the implemented clean-break contract in Spec 010. The command,
runtime, persistence, recovery, event, prompt, and UI surfaces use the same
terminology and reject former names instead of translating them.

The active Run declares one monotonic semantic stage:

- **working**: ordinary execution; new Incorporate input becomes effective at
  the next eligible Step of the current Run;
- **summary**: final synthesis has begun; new Incorporate input waits for the
  active Run to settle and becomes effective in a Successor Run.

The stage selects a structured **Incorporation Point**, not a different mode.
The current values are `next-step` and `successor-run`. The contract can later
add a bounded value such as `after-steps(N)`, but an implementation must reject
an unimplemented point instead of silently choosing another boundary. The model
may declare `summary` before its literal last call when it has genuinely entered
final synthesis, but the declaration is a serious workflow signal and cannot
oscillate back to `working`.

Input timing and Task identity are independent decisions. An incorporated
correction may continue the same Task in either the current Run or a Successor
Run. A separately submitted request may create a new Task even when it appears
in the same Session. No send mode alone decides whether work is the same Task.

## Typical Flows

### One Input, One Task, Several Steps

The user asks for a defect to be fixed. The Session records one Input and the
runtime creates Task A and Run A1. Step 1 inspects files, Step 2 edits them, and
Step 3 runs verification and writes the final response. Three Steps and several
Tool Calls still belong to one Run and one Task.

### Direction Added During Ordinary Work

While Run A1 is in `working`, the user adds a constraint through Incorporate
Mode. The input keeps its own identity but becomes effective at Step 3 of A1.
It modifies Task A; it does not create another Task or another input mode.

### Direction Added During Final Synthesis

Run A1 has entered `summary` when the user adds another constraint. Reopening
the nearly finished synthesis would make the result unstable, so the input
remains incorporated work but becomes effective in Successor Run A2. Task A is
still the same Task unless the content independently defines new work.

### A Separate Request In The Same Session

After Task A completes, the user asks for an unrelated documentation audit.
The conversation and project context remain in the same Session, while the new
objective, scope, and acceptance criteria create Task B and Run B1.

### A Provider Retry

Step 2 sends Model Call 1, which fails before a response is accepted. The
runtime retries as Model Call 2 and accepts its response. This is one Step with
two Model Calls, not two Steps and not two Tasks.

### One Response With Several Tools

One Model Response requests two independent reads and one write. They form one
Tool Batch containing three Tool Calls. The scheduler may overlap the reads and
serialize the write. A Tool Call count must never be used as a Step count.

### Delegated Child Work

Task A creates Child Task A.1 in another controlled Session. A.1 has its own
Runs, lifecycle, result, and evidence. Its result returns to Task A, but neither
Session identity nor Child Task completion automatically completes Task A.

### A Run Stops Before The Task Is Done

Run A1 stops after a tool error. The runtime records A1 as stopped and Task A as
`needs-attention` or another truthful nonterminal outcome. Starting Run A2 may
continue Task A. Calling A1 finished must never be rewritten as Task A completed.

### One Turn From The Shell

`bin/che` admits one Input, creates or resumes a Session, and runs one Run.
The process exits when that Run ends. The Session file is the same one Emacs
opens later. The shell entry does not create a second kind of Task or Session.

### Queue And Task Identity

Two queued inputs are scheduled as separate future Runs. They may describe two
Tasks, or the second may continue the first. Queue order controls dispatch; it
does not determine workload identity.

## Writing And UI Rules

- User-facing copy may say "conversation" where Session mechanics are not
  important, but design and diagnostics use **Session**.
- Never use Session as a synonym for Task, Run, project, working directory, or
  workspace.
- Never use Task as a synonym for Model Call, Run, Plan, or TODO item.
- Never infer Task completion from a final-looking assistant message.
- Never infer Task identity from the input mode or display location.
- Every diagnostic that mentions a failure should identify its boundary: for
  example, "Model Call failed in Run A1, Step 2" or "Task A needs attention".
- Public documentation introduces Session and Task first, then Run and Step;
  provider and tool details come after those boundaries are understood.

## Related Contracts

- [Architecture](architecture/design.md)
- [User guide](books/user-guide.md)
- [Running-input behavior](../specs/0010-send-while-running.md)
- [Unified runtime tasks](../specs/0016-unified-runtime-tasks.md)
- [Durable work plans](../specs/0022-durable-work-plans.md)
- [Multi-session delegation](../specs/0049-multi-session-delegation-and-transfer.md)
