# Session Root, Working Directory And Work Targets

Status: active; topology, effect routing, dependency guards and workspace return implemented; the work target is an entry point under `dangerous`, 2026-09-17
Date: 2026-09-09
Roadmap: M24
Decision: —

## Goal

Represent where a conversation is anchored, where a command runs and which real
projects it may operate on as three different concepts. A working directory may
contain zero, one or many projects, and one session may intentionally work across
multiple projects without calling its UI grouping a project.

This spec replaces the earlier one-root-equals-one-project assumption. It is a
clean pre-1.0 contract: there is one current representation and no compatibility
shadow, fallback schema or dual write.

Session root is explicit state. Reading it never substitutes working directory,
code-project metadata or the active target. Constructors that need an anchor
must set it in the same transaction that establishes the initial filesystem
context; a malformed or incomplete Session therefore exposes no root instead of
quietly acquiring a different identity.

Every consumer preserves that distinction. Capability capture may register an
active target from an explicit Session root, but never from the working
directory. Request context, approval repository identity and instruction
discovery likewise carry a missing root as missing; none reconstructs it from
cwd. Working directory remains an independent execution and relative-path scope.

## Vocabulary

- **session group**: catalog/UI organization for chats. It grants no filesystem
  scope and is never called a project in runtime contracts.
- **session root**: stable instruction and context anchor for the conversation. It
  may be a directory containing several projects or no repository at all.
- **working directory**: current directory used for relative paths and process
  execution. It may move frequently and does not redefine the session root.
- **work target**: a real external project, repository or source tree that the
  session may inspect or change. It has stable identity, canonical root, kind,
  detection evidence and scoped instruction graph.
- **active target**: the work target selected for an operation, task or plan item.
- **owned workspace**: a checkout/worktree or other isolated directory created for
  one work target under the workspace ownership contract.

## Detection And Registration

Interactive creation begins with an explicit working-directory choice, not a
session-name prompt. The selected canonical directory is persisted before the new
buffer opens and supplies the initial session root until an explicit `/root`
change. The same creation transaction registers the detected work target and
selects it as active, so the first Agent request can read and write within the
explicitly chosen scope without a later `/target` repair. Session naming is
independent and may remain anonymous while directory, instruction and tool routing
are already fully defined. A constructor must reject reinitializing an existing
target registry instead of silently replacing it.

The creation prompt is a direct path submission surface, not a navigational
directory picker. It starts empty, accepts a pasted absolute or relative path on
one `RET`, trims surrounding whitespace and one matching quote pair, expands `~`
and environment variables, requires an existing directory, then persists its
canonical `file-truename`. Empty input selects the current directory. `RET` never
means "descend into this candidate" and therefore cannot force a user to choose
the path one component at a time.

Detection combines canonical filesystem identity, VCS evidence and recognized
project markers. It records why a candidate was detected, nested-boundary evidence
and confidence; it never treats the first manifest found as permission to write.

Git top-level is strong repository evidence but does not erase nested project
boundaries. Marker files establish language/build identity only when their parent
relationship is unambiguous. Ambiguous candidates are listed for explicit
selection. Detection performs no recursive unbounded scan and no write.

Registration creates a versioned work-target record with target id, canonical root,
kind, VCS identity when present, marker evidence, instruction-graph roots and
timestamps. Removing registration does not delete files or a workspace.

## Implementation Status

The current implementation persists one bounded registry of at most 64 canonical
targets. Read-only breadth-first discovery inspects at most 256 directories through
depth two, does not follow directory symlinks and preserves explicit nested marker
boundaries instead of always lifting them to a containing Git root. Registration,
selection and removal publish durable revisioned audit records. Removal requires an
exact target id and refuses the active target or a target with an owned workspace.

The immutable run capability snapshot freezes the complete registry digest, active
target and instruction-graph digest. The protected runtime projection exposes total
count, at most 16 bounded identity summaries, a truncation flag and detailed active
target identity. A registered path that vanished after persistence fails snapshot
creation with `che-work-target-path-missing`; it is never silently replaced by root
or cwd. Root, cwd and active-target instruction graphs remain separately scoped and
are deduplicated only by fragment identity.

Tool inspection, scheduling, checkpointing, approval and execution now share the immutable
route reconstructed from the run capability snapshot. Every prepared call carries snapshot,
target, effective-directory and optional workspace identity. Precise file and process writes
require an active target and remain inside its canonical root, or inside its matching owned
workspace when one is active. A missing target, registry mismatch, vanished route directory
or out-of-target write becomes a typed `tool-route-invalid` result before plugin hooks,
checkpoint mutation, approval or external effects. Read-only and target-neutral tools remain
valid for a conversation with no filesystem root; absence of a directory is not itself a
corrupt route. Before target selection, reads are bounded to registered targets and the frozen
working directory. After selection, both reads and writes are bounded to the active effect root;
other registered targets and globally configured roots cannot silently widen that call.

Workspace release now validates a safe return plan before cleanup, persists the
workspace transition, moves every session-owned directory reference and live buffer
default directory outside the workspace, and only then permits Git removal. A session
save failure leaves the workspace present and retryable. A missing source falls back to
the stable session root, retains the workspace and reports `needs-attention`; a registered
target rooted inside the workspace blocks cleanup until that topology is repaired. Return
and cleanup publish distinct facts.

Agent Task creation now freezes the selected target in durable task metadata. Plan creation
binds the immutable executing route when called as a tool, including an explicit target-free
route, and otherwise binds the selected session target. Removing a target refuses any same-
session nonterminal Task or active/blocked Plan carrying that identity. Closed historical work
does not become a permanent topology lock.

Safe-boundary adoption of in-flight target changes is not implemented by this slice and remains
required below.

## Directory And Target Commands

- `/root` reports session root, working directory and active target.
- `/root <dir>` changes only the session root after validation.
- `/cd <dir>` changes only the working directory.
- `/target list` shows bounded registered targets and evidence.
- `/target add <dir>` detects and registers one target without selecting it.
- `/target use <id-or-unambiguous-name>` selects an active target.
- `/target remove <id>` removes registration only when no open Task, open Plan or owned
  workspace depends on it.

Matching interactive commands include `che-switch-session-root`,
`che-switch-session-workdir`, `che-add-session-target` and
`che-switch-session-target`. Runtime changes are audited and never sticky plain
input commands.

## Work Target As Entry, Not As Boundary, Under `dangerous`

A work target keeps its identity, registration, canonical root, instruction
graph and ownership role in every mode. What changes under `dangerous`
(Spec 012) is only whether it bounds a filesystem effect:

- with approval modes that still ask, an active work target bounds routed file
  writes, and a write outside it is a `boundary` refusal;
- under `dangerous`, the working directory and the active target act as the
  entry point: they decide relative-path resolution, process default directory
  and which instruction graph is discovered first, and they do not restrict which
  path a call may read or write.

The snapshot still freezes root, working directory, active target and workspace
identity, because those are identity facts that effect routing must keep exact
even when they grant no boundary.

## Run Snapshot And Routing

Each Agent run freezes session root, working directory, registered-target digest,
active target id, target root, instruction-graph digest and owned workspace id. A
prepared tool call records its snapshot, target and effective directory. Filesystem
writes without an unambiguous active target fail before side effects, and an active
owned workspace replaces its source target only when workspace identity and source
root match the frozen route exactly.

Process normalization runs inside that same route before scheduler resource classification,
so relative directories and declared effects cannot resolve once for scheduling and again
against a different directory for approval or execution. Live capability drift is checked
after lifecycle call transformation but before plugin hooks and checkpoint creation. Route
or preparation failures are ordered tool results; they cannot escape an asynchronous callback
and strand a durable batch.

Every explicit work-target registration, selection or removal first records a
`workTargets`-only capability refresh on the session's active run, then persists the
topology change. The current model response and its effects retain their original
snapshot; the revised topology is adopted only at `before-model-request`. The refresh
is sealed in the executable context, so pause, detach or restart cannot turn a known
change into unexplained drift. A failed refresh record aborts the topology write.

Changing root or working directory while work is in flight follows the same safe-boundary
principle. Any unannounced directory, target, tool, approval or credential drift remains
`capability-snapshot-stale`; an explicit target change never grants permission to absorb
another field. No path change switches a process underneath an active call.

Instruction graphs are assembled per scope: session root, working directory and
each relevant work target. Canonical source/scope/digest identities deduplicate
overlap. A rule applies only to paths inside its declared scope; registration does
not flatten all target rules into one string.

## Workspace Return

An owned workspace always belongs to exactly one work target and records its source
target root. When a merge or release removes that workspace, any session directory
inside it is atomically moved back to the source target root and the next run
snapshot is revised. If the source root no longer exists, the session returns to a
valid session root, retains the workspace and reports `needs-attention` so cleanup is
never mistaken for recovery.

No released path may remain as working directory, active target root or default
tool directory. Workspace cleanup and directory return publish independent facts so
a successful merge cannot hide a failed return.

## Acceptance

1. A session root containing two repositories detects two work targets without
   selecting one for writes.
2. `/cd` never changes session root or active target; `/root` never changes working
   directory.
3. ambiguous target names and nested markers perform no write and request explicit
   identity.
4. one session can alternate operations across two registered targets while every
   call records the correct target, rules and canonical directory.
5. registering, selecting or removing a target during an active or detached run leaves
   the current snapshot unchanged, persists one `workTargets` refresh and adopts it only
   at the next safe revised snapshot; unrelated drift still stops the run.
6. releasing the active owned worktree returns the session to its source target and
   leaves no reference to the removed path.
7. restart restores root, working directory, targets, active target and workspace
   association exactly or reports a typed missing-path condition.
8. session groups never grant file scope and never appear as work-target identity.
9. instruction fragments retain distinct source, scope and digest identities.
10. all path discovery is bounded, read-only and covered by nested, symlink and
    multi-repository fixtures.
11. creating a session atomically persists its root and working directory, registers
    the detected target and selects it as active before naming; an anonymous session
    never loses that topology when its title arrives or after restart.
12. a complete path pasted into the creation prompt is accepted by one `RET`,
    including a quoted path containing spaces; empty input selects the canonical
    current directory and a missing path fails without creating a session.
13. after switching to another target, the former target cannot be removed while a
    Task or Plan remains bound to it; closing those owners permits removal.
14. a Session with only a working directory has no root, repository identity or
    implicit work target; capability capture and context assembly preserve that
    explicit absence.

### Workspace authority and content observations

Run capability drift compares workspace ownership identity, route, source root, base
revision and availability. `dirty` and `owned-active` describe the same available
owned workspace; their content cleanliness observation does not grant or revoke
execution authority. Preserve the observation in persisted/public facts, but do
not stop a Run solely because edits or a signed commit change cleanliness. Missing,
foreign, released or otherwise unavailable states and identity changes remain
drift. Git mutations continue to enforce their exact HEAD and remote leases.
