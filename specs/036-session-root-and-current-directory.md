# Session Root, Working Directory And Work Targets

Status: active; directory-first creation implemented, remaining topology planned
Date: 2026-09-07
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
change. Session naming is independent and may remain anonymous while directory,
instruction and tool routing are already fully defined.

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

## Directory And Target Commands

- `/root` reports session root, working directory and active target.
- `/root <dir>` changes only the session root after validation.
- `/cd <dir>` changes only the working directory.
- `/target list` shows bounded registered targets and evidence.
- `/target add <dir>` detects and registers one target without selecting it.
- `/target use <id-or-unambiguous-name>` selects an active target.
- `/target remove <id>` removes registration only when no active task/workspace
  depends on it.

Matching interactive commands include `chat-switch-session-root`,
`chat-switch-session-workdir`, `chat-add-session-target` and
`chat-switch-session-target`. Runtime changes are audited and never sticky plain
input commands.

## Run Snapshot And Routing

Each Agent run freezes session root, working directory, registered-target digest,
active target id, target root, instruction-graph digest and owned workspace id. A
tool call names its target and effective directory. Relative writes without an
unambiguous active target fail before side effects.

Changing root, working directory or active target while work is in flight creates a
new revision for the next safe boundary. If the current effect depends on the old
directory, the run pauses with `capability-snapshot-stale`; it never switches a
process underneath an active call.

Instruction graphs are assembled per scope: session root, working directory and
each relevant work target. Canonical source/scope/digest identities deduplicate
overlap. A rule applies only to paths inside its declared scope; registration does
not flatten all target rules into one string.

## Workspace Return

An owned workspace always belongs to exactly one work target and records its source
target root. When a merge or release removes that workspace, any session directory
inside it is atomically moved back to the source target root and the next run
snapshot is revised. If the source root no longer exists, the session returns to a
valid session root and reports `needs-attention`.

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
5. a runtime switch during an active effect applies only at a safe revised snapshot.
6. releasing the active owned worktree returns the session to its source target and
   leaves no reference to the removed path.
7. restart restores root, working directory, targets, active target and workspace
   association exactly or reports a typed missing-path condition.
8. session groups never grant file scope and never appear as work-target identity.
9. instruction fragments retain distinct source, scope and digest identities.
10. all path discovery is bounded, read-only and covered by nested, symlink and
    multi-repository fixtures.
11. creating a session selects and restores its working directory before naming,
    and an anonymous session never loses that directory when its title arrives.
12. a complete path pasted into the creation prompt is accepted by one `RET`,
    including a quoted path containing spaces; empty input selects the canonical
    current directory and a missing path fails without creating a session.
