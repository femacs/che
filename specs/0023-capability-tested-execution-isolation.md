# Capability-Tested Execution Isolation

Status: implemented
Date: 2026-08-28
Roadmap: M15
Decision: 0029

## Goal

Limit what model-directed commands can actually read, write, inherit and reach
over the network. Approval remains an intent decision; execution policy is a
separate operating-system enforcement boundary whose claims must be measured.

## Contracts

The exact unversioned execution request contains `policy`, canonical
`read-roots` and `write-roots`, `network`, allowed environment keys, required
process-tree cleanup and a transient network authorization ID. Durable records
never store environment values or network tokens. Missing or alternate fields
are rejected; no request is silently converted to `local`.

Every backend publishes measured facts for filesystem, network, environment,
timeout, process-tree cleanup, platform and availability. A request starts only
when its selected backend can enforce every required fact. Backend mismatch and
platform unavailability return explicit blocked errors; no restricted policy can
fall back to unrestricted local execution.

## Policies

- `local` is an explicit unrestricted user choice and retains inherited environment behavior.
  Its `network` field declares outbound intent, not host network isolation.
  `network=true` requires the same fresh exact receipt and one-use token as the
  restricted outbound policies; `network=false` preserves existing host execution
  without claiming that the OS blocks network access.
  A supplied timeout still bounds its direct process. A backend-owned asynchronous
  timer publishes `timed-out` and terminates that process without blocking the
  event loop. Completion and cancellation clear that exact process timer; late
  callbacks cannot act on a replacement attempt. On the measured Darwin pipe
  subprocess platform, required cleanup terminates the owned private process
  group without waiting in the UI loop. Non-pipe or unmeasured host cleanup
  requests fail before spawning; detached groups are outside this guarantee.
- `inspect` reads only canonical project roots, writes nowhere and has no network.
- `build` reads and writes declared project roots and has no network.
- `network-inspect` reads declared roots, writes nowhere and has network after
  one fresh exact outer tool decision.
- `networked-build` has build access plus network after one fresh exact outer
  tool decision.

Network authorization is opaque, bound to request, session, task, operation,
permission evidence and approved resource/command digests, and consumed once.
The token also freezes backend, policy, argv and declared network intent; changing
those fields after claim fails before process creation.
The outer tool approval issues one 60-second runtime receipt; the execution
adapter consumes it to mint the request token without asking again. A mismatch,
cancellation or preparation failure spends or revokes the transient authority.
Retry requires a new decision. Approval and Guard continue to own their existing
session audit records; execution emits correlated policy and network facts
without creating another approval store.

## Owned Process Group Termination

Cancellation and timeout immediately signal KILL to only the private group
captured when this backend creates a pipe subprocess. No TERM grace timer,
`accept-process-output` loop or delayed signal may enter the production callback.
The old Darwin termination-grace option is removed. Terminal completion with
required cleanup also closes remaining group children, even after the leader
exits. Ownership is consumed before signalling, so reentrant cleanup cannot
signal the same stale group again. Foreign processes are never inferred from
Task IDs, scanned globally or signalled. A child that deliberately creates a new
session/group is outside the measured group-cleanup guarantee.

The execution metadata and managed-directory cleanup paths still contain
synchronous filesystem work. Removing a cancellation wait is not acceptance of
all I/O latency or the pending ordered asynchronous persistence implementation.

## Darwin Backend

The Darwin backend is registered only with the result of a bounded foreground
`sandbox-exec` deny-default probe. Each process receives a generated profile,
canonical project roots, a backend-owned temporary HOME/TMPDIR, a filtered
environment, optional backend timeout and a private process group. The backend
derives Xcode developer and SDK paths and resolves Apple tool shims to real
binaries so compilers work without granting writes to the system user temp
directory. Installed command entrypoints whose canonical path is inside an
application bundle under `/Applications` receive read access to that exact
bundle's runtime resources. This includes symlinked CLI wrappers. The backend
uses the resolved executable, not arbitrary argument paths; it never adds all
of `/Applications`, a user-directory bundle, write access or network access.

An approved Python entrypoint may resolve through a project virtual environment
to a CPython installation under the user's default `~/.local/share/uv/python/`
store. The backend recognizes only a canonical `cpython-*` installation's
`bin/python` or numbered Python binary, with an existing `lib` directory, and
grants read access to that one installation. A link escaping the managed store,
an arbitrary user executable, argument paths and sibling installations grant no
runtime access. This derives loader/standard-library access from the selected
executable, not additional project file authority; it grants neither writes nor
network and preserves the backend-owned HOME/TMPDIR. Custom installation roots
require their existing explicit resource authority, not a guessed wider root.

Terminal exit, timeout, explicit cancellation and start-preparation errors all
remove backend temporary state. Timeout and cancellation immediately KILL the
captured private group without waiting, covering group descendants as well as
the leader.

The backend is platform-specific and replaceable. Its availability string is a
measured runtime fact, not a compatibility promise; an OS change can make the
same policy unavailable until a different backend is implemented and tested.

## Integrations

Read-only shell commands use `inspect`. Background tasks and project verification
use `build`. Existing MCP, external subagent and transport processes remain
explicit local paths until their own policy requirements are designed; they are
not relabeled as isolated.

Approval mode and exact consent select the execution boundary for every
model-directed command path. `dangerous`, a one-time person approval, a Guard
approval and a matching exact human authorization run only the covered command
on the explicit unrestricted `local` backend: inherited environment, real HOME,
normal network and no sandbox profile. `dangerous` applies this contract to the
whole session; exact consent applies it only to the approved proposal.

Deterministic rule decisions remain isolated: shell inspection uses `inspect`,
while background work, verification and REPL use `build`. A process proposal is
fully normalized before approval, but its project boundary is enforced only
after the consent kind is known. Its call-specific approval predicate checks
normalized directories and declared resources against the current file boundary
before the automatic read-only fast path; outside resources require an exact
decision, not an implicit sandbox expansion. File-tool containment and frozen target
identity remain independent capability boundaries.

An Agent-facing background-task summary exposes only its public task ID,
command, status and exit code. Backend log paths remain internal because they
live outside the project read boundary. Output is consumed only through the
session-scoped task-output operation; no public result may invite the Agent to
read an inaccessible implementation path.

## Acceptance

- project reads succeed while project-external reads fail;
- project writes and real Clang compilation succeed;
- parent writes and symbolic-link escapes fail;
- inspect/build network bind fails while approved network-inspect and
  networked-build binds succeed;
- network receipt and request token are exact, one-use, absent from durable
  request JSON and removed on cancellation or preparation failure;
- undeclared environment variables and the real user HOME are hidden;
- backend mismatch and missing platform capability fail before process creation;
- timeout and cancellation remove shell children, listeners and temporary roots;
- backend preparation failure removes a temporary root created before process start;
- inexact records fail before installation and never become local requests;
- dangerous mode runs shell commands, background tasks, verification steps and
  REPL processes on the `local` backend;
- a one-time person approval, Guard approval or matching exact human
  authorization preserves host cwd, HOME, environment and network for exactly
  the covered process proposal;
- deterministic rule-authorized process calls retain the `inspect` / `build`
  sandbox and boundary checks;
- shell, background task and verification adapters preserve their existing behavior.

## Verification

The foreground probe reported Darwin `scoped` filesystem, `controlled` network,
`explicit` environment, timeout and process-tree cleanup as available. Sixteen
focused execution tests and forty-seven adapter tests passed with zero unexpected
results. Process, listener and temporary-directory scans were empty after the
tests. The canonical suite result is recorded in the M15 stage log.

## Native Signed Publication

Spec061 native publication uses fixed asynchronous local read observations before
approval, then explicitly approved host execution for signing and existing
configured authentication. Every subprocess has a deadline and required measured
private-group cleanup. Push records network=true and consumes its exact token;
read checks and commit do not claim OS network isolation. General process/file
boundaries are unchanged. Native code validates owned Git topology and scheduler
resources instead of declaring the shared metadata root as a generic write grant.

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

## Signed native integration

Spec061 `vcs_publish integrate` extends the exact native outbound protocol with
signed fast-forward landing to an observed default branch. An explicit old-object
lease, ancestor proof, bounded all-commit signature validation and published
source tracking identity are required before and after exact consent. Existing
owned workspace/repository locks, async cancellation and one-use outbound receipt
remain authoritative. This grants no generic process metadata or policy mutation.
