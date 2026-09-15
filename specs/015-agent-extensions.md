# Agent Extensions

Status: implemented
Date: 2026-08-28
Roadmap: M3
Decision: 0021

## Goal

Let hooks, reusable skills and custom agents change runtime behavior without
forking the agent loop, branching on a provider name or widening a session's
authority. Resolution happens before dispatch and produces a bounded snapshot
that can be inspected and audited later.

## Trust Boundary

User manifests live under `~/.chat/skills/` and `~/.chat/agents/`. Project
manifests live under `.chat/skills/` and `.chat/agents/`, but remain inert until
their canonical project root appears in
`chat-extension-trusted-project-roots`.

Manifest files are JSON data. Discovery records filenames and precedence only;
the body is parsed when an identifier is resolved. Readers reject oversized,
malformed or structurally inexact manifests and never evaluate text from them.

## Runtime Hooks

`chat-runtime-hook` is one unversioned named declaration over `chat-event`, not a
second event bus. A declaration states:

- stable id, owner and source;
- blocker or observer phase and accepted event types;
- deterministic priority;
- handler and optional local timeout;
- project root when the source is project-local.

Blockers may target only lifecycle events that M1 marks blockable. Their
timeout and failure decisions therefore inherit the lifecycle fail-closed
policy. Observer failures remain isolated. Plugin-owned declarations join the
plugin rollback stack and are removed or restored when their owner stops.

## Skills

`chat-skill` has one unversioned shape containing an id, revision, description, instructions,
requested tools and model capability requirements. The id must match the
manifest filename. Explicit registrations outrank files; trusted project files
outrank user files.

Instructions and requirements become active only when a resolved profile names
the skill. A skill may narrow the effective run but cannot advertise or execute
a tool outside the authority already granted by the session and profile.

## Agent Profiles

`chat-agent-profile` has one unversioned shape and can declare ordered parents, instructions,
provider and model preferences, required capabilities, skills, enabled and
disabled tools, approval mode, maximum steps, context budget, subagent limit
and background intent.

Resolution follows these rules:

1. parent profiles resolve left to right and cycles fail;
2. instruction fragments append in provenance order;
3. tool allowlists intersect and disabled tools union;
4. approval resolves to the stricter value;
5. numeric limits resolve to the smaller value;
6. skills add instructions and requirements but no authority;
7. known model capability conflicts fail before transport starts.

The selected profile id persists in the existing session tool configuration.
Each run receives a transient execution-session copy containing its effective
overlay, while the original transcript and earlier session messages remain
unchanged. A `profile-resolved` event stores a bounded reproducibility snapshot
with profile revision, source digest, model choice, skill revisions, effective
authority and conflict diagnostics.

Profile resolution produces separate provider and concrete-model values. A
provider override without an explicit model resolves that provider's default;
it never inherits the previous provider's model. The resulting pair is frozen
on the Agent Run before dispatch. Profiles, follow-up options, retries and child
execution cannot replace the model after the Run starts.

Context-budget and background fields are part of the closed shape so later
task and context stages can consume them. M3 resolves and snapshots these
fields; it does not claim task scheduling or a new context compaction policy.

## Current Contract

Built-in code, office and daily capability commands register current-schema
profiles. Session tool overlays and runtime extensions use the same profile and
named `chat-runtime-hook` contracts without an alternate hook path.

Forged tools use one unversioned, closed persistence header containing exactly
`chat-tool`, `name`, `description`, `language`, `parameters` and `permissions`.
Readers reject old version headers, missing or extra fields and malformed JSON;
there is no migration, fallback reader or inferred default shape.

## User Settings Boundary

Spec 047 owns the native personalization and general Agent rule settings surface.
It edits structured preference/rule records and resolves them through this profile
contract plus Spec 021 context fragments. It does not add another profile store,
prompt builder, extension loader or authority path.

## Acceptance

- every extension uses the existing runtime and lifecycle contracts;
- project-local extension data is inactive until explicitly trusted;
- model conflicts fail before a request reaches a provider;
- every Run and child Run has one immutable provider/concrete-model pair;
- no skill or profile silently widens tools or weakens approval;
- resolved behavior is inspectable, reproducible and session-audited;
- changing a profile does not rewrite history.
