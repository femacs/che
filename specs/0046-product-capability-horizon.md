# Product Capability Horizon

Status: planned inventory
Date: 2026-09-07
Priority: P1-P5
References: Specs 001-049

## Purpose

Keep broad product ideas discoverable without turning them into current promises
or allowing them to interrupt the active implementation sequence. This document
classifies capability families, assigns an owner or future design need and defines
promotion rules. Normative behavior remains in the referenced Specs.

## Priority Order

1. **P1: usable conversation-driven coding.** Complete Spec 042 and M22-M26.
2. **P2: long-horizon Roadmap mode.** Complete Spec 043 after P1 acceptance.
3. **P3: richer session organization and collaboration.** Session modes,
   discussion export, message relations, composite views and local multi-Agent
   collaboration.
4. **P4: distributed and extensible operation.** Headless/server runtimes, remote
   rules, subscriptions, connectors, plugins, cross-node transfer and automation.
5. **P5: enterprise and domain platforms.** Enterprise collaboration, content
   suites, media experiences, specialist development systems and service markets.

A lower number wins when work competes for the same runtime or UI surface. New
ideas enter the Spec 027 admission ledger and this horizon; they do not preempt an
active atomic item unless the user marks them urgent or they expose a safety or
data-loss defect.

## Capability Map

### Core Conversation And Coding

- session lifecycle, exact provider/model configuration and delayed switching:
  Specs 007-010, 030, 037 and 041;
- Markdown/MDP, typed output, reasoning/tool folds and interim/final grouping:
  Specs 004-006;
- files, images, attachments and long pasted text: Spec 017;
- session-scoped context/wire logs, filtered historical recall, Agent
  self-awareness, scratch storage and shared knowledge: Specs 009, 019, 021, 027
  and 040;
- multi-step/multi-tool execution, finite/unlimited step budgets, approval and
  command safety: Specs 001-003, 011-013, 023, 029 and 038;
- append, interrupt, queue, staging, queue edit/merge/split and work shelf:
  Specs 010, 025 and 026;
- project roots, working directories, work targets and public commands: Specs 036
  and 040;
- language and model-specific optimization: Specs 028 and 029;
- pause, hold, resume and stop: Spec 039.
- native user personalization and general Agent rule settings: Spec 047.

### Goals, Planning And Collaboration

- durable Goal, replaceable Plan/TODO and work notes: Specs 021-022 and the active
  reliability plan;
- Roadmap long-horizon orchestration: Spec 043;
- requirement admission, historical recall, global catalog, parent/child/sibling
  Agents, roles, topics and local messaging: Spec 027;
- remote event subscriptions, scoped rules, distributed/headless sessions and
  collaborative groups: Specs 031-034;
- session modes and discussion export: Spec 044;
- replies, quotes, multi-session pages and explicit merge/split: Spec 045;
- read-only review and coding collaboration: the active reliability plan M16.

### Runtime, Automation And Control

- unified foreground/background tasks and process ownership: Spec 016;
- checkpoints, workspaces and execution recovery: Spec 018;
- REPL runtimes: Spec 035;
- timers and reusable scheduled work compose Spec 031 events with Spec 016 tasks;
  a separate scheduler Spec is required before implementation;
- a bounded local static HTTP service composes task/process ownership and explicit
  port policy; a separate service-runtime Spec is required before implementation;
- command-line, daemon, remote-control and server operation build on Specs 020,
  033 and 040 and require authenticated authority projection;
- independent computer control is the exploratory Spec 048 application boundary;
  it cannot bypass typed effects, approval, isolation or audit.
- multi-session delegation and local/remote task transfer: Spec 049; implementation
  begins only after P1 acceptance and preserves every existing state owner.

### Extension And Connection Surface

- skills, profiles, roles and plugins: Spec 015;
- connection profiles and local model runtimes: Spec 041;
- external connectors, Git hosting, repository review services, bots and outside
  AI runtimes require versioned adapters over existing event, task, artifact and
  approval contracts;
- remote rule and skill catalogs use signed subscription/update contracts from
  Specs 031-032, never arbitrary prompt concatenation.

### Personal, Distributed And Enterprise Product

Future designs may cover personal knowledge, identity, authenticated human/Agent
collaboration, work attribution, enterprise messaging, organizational storage,
collaborative documents, project management and private/on-premise deployment.
They must preserve per-session privacy, explicit participant identity, scoped
authority and attributable work records from Specs 024, 027 and 034.

app-bridge and JM may provide transport or application integration, but local chat
semantics remain independently testable and no network layer becomes the owner of
session truth.

### Rich Input And Domain Experiences

Voice input, speech-to-text, audio/video playback, design workflows, AI-driven
application builders and specialist review systems are future capability packs.
They reuse typed content/artifacts and mode-scoped capability resolution. Each
requires its own threat model, resource ownership and acceptance corpus before it
is advertised.

### Service Marketplace Horizon

Remote human/Agent service delivery, including work performed on a participant's
machine, is exploratory. A future Spec must define identity, informed consent,
device authority, billing/work measurement, audit, revocation, dispute evidence
and data isolation before any implementation or product promise.

## Promotion Rule

A horizon item becomes construction work only when:

1. an owning Spec defines data, authority, lifecycle, UI, failure and cleanup;
2. dependencies and conflicts with accepted Specs are resolved in the design;
3. deterministic tests and a bounded live acceptance plan exist;
4. it is placed after the current higher-priority gate;
5. the active plan and handoff name it explicitly.

Until then it is a recorded requirement, not an implemented or scheduled
capability.
