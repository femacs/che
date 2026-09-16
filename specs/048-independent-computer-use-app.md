# Independent Computer Use App

Status: planned (exploratory design record)
Date: 2026-09-07
Priority: P4
Depends on: Specs 016, 017, 018, 024, 033, 039, 040 and 046

## Goal

Record the boundary for a future independent Computer Use application that can
observe and operate a graphical computer under explicit human authority. It is a
separate application and runtime, not a collection of hidden chat.el tool calls.

No implementation, product availability or supported platform is claimed by this
record. A construction Spec requires separate feasibility, accessibility,
security, latency and recovery investigations.

## Application Boundary

The application owns operating-system observation and input execution. chat.el
may act as one controller through a versioned protocol, but remains the owner of
its own session, Goal, plan, message and approval records. Neither side copies the
other's state store.

The protocol separates:

- **observation**: bounded screen/window/accessibility snapshots with provenance,
  freshness and redaction metadata;
- **intent**: a proposed typed action or bounded action plan;
- **grant**: exact device, application/window, action class, duration and limits;
- **execution**: stable operation identity and lifecycle;
- **evidence**: before/after observations, result and uncertainty;
- **control**: pause, resume, force stop, reconcile and revoke.

Natural-language model output is never executed directly. Every side effect must
cross typed validation and the effective grant boundary.

## Safety And Privacy

- device connection and human identity are authenticated independently;
- passwords, secure fields and excluded applications are not exposed to model
  context or ordinary logs;
- observations are minimized, short-lived and referenced rather than copied into
  transcripts;
- destructive, financial, identity, publication and external-message actions
  require explicit policy and evidence appropriate to their effect;
- remote control is opt-in, visibly active and immediately revocable;
- force stop prevents new actions, cancels controllable in-flight input and
  preserves an auditable partial result;
- restart never repeats an ambiguous non-idempotent action automatically.

## Product Shape

The independent App needs its own connection/status view, current observation,
action timeline, permission scope, emergency stop, owned-process cleanup and
accessibility support. Headless service operation and a visible local controller
are two projections of one runtime, not two behavior implementations.

Future specialization may include desktop operation, browser operation, design
workflows and application-specific adapters. Each adapter declares its observation
and action vocabulary and cannot bypass the common grant/audit boundary.

## Promotion Gate

Before implementation enters an active Roadmap milestone, a follow-on Spec must
freeze protocol schema, supported platforms, trust model, redaction, action
taxonomy, accessibility strategy, deterministic simulator, kill behavior,
resource limits and a real-device acceptance plan.

At minimum, acceptance must prove exact-window authority, stale-observation
refusal, secret redaction, immediate force stop, restart reconciliation and zero
actions outside the granted application/action scope.
