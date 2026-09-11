# Prompt Prefix Cache Optimization

> Status: planned; no implementation is claimed by this document.

## Objective

Restructure provider payload construction around a deterministic stable prefix
and an append-only dynamic trajectory. Providers that explicitly support prompt
caching may project that structure into their native cache controls, while the
canonical request remains valid when caching is unavailable.

This is an optimization project, not part of the current documentation cleanup.
Behavior, security boundaries, and recovery semantics take precedence over cache
hit rate.

## Problem

Long Agent requests repeatedly include resident instructions, tool schemas, and
other largely stable material. Cache-aware APIs can sometimes reuse that prefix,
but only when its serialized content and ordering remain stable.

The current provider layer does not expose one canonical classification of:

- stable resident instructions;
- stable tool definitions;
- request-scoped environment and policy facts;
- dynamic conversation and tool trajectory;
- provider-specific cache identity and usage evidence.

Without that classification, individual adapters may reorder fields, mix dynamic
data into a stable prefix, or report a cache optimization that cannot be audited.

## Design Constraints

1. Accepted prompt, tool, approval, context, and recovery behavior must remain
   unchanged unless its owning specification is revised first.
2. Stable segments must serialize deterministically: ordering, whitespace,
   schema projection, and capability selection all matter.
3. Dynamic facts such as time, working directory changes, budget reminders, and
   recent tool results must not rewrite earlier stable content.
4. Cache controls are provider capabilities. Adapters send them only when the
   active connection profile explicitly supports the field.
5. The runtime must not guess cache behavior from a model-name substring.
6. Cache keys and telemetry must not contain credentials, user message text, or
   raw private paths.
7. Pre-1.0 internal structures may be replaced cleanly. The design does not keep
   aliases, dual payload builders, or fallback serialization merely for an
   abandoned internal format.

## Proposed Architecture

### Canonical Segment Model

Introduce an ordered request representation with explicit segment classes:

| Segment | Stability | Examples |
| --- | --- | --- |
| Resident policy | session-stable | base Agent rules and selected profile |
| Tool contract | request-series-stable | normalized tool schemas and names |
| Request facts | request-scoped | provider, model, approval, work target |
| Trajectory | append-only | user, assistant, and tool-result messages |
| Continuation hint | step-scoped | budget or recovery guidance for the next step |

The segment model is language-independent. Provider adapters decide how a
supported wire protocol represents each segment.

### Deterministic Prefix Identity

Calculate a digest from the canonical serialization of cache-eligible segments.
The digest is evidence and a cache-key input, not a replacement for the actual
payload. Logs record only the digest, segment sizes, adapter, capability revision,
and cache policy.

A prefix identity changes when any semantic input changes, including the selected
Agent profile or tool schema. It must not change because of map iteration order,
incidental whitespace, or unrelated dynamic trajectory growth.

### Provider Projection

Each adapter declares facts such as:

- whether explicit prompt-cache controls are supported;
- which payload locations accept those controls;
- whether cache identity is supplied by the client or derived by the provider;
- how cached input usage is reported;
- which token-limit and streaming-usage fields are valid.

The adapter maps canonical segments only to fields supported by that contract.
Absence of a cache capability produces the normal current payload, not a second
legacy execution path.

### Dynamic Trajectory

Conversation messages and tool results remain append-only until context policy
chooses compaction. Request-scoped reminders are appended near the continuation
point instead of mutating resident instructions. Compaction creates a new,
explicit prefix generation with its own digest and checkpoint.

### Observability

Normalize available provider usage into optional fields:

- input and output tokens;
- cached input tokens;
- cache-write tokens when reported;
- time to first event and total duration;
- prefix digest and generation;
- adapter capability revision.

Missing provider evidence remains unknown. The UI and reports must not convert an
absent metric into zero or claim a cache hit from latency alone.

## Delivery Stages

1. **Inventory** maps every current payload builder and every source of resident,
   request-scoped, and dynamic content.
2. **Canonical projection** introduces deterministic segments and golden payload
   tests without enabling provider cache fields.
3. **Behavior parity** verifies tool calls, attachments, streaming, reasoning,
   compaction, retry, and recovery against the previous accepted behavior.
4. **Capability integration** adds cache controls one provider adapter at a time
   behind explicit capability declarations.
5. **Usage normalization** records cache evidence without coupling core logic to
   provider-specific response fields.
6. **Bounded live validation** confirms wire acceptance and reported cache usage
   only for providers and credentials explicitly available for that campaign.
7. **Long-session observation** compares real sessions and feeds findings back
   into context and prefix design.

Token-limit normalization and streaming usage collection may be delivered as
independent provider correctness work. They must not be hidden inside a cache
change or used as evidence that caching itself works.

## Acceptance Criteria

- Identical semantic inputs produce byte-identical cache-eligible projections
  and the same prefix digest.
- Dynamic trajectory growth does not alter the stable-prefix digest.
- Changing resident policy, tool schema, provider capability revision, or Agent
  profile changes the digest.
- Providers without an explicit cache capability receive no unsupported cache
  fields.
- Existing request behavior passes focused and canonical regression suites.
- Live validation records the exact adapter, capability, request digest, provider
  usage evidence, latency, and failure class.
- Cost or latency benefits are stated only after repeatable provider evidence;
  this design sets no unverified percentage target.

## Risks

- A semantically harmless serialization change can invalidate a remote cache.
- Provider behavior and usage fields can change independently of chat.el.
- Overly broad stable segments can freeze data that should be request-scoped.
- Overly narrow segments reduce reuse and add complexity without benefit.
- Cache optimization can obscure a correctness regression if payload diffs are
  not inspected before live testing.

The first implementation goal is therefore deterministic, auditable payload
construction. Reduced cost and latency are later validation outcomes, not design
assumptions.
