# 052 — Provider Request Preparation And Service Routing

Status: active; request preparation, service routing, custom-gateway Go model selection and request-path convergence are implemented; final canonical suite is blocked only by unrelated local Clojure/Ollama environment failures

## Purpose

Model dispatch has two identities that must not be collapsed. The user selects a
model target, while the final URL may require a host-service policy such as
custom-gateway's attribution headers. This spec defines one request-preparation
contract so model routing, provider serialization and transport sending cannot
silently disagree.

### Network terminal classification

A process deletion event alone is not cancellation evidence. Preserve an already
named terminal result; otherwise classify buffered HTTP rejection, incomplete
response, or connection closure before response. Settle once before releasing
buffers. Neither a generic deletion nor diagnostics authorize model retries or
replay of previously completed tools.

## Behavior Contract

Every model HTTP request is prepared exactly once into a canonical request
envelope before any buffer, process or network connection is created. Transports
consume the envelope and must not rebuild the URL, authentication headers,
provider body, timeout or request identity.

A target selected by a user is resolved to a concrete provider, concrete model and
wire protocol before it enters prepared, pending or active model-selection state.
The public selector is display input; the concrete target is the runtime fact.
Retry, stream reconnect and endpoint cooling keep the same concrete target and the
same logical request identity. They never switch providers, models, protocols or
Zen/Go product families.

After the connection profile and endpoint are frozen, the final URL is classified
by a service-client router. The router may add service-owned policy to the
canonical envelope. Generic OpenAI-compatible and Anthropic-compatible serializers
remain service-neutral; service-specific rules live in registered service clients.

## Canonical Request Envelope

The envelope contains:

- concrete provider symbol;
- concrete model string;
- wire protocol. The live plist symbols are `openai`, `anthropic`, and `gemini`. The names `openai-chat-completions` and `anthropic-messages` refer to the first two families. Field placement and the compatible-host table are owned by 057;
- final URL after connection-profile override and endpoint choice;
- HTTP method, currently `POST`;
- canonical HTTP headers;
- one UTF-8 encoded JSON request body;
- request timeout computed by Spec 041 profile-selection ownership, also used
  by Agent safe-checkpoint deadlines;
- request-local transport policy for proxy, TLS and curl selection;
- identity fields: `client-id`, `session-id`, `request-id` and optional
  `project-id`;
- public connection facts safe for diagnostics.

The envelope is transient. It is not persisted, written into the transcript,
copied into restart state or exposed to provider-visible prompts.

## Stream Byte Framing

The SSE response is UTF-8. Native transport chunks are arbitrary octet fragments,
not character or JSON boundaries. Keep an incomplete line as octets; join it with
subsequent octets before decoding each complete line once. Native transport stays
binary in both directions because the canonical request body is already encoded.
This clarifies the response framing boundary without changing request preparation,
provider payload contracts or supported SSE event grammar. Malformed JSON still
reaches the normalized request error; no replacement, silent skip or synchronous
retry is authorized. Cancellation and terminal flushing keep existing ownership.
The regression must split Unicode content and reasoning at every byte boundary
and preserve the exact decoded payload without additional network requests.

## Header Ownership

The core request layer owns `Content-Type` and `User-Agent`. `User-Agent` is
`che/<che-version>` and uses the existing package version constant. This spec
does not authorize a version-number change.

The protocol authentication layer owns `Authorization`, `x-api-key` and
`anthropic-version`. Provider `:headers` may add only non-reserved headers.

The custom-gateway service policy owns `x-custom-client`, `x-custom-gateway-session`,
`x-custom-gateway-request` and `x-custom-gateway-project`.

Header names are compared case-insensitively. Duplicate same-name same-value
headers fold to one entry. Duplicate same-name different-value headers fail before
network I/O. Header names must be valid HTTP tokens, and neither names nor values
may contain CR, LF or NUL. Diagnostics may report header names and body length,
but not authentication values, full request bodies or credential-bearing URLs.

## custom-gateway URL Classification

custom-gateway classification parses the final URL. Substring matching is forbidden.

A URL matches only when all of these hold:

- scheme is `https`;
- host is exactly `custom-gateway.ai` after case normalization;
- no userinfo is present;
- port is absent or `443`;
- path is exactly one of:
  - `/zen/v1/chat/completions`;
  - `/zen/v1/messages`;
  - `/zen/v1/responses`;
  - `/zen/go/v1/chat/completions`;
  - `/zen/go/v1/messages`;
  - `/zen/go/v1/responses`.

The query string remains part of the final URL but does not affect service
classification and must not be logged. Subdomains, suffix hosts, userinfo, wrong
ports, percent-encoded separators, extra path segments and similar-looking paths
do not match.

## custom-gateway Service Policy

Every exact Zen or Go match receives:

- `User-Agent: che/<che-version>`;
- `x-custom-client: che`;
- `x-custom-gateway-session`;
- `x-custom-gateway-request`;
- optional `x-custom-gateway-project`.

`x-custom-gateway-session` uses the owning `che-session` id when the logical request
has one. Standalone helper requests without a session receive a temporary session
id derived from the logical request id and scoped only to that request.

`x-custom-gateway-request` is the logical model request id emitted by
`che-model-request-events`. Retries and reconnects of the same logical request
reuse it. A new model request receives a new id.

`x-custom-gateway-project` is sent only when a session root exists. It contains a
non-reversible `sha256:<digest>` of the root path and never the raw path.

custom-gateway Chat Completions uses Bearer authentication. custom-gateway Messages uses
`x-api-key` with `anthropic-version`. If the selected protocol and final custom-gateway
path disagree, dispatch fails locally instead of trying the generic policy.

## custom-gateway Go Model Routing

The package contains no custom-gateway model catalog. Local configuration owns an
ordered `che-llm-custom-gateway-models` alist whose keys are model ids and whose
values are the explicit wire protocols `openai` or `anthropic`. Local
configuration also owns `che-llm-custom-gateway-default-model`, which must name one
entry in that alist.

When the configured list is non-empty, che registers one public
`custom-gateway` selector with the configured order. Entries marked `openai` route
to the custom-gateway Go Chat Completions concrete provider. Entries marked
`anthropic` route to a hidden custom-gateway Go Messages concrete provider before
prepared, pending or active state is stored. With no configured model list,
che registers no selectable custom-gateway Go provider even when credentials exist.

Model ids must be non-empty strings, must be unique, and must have one of the two
supported protocol values. An invalid entry, duplicate id, missing default, or
default absent from the list fails provider registration locally. Protocol is
never inferred from a model-name substring or a `/models` response.

Zen URLs share the custom-gateway service policy but this revision does not register or
show Zen models. The Responses URL family is classified for correctness but no
Responses adapter or selectable Responses model is introduced.

## Failure Semantics

Missing credentials, conflicting headers, malformed headers, non-custom-gateway spoofing
attempts and protocol/path mismatches fail before network I/O. Remote 401, 403,
429, 5xx and model-unavailable responses use the existing bounded provider-error
surface. No failure switches the provider, model, protocol, endpoint product or
Zen/Go family.

custom-gateway model availability is separate from routing correctness. A request whose
route, authentication and headers match this spec but whose upstream model returns
5xx is an availability failure, not permission to add fallback behavior.

## Acceptance Criteria

- AC-1: one logical request creates one envelope, and every transport reads it
  without rebuilding URL, headers or body.
- AC-2: non-custom-gateway providers keep existing protocol behavior, cancellation,
  timeout, proxy, endpoint cooling and bounded errors; the only global header
  change is the real `che/<che-version>` user agent.
- AC-3: exact Zen/Go URLs receive custom-gateway headers; spoofed hosts, subdomains,
  wrong ports and similar paths do not.
- AC-4: Chat Completions and Messages use their own single authentication method.
- AC-5: session-scoped custom-gateway requests keep one stable session id, while
  different sessions and standalone requests remain isolated.
- AC-6: retry and reconnect keep request identity; new model requests receive a
  new identity; failures never route to another model or provider.
- AC-7: the user sees one `custom-gateway` model group containing exactly the
  configured models in configured order; the package contributes no model ids.
- AC-8: custom-gateway Go model selection persists concrete provider and model, not a
  second drift-prone public alias.
- AC-9: missing credentials, auth failures, rate limits, 5xx and unavailable
  models do not trigger fallback.
- AC-10: title generation, Tool Forge, context compaction, Guard and quick query
  use the normalized model event boundary and pass their owning session when they
  have one.
- AC-11: focused tests, request-routing integration, full load-path source loading,
  byte compilation and the canonical suite pass.
- AC-12: a local configuration can expose Chat Completions and Messages models
  together; live qualification uses the configured ids, while Zen remains
  covered by offline service-policy tests unless explicitly authorized for paid
  live requests.

## BDD Scenarios

- Given a normal OpenAI-compatible request, when any supported transport sends it,
  then URL, headers and body bytes match the same envelope and the envelope remains
  unchanged.
- Given a final Go Chat Completions URL, when a compatible provider sends a
  request, then Bearer authentication and custom-gateway headers are present once.
- Given a final Zen Messages URL, when a compatible provider sends a request, then
  `x-api-key`, `anthropic-version` and custom-gateway headers are present once and Bearer
  authentication is absent.
- Given a spoofed or malformed custom-gateway-like URL, when service routing runs, then
  custom-gateway policy is not applied.
- Given reserved-header conflict or CRLF input, when request preparation runs,
  then dispatch fails locally before network I/O and without exposing secrets.
- Given two requests in one session, when identity is generated, then session and
  project identity are stable while request ids differ.
- Given a standalone request, when it targets custom-gateway, then it receives a
  non-reused temporary session id.
- Given a configured model marked `anthropic`, when the target is prepared, then
  the concrete provider is the Messages provider while the UI still displays the
  public owner.
- Given an custom-gateway request is in flight, when the user selects another model, then
  the old request remains unchanged and the new target waits at the delayed switch
  boundary.
- Given custom-gateway returns 503, when the request completes, then the user sees the
  bounded provider error and no fallback request is created.
- Given a session-owned helper request, when it asks the model, then it passes
  through `che-model-request-events` with the owning session.
- Given a business module calls low-level async request APIs directly, when source
  contract tests run, then the test fails except for the low-level adapter and
  runtime bridge.
- Given an custom-gateway Responses URL, when the router classifies it, then the address
  is recognized but no selectable model or adapter exists in this revision.
- Given a default installation with no custom-gateway key, when che loads, then it
  does not contact custom-gateway, enable the provider or change the global default
  model.
- Given no configured custom-gateway model list, when che loads, then it registers
  no selectable custom-gateway Go provider and contributes no model id.

## Implementation Evidence

Implemented on 2026-09-17/18:

- canonical request envelope and transport convergence;
- final-URL service routing and isolated custom-gateway Zen/Go policy;
- configuration-owned `custom-gateway` model list with explicit per-model protocol
  routes and a hidden Messages concrete provider when needed;
- session-owned helper requests through `che-model-request-events`;
- source-contract test rejecting business-module calls to low-level request APIs.

Validation:

- configuration-owned custom-gateway model routing gate: 27/27;
- source loading: passed with Emacs 30.2;
- byte compilation: exited 0 to a temporary `.elc` directory, with existing
  repository warnings outside this revision;
- official Chinese Go endpoint table checked for configured model ids and
  protocols;
- full suite with Emacs 30.2 first in `PATH`: 2726/2728 passed. The remaining
  failures are `che-execution-isolation-build-runs-official-clojure-cli-offline`
  blocked by Maven Central DNS/cache, and
  `che-ollama-managed-process-is-identified-and-reaped` blocked by the local fake
  Ollama readiness log staying empty. Neither failure is in this request-routing
  contract.

## Non-Goals

This revision does not add a Responses adapter, dynamic model discovery, periodic
refresh, a persisted model catalog, Zen model registration, automatic fallback,
release behavior or version-number changes.
