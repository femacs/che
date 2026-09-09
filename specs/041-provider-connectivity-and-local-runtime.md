# Provider Connectivity And Local Runtime

Status: active
Date: 2026-09-07
Roadmap: M25
Depends on: Specs 005, 008, 029, 030, 037 and 038

## Goal

Make endpoint, proxy, concrete-model limits and reasoning controls explicit frozen
run capabilities, and let chat.el connect to or own a bounded local Ollama runtime
without hiding process lifecycle or silently changing model behavior.

## Connection Profiles

A versioned connection profile contains provider/protocol identity, endpoint,
network policy, proxy policy, TLS policy, authentication-source reference and
timeouts. Secret values are resolved only at dispatch and never persisted, logged
or projected to the Agent.

Configuration precedence is explicit:

```text
run override > session profile > provider profile > application default
```

The resolved profile id and digest are frozen in the run capability snapshot. A
change while a run is active applies to the next model request only through a new
run revision; no in-flight request mutates transport configuration.

The durable run context stores only the selected profile id and bounded public
facts. Restart recovery resolves the private profile again from its owner, then
requires its id, revision, digest, source, network/proxy/TLS policy and timeouts to
equal the frozen public facts before parsing or executing the next effect. A
missing or changed profile fails closed; credentials and explicit proxy secrets
are never copied into the run record.

Proxy modes are `inherit`, `direct` or `explicit`. An explicit proxy records scheme,
host, port and an auth-source reference. Invalid TLS/proxy combinations fail before
network dispatch with a typed error and redacted diagnostics.

Provider tool schemas are part of the same immutable request capability. Their
JSON scalar types must survive capture, persistence, restart and final request
encoding exactly. In particular, JSON `false` remains a boolean and must never be
serialized as an implementation marker string; an empty object remains `{}` and
must never collapse into JSON `null`.

### Implemented Connection, Transport And Model Baseline

The first M25 slice provides a strict versioned private profile store, provider,
session, application and run binding precedence, provider-registration fallback,
direct/inherited/explicit proxy policy, TLS policy, auth-source references,
timeouts and bounded public facts. Model dispatch freezes the resolved profile as
request-local capability input; tool preflight receives the same private value and
restart recovery rehydrates it only after matching the immutable public identity.

The transport slice consumes that request-local value without consulting mutable
provider registration again. It applies the frozen endpoint and authentication
owner to synchronous, asynchronous and streaming requests. `direct` mode uses the
in-process transport and suppresses ambient Emacs proxy settings. `inherit` uses
the active process proxy when one exists, while `explicit` always uses its declared
proxy. Proxy requests use curl with a mode-0600 request config and send the body on
stdin, so credentials and payloads do not enter argv or ordinary transport logs.

Connection timeout is enforced independently of response time. Non-streaming
requests also honor the frozen request timeout; streaming retains an unbounded
response interval after connection so a slow but live model is not terminated by
an unrelated wall-clock limit. Unsupported URL schemes, malformed proxy/TLS facts
and missing auth-source material fail before dispatch with bounded diagnostics.

The exact-model slice resolves context window, maximum output, supported tuning
keys, fixed values, thinking choices, reasoning-effort vocabulary and declared
incompatibilities from one exact provider/model identity. Unknown and unsupported
tuning values are rejected before transport. Fixed values are injected when absent,
while an explicit conflict is rejected instead of silently overwritten. Generic,
OpenAI-compatible, Anthropic and Gemini request builders no longer invent a
temperature value. Gemini also omits an undeclared output limit; Anthropic's
protocol-required output limit must come from the effective request or verified
provider configuration and otherwise fails explicitly.

Each Agent request freezes a bounded `modelProfile` containing provider, protocol,
model, source, limits, supported choices, fixed values and effective request values.
The same governed tuning options survive durable pause/restart without credentials.
Restart attachment re-resolves the profile and refuses drift before another request
or tool effect; the recoverable Task records the precise refusal reason.

The managed-runtime slice now registers an explicitly no-auth local provider only
after at least one concrete model is discovered.  `launch`, `status` and `stop`
share one asynchronous runtime owner.  It records a private, atomic and bounded
process identity, refuses to adopt an existing listener, validates PID/start/argv
before every signal, reconciles restart state without killing anything and writes
debounced bounded logs through mode-0600 atomic replacement.  Persisted enum and
list values are decoded through closed vocabularies, and oversized state or
readiness bodies are rejected before general parsing.

## Exact-Model Tuning

Settings attach to an exact provider/protocol/model identity, not a marketing family
or guessed alias. A model profile may define:

- context-window and maximum-output limits;
- thinking enabled/disabled when the provider supports the choice;
- reasoning-effort tier from the provider-declared vocabulary;
- supported request options and incompatible option combinations;
- evidence source, verification time and expiry.

The common layer validates options first. Provider/model adaptation may narrow or
translate a supported option but cannot invent an unknown effort, weaken authority
or silently route to a different model. UI controls show effective value and
provenance. Unsupported values fail before dispatch rather than being ignored.

## Ollama Runtime

Ollama is available in two explicit modes:

- `external`: chat.el connects to a configured endpoint and owns no process;
- `managed`: chat.el starts, observes and stops one process that it owns.

`chat-ollama-launch` and `/ollama launch` start a managed runtime asynchronously,
record the executable, argv, environment allowlist, process identity, endpoint,
bounded log reference and readiness result, then register a connection profile.
The implementation uses the installed CLI's server operation; integration-launch
commands for other applications are not the server lifecycle API.

`chat-ollama-status` and `/ollama status` report ownership, process state and API
readiness. `chat-ollama-stop` and `/ollama stop` stop only a process whose ownership
record matches this runtime. Startup reconciliation never kills a foreign listener.

chat.el does not install the CLI, download a model or pull model weights implicitly.
Those are separate explicit human operations. Runtime logs and readiness bodies are
bounded and redacted. Process startup, health checks and shutdown never block the UI
thread.

## Acceptance

- direct and explicit-proxy fixtures reach the same test provider while recording
  distinct frozen profile identities;
- secrets never appear in session JSONL, runtime events, Trace or error text;
- changing endpoint/proxy/tuning during an active request cannot mutate that request;
- restart continuation refuses a missing or changed connection profile before any
  new request or tool effect;
- strict tool-schema booleans remain booleans across capability capture, durable
  reload and final provider request encoding, and every no-argument tool retains
  an object-valued parameter schema;
- unsupported reasoning effort and incompatible thinking options fail before
  transport start;
- exact model identity and effective context/reasoning settings are visible in run
  evidence and survive restart;
- an external Ollama endpoint is never stopped by chat.el;
- a managed runtime reaches readiness, serves a bounded multimodal-capable request
  when the selected model supports it, and shuts down without an orphan process;
- a foreign process on the configured endpoint produces a precise ownership conflict;
- launch failure, timeout and restart reconciliation leave no owned process or
  unbounded log;
- deterministic transport tests precede focused live local-model acceptance.
