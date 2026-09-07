# Provider Connectivity And Local Runtime

Status: planned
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

Proxy modes are `inherit`, `direct` or `explicit`. An explicit proxy records scheme,
host, port and an auth-source reference. Invalid TLS/proxy combinations fail before
network dispatch with a typed error and redacted diagnostics.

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
