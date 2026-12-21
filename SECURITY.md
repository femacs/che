# Security Policy

## Reporting a Vulnerability

Please **do not** open a public issue for security vulnerabilities. Report suspected security issues privately via **GitHub Security Advisories** on `femacs/che`, or email `mail@liuchong.dev` with reproduction steps and affected components.

## Security Model & Trust Boundaries

- **Deterministic Policy Modes**: Tool execution is governed deterministically by `readonly`, `default`, `auto-workspace`, and `full-auto` modes in `lisp/components/policy/che-policy.el`.
  - `readonly` allows only inspection tools.
  - `default` operates as a strict allowlist: only read-only inspection tools run automatically; all mutating, network, subagent, memory, and external MCP tools require explicit approval.
  - `auto-workspace` restricts unprompted file writes/edits/patches strictly inside the active workspace after checking every target path (including `apply_patch` payloads) against secret-path guards.
- **Sensitive Path Protection**: Read/write/edit/patch access to `.ssh/`, `.gnupg/`, `.aws/`, `.env*`, private keys (`id_rsa`, `id_ed25519`, `id_ecdsa`), `.authinfo*`, `.netrc`, `credentials.json`, and profile `daemon.json` files is denied outside explicit operator override.
- **Loopback Daemon**: Binds to `127.0.0.1` by default, generates its Bearer token using `/dev/urandom` CSPRNG bytes, writes `daemon.json` atomically with `0600` permissions, and verifies tokens in constant time.
- **Webhooks**: Verify HMAC-SHA256 signatures (or configured Bearer tokens) in constant time with persistent `delivery_id` deduplication.
- **HTTP Redirects & Proxy**: Cross-origin redirects automatically strip `Authorization`, `x-api-key`, `Cookie`, and `Proxy-Authorization` headers.
- **Telemetry & Memory Hygiene**: API keys and bearer tokens are redacted before writing rotating logs (`events.log.jsonl`) and blocked from memory storage.
