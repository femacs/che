# AGENTS.md — `CH.E` Engineering Contract

Authoritative contributor and agent rules for `/che`. Every change is gated by [tools/check-boundaries.el](tools/check-boundaries.el).

---

## 1. Layered Architecture &amp; Dependency DAG

The repository separates strictly into three architectural layers:

| Layer | Location | Naming Rule | Allowed Dependencies |
| --- | --- | --- | --- |
| **Components** | `lisp/components/<name>/` | Single public entry `che-<name>.el`; internals `che-<name>-*.el` | Public entries `che-<other>` of lower acyclic DAG components only. Never require `che-<other>-<part>`, `bases/*`, or `assemblies/*`. |
| **Bases** | `lisp/bases/<name>/` | Entry `che-base-<name>.el` | Public component entries `che-<name>` only. Zero domain authority or duplicated loop state machines. |
| **Assemblies** | `lisp/assemblies/` | `che-assembly-<name>.el` | Declaratively wire Bases, Profiles, and Components for one deployment topology. |

---

## 2. Full-Async &amp; Dual-Host Subset

- **Common Subset (`GNU Emacs 31/32 ∩ Eliscript`)**:
  - Every `.el` file must begin with `;;; -*- lexical-binding: t; -*-`.
  - Never use deprecated `when-let` / `if-let`; always use `when-let*` / `if-let*`.
  - Encode/decode JSON exclusively through `che-host-json-encode` / `che-host-json-decode` (empty hash table `{}` for empty objects; preserve `:false`, `:null`, and vector arrays).
  - Enforce `utf-8-unix` across all file, process, socket, and terminal I/O.
- **Zero Synchronous Blocking Primitives**:
  - Outside controlled event-drain helpers in `lisp/components/host/che-host-common.el`, **never** call `url-retrieve-synchronously`, `call-process`, `call-process-region`, `shell-command`, `shell-command-to-string`, `sleep-for`, or blocking `accept-process-output` loops.

---

## 3. Clean Evolution &amp; Delivery Workflow

> [!IMPORTANT]
> Preserve strict clean evolution: **zero internal `schema_version` tags, `v1`/`v2` code branches, legacy format migrators, or compatibility shims**. Version fields belong only on external wire protocols (JSON-RPC `"2.0"`, ACP, MCP).

1. Complete full domain implementation for the target phase (no test-first stubs).
2. Pass full integration &amp; end-to-end verification and fix root causes cleanly.
3. Add targeted protective unit tests, run a clean rebuild, and push GPG-signed commits.

---

## 4. Repository Hygiene &amp; Pre-Commit Gate

- Never commit external reference library/architecture names, private home-directory absolute paths, plaintext secrets/tokens, or generated `.js`/`.mjs` browser outputs.
- Store temporary engineering notes strictly inside `.local/design-tracker.md` (gitignored) and clean them up before final delivery.
- Always run cleanly before committing:

```bash
make clean && make check-boundaries && make check-compile && make clean
```
