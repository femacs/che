# Contributing to CH.E

Thank you for helping improve **CH.E** (`che`).

## Architecture Rules

Every change must preserve the four-layer unidirectional architecture enforced by `tools/check-boundaries.el`:

1. **Components** (`lisp/components/<name>/`): Public entry `che-<name>.el`, private helpers `che-<name>-*.el`. May depend only on public entries of lower acyclic components.
2. **Bases** (`lisp/bases/<name>/`): Thin surface adapters (`che-base-<name>.el`) over public component entries. No duplicated loop or policy state machines.
3. **Assemblies** (`lisp/assemblies/`): Declarative topology wiring (`che-assembly-<name>.el`).
4. **Full-Async Dual-Host Subset**: Target the common lexical-binding subset of FEmacs 0.0.4 / GNU Emacs 31/32 and Eliscript 0.1.6. Blocking primitives are banned outside `lisp/components/host/che-host-common.el`.

## Development Checks

Run the full clean verification sequence before submitting changes:

```sh
make clean
make check-boundaries
make check-compile
ELISCRIPT="$(command -v eliscript)" make test
make clean
```

## Hygiene & Commit Guidelines

- Keep internal code clean: no internal schema version tags or compatibility shims.
- Never commit secrets, personal absolute paths, generated `.mjs`/`.elc` artifacts, or unrelated third-party names/assets.
- Sign commits with GPG (`git commit -S`) using clear Conventional Commit subjects (`feat:`, `fix:`, `refactor:`, `docs:`, `test:`, `ci:`, `chore:`).
