# che Documentation

This directory contains human-facing product documentation. Normative behavior
belongs in `../specs/`; Agent-only plans, evidence, decisions, and historical
investigation belong in `../.agents/`.

## Start Here

| Document | Use it for |
| --- | --- |
| [Repository overview](../README.md) | Install, start, and understand the project at a glance |
| [User guide](books/user-guide.md) | Complete commands, the shell one-turn entry, interaction modes, approvals, storage, and coding workflows |
| [Code workflows](code-mode-usage.md) | Project-aware editing, context, verification, and editor commands |
| [Quick reference](code-mode-cheatsheet.md) | A compact command sheet |
| [Project status](PROJECT_STATUS.md) | Supported, experimental, and deferred capability areas |
| [Troubleshooting](troubleshooting-pitfalls.md) | Recurrent failures, causes, and repairs |

The public HTML version is available at the
[GitHub Pages site](https://liuchong.github.io/che/).

## Concepts And Operations

| Document | Scope |
| --- | --- |
| [Sessions, Tasks, Runs, and Steps](concepts.md) | Canonical product vocabulary, boundaries, and typical flows |
| [Architecture](architecture/design.md) | Runtime layers, ownership, data flow, and invariants |
| [Prompt cache design](architecture/payload-cache-optimization.md) | Planned request-prefix optimization; not implemented |
| [Context budget](context-budget.md) | Category allowances, overflow policy, and inspection |
| [Resident context](resident-context.md) | Protected instruction syntax and caps |
| [Self-knowledge and storage](self-knowledge-and-storage.md) | Session log, scratch space, memory, and knowledge notes |
| [UI performance diagnostics](ui-performance-diagnostics.md) | Request-level rendering and responsiveness evidence |
| [Long-document workflow](tips/long-document-workflow.md) | Section-by-section drafting and revision |

## Product Contracts

Specifications are the authority for accepted behavior. Guides explain how to
use that behavior and must not silently redefine it.

| Area | Specification entry |
| --- | --- |
| Running-input admission | [Spec 010](../specs/0010-send-while-running.md) |
| Unified workload identity | [Spec 016](../specs/0016-unified-runtime-tasks.md) |
| Unified chat and coding surface | [Spec 021](../specs/0021-structured-work-context.md) · [Spec 042](../specs/0042-phase-one-conversational-coding-readiness.md) |
| Reading and source navigation | [Spec 003](../specs/0003-reading-workflow-and-navigation.md) |
| Privacy-safe session export | [Spec 024](../specs/0024-privacy-safe-session-export.md) |
| Programming evaluation | [Spec 028](../specs/0028-programming-evaluation-corpus.md) |
| Model-adaptive reliability | [Spec 029](../specs/0029-model-adaptive-reliability.md) |
| Conversational coding readiness | [Spec 042](../specs/0042-phase-one-conversational-coding-readiness.md) |
| Long-horizon Roadmap mode | [Spec 043](../specs/0043-roadmap-mode.md) |
| Session modes and export | [Spec 044](../specs/0044-session-modes-and-discussion-export.md) |
| Message relations and views | [Spec 045](../specs/0045-message-relations-and-composite-session-views.md) |
| Capability horizon | [Spec 046](../specs/0046-product-capability-horizon.md) |
| Personalization and Agent rules | [Spec 047](../specs/0047-user-personalization-and-agent-rule-settings.md) |
| Independent computer use | [Spec 048](../specs/0048-independent-computer-use-app.md) |
| Multi-session delegation | [Spec 049](../specs/0049-multi-session-delegation-and-transfer.md) |
| Session custom system prompt | [Spec 050](../specs/0050-session-custom-system-prompt.md) |
| Two-stage compaction | [Spec 051](../specs/0051-two-stage-compaction.md) |
| Memory, notes, and knowledge | [Spec 053](../specs/0053-memory-notes-and-knowledge.md) · [Spec 054](../specs/0054-memory.md) · [Spec 055](../specs/0055-notes.md) · [Spec 056](../specs/0056-knowledge.md) |
| Provider protocols and session fields | [Spec 057](../specs/0057-provider-protocols-and-session-fields.md) |
| Command-line one turn | [Spec 058](../specs/0058-cli.md) |

## Documentation Boundaries

- `README.md` is a concise entry point, not a complete manual.
- `books/` holds long-form guides that are read by section.
- `articles/` holds focused architecture and practice articles.
- `tips/` holds short, immediately reusable notes.
- `pages/` and `index.html` are the static public site.
- `PROJECT_STATUS.md` describes capability maturity without copying volatile
  test counts, commit hashes, or campaign results.
- `troubleshooting-pitfalls.md` uses the fixed `Problem`, `Cause`, `Solution`
  shape and merges duplicates before adding entries.

## Maintenance

When behavior changes, update the owning Spec first when the contract changes,
then update the user guide, Pages, command help, and focused reference together.
Keep revision-bound test totals and live-model evidence in `.agents/` records;
link to durable evidence instead of turning a transient result into product copy.

Local links, documented commands, Pages navigation, and the README size budget are
checked by `tests/unit/test-docs.el`.
