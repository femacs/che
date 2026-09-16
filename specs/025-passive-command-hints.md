# Spec 025: Passive Input Hints

- Status: superseded (no successor spec: the shipped design is the input-hint registry, `chat-input-hint-*`)
- Scope: reusable chat input hint engine and slash-command provider
- Replaces: automatic completion-popup option and TAB-triggered selection sessions
- Depends on: Decision 0012, the canonical slash command table and chat i18n

## Problem

A developer typing a slash command needs to see which command names still match
the current prefix. A selectable completion UI is the wrong interaction: it owns
keyboard focus, gives `RET` a candidate-selection meaning, introduces a second
commit step and can move the chat window while the developer is typing.

The input surface instead needs a passive hint. It may show possible continuations,
but it must never become an interactive control. Slash commands are the first
provider, not a one-off renderer.

## Interaction Contract

When point is at the end of a slash-command token that begins at the chat input
marker, the UI may render matching command names. `/s` may therefore show `/save`,
`/send` and `/stage`. The hint disappears when the token no longer denotes a
command prefix, point leaves its end, an argument separator or second slash is
entered, the input is cleared, or the command is submitted.

The hint has all of these invariants:

- it has no selected row, cursor, marker, active keymap or focus;
- Up, Down, mouse movement, `RET` and command dispatch never enter the hint;
- `RET` always keeps the existing chat send/dispatch meaning in one key press;
- it is rendered as restrained buffer text with no border, panel background or
  graphical selection treatment;
- it is display-only: it does not enter buffer text, kill/yank data, session
  storage, transcript, model context or input history;
- it is derived from the canonical command table and the current UI language,
  so the hint cannot advertise an unavailable command;
- at most `chat-ui-command-hint-limit` rows are visible, with a default of 8 and
  an allowed range of 1 through 10;
- the list appears below the input line when all visible rows fit there without
  scrolling the window; otherwise it appears above. When neither side fits the
  requested count, it uses the side with more room and truncates to that room;
- showing, updating and hiding it preserve point, input text and `window-start`.

## Ordering

`chat-ui-command-hint-sort-order` defaults to `alphabetical`. Names are compared
deterministically after case folding, with the original display name as the tie
breaker.

The optional value `frequency` uses successful command dispatch counts stored on
the current session. Higher counts come first; unseen commands and equal counts
fall back to the same alphabetical order. Usage affects display order only. It
cannot remove a candidate, change prefix matching or influence `TAB` completion.

## TAB Completion Contract

`TAB` is independent of the passive hint and never navigates it. It queries the
normal completion-at-point source for the current input token, then performs only
deterministic prefix expansion:

1. one candidate completes to that full candidate;
2. several candidates complete only through their longest common prefix;
3. no candidate, an exact input or no longer common prefix leaves the input
   unchanged;
4. `TAB` never starts a completion session, opens a menu, selects a row or changes
   the meaning of the next `RET`.

This contract applies equally when the active source is slash-command completion
or path completion. Candidate display remains a convenience; prefix completion
must work with the hint disabled.

The former automatic path-completion option and post-insert popup path are removed,
not retained as an opt-in. Path completion remains available through the same
completion-at-point source, but filesystem candidates are computed only after an
explicit `TAB`. A repeated `TAB` with no additional common prefix remains a no-op;
it does not open a selectable list.

## Architecture

The reusable implementation lives in an input-hint module independent of slash
parsing. It owns a buffer-local zero-width overlay and a provider contract. A
provider receives the current buffer/input facts and returns either no model or a
pure hint model containing source identity, prefix and bounded candidates with
display text, completion text and optional annotation. Providers run in declared
priority order; the first applicable provider owns the current hint.

`chat-mode` supplies the slash-command provider and the geometry adapter. One
post-command observer asks the engine for a model, adds deterministic ordering,
direction and visible row count, then projects it to `before-string` or
`after-string`; cleanup deletes the overlay.

The observer must be bounded by the number of registered commands. It performs no
I/O, timer polling or model work. Session command-usage counters are updated only
after a known command handler has been invoked successfully.

Future providers may cover in-memory subcommands, configured model names, loaded
tool names or other bounded vocabularies. Every provider must remain synchronous
and pure: no filesystem scan, process, network request, model request, minibuffer
or unbounded session-history walk may occur from the typing observer. I/O-backed
sources such as path completion stay user-triggered through `TAB` unless they
later gain an already-warm bounded cache with explicit invalidation.

## Non-Goals

- candidate selection, candidate focus or keyboard navigation;
- child frames, tooltips, minibuffers, menus or third-party completion frontends;
- fuzzy, semantic or substring matching;
- automatically inserting a candidate because it ranks first;
- changing slash parsing, unknown-command fallback, sticky command ownership,
  send modes or message staging.
- synchronous I/O or model work while observing ordinary typing.

## Acceptance

Automated tests must prove:

- `/` and a partial prefix show only matching canonical/current-language names;
- alphabetical and frequency ordering are deterministic and capped at 10;
- ties and unseen commands use lexical order;
- enough room selects below, insufficient room selects above, and constrained
  space truncates without moving point or `window-start`;
- moving point away, adding an argument, sending and clearing remove the overlay;
- the overlay adds no buffer characters and owns no keymap;
- `RET` dispatches exactly once while a hint is visible;
- `TAB` completes one candidate or a longest common prefix without opening a
  completion session;
- command and path completion still exclude each other at the slash/path boundary;
- command-table/help/i18n consistency and the full canonical suite remain green.

## 候选显示在哪里（2026-09-16 固化）

- 正常情况：候选画在输入行**上方或下方**的零宽 overlay 上，被动、不可选择、不动焦点、不动输入。
- 排序：先按使用频次，再按字母序；最多 10 行。
- **兜底**：如果窗口没有可用行（放置算法返回 0 行），或者 overlay 放置后仍不可显示（实测出现过 overlay 一创建就是 detached：`overlay-buffer` 与 `overlay-start` 均为 nil），候选会**在 echo 区（状态栏）列出**，形如 `/命令`。这仍然是被动、不可选择的：不接管输入、不阻塞输入、不引入第二次提交。
- 前缀匹配**同时认规范名与当前语言译名**（见下）；完成表的候选也是两者都提供。

### 为什么曾一度只剩状态栏（已查明）

提示 overlay 是**零宽**的；而 Emacs 的 `evaporate` 语义是"overlay 一变空就被删除"，零宽 overlay 从出生起就是空的 —— 于是设置 `evaporate` 的那一瞬间它就被删掉，随后缓存仍认为"已显示"，永不重画。实测链路：`make-overlay` 返回的对象在缓冲里、位置 3；两次 `overlay-put` 之后仍在；`setq` 存入的同一对象 `overlay-buffer`/`overlay-start` 全为 nil；期间没有 `delete-overlay` 调用。

**规则**：零宽 overlay 不得设 `evaporate`。提示的消失改由刷新负责（token 消失后下一次按键模型即为 nil，随即清除）；overlay 挂在 marker 上，文本变动时自行跟随。状态栏那条兜底保留为最后手段（窗口无可用行、或 overlay 仍放不下时）。证据与复现见 `.agents/30-records/logs/stage-2026-09-16-command-hint-vanishes.md`。
