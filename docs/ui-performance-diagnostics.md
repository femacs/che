# UI Performance Diagnostics

## Purpose

Streaming UI problems must be diagnosable from the Session where they occurred.
A fast batch benchmark cannot reproduce the user's heap, frame, hooks, windows,
or event-loop pressure.  At the same time, logging every stream chunk would add
synchronous file writes to the hottest path and could create the lag being
measured.

`chat-ui-performance-diagnostics` therefore collects bounded numeric counters
in memory and writes exactly one summary when a request ends.  It is enabled by
default and records no message body, reasoning text, tool result, or local path.

## Records

The global diagnostic log contains one line beginning with `[UI-PERF]`.  The
same request also appends one structured `ui-performance` record to:

```text
~/.chat/sessions/wire/<session-id>.jsonl
```

Both records carry the request id and terminal outcome.  The Session wire is the
authoritative source when several chat buffers are active at once.

## Reading The Metrics

- `events`: event count plus a per-type distribution.  This shows whether one
  request was dominated by text chunks, reasoning, tools, or lifecycle events.
- `renders`, `scheduled`, `coalesced`, `immediate`, and `paints`: demand versus
  actual paint work.  High event volume is expected; high paint volume is not.
- `timer-late`: the delay between a paint timer's due time and its actual
  callback.  A high value means the Emacs main loop was busy elsewhere, even if
  each measured paint was cheap.
- `paint avg/max`: end-to-end live paint duration.
- `capture/surface/tail/follow/normalize`: cumulative time spent capturing
  window state, updating request/tool surfaces, rendering the live tail,
  restoring window positions, and normalizing accumulated stream content.
- `redraws avg/max`: full transcript reconstruction.  Live output should mostly
  use tail paints; repeated expensive full redraws require investigation.
- `windows follow/preserve/input`: render-time window decisions.  A preserved
  count proves that manual reading state was observed rather than treated as a
  bottom-following window.
- `content/tail/buffer`: maximum accumulated response characters, unstable
  Markdown tail characters, and chat buffer size.  These make size-dependent
  cost visible without retaining text.
- `gc`: collections and collection time during the request.

## Triage Order

1. Compare `timer-late max` with `paint max`.  A large timer delay with a small
   paint points outside the renderer; a large paint points inside it.
2. If paint is large, compare the five phase totals.  `surface` includes request
   panel and tool-target projection; `tail` includes Markdown rendering.
3. If `normalize` grows much faster than content size, inspect accumulated
   content processing before paint coalescing.
4. If `redraws` is high, correlate their count with `message-appended`, model
   switch, terminal, and explicit fold events in the same Session wire.
5. Check GC before changing refresh cadence.  A slow phase that triggered a
   collection is not automatically the allocator that dominates every run.

Disable the summary only for measuring the observer itself:

```elisp
(setq chat-ui-performance-diagnostics nil)
```

Changing the live render interval before reading these records discards the
causal evidence this instrumentation is intended to provide.
