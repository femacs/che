# UI Performance Diagnostics

## Purpose

Streaming UI problems must be diagnosable from the Session where they occurred.
A fast batch benchmark cannot reproduce the user's heap, frame, hooks, windows,
or event-loop pressure.  At the same time, logging every stream chunk would add
synchronous file writes to the hottest path and could create the lag being
measured.

`che-ui-performance-diagnostics` therefore collects bounded numeric counters
in memory.  It writes a periodic live checkpoint while a request is active and
one summary when the request ends.  It is enabled by default and records no
message body, reasoning text, tool result, or local path.

## Records

The global diagnostic log contains periodic lines beginning with
`[UI-PERF-LIVE]` and one terminal line beginning with `[UI-PERF]`.  The same
request also appends one structured `ui-performance` record to:

```text
~/.che/sessions/wire/<session-id>.jsonl
```

Both records carry the request id and terminal outcome.  The Session wire is the
authoritative source when several chat buffers are active at once.

The live checkpoint defaults to a 30-second interval.  It is intentionally a
single bounded log write, not a per-chunk trace.  It exposes event volume,
render demand, completed paints, maximum timer lateness and GC time even when a
request never reaches its terminal summary.

Request preparation also emits phase marks for model switching, plan recovery,
capability synchronization, context selection, tool-prompt construction and
the two budget passes.  These marks distinguish a blocked transport from work
performed synchronously before the transport starts.

The visible send command is an event-loop admission boundary.  It records the
canonical user turn, redraws from durable state and returns before Agent request
preparation starts on a zero-delay continuation.  This is not a worker thread:
the continuation still runs on Emacs' main loop, so every preparation phase
must remain bounded.  Provider I/O is asynchronous after dispatch.  Required
pre-effect checkpoints are ordered durability records, not fire-and-forget
writes; their payloads use message references, bounded Git summaries and
append-only state records. Accumulated full tool-result strings still recur in
recovery snapshots, so ordered persistence is not yet bounded or asynchronous.
Tool-message projections trim/truncate results and cannot serve as lossless
recovery references. A private lossless storage probe establishes feasibility;
it does not establish a supported recovery format or UI latency improvement.
Spec 059 defines the accepted ordered worker/commit/result-reference design;
its production activation is pending. Native IPC probes preserve parent timers
under delayed child I/O, but do not establish graphical responsiveness.

The send trace includes `record`, `redraw`, `live`, `PAINT`, `tools` and `start`
marks.  A delay before `record` belongs to checkpoint/admission persistence; a
delay between `PAINT` and `start` belongs to Agent preflight.  State diagnostics
record sizes and phase durations, never message bodies or raw paths.  Do not
add synchronous per-save or per-event logging to make a hot path observable;
one bounded terminal record and periodic live checkpoints are the supported
observer.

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
6. If the request has no terminal line, read the latest `[UI-PERF-LIVE]`
   checkpoint.  A growing event count with few paints indicates coalescing;
   rapidly increasing paints or timer lateness indicates main-loop pressure.
7. If preparation dominates, compare the latest run-state byte count with its
   record count.  A small number of lifecycle records must not multiply full
   transcript or checkpoint bodies.  Inspect references and bounded summaries
   before changing timer cadence or adding concurrency.

Disable the summary only for measuring the observer itself:

```elisp
(setq che-ui-performance-diagnostics nil)
```

Changing the live render interval before reading these records discards the
causal evidence this instrumentation is intended to provide.
