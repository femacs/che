# 060: Asynchronous Human Shell Jobs

Status: accepted design; native UI adapter implemented; graphical acceptance pending

## Scope

Human shell input through `/cmd`, bang and cmd mode must return to the Emacs
command loop immediately after dispatch. Replace the UI synchronous return-string
adapter with an owned asynchronous job. Session builtins remain immediate local
operations. This does not change command trust, grammar, approval, execution
backend selection, exported environment or working-directory rules in Specs
011/012/023. Model tool execution is outside this UI adapter change.

No synchronous UI fallback is allowed when a module or backend is unavailable.
Errors are reported visibly. A job starts through the existing execution runtime;
its durable attempt remains the external execution authority. The job is only
transient ownership of that attempt, output buffers and a positive deadline.
It is not an Agent Run, a storage owner or restart permission.

## Ownership And Completion

A job owns its execution record, main process, stderr pipe, output buffers and
one deadline. Completion requires the owning execution record to be terminal, main process
termination acknowledged by the wrapped main sentinel and stderr EOF;
process sentinels form this asynchronous barrier without waiting loops. Physical
exit/EOF while the wrapped main sentinel still owes its record transition cannot
classify a running record as failed or completed. Timeout,
cancel, startup failure and normal completion settle exactly once. Close sets
terminal ownership before cancelling processes so synchronous or late sentinels
cannot publish success. Only owned records and pipes are cancelled.

Capture the buffer, Session object, exported environment and directory at launch.
A result is inserted only into that still-live owning buffer with the same Session
object. Concurrent commands have separate jobs; one completion cannot clear or
cancel another. A job survives edits to input and cwd without changing its captured
execution request. Buffer kill and Session buffer reinitialization cancel only
its jobs. `/cancel` cancels those jobs as well as its existing response behavior.
No new command/event vocabulary or automatic retry is introduced.

The existing output text/truncation/full-spill contract remains; stdout and stderr
are separate and both fully drained before formatting. No synthetic stderr process
status line appears. Startup errors and cancellation are visible, never success.
Echo and running/cancel hint are immediate; completion text names the submitted
command so parallel results remain distinguishable. The returned handle projects
running/terminal ownership. The
existing transcript insertion preserves input and point; no streaming redraw is
introduced in this stage.

## Performance And Remaining Scope

The command duration cannot be paid in a UI `accept-process-output`, sleep, sit or
process-live loop, nor moved unchanged into a timer. A real delayed command must
return with a live handle before completion while parent timers run. Tests cover
stderr EOF after main exit, timeout, cancel and duplicate/late sentinels, buffer
kill/reinitialization, exact environment/cwd, trust refusal and parallel jobs.

Existing execution record persistence, output spill/formatting and filesystem
admission are still synchronous; this stage does not claim all I/O or large-output
UI latency is fixed. They remain explicit performance work together with Spec059
Session commit activation, reads, retention/export and rendering. No real history
is deleted, no GUI restart/hot-load and no completed workload replay is required
for the isolated native regression fixture.
