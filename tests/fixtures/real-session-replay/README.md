# Real-Session Replay Fixtures

These fixtures contain only normalized event shapes, aggregate counters,
acceptance thresholds and generalized postconditions for the cases maintained in
the real-session reliability ledger. They contain no transcript text, source
session id, repository identity, source path, account, credential or remote URL.

`chat-real-session-replay` validates a strict per-event field allowlist before it
extracts message, tool, failure, transition, context, persistence and cleanup
metrics. A missing historical measurement remains `null`; it is never inferred
from a different unit. In particular, the current source records measured context
characters but not encoded context bytes, so both initial fixtures intentionally
fail the required context-byte metric.

The committed baseline binds the fixtures to the clean implementation revision
that existed before M22 runtime behavior changed. It is an intentionally failing
measurement of the historical behavior, not an expected-output golden file and
not evidence that M22 acceptance has passed.
