# Reading private token usage receipts

Private JSONL receipts live in `~/.che/token-usage/`. Each request has dispatch,
usage and completed/error records correlated by requestId. Count token values
from usage records; do not sum dispatch and terminal records as extra requests.

keySuffix and keySha256 come from the final request's actual authentication
headers. Compare the full hash for identity and show only the suffix; provider
configuration names alone do not establish which credential paid for a request.
No full credential is written.

Group by purpose, actual credential hash, sessionId, runId and taskId. Native
child Runs may have taskId=null: parentTaskId identifies their parent adapter
Task, while parentSessionId identifies its Session. Keep these fields distinct.
They are captured from the matching connection Session at dispatch and retained
through settlement, rather than looked up later from mutable state. Missing
historical fields remain unknown; do not rewrite old receipts or invent owners.

inputTokens, outputTokens, cacheReadTokens and cacheWriteTokens preserve provider
reported values separately. Cache-read tokens are part of input, not additional
input. Derive noncached input only when the relevant counts are known. A null
usage field is unavailable, not zero. The writer queues records asynchronously;
its acknowledgement counter ignores messages from a superseded worker.
