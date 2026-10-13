# Parent attribution in private token receipts

Native child Runs may have no local programming Task: their adapter Task belongs
to the parent Session. Keep taskId unchanged, including null. Do not fabricate
a local Task or reinterpret accounting metadata as execution authority.

At final request preparation capture parentSessionId and parentTaskId from the
actual connection Session only when its ID matches the request sessionId.
Parent Task comes from that Session's parentTaskId metadata; parent Session comes
from its dedicated parent-session-id field. Copy only bounded identity strings.
Absent/mismatched connection Sessions give null parent attribution. Caller-supplied
parent option fields cannot override these captured facts.

The canonical model runtime captures these bounded facts before removing its
connection-session object from transport options. It clears any supplied
receipt-parent-facts and replaces it with its own Session projection. The final
LLM envelope accepts that projection only for the matching request sessionId;
no live Session object or transcript is forwarded to the provider.

Retain these two fields with the request's dispatch, usage and terminal receipts,
even if live Session metadata changes before settlement. Credential suffix and
full hash still come from final dispatched authentication headers. This changes
neither wire request body/headers, model context, caching, tool authority, Run
lifecycle nor approval. Logging remains asynchronous through its owned writer.
No additional model request, Session enumeration or transcript scan is permitted.

Reports must distinguish local taskId from parentTaskId and correlate by Run and
Session; historical receipts stay unchanged. Missing attribution is unknown,
not an inferred configuration label or an invented task owner.

Model-backed session summaries declare purpose `context-compaction` at their
canonical request producer. Receipts distinguish this auxiliary work from Agent
programming and approval guards. Purpose is local accounting metadata, never an
extra prompt or model call. Existing unclassified historical rows remain unchanged;
attribution from matching session events must be explicitly qualified in reports.

Error receipts retain errorClass from canonical transport classification only
for timeout, dns, connect, tls, http, http-5xx, mid-stream-close and idle-timeout.
Missing or unknown classifications stay null; do not infer a class from error prose.
No raw error message, partial model content or credentials are copied into the
receipt. An error without usage retains unknown computation/billing cost.

Usage receipts represent cumulative counters for one request, not additive
stream deltas. Merge valid nonnegative integer updates into its last snapshot;
missing or invalid fields do not erase previously known counters. Suppress an
unchanged normalized snapshot, including a repeated provider usage frame. Mark
new receipts with usageKind=cumulative-snapshot. Keep distinct request identities
independent even when counters match. Retire the bounded snapshot with terminal
request identity. Provider events and model requests remain unchanged.

Reports merge historical usage updates by requestId, use its final known counters
once, and then sum across requests. Never sum successive usage snapshots. Missing
usage remains unknown; repeated snapshots do not imply extra provider requests.
