# Multimodal Content

Status: active; bidirectional deterministic workflow implemented, final provider acceptance pending
Date: 2026-09-07
Roadmap: M26
Decision: 0023

## Goal

Carry text, images and ordinary files in both directions through one typed message
and artifact pipeline, keeping binary data and local source paths out of session
history and provider differences at the transport boundary.

## Content Contract

`chat-content-part` has one unversioned closed shape containing a type plus the fields required by
that type. Text owns `text`. Image and file parts own a durable attachment id,
display name, MIME type, byte size and SHA-256 digest. Reasoning, tool-call and
tool-result are reserved in the same vocabulary so later runtime projections do
not invent another content shape.

`chat-message.content-parts` is the canonical ordered content vector. Text access is
a derived projection from its text parts, not a second stored source of truth. A
missing, extra or unsupported field fails explicitly. The pre-1.0 format has no runtime
compatibility reader or dual write.

## Attachment Store

`chat-attachment-directory` defaults to `~/.chat/attachments/`. Ingest checks a
regular file and the 25 MB default limit, copies a stable snapshot and addresses
that snapshot by its digest. Equal bytes deduplicate to one atomic payload at
`<sha256>/content`.

The session stores no source path. A reference must be a lowercase 64-character
SHA-256 equal to its declared digest. Resolution checks payload existence,
actual size, the current size limit and the payload digest before encoding or
preview. Display names cannot contain control characters.

## Provider Encoding

- OpenAI-compatible requests use ordered text and image URL parts with local
  image bytes represented as a data URL. Text files become named text blocks.
- Anthropic-compatible requests use text, base64 image sources and supported
  document sources. Text files and PDF documents retain their names.
- Gemini requests use text and inline data parts with MIME type and base64 data.
- Unknown or false input modality support fails before dispatch.
- An unsupported binary file produces an explicit adapter error; it is never
  omitted from the request silently.

Only user messages may carry input attachments in M5. Tool and reasoning data
continue to use their established ordered runtime records while sharing the
versioned content vocabulary.

## Native Input And Transcript

`C-c C-o` stages a file, `C-c C-y` stages a clipboard image and `C-c C-x`
removes a staged attachment. `M-x chat-ui-preview-attachment` previews staged or
recorded content. Compact rows above the input prompt show type, name and size
without changing the text editing region.

Sending records text and parts atomically. Empty text is allowed when at least
one attachment exists. Control commands leave staged attachments alone. During
an active run, insertion queues an attachment-bearing draft as a fresh turn;
queue preserves order and interrupt cancels before sending the replacement.

The transcript renders the same ordered content vector after reload without
exposing local paths. Text uses the shared Markdown projection. Images render
inline only when the current display can decode them; other files and image
fallbacks use compact rows carrying `RET` and mouse-open actions. Inline image
specs are cached by immutable attachment identity, payload file size and
modification time, so an unchanged redraw does not reread and decode the image.
Opening or decoding a cache miss resolves the payload through the size and
SHA-256 checks. Edit-resend restores both text and non-text parts on the new
branch. Context budgeting counts text once, assigns a conservative image cost
and estimates files from bounded byte size.

## Persistence

The current session schema stores typed content parts as the sole non-text content
representation. Text remains a normal text part/projection; there is no dual-write
or compatibility representation. Branch and compaction operate on message objects,
so surviving messages retain references without copying binary bytes.

## Agent Output And Generated Artifacts

Files and images are bidirectional. User input, tool results and assistant-produced
artifacts use the same immutable attachment identity, MIME, digest, size and
provenance vocabulary. Tool output returns a bounded preview plus artifact id rather
than embedding an unbounded file body in model context or transcript.

Generated images display inline only after MIME validation, capability and size
checks. Other files use a stable compact row with preview/open actions. Provider
responses that contain native image/file parts are normalized before entering the
session; unsupported output types become an explicit attachment error, never lost
text or an invisible message.

The Agent can create, inspect and reference artifacts only through scoped tools.
Local source paths, temporary upload URLs and credentials are not transcript
content. Retention and deletion are session-owned and auditable.

The generated-artifact store accepts bounded bytes only through explicit assistant
or tool provenance. Session and run identities are mandatory; tool artifacts
additionally require the originating tool-call identity, while assistant artifacts
must not invent one. Display names are single safe names rather than paths, and
attachment metadata admits only the versioned provenance object.

Tool execution may return one validated structured result containing bounded
model-visible text plus generated image/file parts. Durable tool batches persist
those parts beside the result text, verify their exact session/run/tool-call owner,
clear them on failure or cancellation, and reconstruct them after restart without
re-running a completed tool. The reconstructed tool message keeps text and artifact
parts together in `chat-message.content-parts` while its legacy text accessor remains
a projection.

Provider-native output is normalized at the adapter boundary into one ordered
transient part vector. OpenAI-compatible, Anthropic and Gemini responses preserve
interleaved text, image and file order; malformed base64, remote references and
unsupported provider parts fail explicitly. Before any Agent response is persisted,
binary parts are materialized into the immutable attachment store with exact
assistant/session/run provenance. Pending responses persist only durable references,
validate their ownership and text projection on reload, and never retain raw binary
response bodies. The transcript now retains binary-only answers and exact mixed-part
order, renders generated images or actionable file rows after restart and reuses
verified image decodes across redraws. One composed UI request now carries a
provider-native artifact through materialization, Assistant persistence, redraw,
session reload, verified byte resolution and the transcript `RET` action. This
deterministic workflow closes the product wiring without inventing a second path;
exact-provider qualification remains the external acceptance gate.

## Long Paste As A Text Artifact

A long clipboard paste is stored as a session-owned UTF-8 text artifact instead
of expanding the editable prompt without bound. The default threshold and policy
are configurable, but the default behavior is deterministic and non-modal:

1. one paste event is measured before insertion;
2. content above the threshold is normalized as UTF-8, ingested atomically into
   the attachment store and represented by one `text/plain` content part;
3. the input surface shows a compact attachment row plus a bounded preview while
   preserving the surrounding draft and cursor position;
4. undo restores the original pasted text and removes only the unreferenced
   staged artifact; sending commits the immutable artifact reference;
5. an explicit `chat-paste-as-file` command performs the same conversion for any
   selected text, independent of the automatic threshold.

The generated display name is safe and stable within the session. Clipboard
contents never become an arbitrary project file or shared-knowledge entry merely
because they are long. Provider adapters apply their ordinary text-file limits;
unsupported or oversized content fails visibly rather than being truncated
silently.

## Acceptance

- attachments survive save, reload, branch and edit-resend;
- attachment-only messages are valid;
- offline OpenAI-compatible, Anthropic and Gemini fixtures preserve part order and
  MIME data, including streaming and binary-only responses;
- model capability mismatches fail before network dispatch;
- session files contain no absolute source path or embedded binary body;
- forged references and changed payload bytes fail closed;
- assistant-generated files and images retain tool/run provenance and render after
  restart without embedding binary bytes in JSONL;
- one response mixing text, image and file parts keeps exact order and reports every
  unsupported part explicitly;
- a long paste becomes one durable text artifact without freezing the input
  buffer, survives restart and can be undone before send without leaking a file;
- text just below and just above the configured threshold takes the deterministic
  inline/artifact path respectively;
- the canonical suite passes with no unexpected result.
