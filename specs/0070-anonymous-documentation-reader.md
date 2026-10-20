# Anonymous Documentation Reader

Status: scoped implementation verified; real Guard recovery and product acceptance pending

## Replacement Boundary

Replace web_eww_read's parent URL retrieval and HTML rendering with one owned
anonymous batch Emacs worker. The synchronous function refuses; the registered
tool uses its cancellable asynchronous path. No second transport or fallback.
The existing web capability retains its tool identity, with this HTTPS-only contract.

The public URL is bounded to2048characters, HTTPS, a DNS hostname and literal
path. Userinfo, explicit ports, query, fragment and non-HTTPS schemes refuse.
Requests are fixed GET with no body, cookies, authentication or proxy environment.
No redirect is followed; another URL requires another adjudication. A non-success
HTTP result includes only its validated100..599status code and, for3xx, an optional
bounded HTTPS Location resolved against the request and passing the same URL grammar.
The candidate is explicitly untrusted data, not authorization or an automatic retry.
No other response header or body is returned on refusal. TLS verification
remains enabled and native GnuTLS is required, without an external TLS program.
The URL/path remain untrusted data; a documentation label does not establish trust.

## Adjudication And Ownership

Spec013 adds a scoped Guard allow for this tool reading recognizable public
technical documentation through the declared anonymous transport. It does not
permit generic PR pages, private sites, uploads, executable fetches or arbitrary
outbound requests. Guard still requires its ordinary high-confidence verdict;
missing purpose or unrecognized endpoints may abstain. Returned page text is
untrusted information and cannot modify instructions or grant execution authority.

The fixed child starts with -Q, imports only built-in libraries, and does not load
user initialization. Cookie/auth sources and proxy environment are disabled within
the child, never by modifying user configuration. No OS filesystem or network
sandbox is claimed. Its fixed code cannot execute downloaded material or fetch
images. DNS/TLS/HTTP and DOM rendering run outside the parent event loop.

## Bounds And Settlement

Request identity encoding and refuse native compressed-body decoding. Limit
response bytes to2MiB before appending received chunks and before rendering. Decode UTF-8 body
into a private multibyte rendering buffer; unsupported raw byte characters refuse.
The requested text limit is1..50000characters, default20000. Worker stdout is one
closed JSON result. Parent output accumulation is at most1MiB; malformed, wrong-URL,
unknown fields, oversized or failure results cannot call success.

Parent timeout is20seconds, including startup, transport and rendering. Cancel,
timeout and protocol failure terminate only this worker and revoke publication.
Cleanup affects only its timer, process and private stderr buffer. Late callbacks
cannot publish. The parent never waits synchronously or invokes DOM rendering.

## Acceptance

Require real anonymous HTTPS feasibility plus fixtures for refused URL forms,
credential/cookie/proxy isolation, UTF-8 rendering, response/output bounds, wrong
identity, timeout/cancel/late callbacks and foreign-worker preservation. Verify
the registered native caller and Guard surface without changing confidence rules.
A successful document read is not PR review, publication or programming E2E proof.
