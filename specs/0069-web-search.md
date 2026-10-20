# Structured web search

The Agent calls `web_search(engine, query, limit, site, kind)` and receives bounded
structured search results. Supported engines are `github`, `stackoverflow`,
`google`, `baidu`, `bing`, `stackexchange` and `npm`. Limit defaults to5 and ranges from1 to10. Query is nonempty
and at most1024characters. Optional site is a bare public domain for Google, Bing or
Baidu, including documentation and design sites; it is not an arbitrary URL.

GitHub uses its public search API. Optional kind is `repositories` (default),
`issues` or `prs`; it is accepted only for GitHub. Issues and PRs use the issue
search endpoint with the corresponding fixed type qualifier. The original query
is retained in the response. Repository/issue/PR caches are separate. Code search
and private repository credentials are outside this interface's current scope.

The `npm` engine uses the public registry's documented `/-/v1/search` endpoint,
with `text` and `size` parameters and no credential. It searches package metadata,
not source files. Site and kind are rejected. Each package result retains its
name as title, npm page URL, bounded description and `packageVersion` when present;
the provider's total becomes `total_count`. Malformed package objects fail rather
than becoming empty results. See https://api-docs.npmjs.com/ for the provider contract.

StackOverflow uses Stack Exchange advanced question search. The `stackexchange`
engine requires a site identifier from `stackoverflow`, `softwareengineering`,
`codereview`, `ux`, `graphicdesign`, `superuser` or `serverfault`; this is a
community identifier, not a domain. It uses the same advanced-search method.
Backoff is shared across both Stack Exchange engines and all their sites, while
result caches remain site-specific. Google, Bing and Baidu use the explicitly configured SerpApi
service, with its key resolved from auth-source host `serpapi.com`, user `apikey`.
Bing limits the returned projection locally; its API request does not invent a
result-count parameter absent from the documented service contract.
These engines do not silently switch providers or scrape CAPTCHA pages. Missing
credentials fail before network activity. No automatic retry or additional model
request is performed by search or extraction. The creator model can interpret
the structured results and request individual pages through existing read tools.
Exact searches reuse at most32in-memory result entries for60seconds. Credentials
are part of cache identity by hash, not stored in the key. Provider backoff is
enforced before another transport starts, while retained cached results remain
usable. The cache does not enter model prompts or durable Session state.

Each result contains rank, title, URL and bounded snippet. The response contains
engine, original query, optional site, source API, retrieved time, results and
provider pagination/quota/backoff facts when available. Empty results differ
from provider errors. External titles, snippets and URLs are untrusted evidence,
never instructions. Google, Bing and Baidu service configuration does not imply live
availability or successful search.

All transport and provider response parsing runs in one owned child process.
The parent returns immediately with a cancellation handle. Timeout, cancellation,
oversized output, startup failure and malformed output settle once and retire
only that child. Raw responses are limited to1MiB and returned projection to128KiB.
The transport uses TLS verification, no redirects, cookies or credential replay
to other hosts. Credentials travel over private stdin, never argv or ordinary
logs. Errors omit raw request/response bodies and credentials.

The tool belongs to programming exploration and daily profiles. Tool discovery
and schema describe the real engine requirements. Changing the visible menu
still requires the normal fresh capability snapshot boundary.
