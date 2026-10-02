# Delivering Changes From An Owned Workspace

The programming Agent uses `vcs_publish` for signed commits in its active owned
worktree and ordinary pushes of that exact signed HEAD to an existing configured
upstream feature branch. Review profiles do not expose this mutation tool.

Commit accepts exactly `operation` (`commit`), `workspaceId`, `expectedHead`,
`paths` and `message`. Use a full object ID and literal repository-relative files,
including tracked deletions. Patterns, directories, metadata and escapes fail.
A pre-existing staged index is preserved by refusing.

Push accepts exactly `operation` (`push`), `workspaceId`, `expectedHead`, `remote`
and `branch`. The configured upstream must match and its known configured default
must differ. Use a configured remote name, never a URL, refspec or force option.
Native read observations run asynchronously before exact approval. Push consumes
one outbound receipt; signing uses normal host facilities. Missing signing never
falls back to an unsigned commit. The tool cannot install keys or disable hooks.

A `verified` result includes `verifiedHead` after postconditions pass. `partial`
means staging may have occurred; `unknown` means a commit or remote update may
have occurred without verified outcome. Inspect HEAD/index or exact remote refs
through normal query tools before another effect. No reset, rollback, merge,
rebase or automatic retry is available.

Process stages have deadlines and owned cancellation. Cleanup is measured for
Darwin pipe executions; required unsupported cleanup refuses. Git stages do not
wait in the UI event loop. Metadata probes and state persistence still have
separate performance limits. Git delivery is separate from CI, review, merge,
deployment and issue/PR command acceptance.
