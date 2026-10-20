;;; che-tool-guidance.el --- Menu-scoped tool guidance -*- lexical-binding: t; -*-

;;; Commentary:
;; Operational knowledge is selected by the same IDs as provider declarations.
;; This table never registers tools or grants permission to execute them.

;;; Code:
(require 'cl-lib)
(require 'subr-x)

(defconst che-tool-guidance--entries
  '(
    ((open_file) . "Use open_file when the user asks to open a file in Emacs; it can select a line or column.")
    ((files_list) . "Use files_list for directory entries, then inspect focused paths.")
    ((files_find) . "Use files_find for recursive directory text search; avoid unrelated broad scans.")
    ((files_grep) . "`files_grep` searches one known file path, not directories.")
    ((files_read files_read_lines files_write files_replace apply_patch) . "Read files before editing. Use files_read or files_read_lines in the current Run. Previous transcript reads and process output do not establish the current Run's file observation. After a file-not-read refusal, read the file before another dependent edit; do not bypass it with a process rewrite. Inspect the edited file or diff before declaring success.")
    ((files_read files_read_lines) . "Prefer files_read_lines for known ranges in large files; files_read reads a file body.")
    ((files_write) . "Use files_write for new files or intentional whole-file rewrites, not printing intended file bodies in chat.")
    ((files_replace) . "Use files_replace for exact/regex replacements with expected_count or line_hint when matches may be ambiguous. A stale match needs a fresh read.")
    ((apply_patch) . "Use apply_patch for targeted existing-file edits across hunks with surrounding context.")
    ((process_run process_pipeline) . "process_run executes one direct executable with literal argv; process_pipeline connects declared stdout-to-stdin stages. Never encode shell syntax in argv. Use authorized process_run calls to discover installed CLI tools and read their help when no specialized tool fits.")
    ((programming_capability_activate) . "Use programming_capability_activate to request optional capability groups. Discover capabilities without assuming new authorization; use only tools actually available afterwards.")
    ((programming_verification_plan programming_verification_run programming_verification_read_result) . "After edits prefer programming_verification_plan then programming_verification_run. Verification IDs are typed: pass the profile ID to the run, then the distinct verification ID to programming_verification_read_result.")
    ((programming_compile_task work_task_start programming_task_await work_task_await) . "programming_compile_task / work_task_start return immediately. Use programming_task_output / work_task_output for an immediate snapshot, and programming_task_await / work_task_await to suspend the continuation. Never busy-poll or start a background sleep. Use an exact compile task only for checks absent from the verification profile. Build/test tools use an isolated temporary HOME and TMPDIR; do not move caches into the project or clean them without authorization.")
    ((vcs_publish) . "Use vcs_publish for signed commit or ordinary push from the active owned worktree. Supply exact workspaceId and full expectedHead; commit names literal paths and message, push names the configured nondefault upstream remote and branch. A partial or unknown result requires inspection before another effect. Do not route around metadata boundaries with process commands.")
    ((pr_publish) . "Use pr_publish to create a GitHub PR from the already published signed owned feature HEAD. Supply workspaceId, expectedHead, remote, branch, observed default base, literal title/body and explicit draft boolean. A submitted URL requires independent remote PR SHA and CI verification; unknown effects require reconciliation before another creation. Never bypass this with process commands.")
    ((pr_inspect pr_ready) . "Use pr_inspect before pr_ready and independently after submission. Native read-only PR, workflow and conversation observations remain available at an unsigned published HEAD; they never prove signature validity, and each mutation independently requires a valid signature. Both use workspaceId, expectedHead, configured remote/branch and the exact PR number. Remote readiness has no server SHA CAS: submitted is not verified. A refused, conflict or unknown result cannot satisfy required readiness or Task completion. Do not invent file writes or copy credentials to make general process tools authenticate. Inspect unknown effects before another mutation.")
    ((pr_merge pr_merge_inspect pr_merge_status) . "For normal PR merge, first use pr_merge_inspect at the exact published HEAD. Regular PRs may target their observed nondefault base; explicit host-managed stack membership is unsupported. Use its fresh observationId with pr_merge and method merge/squash. Hosted rebase is refused because it rewrites commits without preserving signatures; do not bypass that refusal with general commands. Verify the resulting remote commit signature separately before declaring signed delivery complete. The host enforces expected HEAD and normal queue/rules with bypass_rules=false. Submitted, pending or enqueued is not completion. Read any returned requestId with pr_merge_status and independently confirm pr_inspect state MERGED at the expected HEAD. Never retry unknown merge effects blindly or use general commands to bypass the native tools.")
    ((pr_threads pr_thread_reply pr_thread_resolve) . "Use pr_threads to read complete review threads at the owned published PR HEAD. Verify findings against current code/tests; isOutdated alone is insufficient. Use pr_thread_reply for an in-thread conclusion, using actual viewerLogin as expectedActor; independently read its exact returned commentId with pr_threads before resolution. Reply does not resolve. pr_thread_resolve requires observationId and an explicit array threadIds of 1..16 independently verified findings from that actual scoped read, plus the same workspace/HEAD/remote/branch/number. Each selected set needs exact consent and fresh pr_threads readback of every selected id before the next set; a singleton closes one finding. Submitted or unknown never proves review-gate or merge completion. Never bypass these tools with general host commands.")
    ((pr_checks) . "Use pr_checks for the exact owned published PR HEAD's complete bounded check contexts and reviewDecision. Preserve pending, skipped and failed results; null rollup is absence, not a pass. readinessVerified means OPEN/non-draft only, not CI or merge acceptance. This read grants no workflow rerun, review, merge or deployment authority.")
    ((pr_workflow_inspect pr_workflow_rerun) . "Use pr_workflow_inspect for actual workflow run identity, never infer a run id from check ids or URLs. Use the default owned-pr binding for pull_request_target. For a downstream workflow_run on the default branch, use explicit repository binding and its observed runHead/runBranch; this proves run identity only, so verify its purpose and goal linkage independently. Only completed matching runs yield replay membership. pr_workflow_rerun requires its fresh observationId and expectedAttempt, this Task's explicit verified workflow purpose and a separate exact approval. Original actor privileges/workflow side effects apply; no debug/dispatch/inputs or automatic retry. Submitted/unknown requires fresh workflow/check readback; rerun does not emit workflow_run requested and does not prove gate, merge or delivery.")
    ((conversation_inspect conversation_comment conversation_comment_read) . "Use conversation_inspect for actual issue/PR identity and viewer at this owned published feature. targetKind must be exactly issue or pull-request as declared by the schema enum; never guess aliases. Issue targets have no remote HEAD. conversation_comment requires its fresh OPEN observationId, expectedActor and literal body; comments may trigger external code/workflows, so exact consent and active Task purpose are required. The invocation alias is not the author. Membership is consumed before posting; submitted or unknown needs independent conversation_comment_read of a known commentId and exact body/actor/target comparison. Never repost unknown effects or bypass these tools with authenticated commands; a confirmed comment is not webhook, workflow, code-write, merge or deployment proof.")
    )
  "Ordered (TOOL-IDS . TEXT) entries; each matching entry renders once.")

(defun che-tool-guidance-for-tools (ids)
  "Return deterministic operational guidance for the advertised symbol IDS.
Unknown IDs add no prose.  Table order, not menu order, determines the bytes."
  (string-join
   (cl-loop for (members . text) in che-tool-guidance--entries
            when (cl-some (lambda (id) (memq id ids)) members)
            collect text)
   "\n"))

(provide 'che-tool-guidance)
;;; che-tool-guidance.el ends here
