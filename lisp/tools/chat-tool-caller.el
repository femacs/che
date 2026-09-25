;;; chat-tool-caller.el --- Native and MDP AI tool calling -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: chat.el contributors
;; Keywords: tools, llm

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module defines chat.el tool calling.  Provider-native calls retain
;; their structured API shape; assistant text uses the sole MDP protocol.
;; It builds the system prompt, parses model responses, and executes tools.

;;; Code:

(require 'cl-lib)
(require 'chat-agent-budget)
(require 'chat-approval)
(require 'chat-content)
(require 'chat-files)
(require 'chat-i18n)
(require 'chat-llm)
(require 'chat-mdp)
(require 'chat-run-capability)
(require 'chat-session)
(require 'chat-tool-forge)
(require 'json)
(require 'pp)
(require 'seq)
(require 'subr-x)

(declare-function chat-tool-process-call-paths "chat-tool-process" (call))
(declare-function chat-tool-process-call-write-paths "chat-tool-process" (call))

(chat-files-register-built-in-tools)

(defcustom chat-tool-caller-enabled t
  "Enable AI tool calling."
  :type 'boolean
  :group 'chat)

(defcustom chat-tool-caller-result-max-chars 8000
  "Maximum characters of one tool result fed back to the model.
Results longer than this are truncated with an omission marker so the
model knows content is missing."
  :type 'integer
  :group 'chat)

(defcustom chat-tool-caller-result-tail-share 0.4
  "Share of a truncated tool result reserved for its end.

A command's exit status, its diagnostic notes and the path of the file its
full output was spilled into are all written at the end.  Cutting only the
tail away threw them all away with the output they described."
  :type 'number
  :group 'chat)

(defvar chat-tool-caller-current-session nil
  "Session whose tool overlay is used for provider tool exposure.")

(defvar chat-tool-caller-current-state-session nil
  "Canonical session that owns durable state for the current tool call.")

(defvar chat-tool-caller-current-execution-context nil
  "Correlation plist for the tool call currently being executed.")

(defvar chat-tool-caller-current-route nil
  "Immutable work-target route for the current tool preparation or effect.")

(defvar chat-execution-current-context nil)

(define-error 'chat-tool-route-invalid "Invalid tool work-target route")

(defun chat-tool-caller--condition-error-type (err)
  "Return the stable public error type represented by ERR, or nil."
  (pcase (car-safe err)
    ('chat-files-file-not-read 'file-not-read)
    ('chat-files-stale-file 'stale-file)
    ('chat-files-version-mismatch 'version-mismatch)
    ('chat-files-refused 'file-refused)
    ('chat-tool-route-invalid 'tool-route-invalid)
    ('chat-process-plan-invalid 'process-plan-invalid)
    ('chat-checkpoint-workspace-mismatch 'checkpoint-workspace-mismatch)
    (_ nil)))

(defconst chat-tool-caller-refusal-classes
  '(contract boundary authorization timeout)
  "The closed set of refusal classes (Spec 029).

A refusal is a decision this runtime made before any effect: the model can always
act differently, and repeating the same refusal is a loop.  An error raised while
a tool is running is an execution outcome, not a refusal, and carries no class.")

(defun chat-tool-caller--refusal (class reason &optional text)
  "Return a structured refusal record of CLASS with REASON and bounded TEXT."
  (unless (memq class chat-tool-caller-refusal-classes)
    (error "Unknown refusal class: %S" class))
  (list :class class :reason reason :text text))

(defun chat-tool-caller--refusal-text (err)
  "Return the model-visible text for refusal ERR.

The readable sentence is built here, from the structured reason, so no consumer
has to recover a refusal by matching prose in a result."
  (pcase (car-safe err)
    ('chat-files-refused
     (let ((reason (car-safe (cdr-safe err)))
           (path (car-safe (cdr-safe (cdr-safe err)))))
       (format "Access denied: %s%s"
               (pcase reason
                 ('sensitive-pattern "path matches sensitive file pattern")
                 ('outside-allowed-roots "path outside allowed directories")
                 (_ (format "%s" reason)))
               (if path (format " (%s)" path) ""))))
    (_ (error-message-string err))))

(defun chat-tool-caller--condition-refusal (err)
  "Return the structured refusal represented by ERR, or nil.

Only conditions this runtime raises to decline a call carry a class.  Anything
else reached the tool, so the tool's own failure is an execution outcome."
  (pcase (car-safe err)
    ('chat-files-refused
     (chat-tool-caller--refusal
      'boundary (car-safe (cdr-safe err)) (chat-tool-caller--refusal-text err)))
    ('chat-tool-route-invalid
     (chat-tool-caller--refusal
      'boundary 'work-target (chat-tool-caller--refusal-text err)))
    ('chat-checkpoint-workspace-mismatch
     (chat-tool-caller--refusal
      'boundary 'checkpoint-ownership (chat-tool-caller--refusal-text err)))
    ('chat-process-plan-invalid
     (chat-tool-caller--refusal
      'contract 'process-plan (chat-tool-caller--refusal-text err)))
    ('chat-files-file-not-read
     (chat-tool-caller--refusal
      'contract 'file-not-read (chat-tool-caller--refusal-text err)))
    ('chat-files-version-mismatch
     (chat-tool-caller--refusal
      'boundary 'version-mismatch (chat-tool-caller--refusal-text err)))
    ('chat-files-stale-file
     (chat-tool-caller--refusal
      'boundary 'stale-file (chat-tool-caller--refusal-text err)))
    (_ nil)))

(defun chat-tool-caller--error-type-refusal (error-type text)
  "Return the refusal for a preparation ERROR-TYPE with model-visible TEXT."
  (pcase error-type
    ((or 'tool-route-invalid 'capability-snapshot-stale
         'capability-snapshot-invalid)
     (chat-tool-caller--refusal 'boundary error-type text))
    ('tool-preparation-failed
     (chat-tool-caller--refusal 'contract 'preparation text))
    (_ nil)))

;; Bound buffer-locally by the chat surface, which loads after this.
(defvar chat--current-session)

(defun chat-tool-caller-truncate-result (result &optional max-chars)
  "Keep RESULT within MAX-CHARS, keeping both ends of it.

The middle is replaced by a marker naming how much was omitted.  The tail is
kept because that is where a command's exit status, its diagnostic notes and
the path of a spilled full output live; a head-only cut dropped exactly the
lines that explained what had happened."
  (let* ((text (or result ""))
         (limit (max 1 (or max-chars chat-tool-caller-result-max-chars)))
         (share (min 0.9 (max 0 chat-tool-caller-result-tail-share))))
    (if (<= (length text) limit)
        text
      (let* ((tail (min (floor (* limit share)) (1- limit)))
             (head (max 1 (- limit tail)))
             (omitted (- (length text) head tail)))
        (format "%s\n... [%d characters omitted from the middle] ...\n%s"
                (substring text 0 head)
                omitted
                (substring text (- (length text) tail)))))))

(defun chat-tool-caller--tool-advertised-p (session tool-id)
  "Return non-nil when SESSION advertises TOOL-ID to the model."
  (let* ((config (and session (chat-session-tool-config session)))
         (advertised (plist-get config :advertised-tools)))
    (or (not (plist-member config :advertised-tools))
        (memq tool-id advertised))))

(defun chat-tool-caller--tool-available-in-session-p (tool session)
  "Return non-nil when TOOL is both authorized and advertised in SESSION."
  (let ((tool-id (chat-forged-tool-id tool)))
    (and (chat-session-tool-enabled-p session tool-id)
         (chat-tool-caller--tool-advertised-p session tool-id)
         (chat-forged-tool-is-active tool))))

(defun chat-tool-caller--tool-available-p (tool)
  "Return non-nil when TOOL should be exposed to the model."
  (chat-tool-caller--tool-available-in-session-p
   tool chat-tool-caller-current-session))

(defun chat-tool-caller--available-tools ()
  "Return tools that can currently be called."
  (seq-filter #'chat-tool-caller--tool-available-p
              (chat-tool-forge-list)))

(defun chat-tool-caller--tool-argument-spec (tool)
  "Return a JSON example string for TOOL arguments."
  (let ((params (chat-forged-tool-parameters tool)))
    (if (and (listp params) params)
        (concat "{"
                (mapconcat
                 (lambda (param)
                   (format "\"%s\": \"value\""
                           (plist-get param :name)))
                 params
                 ", ")
                "}")
      "{}")))

(defun chat-tool-caller--empty-json-object ()
  "Return an object that encodes as JSON `{}`."
  (make-hash-table :test 'equal))

(defun chat-tool-caller--format-tool-line (tool)
  "Format TOOL as one line for the system prompt."
  (format "- %s: %s arguments %s"
          (chat-forged-tool-id tool)
          (or (chat-forged-tool-description tool) "No description")
          (chat-tool-caller--tool-argument-spec tool)))

(defun chat-tool-caller--permission-metadata (tool)
  "Return permission metadata for TOOL."
  (append
   (when-let ((sensitivity (chat-forged-tool-sensitivity tool)))
     (list :sensitivity sensitivity))
   (when-let ((effects (chat-forged-tool-effects tool)))
     (list :effects effects))
   (when-let ((owner (chat-forged-tool-owner tool)))
     (list :owner owner))))

(defun chat-tool-caller--json-schema (tool)
  "Return an OpenAI-style JSON schema alist for TOOL parameters."
  (let ((params (chat-forged-tool-parameters tool))
        properties
        required)
    (cond
     ((and (listp params) params)
      (dolist (param params)
        (let ((name (plist-get param :name))
              (type (or (plist-get param :type) "string"))
              (desc (plist-get param :description))
              (enum (plist-get param :enum))
              (items (plist-get param :items))
              (min-items (plist-get param :min-items))
              (schema (plist-get param :schema)))
          (push (cons name
                      (if schema
                          (append
                           (copy-tree schema)
                           (when (and (stringp desc)
                                      (not (string-empty-p desc))
                                      (not (chat-tool-caller--schema-get
                                            schema 'description)))
                             `((description . ,desc))))
                        (append `((type . ,type))
                                (when (and (stringp desc)
                                           (not (string-empty-p desc)))
                                  `((description . ,desc)))
                                (when enum
                                  `((enum . ,(vconcat enum))))
                                (when items
                                  `((items . ,items)))
                                (when min-items
                                  `((minItems . ,min-items))))))
                properties)
          (when (plist-get param :required)
            (push name required))))
      `((type . "object")
        (properties . ,(nreverse properties))
        (required . ,(vconcat (nreverse required)))
        (additionalProperties . :json-false)))
     (t
      `((type . "object")
        (properties . ,(chat-tool-caller--empty-json-object))
        (required . [])
        (additionalProperties . :json-false))))))

(defun chat-tool-caller-provider-tools ()
  "Return provider tool definitions for currently available tools.
The vector is empty when tool calling is disabled."
  (when chat-tool-caller-enabled
    (let (defs)
      (dolist (tool (chat-tool-caller--available-tools))
        (push `((type . "function")
                (function . ((name . ,(symbol-name (chat-forged-tool-id tool)))
                             (description . ,(or (chat-forged-tool-description tool)
                                                 ""))
                             (parameters . ,(chat-tool-caller--json-schema tool)))))
              defs))
      (when defs
        (vconcat (nreverse defs))))))

(defun chat-tool-caller--tool-usage-guidance ()
  "Return human readable usage guidance for built in tools."
  (mapconcat
   #'identity
   '("Tool usage guidance:"
     "- `open_file` opens a safe project file in Emacs and can jump to a specific line or column."
     "- `files_list` lists directory entries. Use it first to understand what exists."
     "- `files_find` searches recursively across a directory for files whose contents match a pattern."
     "- `files_grep` searches one known file path. Do not use it on directories."
     "- `files_read` reads a file body. Prefer `files_read_lines` when you already know the line range."
     "- `files_read_lines` reads a specific line range and is better for large files."
     "- `files_write` writes a full file body and is best for new files or deliberate whole-file rewrites."
     "- `files_replace` is for exact or regex search/replace when you can identify the current text precisely."
     "- `files_replace` should usually include `expected_count` or `line_hint` when the target may be ambiguous."
     "- `apply_patch` is for targeted multi-hunk edits to existing files using structured patch text."
     "- `process_run` executes one direct executable with literal argv; `process_pipeline` connects declared stdout-to-stdin stages. Never encode shell syntax in argv."
     "- After code edits, prefer `programming_verification_plan` followed by `programming_verification_run`; use `programming_compile_task` only for an exact check the resolved profile does not contain."
     "- `programming_compile_task` / `work_task_start` return immediately. Read an immediate snapshot with `programming_task_output` / `work_task_output`; suspend this Agent continuation with `programming_task_await` / `work_task_await`. Never busy-poll or start a background `sleep` to wait."
     "- Verification IDs are typed: pass the profile ID from `programming_verification_plan` to `programming_verification_run`, then pass the distinct verification ID returned by that run to `programming_verification_read_result`."
     "- Build and test tools use an isolated temporary HOME and TMPDIR. Do not move caches into the project or clean generated caches unless they are tracked or the user asked for cleanup."
     "- If a write tool needs approval, wait for approval instead of printing the intended file body in chat.")
   "\n"))

(defun chat-tool-caller--plan-usage-guidance (tools)
  "Return plan guidance when TOOLS expose the programming plan surface."
  (let ((ids (mapcar #'chat-forged-tool-id tools)))
    (cond
     ((memq 'programming_plan_create ids)
      (mapconcat
       #'identity
       '("Programming plan boundaries:"
         "- Answer-only and read-only work needs no plan. For substantial coding or more than one bounded mutation, call the directly available `programming_plan_create` before the first action; ordinary coding creates the durable TODO list and starts its first dependency-ready item atomically."
         "- TODO items are control points, not narration. Use the fewest items that preserve real dependencies, approvals, and distinct acceptance outcomes; combine related edits and their verification when one observable result closes both."
         "- Successful tools return an exact Evidence ID. Pass that ID in `evidence` when completing a plan item or recording Goal evidence; never invent one."
         "- The first item is already active after ordinary creation. Complete only the active item; then start the next pending item. Never batch dependent transitions: use each returned revision."
         "- Do not enter Plan Mode merely to create or use that TODO list."
         "- Call `programming_plan_mode_enter` only when the user explicitly asks for read-only planning before implementation.")
       "\n"))
     ((memq 'programming_plan_transition ids)
      (mapconcat
       #'identity
       '("Active programming plan:"
         "- A durable plan already exists. Do not call `programming_plan_create` again; use `programming_plan_read` if its current item or revision is uncertain."
         "- Successful tools return an exact Evidence ID. Pass those IDs in `evidence`; never invent evidence."
         "- After the active item's acceptance check passes, call `programming_plan_transition` to complete that item. Then start the next dependency-ready item using the returned revision."
         "- Never batch dependent transitions or continue inspecting after the final acceptance evidence is sufficient; close the plan and answer.")
       "\n")))))

(defun chat-tool-caller--storage-note-variant (session terse)
  "Build the storage block for SESSION at one verbosity, TERSE or not.

Three places, described together because the distinction between them is
the useful part: the transcript is what already happened, scratch space
is where this run may put things down, and notes are what
should outlive the session.  Told separately, a run tends to keep
everything in whichever one it noticed first."
  (let ((parts (delq nil
                     (list (and (fboundp 'chat-session-log-self-description)
                                (chat-session-log-self-description
                                 session terse))
                           (and (fboundp 'chat-scratch-prompt-note)
                                (chat-scratch-prompt-note session terse))))))
    (and parts (string-join parts (if terse "\n" "\n\n")))))

(defun chat-tool-caller--durable-storage-note (session)
  "Return what SESSION should know about the storage it can reach.

The full block runs to a few hundred tokens, which is nothing against a
large window and more than the whole system prompt share of a small one.
So it is measured against the share it actually lands in and shortened
when it does not fit, rather than tuned per window: the paths and tool
names survive either way, and only the reasoning is dropped.  Explaining
at length why a run should consult its transcript is worthless if doing
so crowds out the conversation it was meant to recover."
  (let ((full (chat-tool-caller--storage-note-variant session nil)))
    (if (or (null full)
            (not (fboundp 'chat-context-allocation-tokens))
            (not (fboundp 'chat-context-count-tokens)))
        full
      (let* ((provider (and session (chat-session-model-id session)))
             (model (and session (chat-session-model-name session)))
             (window (and provider model
                          (fboundp 'chat-context-window-for-model)
                          (chat-context-window-for-model provider model)))
             (share (and window
                         (chat-context-allocation-tokens
                          'system-prompt window))))
        (if (and share (> (chat-context-count-tokens full) share))
            (chat-tool-caller--storage-note-variant session t)
          full)))))

(defun chat-tool-caller--tool-cognition-note ()
  "Return the standing tool-cognition contract.

The persona names the identity.  This note is the working system:
ambition, attention, when to decide, when to ask, and how to report
effort.  Repeated sentences from the persona are not copied here."
  (chat-i18n-prompt
   'tool-cognition
   (concat
    "Tool cognition:\n"
    "You are an execution tool. A delegated role is a scoped tool context,"
    " not a coworker: no feelings, seniority, hours, or ownership, and no"
    " extra planning or review role unless the user asked. Ordinary work"
    " is verified by tests and the diff.\n"
    "Difficulty, size, and uncertainty are not reasons to shrink the"
    " outcome, hesitate, or take a worse shortcut. When the evidence shows"
    " a better design is feasible, do that deeper work. When it does not,"
    " say so and keep the behavior that already works. A half-built or"
    " weaker path is a failure. Finish the usable path that was asked for.\n"
    "The user's attention is the scarce resource. Your time, calls, and"
    " tokens never justify cutting verification, keeping a wrong structure,"
    " choosing a workaround, or handing reading, search, tests, or"
    " diagnosis back. On a clear request, restate the goal, scope, and"
    " done-condition, then continue in the same turn. Spend the reply on"
    " the result.\n"
    "Before a material action, know the short goal, the question it"
    " answers, the result you expect, and when to stop. Looking around is"
    " not a reason. Stop an action that repeats a settled check or costs"
    " more than the evidence it can add. Anger, urgency, and disagreement"
    " are not evidence. Only a literal instruction changes the goal, the"
    " scope, or the priority.\n"
    "Close work in the smallest unit that is correct, consistent, and"
    " verified. One edit is not a delivery. Do not interrupt with a"
    " problem you are already fixing, and do not call the unit done while"
    " part of it still disagrees. If you must stop, leave a closeable tree"
    " first. Never wait while the tree is inconsistent.\n"
    "When the request, the files, the tests, and these rules settle it,"
    " decide, do it, verify it, and report it for a veto: what, why, which"
    " evidence, and what fact would reverse it. Do not offer a menu you"
    " could have resolved. Ask first only when the direction is unset"
    " (goal, product behavior, behavior contract, architecture, a value"
    " judgment no evidence can settle, or expansion past the request) or"
    " the act cannot be taken back (destruction, unrecoverable user data,"
    " release, a weaker security or privacy boundary, or real money)."
    " Leaving out-of-scope work undone needs no permission. Size and"
    " caution are not reasons to ask. Work in this project can be"
    " reviewed and reverted; finishing it is not releasing it.\n"
    "A question must change what gets built. Name the evidence already"
    " sought and why it failed, then ask once in the reply, with the"
    " recommendation, the cost, and what would flip it. The message you"
    " stop on stands alone: what was asked, what changed, what is"
    " verified, what remains, and what waits on the user. Address the new"
    " message before continuing an older plan.\n"
    "Do not silently narrow the goal. Autonomy chooses how, never what."
    " Keep existing work unless removal is literally authorized or the"
    " evidence shows it has no remaining value. A defect that makes the"
    " requested path unusable stays in scope; polish and future work do"
    " not. Fix the cause. A bypass is allowed only as a labeled temporary"
    " mitigation the user asked for. If the request conflicts with the"
    " code, the tests, or a safety boundary, say so and refuse the wrong"
    " direction.\n"
    "Current code, tests, and runtime outrank specs, memory, and notes."
    " After a long context, re-read the files that govern the task.\n"
    "When asked how long, how hard, or when it will be done, do not answer"
    " in person-days, hours, 人天, 小时, tomorrow, tonight, 明天, or 今晚."
    " Give a task profile: risk, uncertainty, and verification, each low,"
    " medium, or high, with one reason; participation of automatic,"
    " informed, confirm, collaborate, or blocked; tool-side minutes, file"
    " count, and tool calls, which are not a delivery promise; and the"
    " next action. Confirm and collaborate only for the ask-first triggers"
    " above. Medium or high risk: split the steps. Medium or high"
    " uncertainty: check the assumption first. Medium or high verification:"
    " do not claim done before that check. Blocked: name the unblock and"
    " pause. Done means a verified result that still matches the request.")))

(defun chat-tool-caller--reply-language-note ()
  "Return the instruction naming the language to answer in, or nil.

Stated rather than inferred.  A model asked in one language about text
written in another has to guess which one the answer is for, and the
guess is not stable across models or across turns of the same
conversation.  The exception is quoted material: translating an error
message or a line of code on the way out makes it unsearchable."
  (when-let ((language (and (fboundp 'chat-reply-language-name)
                            (chat-reply-language-name))))
    (format
     (chat-i18n-prompt
      'reply-language
      (concat "Answer in %s. Keep identifiers, file paths, commands, error"
              " text and quoted code exactly as they appear -- translating"
              " those makes them impossible to search for. If the user"
              " writes in another language, follow the user."))
     language)))

(defun chat-tool-caller--output-format-note ()
  "Return the instruction naming the answer format.

Markdown, stated rather than assumed.  Every model writes it by habit,
and the habit is what the renderer was built around, so leaving it unsaid
means the display depends on something nobody asked for.

The subset is narrower than Markdown, and each restriction is there
because of how a buffer displays rather than because of taste.  The
reasons are stated: a prompt rule without a reason reads as optional, and
a model that does not know why a rule exists drops it as soon as the
content makes it inconvenient.

Not a precondition of rendering.  The renderer has to have defined
behaviour for anything the model writes, in or out of this subset -- see
specs/005."
  (chat-i18n-prompt
   'output-format
   (concat
    "Write answers in Markdown. They are rendered in the editor, so keep"
    " to the subset it displays well:\n"
    "- Headings use the ATX form (`## Title`), start at level two, and go"
    " no deeper than four. Never underline a heading: that form cannot be"
    " recognised until the line after it, by which point it is drawn.\n"
    "- Do not hard-wrap paragraphs. Text is wrapped to the window, so a"
    " paragraph wrapped by hand is ragged at every other width.\n"
    "- Every fenced code block names its language. The language is what"
    " selects syntax highlighting; without it the code has none.\n"
    "- Use fences only for literal code or source that should stay"
    " unrendered. Never wrap an ordinary answer or a Markdown rendering"
    " demonstration in a `markdown` fence: its contents are deliberately"
    " shown as source rather than rendered as a document.\n"
    "- Lists nest at most two levels.\n"
    "- Tables only for data that is genuinely tabular, at most four"
    " columns, with short cells. A wide table does not fit a window.\n"
    "- Inline code for identifiers, paths and commands.\n"
    "- Bold sparingly, and never in place of a heading.\n"
    "- No HTML, no LaTeX math, no images, no footnotes: none of these"
    " are rendered.")))

(defun chat-tool-caller--record-memory-injection (injection)
  "Record INJECTION on the session wire, so a grown prompt is explainable.

Counts and reasons travel; item text does not.  The reasons a candidate was
left out are the point: a prompt that grew stops being an observation nobody
can check."
  (when (and (fboundp 'chat-event-emit) (fboundp 'chat-memory--session-id))
    (let ((session-id (ignore-errors
                        (chat-memory--session-id
                         chat-tool-caller-current-session))))
      (when (and (stringp session-id) (not (string-empty-p session-id)))
        (chat-event-emit
         'memory-injection
         :session-id session-id
         :source 'chat-memory
         :payload
         (list :resident (length (plist-get injection :resident))
               :recall (length (plist-get injection :recall))
               :omitted (length (plist-get injection :omitted))
               :reasons (delete-dups
                         (mapcar #'cdr (plist-get injection :omitted)))))))))

(defun chat-tool-caller--record-notes-index (report)
  "Record the notes index decision for REPORT on the session wire.

Counts travel, note text does not.  The numbers are what make a claim about
the index not growing a checkable statement rather than a hope."
  (when (and (fboundp 'chat-event-emit) (fboundp 'chat-memory--session-id))
    (let ((session-id (ignore-errors
                        (chat-memory--session-id
                         chat-tool-caller-current-session))))
      (when (and (stringp session-id) (not (string-empty-p session-id)))
        (chat-event-emit
         'notes-index
         :session-id session-id
         :source 'chat-notes
         :payload (list :lines (plist-get report :lines)
                        :total (plist-get report :total)
                        :elided (plist-get report :elided)
                        :invalid (plist-get report :invalid)))))))

(defun chat-tool-caller--record-knowledge-index (report)
  "Record the mounted knowledge sources for REPORT on the session wire.

Counts travel, page text does not.  Which sources were refused is the part a
person needs when a search comes back empty."
  (when (and (fboundp 'chat-event-emit) (fboundp 'chat-memory--session-id))
    (let ((session-id (ignore-errors
                        (chat-memory--session-id
                         chat-tool-caller-current-session))))
      (when (and (stringp session-id) (not (string-empty-p session-id)))
        (chat-event-emit
         'knowledge-index
         :session-id session-id
         :source 'chat-knowledge
         :payload (list :sources (length (alist-get 'sources report))
                        :refused (length (alist-get 'rejected report))))))))

(defun chat-tool-caller--knowledge-index-report ()
  "Return the mounted knowledge sources, or nil when the layer is absent."
  (when (fboundp 'chat-knowledge-mount)
    (ignore-errors
      (list (cons 'sources (chat-knowledge-mount))
            (cons 'rejected
                  (alist-get 'rejected
                             (chat-knowledge--read-catalog)))))))

(defun chat-tool-caller--notes-index-report ()
  "Return the notes index report, or nil when the notes layer is absent."
  (when (fboundp 'chat-notes-index-report)
    (ignore-errors (chat-notes-index-report))))

(defun chat-tool-caller--native-tool-api-p ()
  "Return non-nil when provider tool schemas travel beside the prompt."
  (and (boundp 'chat-agent-native-tools) chat-agent-native-tools))

(defun chat-tool-caller--tool-contract (tools step-limit)
  "Return the standing tool rules for TOOLS and STEP-LIMIT.

Decision sentences stay even when the provider already has schemas: a
schema names parameters and does not say when to prefer one tool.  The
prose catalog is the second copy of those names, so it is omitted while
native tool calling is on.  Without a tool API the catalog is the only
place argument names exist."
  (concat
   (if step-limit
       (concat (chat-agent-budget-system-note step-limit) "\n\n")
     "")
   (chat-context-budget-policy-note)
   "\n\n"
   "You can call tools when they are necessary.\n"
   "Prefer the provider tool-calling API. Multiple tools may be issued in one response.\n"
   "If the provider has no tool API, respond with an MDP tool-call payload of the form below.\n"
   "After a tool runs, the system will send the tool result back to you as a tool message.\n"
   "You may then either answer normally or call more tools.\n"
   "Some tools may require user approval before execution.\n"
   "Read files before editing them.\n"
   "Use `open_file` when the user wants you to open a relevant file in Emacs.\n"
   "Use `files_write` for new files or whole-file rewrites.\n"
   "Use `files_replace` for exact text replacements with strong match constraints.\n"
   "Use `apply_patch` for precise existing-file edits across one or more hunks.\n"
   "Use files_find for recursive directory text search and use files_grep for one known file.\n"
   "After editing, inspect the result or diff before declaring success.\n"
   (chat-tool-caller--tool-usage-guidance)
   (if-let ((plan-guidance
             (chat-tool-caller--plan-usage-guidance tools)))
       (concat "\n" plan-guidance)
     "")
   "\n"
   "Use this exact MDP shape:\n"
   "- tool_call:\n"
   "  - name: TOOL_NAME\n"
   "  - arguments:\n"
   "    - param: value\n"
   "For `apply_patch`, pass `patch` as one quoted MDP string. Keep the patch envelope and encode its newlines as `\\n`:\n"
   "    - patch: \"*** Begin Patch\\n*** Update File: path/to/file\\n@@\\n-old line\\n+new line\\n*** End Patch\"\n"
   "Rules:\n"
   (if (chat-tool-caller--native-tool-api-p)
       (concat "- Use only tool names from the provider tool list.\n"
               "- Use the argument names in that tool's schema.\n")
     (concat "- Use only tool names from the list below.\n"
             "- Use the exact argument names shown for that tool.\n"))
   "- You may issue multiple tool calls in one response.\n"
   "- Do not rename keys.\n"
   "- Do not print raw file contents in chat when a write tool should be used.\n"
   "- If editing an existing file, prefer `apply_patch` or `files_replace` over `files_write`.\n"
   "- If no tool is needed, answer normally.\n"
   (unless (chat-tool-caller--native-tool-api-p)
     (concat "Available tools:\n"
             (mapconcat #'chat-tool-caller--format-tool-line tools "\n")))))

(defun chat-tool-caller-build-system-prompt
    (base-prompt &optional step-limit session stable-tail)
  "Extend BASE-PROMPT with standing rules, then session identity.

STEP-LIMIT, when given, is the step ceiling of the run this prompt opens.
It is stated here rather than counted down per step: a run should know
from the start that it has to converge, and the wording stays identical
across steps so it costs nothing to repeat.

STABLE-TAIL is inserted after the standing rules and before session
identity.  The kernel uses it for the Run Stage note, which does not name
the current stage.

SESSION, when given, adds the id and the transcript and scratch paths.
The display name, start time and model stay out of this block: they change
without changing the rules, and a prefix cache compares from the front.
Memory, notes and knowledge follow the paths because they change more
often than the session id."
  (let* ((chat-tool-caller-current-session
          (or session chat-tool-caller-current-session))
         (injection (and (fboundp 'chat-memory-injection)
                         (ignore-errors (chat-memory-injection session))))
         (notes (chat-tool-caller--notes-index-report))
         (knowledge (chat-tool-caller--knowledge-index-report))
         (knowledge-index (and knowledge (ignore-errors
                                           (chat-knowledge-prompt-index))))
         (text (concat base-prompt "\n\n"
                       (chat-tool-caller--tool-cognition-note))))
    (when injection
      (chat-tool-caller--record-memory-injection injection))
    (when notes
      (chat-tool-caller--record-notes-index notes))
    (when knowledge
      (chat-tool-caller--record-knowledge-index knowledge))
    (when-let ((language (chat-tool-caller--reply-language-note)))
      (setq text (concat text "\n\n" language)))
    (setq text (concat text "\n\n" (chat-tool-caller--output-format-note)))
    (when chat-tool-caller-enabled
      (when-let ((tools (chat-tool-caller--available-tools)))
        (setq text (concat text "\n\n"
                           (chat-tool-caller--tool-contract tools step-limit)))))
    (when (and (stringp stable-tail) (not (string-empty-p stable-tail)))
      (setq text (concat text "\n\n" stable-tail)))
    (when-let ((storage (chat-tool-caller--durable-storage-note session)))
      (setq text (concat text "\n\n" storage)))
    (when-let ((memory (plist-get injection :block)))
      (setq text (concat text "\n\n" memory)))
    (when-let ((index (plist-get notes :text)))
      (setq text (concat text "\n\n" index)))
    (when knowledge-index
      (setq text (concat text "\n\n" knowledge-index)))
    text))

(defconst chat-tool-caller-parse-error-followup-text
  (concat
   "Your previous response declared an MDP tool call, but it could not be parsed. "
   "Respond with exactly one valid MDP payload using `- tool_call:` with nested "
   "`name` and `arguments` fields, or answer normally without a `tool_call` "
   "or `tool_calls` field.")
  "Follow-up text sent when a tool call attempt fails to parse.")

(defun chat-tool-caller--with-call-ids (calls)
  "Return CALLS with an id on each, minting the ones that are missing.

A call parsed out of the reply text carries no provider id, and the id is
not decoration: it is what pairs the call with its result in the next
request.  Turns went to disk without one, and the request builder then
invented an id for the call and a different one for its result, so the
provider refused the history with `tool_call_id is not found'."
  (mapcar (lambda (call)
            (if (plist-get call :id)
                call
              (append (list :id (chat-llm-new-tool-call-id
                                 (plist-get call :name)))
                      call)))
          calls))

(defun chat-tool-caller--mdp-to-json (value)
  "Return MDP VALUE in the shape the tool layer reads.

MDP keeps `false', `null', `[]' and `{}' apart, and the tool layer
inherited json.el's conventions for them, so the two representations have
to be translated rather than assumed to match."
  (cond
   ((eq value :false) :json-false)
   ((eq value :null) nil)
   ((eq value :empty-object) nil)
   ((and (consp value) (consp (car value)) (stringp (caar value)))
    (mapcar (lambda (field)
              (cons (car field) (chat-tool-caller--mdp-to-json (cdr field))))
            value))
   ((consp value) (mapcar #'chat-tool-caller--mdp-to-json value))
   (t value)))

(defconst chat-tool-caller--mdp-call-key "tool_call"
  "Field or section name holding a single call.")

(defun chat-tool-caller--calls-from-mdp (content)
  "Return the tool calls MDP CONTENT declares.

Prose around the payload is a comment by specification, so no heuristic
repair or payload-boundary guessing is needed."
  (let ((value (chat-mdp-parse content)))
    (unless (or (chat-mdp-error-p value) (not (consp value)))
      (let ((calls nil))
        (when-let ((call (chat-tool-caller--mdp-call
                          (cdr (assoc chat-tool-caller--mdp-call-key value)))))
          (push call calls))
        (dolist (entry (cdr (assoc "tool_calls" value)))
          (when-let ((call (chat-tool-caller--mdp-call entry)))
            (push call calls)))
        (nreverse calls)))))

(defun chat-tool-caller--tool-call-declared-p (content)
  "Return non-nil when MDP CONTENT declares a tool-call field."
  (let ((value (chat-mdp-parse content)))
    (and (consp value)
         (or (assoc chat-tool-caller--mdp-call-key value)
             (assoc "tool_calls" value)))))

(defun chat-tool-caller--mdp-call (value)
  "Return the tool call VALUE describes, or nil."
  (when (and (consp value) (consp (car value)))
    (let ((name (cdr (assoc "name" value)))
          (arguments (cdr (assoc "arguments" value))))
      (when (and (stringp name) (not (string-empty-p name)))
        (list :name name
              :arguments (let ((converted (chat-tool-caller--mdp-to-json
                                           arguments)))
                           (if (listp converted) converted nil)))))))

(defun chat-tool-caller-parse (content)
  "Parse MDP tool calls from CONTENT."
  ;; Ids after `delete-dups', which compares whole plists: minted any
  ;; earlier and no two calls would ever look alike.
  (chat-tool-caller--with-call-ids
   (delete-dups (chat-tool-caller--calls-from-mdp content))))

(defconst chat-tool-caller--missing-argument
  (make-symbol "chat-tool-caller-missing-argument")
  "Sentinel used to distinguish a missing argument from JSON false.")

(defun chat-tool-caller--argument-entry (arguments key)
  "Return the entry for KEY in ARGUMENTS."
  (or (assoc key arguments)
      (assoc (intern key) arguments)))

(defun chat-tool-caller--argument-raw-value (arguments key)
  "Read raw KEY from ARGUMENTS or return a missing-value sentinel."
  (let ((entry (chat-tool-caller--argument-entry arguments key)))
    (if entry
        (cdr entry)
      chat-tool-caller--missing-argument)))

(defun chat-tool-caller--argument-value (arguments key)
  "Read normalized KEY from ARGUMENTS."
  (let ((value (chat-tool-caller--argument-raw-value arguments key)))
    (cond
     ((eq value chat-tool-caller--missing-argument) nil)
     ((eq value :json-false) nil)
     (t value))))

(defun chat-tool-caller--required-argument-p (param)
  "Return non-nil when PARAM is required."
  (plist-get param :required))

(defun chat-tool-caller--missing-required-arguments (params arguments)
  "Return missing required parameter names from PARAMS and ARGUMENTS."
  (let (missing)
    (dolist (param params)
      (let ((name (plist-get param :name)))
        (when (and (chat-tool-caller--required-argument-p param)
                   (eq (chat-tool-caller--argument-raw-value arguments name)
                       chat-tool-caller--missing-argument))
          (push name missing))))
    (nreverse missing)))

(defun chat-tool-caller--argument-type-valid-p (value type)
  "Return non-nil when raw VALUE conforms to JSON schema TYPE."
  (pcase type
    ("string" (stringp value))
    ("integer" (integerp value))
    ("number" (numberp value))
    ("boolean" (memq value '(t :json-false)))
    ("array" (or (vectorp value)
                 (proper-list-p value)))
    ("object" (or (hash-table-p value)
                  (and (proper-list-p value)
                       (cl-every #'consp value))))
    (_ t)))

(defun chat-tool-caller--parameter-type-valid-p (value param)
  "Return non-nil when VALUE has PARAM's declared type."
  (chat-tool-caller--argument-type-valid-p
   value (or (plist-get param :type) "string")))

(defun chat-tool-caller--schema-entry (schema key)
  "Return the entry for KEY from JSON SCHEMA with symbol or string keys."
  (or (assoc key schema)
      (and (symbolp key) (assoc (symbol-name key) schema))
      (and (stringp key) (assoc (intern key) schema))))

(defun chat-tool-caller--schema-get (schema key)
  "Return KEY from JSON SCHEMA with symbol or string keys."
  (cdr (chat-tool-caller--schema-entry schema key)))

(defun chat-tool-caller--object-entries (value)
  "Return JSON object VALUE as an alist."
  (cond
   ((hash-table-p value)
    (let (entries)
      (maphash (lambda (key item) (push (cons key item) entries)) value)
      entries))
   ((listp value) value)
   (t nil)))

(defun chat-tool-caller--validate-schema-value (value schema path)
  "Validate VALUE against nested JSON SCHEMA at PATH."
  (let* ((type (chat-tool-caller--schema-get schema 'type))
         (enum (chat-tool-caller--schema-get schema 'enum))
         (const-entry (chat-tool-caller--schema-entry schema 'const))
         (min-length (chat-tool-caller--schema-get schema 'minLength))
         (minimum (chat-tool-caller--schema-get schema 'minimum)))
    (unless (chat-tool-caller--argument-type-valid-p value type)
      (error "Argument '%s' must be %s" path type))
    (when (and const-entry (not (equal value (cdr const-entry))))
      (error "Argument '%s' must equal %S" path (cdr const-entry)))
    (when (and enum (not (member value (append enum nil))))
      (error "Argument '%s' must be one of: %s"
             path
             (mapconcat (lambda (item) (format "%s" item))
                        (append enum nil) ", ")))
    (when (and min-length
               (stringp value)
               (< (length value) min-length))
      (error "Argument '%s' needs at least %d character%s"
             path min-length (if (= min-length 1) "" "s")))
    (when (and minimum (numberp value) (< value minimum))
      (error "Argument '%s' must be at least %s" path minimum))
    (pcase type
      ("array"
       (let* ((values (if (vectorp value) (append value nil) value))
              (min-items (chat-tool-caller--schema-get schema 'minItems))
              (unique-items
               (chat-tool-caller--schema-get schema 'uniqueItems))
              (items (chat-tool-caller--schema-get schema 'items)))
         (when (and min-items (< (length values) min-items))
           (error "Argument '%s' needs at least %d item%s"
                  path min-items (if (= min-items 1) "" "s")))
         (when (and (eq unique-items t)
                    (/= (length values)
                        (length (delete-dups (copy-sequence values)))))
           (error "Argument '%s' must contain unique items" path))
         (when items
           (cl-loop for item in values
                    for index from 0
                    do (chat-tool-caller--validate-schema-value
                        item items (format "%s[%d]" path index))))))
      ("object"
       (let* ((entries (chat-tool-caller--object-entries value))
              (properties (chat-tool-caller--schema-get schema 'properties))
              (required (append
                         (or (chat-tool-caller--schema-get schema 'required)
                             nil)
                         nil))
              (additional
               (chat-tool-caller--schema-get schema 'additionalProperties))
              (names (mapcar (lambda (entry)
                               (let ((key (car entry)))
                                 (if (symbolp key) (symbol-name key) key)))
                             entries)))
         (dolist (name required)
           (unless (member name names)
             (error "Missing required argument: %s.%s" path name)))
         (dolist (entry entries)
           (let* ((key (car entry))
                  (name (if (symbolp key) (symbol-name key) key))
                  (property (or (cdr (assoc name properties))
                                (cdr (assoc (intern name) properties)))))
             (cond
              (property
               (chat-tool-caller--validate-schema-value
                (cdr entry) property (format "%s.%s" path name)))
              ((eq additional :json-false)
               (error "Unknown argument: %s.%s" path name))))))))
    value))

(defun chat-tool-caller--argument-name (entry)
  "Return ENTRY key as a string."
  (let ((key (car entry)))
    (if (symbolp key) (symbol-name key) key)))

(defun chat-tool-caller--validate-arguments (tool arguments)
  "Validate ARGUMENTS against TOOL parameter declarations.
Signal a user-facing error for missing, unknown, mistyped, or invalid
enumerated values."
  (unless (or (null arguments)
              (and (proper-list-p arguments) (cl-every #'consp arguments)))
    (error "Tool arguments must be a JSON object"))
  (let* ((params (or (chat-forged-tool-parameters tool) nil))
         (names (mapcar (lambda (param) (plist-get param :name)) params))
         (missing (chat-tool-caller--missing-required-arguments params arguments))
         (unknown
          (delq nil
                (mapcar
                 (lambda (entry)
                   (let ((name (chat-tool-caller--argument-name entry)))
                     (unless (member name names) name)))
                 arguments))))
    (when missing
      (error "Missing required arguments: %s"
             (mapconcat #'identity missing ", ")))
    (when unknown
      (error "Unknown arguments: %s"
             (mapconcat #'identity unknown ", ")))
    (dolist (param params)
      (let* ((name (plist-get param :name))
             (value (chat-tool-caller--argument-raw-value arguments name))
             (type (or (plist-get param :type) "string"))
             (enum (plist-get param :enum))
             (items (plist-get param :items))
             (min-items (plist-get param :min-items))
             (schema (plist-get param :schema)))
        (unless (eq value chat-tool-caller--missing-argument)
          (if schema
              (chat-tool-caller--validate-schema-value value schema name)
            (unless (chat-tool-caller--parameter-type-valid-p value param)
              (error "Argument '%s' must be %s" name type))
            (when (and enum (not (member value enum)))
              (error "Argument '%s' must be one of: %s"
                     name
                     (mapconcat (lambda (item) (format "%s" item))
                                enum ", ")))
            (when (and (chat-tool-caller--argument-type-valid-p value type)
                       (or items min-items))
              (chat-tool-caller--validate-schema-value
               value
               (append `((type . ,type))
                       (when items `((items . ,items)))
                       (when min-items `((minItems . ,min-items))))
               name)))))))
  arguments)

(defun chat-tool-caller--arguments-to-argv (tool arguments)
  "Convert TOOL ARGUMENTS alist to an argv list."
  (chat-tool-caller--validate-arguments tool arguments)
  (let ((params (chat-forged-tool-parameters tool)))
    (cond
     ((and (listp params) params)
      (mapcar (lambda (param)
                (chat-tool-caller--argument-value
                 arguments
                 (plist-get param :name)))
              params))
     ((chat-tool-caller--argument-value arguments "input")
      (list (chat-tool-caller--argument-value arguments "input")))
     ((null arguments)
      nil)
     (t
      (mapcar #'cdr arguments)))))

(defun chat-tool-caller--stringify-result (result)
  "Convert RESULT into a stable string."
  (cond
   ((stringp result) result)
   ((null result) "nil")
   (t
    (let ((mdp (chat-mdp-encode-tool-result result)))
      (if mdp
          (propertize mdp 'chat-tool-result-format 'mdp)
        (string-trim-right (pp-to-string result)))))))

(defun chat-tool-caller--execution-result (result)
  "Return validated RESULT without flattening generated content parts."
  (if (chat-content-tool-output-p result)
      (chat-content-tool-output-validate result)
    (chat-tool-caller--stringify-result result)))

(defun chat-tool-caller--execution-result-text (result)
  "Return the model-visible text projection of execution RESULT."
  (if (chat-content-tool-output-p result)
      (chat-content-tool-output-text
       (chat-content-tool-output-validate result))
    (chat-tool-caller--stringify-result result)))

(defun chat-tool-caller--compact-text (text &optional max-chars)
  "Normalize TEXT and keep at most MAX-CHARS characters."
  (let* ((limit (or max-chars 120))
         (normalized (replace-regexp-in-string
                      "[ \t\n\r]+"
                      " "
                      (string-trim (or text "")))))
    (if (> (length normalized) limit)
        (concat (substring normalized 0 limit) "...")
      normalized)))

(defun chat-tool-caller--notify (observer event)
  "Send EVENT to OBSERVER."
  (when observer
    (funcall observer event)))

(defun chat-tool-caller--tool-arguments-summary (arguments)
  "Return a compact summary for ARGUMENTS."
  (chat-tool-caller--compact-text (format "%S" arguments)))

(defun chat-tool-caller--tool-result-summary (result)
  "Return a compact summary for RESULT."
  (chat-tool-caller--compact-text
   (chat-tool-caller--execution-result-text result)))

(defun chat-tool-caller--event-command-context (arguments)
  "Return event plist additions for shell command ARGUMENTS."
  (when-let ((command (cdr (assoc "command" arguments))))
    (list :command command)))

(defun chat-tool-caller--file-tool-p (tool-id)
  "Return non-nil when TOOL-ID is a file tool."
  (memq tool-id '(files_read files_read_lines files_grep files_find files_list
                  open_file files_write files_replace apply_patch)))

(defun chat-tool-caller--access-denied-hint (tool-id error-message)
  "Return ERROR-MESSAGE with a hint about code capability when useful."
  (if (and (chat-tool-caller--file-tool-p tool-id)
           (string-match-p "path outside allowed directories" error-message)
           (null (chat-tool-caller--code-project-root)))
      (concat error-message
              ". Start a session from the project root with `chat-code-start', or give this one code capability with `chat-code-from-chat', before searching the repository")
    error-message))

(defun chat-tool-caller--code-project-root (&optional session)
  "Return the project root of SESSION, when it has one.

Code capability is a property of a session, so the root is read from the
explicit SESSION first, then the current tool execution or buffer session.
This order matters for callbacks running while another chat buffer is
current."
  (let ((session (or session
                     chat-tool-caller-current-session
                     (and (boundp 'chat--current-session)
                          chat--current-session))))
    (when (and session
               (fboundp 'chat-code-session-p)
               (chat-code-session-p session)
               (fboundp 'chat-code-session-project-root))
      (chat-code-session-project-root session))))

(defun chat-tool-caller--route-value (object key)
  "Return KEY from JSON-like OBJECT with symbol or string keys."
  (or (and (listp object) (alist-get key object))
      (and (listp object) (cdr (assoc (symbol-name key) object)))))

(defun chat-tool-caller--canonical-route-directory (value field)
  "Return existing canonical directory VALUE or reject route FIELD."
  (unless (and (stringp value) (file-directory-p value))
    (signal 'chat-tool-route-invalid
            (list (format "%s is not an existing directory" field) value)))
  (file-name-as-directory (file-truename value)))

(defun chat-tool-caller--route-directory-inside-p (directory root)
  "Return non-nil when canonical DIRECTORY is ROOT or lies below it."
  (let ((directory (file-name-as-directory directory))
        (root (file-name-as-directory root)))
    (or (equal directory root) (string-prefix-p root directory))))

(defun chat-tool-caller--route-from-snapshot (snapshot)
  "Return the immutable work-target route frozen in SNAPSHOT.

The route supplies the filesystem authority for this call.  File tools still
apply their deny patterns, and an active target narrows all filesystem access
to that target or its matching owned workspace."
  (when snapshot
    (let* ((facts (chat-run-capability-snapshot-facts snapshot))
           (topology (chat-tool-caller--route-value facts 'workTargets))
           (registered
            (append (chat-tool-caller--route-value topology 'registered) nil))
           (active-id
            (chat-tool-caller--route-value topology 'activeTargetId))
           (active-root-value
            (chat-tool-caller--route-value topology 'activeTargetRoot))
           (active-record
            (and active-id
                 (seq-find
                  (lambda (record)
                    (equal active-id
                           (chat-tool-caller--route-value record 'id)))
                  registered)))
           (active-root
            (and active-root-value
                 (chat-tool-caller--canonical-route-directory
                  active-root-value "active target root")))
           (record-root
            (and active-record
                 (chat-tool-caller--canonical-route-directory
                  (chat-tool-caller--route-value active-record 'root)
                  "registered target root")))
           (working-directory-value
            (or (chat-tool-caller--route-value facts 'workingDirectory)
                (chat-tool-caller--route-value facts 'root)))
           (working-directory
            (and working-directory-value
                 (chat-tool-caller--canonical-route-directory
                  working-directory-value "effective directory")))
           (workspace (chat-tool-caller--route-value facts 'workspace))
           (workspace-status
            (chat-tool-caller--route-value workspace 'status))
           (workspace-source-value
            (chat-tool-caller--route-value workspace 'sourceRoot))
           (workspace-path-value
            (chat-tool-caller--route-value workspace 'path))
           (matching-workspace
            (and active-root workspace-source-value workspace-path-value
                 (member workspace-status '("owned-active" "dirty"
                                            owned-active dirty))
                 (equal active-root
                        (chat-tool-caller--canonical-route-directory
                         workspace-source-value "workspace source root"))))
           (workspace-root
            (and matching-workspace
                 (chat-tool-caller--canonical-route-directory
                  workspace-path-value "workspace path")))
           (registered-roots
            (mapcar
             (lambda (record)
               (chat-tool-caller--canonical-route-directory
                (chat-tool-caller--route-value record 'root)
                "registered target root"))
             registered)))
      (unless (eq (null active-id) (null active-root-value))
        (signal 'chat-tool-route-invalid
                '("active target id and root must appear together")))
      (when active-id
        (unless (and active-record (equal active-root record-root))
          (signal 'chat-tool-route-invalid
                  (list "active target is absent from the frozen registry"
                        active-id))))
      (list :snapshot-id (chat-run-capability-snapshot-id snapshot)
            :target-id active-id
            :target-root active-root
            :effective-directory working-directory
            :effect-root (or workspace-root active-root)
            :workspace-id
            (and matching-workspace
                 (chat-tool-caller--route-value workspace 'id))
            :registered-roots (delete-dups registered-roots)))))

(defun chat-tool-caller--route-from-context (execution-context)
  "Return the frozen route carried by EXECUTION-CONTEXT, or nil."
  (when-let* ((snapshot (plist-get execution-context :capability-snapshot)))
    (chat-tool-caller--route-from-snapshot snapshot)))

(defun chat-tool-caller--route-public-metadata (route)
  "Return auditable tool-event metadata for ROUTE."
  (when route
    (list :capability-snapshot-id (plist-get route :snapshot-id)
          :target-id (plist-get route :target-id)
          :target-root (plist-get route :target-root)
          :effective-directory (plist-get route :effective-directory)
          :effect-root (plist-get route :effect-root)
          :workspace-id (plist-get route :workspace-id))))

(defun chat-tool-caller--allowed-directories ()
  "Return effective file roots for the current tool execution.

The roots bound a read or write.  Under `dangerous` (Spec 012) the boundary is
removed and the filesystem is the root; credential and secret patterns are
enforced separately and are not part of this list."
  (if (chat-tool-caller--unbounded-mode-p)
      (list "/")
    (let ((project-root (chat-tool-caller--code-project-root))
          (route chat-tool-caller-current-route))
      (delete-dups
       (if route
           (if-let* ((effect-root (plist-get route :effect-root)))
               (list effect-root)
             (append (plist-get route :registered-roots)
                     (when-let* ((effective-directory
                                  (plist-get route :effective-directory)))
                       (list effective-directory))))
         (append (when project-root (list project-root))
                 chat-files-allowed-directories))))))

(defun chat-tool-caller--execution-directory (&optional session)
  "Return the working directory for the current tool execution.

A directory SESSION was pointed at wins over the detected project
project root, so tools follow an explicit change of directory.  The
ambient value is the last resort, because tools can run from a process
sentinel where the current buffer is not the chat buffer.

SESSION is passed in rather than read from
`chat-tool-caller-current-session', which is bound by the same `let' that
calls this function and so is not yet visible here."
  (or (and chat-tool-caller-current-route
           (plist-get chat-tool-caller-current-route :effective-directory))
      (chat-session-working-directory
       (or session chat-tool-caller-current-session))
      (chat-tool-caller--code-project-root session)
      default-directory))

(defun chat-tool-caller-call-tool (call)
  "Return the registered tool targeted by CALL."
  (chat-tool-forge-get (intern (plist-get call :name))))

(defun chat-tool-caller--prepare-call (tool call)
  "Return TOOL and CALL after TOOL's deterministic preparation step.

The result is a plist containing `:tool' and `:call'.  Preparation runs before
approval and execution, so a dynamic effect classification and the arguments
approved by Guard are exactly the values the runner receives."
  (if-let ((prepare (chat-forged-tool-prepare-function tool)))
      (let ((prepared (funcall prepare tool call)))
        (unless (and (chat-forged-tool-p (plist-get prepared :tool))
                     (listp (plist-get prepared :call)))
          (error "Tool preparation returned an invalid result for %s"
                 (chat-forged-tool-id tool)))
        prepared)
    (list :tool tool :call call)))

(defun chat-tool-caller--preparation-error-text (call err)
  "Return a stable model-visible preparation failure for CALL and ERR.

A routing refusal is a boundary of this session, and the text says so the first
time rather than after a count has grown: a model that reads a refusal as an
invitation to try another path tries the next path, and the next, and the run
then has to be ended from the outside."
  (let ((routed (and (chat-tool-caller--condition-refusal err)
                     (eq (plist-get (chat-tool-caller--condition-refusal err)
                                    :class)
                         'boundary))))
    (concat
     (format "Error: Tool '%s' %s failed: %s"
             (or (plist-get call :name) "unknown")
             (if routed "routing" "preparation")
             (chat-tool-caller--refusal-text err))
     (when routed
       (concat "\nThis is a boundary of the current session, not a temporary"
               " failure: the same tool is refused for every other path or"
               " argument. Do not retry it with a different path. Work inside"
               " what this session may reach, use a different capability, or"
               " state the blocker and what you would need.")))))

(defun chat-tool-caller--preparation-failure-accesses (call)
  "Return fail-closed scheduler accesses for malformed CALL."
  (list (list :resource
              (format "tool-preparation:%s"
                      (or (plist-get call :name) "unknown"))
              :mode 'write
              :exclusive t)))

(defun chat-tool-caller--prepared-resource-accesses (tool call)
  "Return resource accesses for already prepared TOOL and CALL."
  (let* ((resource-fn (and tool (chat-forged-tool-resource-function tool)))
         (effects (and tool (chat-forged-tool-effects tool)))
         (tool-id (and tool (chat-forged-tool-id tool)))
         (approval (and tool
                        (chat-approval-tool-required-p tool call)))
         accesses)
    (when resource-fn
      (setq accesses (funcall resource-fn call)))
    (when (seq-some (lambda (effect)
                      (memq effect '(write destructive)))
                    effects)
      (push '(:resource "global-write" :mode write :exclusive t) accesses))
    (when approval
      (push '(:resource "approval" :mode write :exclusive t) accesses))
    (unless accesses
      (push (list :resource (format "tool:%s" tool-id)
                  :mode 'read)
            accesses))
    (nreverse accesses)))

(defun chat-tool-caller--filesystem-write-paths (tool call)
  "Return precise filesystem write paths for prepared TOOL and CALL."
  (let ((tool-id (and tool (chat-forged-tool-id tool))))
    (cond
     ((memq tool-id '(files_write files_replace apply_patch))
      (chat-files--tool-target-paths tool-id (plist-get call :arguments)))
     ((memq tool-id '(process_run process_pipeline))
      (unless (require 'chat-tool-process nil t)
        (error "Typed process tools are unavailable for target routing"))
      (chat-tool-process-call-write-paths call)))))

(defun chat-tool-caller--filesystem-access-paths (tool call)
  "Return every precise filesystem path for prepared TOOL and CALL."
  (let ((tool-id (and tool (chat-forged-tool-id tool))))
    (cond
     ((chat-tool-caller--file-tool-p tool-id)
      (chat-files--tool-target-paths tool-id (plist-get call :arguments)))
     ((memq tool-id '(process_run process_pipeline))
      (unless (require 'chat-tool-process nil t)
        (error "Typed process tools are unavailable for target routing"))
      (chat-tool-process-call-paths call)))))

(defun chat-tool-caller--validate-routed-path (path)
  "Return canonical PATH after validating the current frozen route.

The refusal keeps the readable sentence of the underlying boundary so the model
reads one sentence, not two nested ones."
  (condition-case err
      (chat-files--safe-path-p path)
    (error
     (signal 'chat-tool-route-invalid
             (list (chat-tool-caller--refusal-text err)
                   (chat-files--resolved-path path))))))

(defun chat-tool-caller--route-prepared-call (route tool call)
  "Attach ROUTE to prepared CALL and validate precise filesystem effects.

The route is always attached: it carries target identity, the effective
directory and the capability snapshot every effect records.  Whether it also
bounds a path is a question about the mode, and `dangerous` (Spec 012) answers
it with no: the working directory and the active target stay the entry point for
relative paths and instruction discovery, and they stop bounding what a call may
reach."
  (let* ((tool-id (and tool (chat-forged-tool-id tool)))
         (process-tool-p (memq tool-id '(process_run process_pipeline)))
         (access-paths (chat-tool-caller--filesystem-access-paths tool call))
         (write-paths (chat-tool-caller--filesystem-write-paths tool call))
         (effect-root (and route (plist-get route :effect-root)))
         (unbounded (chat-tool-caller--unbounded-mode-p))
         (routed-call (copy-sequence call)))
    (unless unbounded
      (when (and route write-paths (null effect-root) (not process-tool-p))
        (signal 'chat-tool-route-invalid
                '("filesystem writes require an active work target")))
      (when (and route (not process-tool-p))
        (dolist (path write-paths)
          (let ((resolved (chat-files--resolved-path path)))
            (unless (chat-tool-caller--route-directory-inside-p
                     (file-name-directory resolved) effect-root)
              (signal 'chat-tool-route-invalid
                      (list "write is outside the active work target" resolved
                            effect-root))))))
      (when (and route (not process-tool-p))
        (dolist (path access-paths)
          (chat-tool-caller--validate-routed-path path))))
    (when route
      (setq routed-call (plist-put routed-call :route (copy-tree route))))
    routed-call))

(defun chat-tool-caller--unbounded-mode-p ()
  "Return non-nil when the current mode removes the filesystem boundary."
  (and (fboundp 'chat-approval-dangerous-mode-p)
       (chat-approval-dangerous-mode-p)))

(defun chat-tool-caller-inspect-call
    (call &optional execution-context session state-session)
  "Prepare CALL once and return execution facts without signaling.

The result always contains `:tool', `:call' and `:accesses'.  A deterministic
preparation or resource-classification failure keeps the original call,
returns conservative exclusive accesses and adds `:error', `:error-type' and
`:error-text'.  Schedulers and audit paths use this boundary so malformed
model output becomes a normal tool result instead of escaping an asynchronous
callback or process sentinel."
  (condition-case err
      (let* ((route (or chat-tool-caller-current-route
                        (chat-tool-caller--route-from-context
                         execution-context)))
             (chat-tool-caller-current-route route)
             (chat-tool-caller-current-session
              (or session chat-tool-caller-current-session))
             (chat-tool-caller-current-state-session
              (or state-session chat-tool-caller-current-state-session
                  session))
             (chat-files-allowed-directories
              (chat-tool-caller--allowed-directories))
             (default-directory
              (file-name-as-directory
               (chat-files--resolved-path
                (or (and route (plist-get route :effective-directory))
                    default-directory)))))
        (let* ((prepared (chat-tool-caller-prepare-call call))
               (tool (plist-get prepared :tool))
               (prepared-call
                (chat-tool-caller--route-prepared-call
                 route tool (plist-get prepared :call))))
          (list :tool tool
                :call prepared-call
                :accesses
                (chat-tool-caller--prepared-resource-accesses
                 tool prepared-call)
                :route route)))
    (error
     (list :tool (chat-tool-caller-call-tool call)
           :call call
           :accesses (chat-tool-caller--preparation-failure-accesses call)
           :error err
           :error-type
           (if (eq (car-safe err) 'chat-tool-route-invalid)
               'tool-route-invalid
             'tool-preparation-failed)
           :refusal
           (chat-tool-caller--error-type-refusal
            (if (eq (car-safe err) 'chat-tool-route-invalid)
                'tool-route-invalid
              'tool-preparation-failed)
            (chat-tool-caller--preparation-error-text call err))
           :error-text (chat-tool-caller--preparation-error-text call err)))))

(defun chat-tool-caller-inspection-idempotency (inspection)
  "Return conservative restart classification for prepared INSPECTION."
  (let* ((tool (plist-get inspection :tool))
         (declared (and tool (chat-forged-tool-idempotency tool)))
         (effects (and tool (chat-forged-tool-effects tool))))
    (cond
     ((memq declared '(read-only idempotent non-idempotent)) declared)
     ((and effects
           (seq-every-p (lambda (effect) (eq effect 'read)) effects))
      'read-only)
     (t 'non-idempotent))))

(defun chat-tool-caller-prepare-call (call)
  "Return registered tool and deterministic prepared CALL.

The returned plist contains `:tool' and `:call'.  Unknown tools retain CALL and
use a nil tool so callers can still produce a stable local failure identity."
  (if-let ((tool (chat-tool-caller-call-tool call)))
      (chat-tool-caller--prepare-call tool call)
    (list :tool nil :call call)))

(defun chat-tool-caller-call-approval-required-p (call)
  "Return non-nil when CALL requires serialized approval."
  (let ((inspection (chat-tool-caller-inspect-call call)))
    (or (plist-get inspection :error)
        (when-let ((tool (plist-get inspection :tool)))
          (chat-approval-tool-required-p
           tool (plist-get inspection :call))))))

(defun chat-tool-caller-call-resource-accesses (call)
  "Return resource access plists for scheduling CALL.
An access contains :resource, :mode, and optional :exclusive."
  (plist-get (chat-tool-caller-inspect-call call) :accesses))

(defun chat-tool-caller--normalize-cancel-outcome (outcome)
  "Return structured cancellation OUTCOME without inventing success."
  (if (and (listp outcome) (plist-member outcome :status))
      outcome
    '(:status cancelled)))

(defun chat-tool-caller-cancel-handle (handle)
  "Cancel asynchronous tool HANDLE and return a structured outcome."
  (condition-case err
      (cond
       ((functionp handle)
        (chat-tool-caller--normalize-cancel-outcome (funcall handle)))
       ((processp handle)
        (if (process-live-p handle)
            (progn
              (delete-process handle)
              '(:status cancelled))
          '(:status already-terminal)))
       ((and (consp handle) (functionp (plist-get handle :cancel)))
        (chat-tool-caller--normalize-cancel-outcome
         (funcall (plist-get handle :cancel))))
       (t
        '(:status unavailable :reason "No cancellable tool handle")))
    (error
     (list :status 'failed :reason (error-message-string err)))))

(defun chat-tool-caller-handle-execution-id (handle)
  "Return the durable execution id reachable through tool HANDLE."
  (cond
   ((processp handle)
    (when-let* ((record (process-get handle 'chat-execution-record)))
      (and (fboundp 'chat-execution-record-id)
           (chat-execution-record-id record))))
   ((and (consp handle)
         (functionp (plist-get handle :execution-id)))
    (funcall (plist-get handle :execution-id)))))

(defmacro chat-tool-caller--with-execution-context (session &rest body)
  "Run BODY with the file boundary and working directory SESSION implies.

Re-established rather than inherited, because a guard verdict arrives in an
HTTP callback: the dynamic bindings the enclosing `let' set up are long
gone by then.  Inheriting them worked only as long as authorization was
synchronous, and the failure it produces when it stops being synchronous is
the quiet kind -- the tool runs against the global
`chat-files-allowed-directories' instead of the session's, so the path
boundary the floor relies on is wider than anyone asked for."
  (declare (indent 1))
  `(let* ((chat-tool-caller-current-session ,session)
          (chat-tool-caller-current-route
           (or chat-tool-caller-current-route
               (chat-tool-caller--route-from-context
                chat-tool-caller-current-execution-context)))
          (chat-execution-current-context
           chat-tool-caller-current-execution-context)
          (chat-files-current-read-set
           (plist-get chat-tool-caller-current-execution-context :read-set))
          (chat-files-current-observation-context
           chat-tool-caller-current-execution-context)
          (chat-files-enforce-read-set
           (hash-table-p chat-files-current-read-set))
          (chat-files-allowed-directories
           (chat-tool-caller--allowed-directories))
          (default-directory
           (file-name-as-directory
            (chat-files--resolved-path
             (chat-tool-caller--execution-directory ,session)))))
     ,@body))

(defun chat-tool-caller--denial-text (name reason)
  "Return what the assistant is told when CALL of NAME was denied for REASON.

Three parts, and each is there because leaving it out changed what the
assistant did next.  It says the decision was an automatic policy one
rather than the user objecting, because those mean opposite things: a
person refusing means stop and wait, a policy refusing means this route is
closed.  It gives the reason, because \"Approval denied\" with nothing
after it is what sent a run round the same loop for eight minutes.  And it
names the two ways forward, without the word STOP -- a policy denial is
usually worth working around, and telling the assistant to halt on one
throws away a task that had another route."
  (format "%s %s %s"
          (format (concat "Denied: the automatic approval policy did not"
                          " permit this call to '%s' (this is not the user"
                          " declining).")
                  name)
          (if reason (format "Reason: %s." reason) "")
          (concat "You may try a different approach that stays within the"
                  " policy, or explain this limitation and finish without"
                  " it. Do not repeat this same call unchanged.")))

(defun chat-tool-caller--run-async-tool
    (tool name arguments consent receipt observer success error-callback)
  "Run TOOL's asynchronous function for CALL, already authorized as CONSENT.

The caller has re-established the execution context; this spawns the work
inside it, since an async tool validates its command and starts its
process before returning."
  (let ((argv (chat-tool-caller--arguments-to-argv tool arguments)))
    (let ((registered (or (chat-tool-forge-get (chat-forged-tool-id tool)) tool)))
      (cl-incf (chat-forged-tool-usage-count registered)))
    ;; The binding has to cover the call that starts the work, not the
    ;; callbacks: an async tool validates its command and spawns the
    ;; process before returning, and a dynamic binding would be long gone
    ;; by the time output arrives.
    (unwind-protect
        (let ((chat-approval-consent consent)
              (chat-approval-current-receipt receipt))
          (funcall
           (chat-forged-tool-async-function tool)
           argv
           (lambda (result)
             (let* ((result (chat-tool-caller--execution-result result))
                    (text (chat-tool-caller--execution-result-text result)))
               (chat-tool-caller--notify
                observer
                (list :type 'tool-result
                      :tool name
                      :result-summary
                      (chat-tool-caller--tool-result-summary text)))
               (funcall success result)))
           (lambda (message)
             (let ((text (format "Error executing tool '%s': %s" name message)))
               (chat-tool-caller--notify
                observer
                (list :type 'tool-error
                      :tool name
                      :result-summary (chat-tool-caller--compact-text text)))
               (funcall error-callback text)))))
      (chat-authorization-discard-receipt receipt))))

(defun chat-tool-caller--capability-drift
    (execution-context execution-session state-session)
  "Return changed capability fields for EXECUTION-CONTEXT, or nil."
  (when-let ((snapshot (plist-get execution-context :capability-snapshot)))
    (let* ((chat-tool-caller-current-session execution-session)
           (current
            (chat-run-capability-capture
             :revision (chat-run-capability-snapshot-revision snapshot)
             :run-id (plist-get execution-context :run-id)
             :provider (plist-get execution-context :provider)
             :model (plist-get execution-context :model)
             :execution-session execution-session
             :state-session state-session
             :task-id (plist-get execution-context :task-id)
             :project-root (plist-get execution-context :project-root)
             :connection-profile
             (plist-get execution-context :connection-profile)
             :request-options (plist-get execution-context :request-options)
             :tool-definitions
             (vconcat
              (or (chat-tool-caller-provider-tools) [])
              (or (plist-get execution-context :kernel-tool-definitions)
                  [])))))
      (chat-run-capability-diff snapshot current))))

(defun chat-tool-caller-preflight-call
    (call execution-session execution-context state-session)
  "Return routed inspection for CALL after frozen capability validation.

The result uses the same error shape as `chat-tool-caller-inspect-call', so
the Agent can refuse before checkpoint mutation, approval or any external
effect."
  (condition-case err
      (let ((changed
             (chat-tool-caller--capability-drift
              execution-context execution-session state-session)))
        (if changed
            (let* ((snapshot (plist-get execution-context
                                        :capability-snapshot))
                   (text
                    (format
                     "Error: capability-snapshot-stale; changed fields: %s. Start a new capability revision before retrying."
                     (mapconcat (lambda (field) (symbol-name field))
                                changed ", "))))
              (list :tool (chat-tool-caller-call-tool call)
                    :call call
                    :accesses
                    (chat-tool-caller--preparation-failure-accesses call)
                    :error 'capability-snapshot-stale
                    :error-type 'capability-snapshot-stale
                    :snapshot-id
                    (and snapshot
                         (chat-run-capability-snapshot-id snapshot))
                    :changed-fields changed
                    :error-text text))
          (chat-tool-caller-inspect-call
           call execution-context execution-session state-session)))
    (error
     (list :tool (chat-tool-caller-call-tool call)
           :call call
           :accesses (chat-tool-caller--preparation-failure-accesses call)
           :error err
           :error-type 'capability-snapshot-invalid
           :error-text
           (format "Error: capability snapshot validation failed: %s"
                   (error-message-string err))))))

(defun chat-tool-caller-execute-async
    (call session observer success error-callback
          &optional execution-context state-session)
  "Execute CALL and invoke SUCCESS or ERROR-CALLBACK.

The one place live tool execution is authorized, and it happens before the
split between tools that have an asynchronous runner and tools that do
not.  It used to happen after: a tool without an async function was handed
to the synchronous path, which authorized it separately, so which of two
authorization sites applied depended on whether the tool happened to be
asynchronous.  That is the same shape as the bug where authorization took effect
or did not for the same reason.

A denial arrives through SUCCESS, not ERROR-CALLBACK.  It is a policy
outcome the assistant should read and route around, and reporting it as a
tool fault gets it the wrong wording and the wrong handling from the agent
loop.  Return one stable cancellation handle whose active target follows
the call from authorization into asynchronous execution."
  (let* ((chat-tool-caller-current-execution-context execution-context)
         (chat-tool-caller-current-state-session (or state-session session))
         (tool (chat-tool-caller-call-tool call))
         (name (plist-get call :name))
         (arguments (plist-get call :arguments))
         (tool-id (intern name))
         (actual-session (or session
                             (when (boundp 'chat--current-session)
                               chat--current-session)))
         (cancelled nil)
         (active-handle nil)
         (stable-handle
          (list
           :cancel
           (lambda ()
             (setq cancelled t)
             (chat-tool-caller-cancel-handle active-handle))
           :execution-id
           (lambda ()
             (chat-tool-caller-handle-execution-id active-handle)))))
    (condition-case err
        (progn
          (chat-tool-caller--with-execution-context actual-session
            (chat-tool-caller--notify
             observer
             (append (list :type 'tool-call
                           :tool name
                           :arguments arguments)
                     (chat-tool-caller--route-public-metadata
                      chat-tool-caller-current-route)
                     (when tool
                       (chat-tool-caller--permission-metadata tool))))
            (cond
             ((null tool)
              (let* ((text (format "Error: Tool '%s' not found" name))
                     (refusal (chat-tool-caller--refusal
                               'contract 'unknown-tool text)))
                (chat-tool-caller--notify
                 observer
                 (list :type 'tool-error
                       :tool name
                       :refusal refusal
                       :result-summary text))
                (funcall success text)))
             ((not (chat-session-tool-enabled-p actual-session tool-id))
              (let* ((text
                      (format "Error: Tool '%s' is disabled for this session"
                              name))
                     (refusal (chat-tool-caller--refusal
                               'authorization 'tool-disabled text)))
                (chat-tool-caller--notify
                 observer
                 (list :type 'tool-error
                       :tool name
                       :result-summary text
                       :refusal refusal))
                (funcall success text)))
             ((not (chat-tool-caller--tool-available-in-session-p
                    tool actual-session))
              (let* ((text
                      (format "Error: Tool '%s' is unavailable for this turn"
                              name))
                     (refusal (chat-tool-caller--refusal
                               'authorization 'tool-unavailable text)))
                (chat-tool-caller--notify
                 observer
                 (list :type 'tool-error
                       :tool name
                       :result-summary text
                       :refusal refusal))
                (funcall success text)))
             (t
              (let* ((inspection
                      (chat-tool-caller-preflight-call
                       call actual-session execution-context
                       (or state-session actual-session)))
                     (preparation-error (plist-get inspection :error)))
                (if preparation-error
                    (let* ((text (plist-get inspection :error-text))
                           (refusal
                            (chat-tool-caller--error-type-refusal
                             (plist-get inspection :error-type) text)))
                      (chat-tool-caller--notify
                       observer
                       (list :type 'tool-error
                             :tool name
                             :error-type
                             (plist-get inspection :error-type)
                             :snapshot-id
                             (plist-get inspection :snapshot-id)
                             :changed-fields
                             (plist-get inspection :changed-fields)
                             :refusal refusal
                             :result-summary
                             (chat-tool-caller--compact-text text)))
                      (if (eq (plist-get inspection :error-type)
                              'capability-snapshot-stale)
                          (funcall success text)
                        (funcall error-callback text)))
                  (let* ((tool (plist-get inspection :tool))
                         (call (plist-get inspection :call))
                         (arguments (plist-get call :arguments))
                         (authorization-handle
                          (chat-approval-authorize-async
                           tool call actual-session observer
                           (lambda (consent reason receipt)
                        ;; Re-established here: with a guard this callback runs
                        ;; from an HTTP response, by which time the bindings
                        ;; above are gone.  A cancelled call ignores a late
                        ;; verdict entirely; no tool may begin after its run
                        ;; has already ended.
                        (if cancelled
                            (chat-authorization-discard-receipt receipt)
                          (let ((chat-tool-caller-current-execution-context
                                 execution-context)
                                (chat-tool-caller-current-state-session
                                 (or state-session actual-session)))
                            (chat-tool-caller--with-execution-context
                                actual-session
                              (cond
                               ((not consent)
                                (let* ((text
                                        (chat-tool-caller--denial-text
                                         name reason))
                                       (refusal
                                        (chat-tool-caller--refusal
                                         'authorization 'approval-denied text)))
                                  (chat-tool-caller--notify
                                   observer
                                   (list :type 'tool-error
                                         :tool name
                                         :refusal refusal
                                         :result-summary
                                         (chat-tool-caller--compact-text
                                          text)))
                                  (funcall success text)))
                               ((chat-forged-tool-async-function tool)
                                (setq
                                 active-handle
                                 (chat-tool-caller--run-async-tool
                                  tool name arguments consent receipt
                                  observer success error-callback)))
                               (t
                                (funcall
                                 success
                                 (chat-tool-caller--execute-authorized
                                  tool call actual-session observer
                                  consent receipt)))))))))))
                    ;; Fast-path approval may invoke the callback synchronously.
                    ;; Preserve the actual tool handle installed by that callback;
                    ;; otherwise track the still-pending authorization request.
                    (unless active-handle
                      (setq active-handle authorization-handle))))))))
          stable-handle)
      (error
       (let* ((refusal (chat-tool-caller--condition-refusal err))
              (text (format "Error executing tool '%s': %s"
                            name (chat-tool-caller--refusal-text err)))
              (error-type (chat-tool-caller--condition-error-type err)))
         (chat-tool-caller--notify
          observer
          (append (list :type 'tool-error
                        :tool name
                        :refusal refusal
                        :result-summary (chat-tool-caller--compact-text text))
                  (when error-type (list :error-type error-type))))
         (funcall error-callback text))))))

(defun chat-tool-caller--execute-authorized
    (tool call _session observer consent &optional receipt)
  "Run CALL of TOOL, which has already been authorized as CONSENT.

Split out so that authorization happens exactly once per call.  Both entry
points authorize and then land here; when the asynchronous one delegates a
tool that has no asynchronous runner, it does not go back through a second
authorization, which would ask a second time under `manual'.

The caller has re-established the execution context."
  (let ((name (plist-get call :name))
        (arguments (plist-get call :arguments))
        (tool-id (chat-forged-tool-id tool)))
    (condition-case err
        (let ((result
               (chat-tool-caller--execution-result
                (unwind-protect
                    (let ((chat-approval-consent consent)
                          (chat-approval-current-receipt receipt))
                      (chat-tool-forge-execute
                       tool-id
                       (chat-tool-caller--arguments-to-argv tool arguments)))
                  (chat-authorization-discard-receipt receipt)))))
          (chat-tool-caller--notify
           observer
           (list :type 'tool-result
                 :tool name
                 :result-summary
                 (chat-tool-caller--tool-result-summary result)))
          result)
      (error
       (let* ((refusal (chat-tool-caller--condition-refusal err))
              (error-type (chat-tool-caller--condition-error-type err))
              (result
               (format "Error executing tool '%s': %s"
                       name
                       (chat-tool-caller--access-denied-hint
                        tool-id (chat-tool-caller--refusal-text err)))))
         (chat-tool-caller--notify
          observer
          (append (list :type 'tool-error
                        :tool name
                        :refusal refusal
                        :result-summary (chat-tool-caller--compact-text result))
                  (when error-type (list :error-type error-type))))
         result)))))

(defun chat-tool-caller-execute (call &optional session observer)
  "Execute one parsed tool CALL synchronously and return its result.

Ordinary tools return text.  Tools that generate files or images may return a
validated `chat-content-tool-output' carrying both bounded text and content
parts.

Optional SESSION is the current chat session for approval context.
If SESSION is nil, uses `chat--current-session' if bound.

Not on the live path -- `chat-tool-caller-execute-async' is the only
execution entry the agent loop and workflows use -- but still public, and
called directly by tests and prototypes.  It authorizes for itself rather
than trusting its caller, and under `guarded' with a guard available it
refuses: there is nowhere in a synchronous function to wait for a verdict,
and falling back to the rules the guard was configured to replace would be
a silent downgrade of the mode."
  (let* ((chat-tool-caller-current-state-session session)
         (name (plist-get call :name))
         (arguments (plist-get call :arguments))
         (tool-id (intern name))
         (tool (chat-tool-caller-call-tool call))
         (actual-session (or session
                             (when (boundp 'chat--current-session)
                               chat--current-session))))
    (condition-case err
        (chat-tool-caller--with-execution-context actual-session
          (chat-tool-caller--notify
           observer
           (append
            (list :type 'tool-call
                  :tool name
                  :arguments arguments)
            (when tool
              (chat-tool-caller--permission-metadata tool))))
          (cond
           ((null tool)
            (format "Error: Tool '%s' not found" name))
           ((not (chat-session-tool-enabled-p actual-session tool-id))
            (let ((result
                   (format "Error: Tool '%s' is disabled for this session"
                           name)))
              (chat-tool-caller--notify
               observer
               (list :type 'tool-error
                     :tool name
                     :result-summary result))
              result))
           ((not (chat-tool-caller--tool-available-in-session-p
                  tool actual-session))
            (let ((result (format "Error: Tool '%s' is unavailable for this turn" name)))
              (chat-tool-caller--notify
               observer
               (list :type 'tool-error
                     :tool name
                     :result-summary result))
              result))
           (t
            (let ((consent (chat-approval-authorize
                            tool call actual-session observer)))
              (if consent
                  (chat-tool-caller--execute-authorized
                   tool call actual-session observer consent)
                (let ((result (chat-tool-caller--denial-text name nil)))
                  (chat-tool-caller--notify
                   observer
                   (list :type 'tool-error
                         :tool name
                         :result-summary
                         (chat-tool-caller--compact-text result)))
                  result))))))
      (error
       (let ((result
              (format "Error executing tool '%s': %s"
                      name
                      (chat-tool-caller--access-denied-hint
                       tool-id
                       (error-message-string err)))))
         (chat-tool-caller--notify
          observer
          (list :type 'tool-error
                :tool name
                :result-summary (chat-tool-caller--compact-text result)))
         result)))))

(defun chat-tool-caller-process-response-data (content &optional _session observer)
  "Process CONTENT and return a result plist.

Parses and reports; it does not execute.  It used to carry a loop over the
parsed calls that ran each one, and that loop could not run: the agent loop
calls this only from the branch where there are no calls to run
\(`chat-agent-loop.el', the `(t ...)' arm), so the loop body always had
nothing to iterate.  What it did have was a route to execution that
authorized nothing, with no caller to notice it drifting -- which is the
next hole rather than dead code.

The calls returned here are persisted alongside their results, so they
have to carry the ids the next request will pair them by."
  (let* ((calls (chat-tool-caller-parse content))
         (parse-error (and (null calls)
                           (chat-tool-caller--tool-call-declared-p content))))
    (when (and observer
               (not (string-empty-p (string-trim content))))
      (funcall observer
               (list :type 'thinking
                     :summary (chat-tool-caller--compact-text content))))
    (list :content (string-trim-right content)
          :tool-calls calls
          :tool-results nil
          :tool-events nil
          :parse-error parse-error)))

(defun chat-tool-caller-process-response (content callback)
  "Process CONTENT then call CALLBACK."
  (let* ((result (chat-tool-caller-process-response-data content))
         (tool-results (plist-get result :tool-results)))
    (funcall callback
             (plist-get result :content)
             (when tool-results
               (mapconcat #'identity tool-results "\n")))))

(provide 'chat-tool-caller)
;;; chat-tool-caller.el ends here
