;;; che-tool-shell.el --- Shell command execution tool for che -*- lexical-binding: t -*-

;;; Commentary:
;; This tool allows the AI to execute shell commands and get results.
;; Use with caution - only enable in trusted environments.

;;; Code:

(require 'che-command-gate)
(require 'che-execution)
(require 'che-files)
(require 'che-tool-forge)
(require 'seq)
(require 'subr-x)

(declare-function che-approval-command-consent-p "che-approval" ())
(declare-function che-approval-local-execution-p "che-approval" (&optional session))

(defcustom che-tool-shell-enabled nil
  "Enable shell command execution tool.
WARNING: Only enable in trusted environments."
  :type 'boolean
  :group 'chat)

(defcustom che-tool-shell-allowed-commands
  '("ls" "cat" "pwd" "echo" "printf" "head" "tail" "grep" "find" "wc" "which"
    "type" "du" "stat" "sort" "uniq" "cut" "sed" "awk" "tr" "git" "sleep")
  "List of allowed shell commands for safety.

`git' is admitted per subcommand, not as a word: only the read-only ones
in `che-command-gate-git-read-only-subcommands' pass, so `git log' runs
and `git push' does not.  It was absent for a long time with no reason
recorded, which cost more than it protected -- reading a repository's
history is what `cat' and `find' were already allowed to do the slow way,
and the work that needs it (release notes, changelogs, review) cannot be
done at all without it.

`sleep' is here so intentional delays block the tool call itself.  A
background `sleep' via work/compile tasks returns immediately and does
not wait, which is why models busy-polled forever after starting one."
  :type '(repeat string)
  :group 'chat)

(defcustom che-tool-shell-whitelist '()
  "List of command patterns that can execute without approval.
Each pattern is matched against the command string:
- If pattern ends with space, matches any command starting with that pattern
- Otherwise, requires exact match
Examples:
  \"ls \" matches \"ls\", \"ls -l\", \"ls /path\"
  \"ls\" matches only \"ls\" exactly
  \"git status\" matches only \"git status\" exactly
  \"git \" matches \"git status\", \"git log\", etc."
  :type '(repeat string)
  :group 'chat)

(defcustom che-tool-shell-default-whitelist
  '("pwd"
    "ls "
    "find "
    "du "
    "stat "
    "wc "
    "head "
    "tail "
    "grep "
    "which "
    "type "
    "sort "
    "uniq "
    "cut "
    "sed "
    "awk "
    "tr "
    ;; Read-only git, one subcommand at a time.  Not the pattern "git ",
    ;; which would also skip approval for `git push' -- the gate would
    ;; still refuse it, so nothing would happen, but a prompt that was
    ;; skipped for a command that then failed reads as a bug rather than
    ;; as a rule.
    "git log "
    "git show "
    "git diff "
    "git status "
    "git rev-parse "
    "git rev-list "
    "git describe "
    "git shortlog "
    "git blame "
    "git ls-files "
    "git for-each-ref "
    "git merge-base "
    "git tag "
    ;; Intentional delay that blocks the tool call. Exact match for the
    ;; program word plus a trailing space so `sleepx' does not match.
    "sleep ")
  "Built in readonly command patterns that bypass approval.
User configured patterns in `che-tool-shell-whitelist' are checked in addition
to these defaults."
  :type '(repeat string)
  :group 'chat)

(defvar che-tool-shell--runtime-whitelist nil
  "Process-local command-gate patterns added interactively.")

(defun che-tool-shell--pattern-match-p (value pattern)
  "Return non-nil when VALUE matches command-gate PATTERN."
  (and (stringp value)
       (stringp pattern)
       (> (length pattern) 0)
       (if (= (aref pattern (1- (length pattern))) ?\s)
           (let ((stem (substring pattern 0 (1- (length pattern)))))
             (and (>= (length value) (length stem))
                  (string-equal (substring value 0 (length stem)) stem)
                  (or (= (length value) (length stem))
                      (= (aref value (length stem)) ?\s))))
         (string-equal value pattern))))

(defun che-tool-shell--parse-cd-prefix (command)
  "Parse COMMAND as an optional safe `cd` prefix form.
Returns plist with :directory and optional :rest when matched."
  (when (string-match "\\`cd[ \t]+\\(.+?\\)\\(?:[ \t]*&&[ \t]*\\(.+\\)\\)?\\'" command)
    (let ((directory (string-trim (match-string 1 command)))
          (rest (match-string 2 command)))
      (when (and directory (not (string-empty-p directory)))
        (list :directory directory
              :rest (and rest (string-trim rest)))))))

(defun che-tool-shell--safe-directory (directory)
  "Return a validated DIRECTORY for shell execution."
  (let* ((unquoted (car (che-command-gate-split directory)))
         (path (or unquoted directory)))
    (che-files--safe-path-p path)))

(defcustom che-tool-shell-timeout 60
  "Default timeout in seconds for foreground shell commands."
  :type 'integer
  :group 'chat)

(defcustom che-tool-shell-max-timeout 300
  "Maximum timeout in seconds for foreground shell commands."
  :type 'integer
  :group 'chat)

(defcustom che-tool-shell-output-max-lines 2000
  "Maximum lines of shell output kept in a tool result."
  :type 'integer
  :group 'chat)

(defcustom che-tool-shell-output-max-chars 50000
  "Maximum characters of shell output kept in a tool result."
  :type 'integer
  :group 'chat)

(defun che-tool-shell--middle-cut (text limit)
  "Return TEXT cut to LIMIT characters, keeping its head and its tail."
  (let* ((tail (floor (* limit 0.4)))
         (head (- limit tail)))
    (concat (substring text 0 head)
            (format "\n... [%d characters omitted] ...\n"
                    (- (length text) limit))
            (substring text (- (length text) tail)))))

(defun che-tool-shell--spill-note (output total-lines total-chars)
  "Write OUTPUT to a temporary file and return the note that names it."
  (let ((spill (make-temp-file "che-shell-output-" nil ".log")))
    (with-temp-file spill
      (insert output))
    (format "[output truncated: %d characters over %d lines; full output saved to %s]"
            total-chars total-lines spill)))

(defun che-tool-shell--truncate-output (output)
  "Return (TEXT . NOTE) after applying output limits to OUTPUT.
NOTE is nil when nothing was truncated.  Truncated output spills into a
temporary file, so NOTE names the file that holds all of it.

Both ends are kept: a build or test log explains itself at the front and
reports its verdict at the back, so keeping only the first lines hides the
error and keeping only the last hides what was run."
  (let* ((lines (split-string output "\n"))
         ;; A trailing newline splits into an empty last line, which would
         ;; push the real last line out of the tail that matters.
         (lines (if (and (cdr lines) (string-empty-p (car (last lines))))
                    (butlast lines)
                  lines))
         (line-limit che-tool-shell-output-max-lines)
         (char-limit che-tool-shell-output-max-chars)
         (line-cut (> (length lines) line-limit))
         (kept-lines
          (if line-cut
              (let ((head (max 1 (floor (* line-limit 0.6)))))
                (append (seq-take lines head)
                        (list (format "... [%d lines omitted] ..."
                                      (- (length lines) line-limit)))
                        (last lines (- line-limit head))))
            lines))
         (joined (string-join kept-lines "\n"))
         (char-cut (> (length joined) char-limit))
         (kept (if char-cut
                   (che-tool-shell--middle-cut joined char-limit)
                 joined)))
    (if (not (or line-cut char-cut))
        (cons output nil)
      (cons kept
            (che-tool-shell--spill-note output (length lines)
                                         (length output))))))

(defun che-tool-shell--format-result (stdout stderr exit-status timed-out timeout)
  "Format subprocess STDOUT and STDERR into a tool result string."
  (let* ((pair (che-tool-shell--truncate-output stdout))
         (text (string-trim-right (car pair)))
         (stderr-note (unless (string-empty-p (string-trim (or stderr "")))
                        (format "[stderr]\n%s" (string-trim-right stderr))))
         (notes (delq nil
                      (list (cdr pair)
                            (and timed-out
                                 (format "[timed out after %d seconds]" timeout))
                            (and (not timed-out)
                                 (integerp exit-status)
                                 (not (zerop exit-status))
                                 (format "[exit status %d]" exit-status))))))
    (string-join (delq nil (list (unless (string-empty-p text) text)
                                 stderr-note
                                 (and notes (string-join notes "\n"))))
                 "\n")))

(defun che-tool-shell-execute-unrestricted (command &optional timeout)
  "Execute COMMAND through the system shell and return the output.

Unlike `che-tool-shell-execute' this applies neither the allowed command
list nor the shell metacharacter check, so pipes, redirection and
variables all work.  It is meant for a command a person typed, where the
person already decided what to run.  Never route model-supplied arguments
here; the AI tool path stays on `che-tool-shell-execute'.

Runs in `default-directory' and reuses the timeout and output limits of
the argv path."
  (che-tool-shell--run-argv
   (list shell-file-name shell-command-switch command)
   timeout))

(defun che-tool-shell--execute-argv (command &optional timeout)
  "Execute COMMAND as a subprocess with TIMEOUT and output limits."
  (che-tool-shell--run-argv (che-command-gate-split command) timeout))

(defun che-tool-shell--local-execution-p ()
  "Return non-nil when this exact call uses the normal host environment.

This includes dangerous mode and explicit consent for the current proposal."
  (and (fboundp 'che-approval-local-execution-p)
       (che-approval-local-execution-p)))

(defun che-tool-shell--execution-request (argv timeout)
  "Build the execution request for ARGV with TIMEOUT.

Dangerous mode and explicit consent for this proposal use the unrestricted
local backend: inherited environment, real HOME, network, no sandbox profile.
Deterministic rule decisions stay on the inspect sandbox -- read-only project
root, no writes, no network, filtered environment."
  (if (che-tool-shell--local-execution-p)
      (che-execution-request-from-context
       argv
       :backend 'local
       :directory default-directory
       :environment (copy-sequence process-environment)
       :policy 'local
       :idempotency 'non-idempotent
       :timeout timeout
       :metadata '((kind . "shell-tool")))
    (che-execution-request-from-context
     argv
     :backend (che-execution-backend-for-policy 'inspect)
     :directory default-directory
     :environment (copy-sequence process-environment)
     :policy 'inspect
     :read-roots (list default-directory)
     :network nil
     :require-process-tree-cleanup t
     :idempotency 'read-only
     :timeout timeout
     :metadata '((kind . "shell-tool")))))

(defun che-tool-shell--run-argv (argv &optional timeout)
  "Run ARGV as a subprocess with TIMEOUT and output limits.
The wait pumps `accept-process-output', so Emacs stays responsive
while the command runs.  Output beyond the configured limits is
truncated and spills into a temporary file."
  (let* ((default-directory (if (file-directory-p default-directory)
                                (file-name-as-directory default-directory)
                              (file-name-as-directory temporary-file-directory)))
         (timeout (min (or timeout che-tool-shell-timeout)
                       che-tool-shell-max-timeout))
         (buffer (generate-new-buffer " *che-shell*"))
         (stderr-buffer (generate-new-buffer " *che-shell-stderr*"))
         (process-environment (che-command-gate-environment))
         (record nil)
         (proc nil)
         (deadline nil)
         (timed-out nil)
         failure)
    (unwind-protect
        (progn
          (setq record
                (che-execution-start
                 (che-tool-shell--execution-request argv timeout)
                 :name "che-shell"
                 :buffer buffer
                 :stderr stderr-buffer
                 :noquery t
                 ;; A pipe, not the pty Emacs hands out by default.  A pty
                 ;; can make a pager wait for input this tool cannot send.
                 :connection-type 'pipe
                 :on-error (lambda (_record reason) (setq failure reason))
                 :on-start (lambda (_record process) (setq proc process))
                 :sentinel #'ignore))
          (setq deadline (+ (float-time) timeout))
          (while (and (not failure) (che-execution-live-p record) (< (float-time) deadline))
            (accept-process-output nil 0.05))
          (when failure (error "%s" failure))
          (when (eq (che-execution-record-status record) 'timed-out)
            (setq timed-out t))
          (when (che-execution-live-p record)
            (setq timed-out t)
            (che-execution-cancel record "shell command timed out"))
          ;; stderr is a second Emacs process.  The command process can exit
          ;; before its final pipe chunk reaches STDERR-BUFFER, so drain that
          ;; process under the same deadline before reading the result.
          (when-let* ((stderr-process (get-buffer-process stderr-buffer)))
            (while (and (process-live-p stderr-process)
                        (< (float-time) deadline))
              (accept-process-output stderr-process 0.05)))
          (che-tool-shell--format-result
           (with-current-buffer buffer (buffer-string))
           ;; The default stderr sentinel appends a status line such as
           ;; "Process che-shell stderr finished"; drop it.  The process
           ;; either process name may carry a <N> suffix when instances
           ;; overlap.
           (replace-regexp-in-string
            "\n?Process che-shell\\(?:<[0-9]+>\\)? stderr\\(?:<[0-9]+>\\)? [^\n]*\n?\\'"
            ""
            (with-current-buffer stderr-buffer (buffer-string)))
           (and (not timed-out) (processp proc) (process-exit-status proc))
           timed-out
           timeout))
      (when (and record (che-execution-live-p record))
        (che-execution-cancel record "shell caller cleanup"))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (when (buffer-live-p stderr-buffer)
        (kill-buffer stderr-buffer)))))

(defun che-tool-shell-runnable-tail (command)
  "Return the part of COMMAND that runs after a safe `cd DIR &&' prefix.

Returns nil when COMMAND has no such prefix or the directory is out of
bounds."
  (when-let ((cd-prefix (che-tool-shell--parse-cd-prefix command)))
    (condition-case nil
        (progn
          (che-tool-shell--safe-directory (plist-get cd-prefix :directory))
          (or (plist-get cd-prefix :rest) ""))
      (error nil))))

(defun che-tool-shell-whitelist-match-p (command)
  "Return non-nil if COMMAND may run without approval.

This is a deterministic command-gate list for human-authored shell input,
not an Agent authorization.  A bare `cd DIR' is allowed on its own: it
reports a directory and changes nothing."
  (let ((tail (che-tool-shell-runnable-tail command)))
    (or (and tail (string-empty-p tail))
        (seq-some
         (lambda (pattern)
           (or (che-tool-shell--pattern-match-p command pattern)
               (and tail
                    (che-tool-shell--pattern-match-p tail pattern))))
         (append che-tool-shell-default-whitelist
                 che-tool-shell-whitelist
                 che-tool-shell--runtime-whitelist)))))

(defun che-tool-shell-whitelist-add (pattern)
  "Add PATTERN to the process-local human command gate."
  (interactive "sCommand pattern to whitelist (e.g., 'ls ' or 'git status'): ")
  (cl-pushnew pattern che-tool-shell--runtime-whitelist :test #'equal)
  (when (called-interactively-p 'interactive)
    (message "Command pattern '%s' will run without approval" pattern)))

(defun che-tool-shell-whitelist-remove (pattern)
  "Drop process-local command-gate PATTERN."
  (interactive
   (list (completing-read
          "Remove pattern: "
          che-tool-shell--runtime-whitelist
          nil t)))
  (setq che-tool-shell--runtime-whitelist
        (delete pattern che-tool-shell--runtime-whitelist))
  (when (called-interactively-p 'interactive)
    (message "Removed '%s'" pattern)))

(defun che-tool-shell-refusal (command)
  "Return why COMMAND may not run here, or nil when it may.

The reason is a `che-command-gate-refusal', not a flag, because the
reader has to be told which rule closed on them.  A single \"not allowed\"
covers an unlisted program, a rejected metacharacter and a writing git
subcommand equally well, which means it distinguishes none of them, and a
reader who cannot tell them apart cannot fix the command -- they can only
abandon the approach, which is what happened."
  (let ((cd-prefix (che-tool-shell--parse-cd-prefix command)))
    (if cd-prefix
        (condition-case nil
            (let ((rest (plist-get cd-prefix :rest)))
              (che-tool-shell--safe-directory (plist-get cd-prefix :directory))
              (and rest (che-tool-shell-refusal rest)))
          ;; The directory itself was refused, which the gate cannot say
          ;; because it is not the gate's question.
          (error (che-command-gate-refusal-create
                  :code 'directory
                  :token (plist-get cd-prefix :directory)
                  :hint "Use a path inside the session's allowed directories")))
      (che-command-gate-check command
                               :commands che-tool-shell-allowed-commands
                               :separators nil))))

(defun che-tool-shell-validate (command)
  "Return non-nil when COMMAND is allowed to run.

Kept as the boolean question because callers and tests ask it; the reason
lives in `che-tool-shell-refusal'."
  (not (che-tool-shell-refusal command)))

(defun che-tool-shell--refusal-message (refusal command)
  "Return REFUSAL as the result text for COMMAND.

Adds the one thing this tool can do that the gate does not know about: a
`cd DIR && COMMAND' prefix is accepted, so a reader told that `&&' is
unavailable is not also told, wrongly, that there is no way to choose a
directory."
  (concat
   (che-command-gate-explain refusal command)
   (when (and (eq (che-command-gate-refusal-code refusal) 'metacharacter)
              (member (che-command-gate-refusal-token refusal) '("&&" ";")))
     ". A single `cd DIR && COMMAND' prefix is the one exception and does work")))

(defun che-tool-shell--prepare-command (command &optional unrestricted)
  "Validate COMMAND once and return its argv/directory or immediate result.
UNRESTRICTED is only the explicitly trusted human UI choice."
  (condition-case err
      (cond
       (unrestricted
        (list :argv (list shell-file-name shell-command-switch command) :directory default-directory))
       ((not che-tool-shell-enabled) (list :result "Error: Shell tool is disabled"))
       ((and (fboundp 'che-approval-command-consent-p) (che-approval-command-consent-p))
        (list :argv (list shell-file-name shell-command-switch command) :directory default-directory))
       ((let ((refusal (che-tool-shell-refusal command)))
          (when refusal (list :result (che-tool-shell--refusal-message refusal command)))))
       (t
        (let ((prefix (che-tool-shell--parse-cd-prefix command)))
          (if prefix
              (let* ((directory (che-tool-shell--safe-directory (plist-get prefix :directory)))
                     (default-directory (file-name-as-directory directory))
                     (rest (plist-get prefix :rest)))
                (if rest (che-tool-shell--prepare-command rest)
                  (list :result (concat directory "\n"))))
            (list :argv (che-command-gate-split command) :directory default-directory)))))
    (error (list :result (format "Error executing command: %s" (error-message-string err))))))

(defun che-tool-shell-execute (command &optional timeout)
  "Execute shell COMMAND and return output.
Optional TIMEOUT (seconds) overrides `che-tool-shell-timeout' and is
capped by `che-tool-shell-max-timeout'.

The command list applies unless somebody already took responsibility for
this exact command: a person, a guard, an exact remembered approval, or
dangerous mode.
Checking the list afterwards would not make either case safer, it would
only overrule the decision -- which is what happened when a user approved
`make test' at the prompt and watched the gate refuse it anyway.

The list still applies to an exact authorization.  Authorization skips the
question, not the rules; only a person looking at this particular command can
override them for that execution."
  (let ((prepared (che-tool-shell--prepare-command command)))
    (if (plist-member prepared :result) (plist-get prepared :result)
      (condition-case err
          (let ((default-directory (plist-get prepared :directory)))
            (che-tool-shell--run-argv (plist-get prepared :argv) timeout))
        (error (format "Error executing command: %s" (error-message-string err)))))))

(provide 'che-tool-shell)
;;; che-tool-shell.el ends here
