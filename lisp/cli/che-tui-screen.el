;;; che-tui-screen.el --- Full-screen viewport TUI with virtual scrollback for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Full-Screen Viewport TUI engine for `che', shared 100% across the Eliscript
;; and Emacs runtimes.
;;
;; Capabilities:
;;   - Alternate Screen Buffer (`DECSET 1049'), SGR Mouse Wheel (`DECSET 1000/1006'),
;;     Bracketed Paste (`DECSET 2004'), and Synchronized Frame Updates (`DECSET 2026').
;;   - Self-managed Virtual Scrollback Buffer (up to 20,000 lines, independent of
;;     the terminal emulator's scrollback limit) with ANSI-aware line wrapping,
;;     proportional Unicode scrollbar, sticky auto-scroll, and scroll-back lock.
;;   - 4-zone full-window layout:
;;       1. Pinned Top Header Bar (Session, Mode/Approval badges, Model, Git, Scroll status)
;;       2. Scrollable Message & Tool Card Viewport (Mouse Wheel, PgUp/PgDn, Ctrl+U)
;;       3. Live Floating Overlays (`/' Command Palette & `@' File Mention Popover)
;;       4. Pinned Multi-line Composer Box & Status Footer (Enter send, Alt+Enter/Ctrl+J
;;          newline, Shift+Tab toggle ACT/PLAN mode, Ctrl+O expand tool output).
;;   - Double-buffered row-level diff renderer for zero-flicker 60fps updates.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'che-tui-term)
(require 'che-tui-render)
(require 'che-tui-input)
(require 'che-tui-workflows)

(declare-function che-version "che" ())
(declare-function che-session-id "che-session" (session))
(declare-function che-session-name "che-session" (session))
(declare-function che-session-working-directory "che-session" (session))
(declare-function che-session-messages "che-session" (session))
(declare-function che-plan-mode-active-p "che-plan-mode" (&optional session))
(declare-function che-approval-effective-mode "che-approval" (&optional session))
(declare-function che-work-plan-current "che-work-plan" (session))
(declare-function che-work-plan-items "che-work-plan" (plan))
(declare-function che-work-plan-item-status "che-work-plan" (item))
(declare-function che-goal-current "che-goal" (session))
(declare-function che-goal-objective "che-goal" (goal))
(declare-function che-goal-status "che-goal" (goal))
(declare-function che-agent-stop "che-agent" (run &optional reason correlation-id))

;; ------------------------------------------------------------------
;; Configuration & State
;; ------------------------------------------------------------------

(defvar che-tui-screen-mode :auto
  "Full-screen TUI mode policy: `:auto', `:fullscreen', or `:inline'.")

(defvar che-tui-screen-max-history-lines 20000
  "Maximum number of logical lines retained in the virtual scrollback buffer.")

(defvar che-tui-screen--active nil
  "Non-nil when the full-screen viewport TUI is currently active on the terminal.")

(defvar che-tui-screen--suspended nil
  "Non-nil when the full-screen viewport is temporarily suspended (e.g. for $EDITOR).")

(defvar che-tui-screen--tty-dev nil
  "Path to the controlling terminal device (e.g. `/dev/ttys001') when in raw mode.")

(defvar che-tui-screen--tty-proc nil
  "Background raw TTY reader and window-size watcher process.")

(defvar che-tui-screen--key-queue nil
  "FIFO list of parsed key/mouse/paste/resize events waiting to be processed.")

(defvar che-tui-screen--raw-escape-buf ""
  "Incomplete trailing escape or bracketed-paste sequence buffer.")

(defvar che-tui-screen--in-paste nil
  "Non-nil when currently accumulating a Bracketed Paste (`\\e[200~...\\e[201~') payload.")

(defvar che-tui-screen--paste-buf ""
  "Accumulated text inside an active Bracketed Paste sequence.")

(defvar che-tui-screen--raw-lines nil
  "Vector or list of committed logical lines in the virtual scrollback buffer.")

(defvar che-tui-screen--partial-line ""
  "Current unfinished trailing line being streamed into the viewport.")

(defvar che-tui-screen--wrapped-lines nil
  "Vector of ANSI-wrapped visual lines for the current `che-tui-screen--wrap-width'.")

(defvar che-tui-screen--wrap-width nil
  "Content column width for which `che-tui-screen--wrapped-lines' was computed.")

(defvar che-tui-screen--scroll-offset 0
  "Number of visual lines scrolled up from the bottom of the viewport (`0' = pinned to bottom).")

(defvar che-tui-screen--input-text ""
  "Current text inside the bottom multi-line Composer Box.")

(defvar che-tui-screen--input-pos 0
  "Character cursor index within `che-tui-screen--input-text'.")

(defvar che-tui-screen--history nil
  "List of previously submitted inputs (most recent first).")

(defvar che-tui-screen--history-index nil
  "Current index into `che-tui-screen--history' during Up/Down navigation, or nil.")

(defvar che-tui-screen--history-stash ""
  "Draft input saved before entering Up/Down history navigation.")

(defvar che-tui-screen--overlay-index 0
  "Currently highlighted candidate index (0-based) in the `/` or `@` overlay popup.")

(defvar che-tui-screen--overlay-dismissed nil
  "When non-nil, suppresses the overlay popup until the input text changes.")

(defvar che-tui-screen--prev-frame nil
  "Vector of row strings from the most recently painted terminal frame.")

(defvar che-tui-screen--last-render-time 0.0
  "Float timestamp of the last full-screen frame render.")

(defvar che-tui-screen--streaming nil
  "Non-nil when an LLM turn is currently streaming in the viewport.")

(defvar che-tui-screen--status-note nil
  "Transient status or hint message shown in the composer header.")

(defvar che-tui-screen--modal-prompt nil
  "When non-nil, a modal prompt string shown in the composer box (e.g. approval or selector).")

(defvar che-tui-screen--active-state nil
  "Current TUI state plist bound while the full-screen loop is running.")

(defvar che-tui-screen--active-run nil
  "Currently running `che-agent' run object during a streaming turn, for Esc/Ctrl+C cancel.")

(defvar che-tui-screen--ctrl-d-pending nil
  "Non-nil when Ctrl+D was pressed once on empty input and awaits a second Ctrl+D to quit.")

(defvar che-tui-screen--pinned-user-raw-index nil
  "0-based index in `che-tui-screen--raw-lines' where the latest user message starts, or nil.")

(defvar che-tui-screen--pinned-user-raw-count 0
  "Number of logical lines in `che-tui-screen--raw-lines' belonging to the latest user message.")

(defvar che-tui-screen--pinned-user-vstart nil
  "0-based visual line index in `che-tui-screen--wrapped-lines' for the latest user message.")

(defvar che-tui-screen--pinned-user-vcount 0
  "Number of wrapped visual lines in `che-tui-screen--wrapped-lines' for the latest user message.")

(defconst che-tui-screen--spinner-frames ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"]
  "Braille spinner frames for streaming status animation.")

(defvar che-tui-screen--spinner-idx 0
  "Current spinner frame index.")

;; ------------------------------------------------------------------
;; Controlling TTY Discovery & Raw Bridge
;; ------------------------------------------------------------------

(defun che-tui-screen-detect-tty-device ()
  "Return the controlling terminal device path (e.g. `/dev/ttys001') or nil."
  (condition-case nil
      (let ((tty-short
             (with-temp-buffer
               (let ((status (call-process "ps" nil t nil
                                           "-o" "tty=" "-p"
                                           (number-to-string (emacs-pid)))))
                 (when (eql status 0)
                   (string-trim (buffer-string)))))))
        (when (and (stringp tty-short)
                   (not (string-empty-p tty-short))
                   (not (string-prefix-p "?" tty-short))
                   (not (equal tty-short "??")))
          (let ((dev (if (string-prefix-p "/" tty-short)
                         tty-short
                       (concat "/dev/" tty-short))))
            (and (file-exists-p dev) dev))))
    (error nil)))

(defun che-tui-screen-supported-p (&optional initial-read-fn)
  "Return non-nil when the current environment should use the full-screen viewport."
  (let ((env-mode (downcase (or (getenv "CHE_TUI_MODE") ""))))
    (cond
     ((or (eq che-tui-screen-mode :inline)
          (member env-mode '("inline" "line" "0" "false" "off")))
      nil)
     ((or (eq che-tui-screen-mode :fullscreen)
          (member env-mode '("fullscreen" "screen" "full" "1" "true" "on")))
      t)
     ;; If a unit test mocked `read-from-minibuffer', stay in line mode so
     ;; existing batch fixtures can feed scripted lines via `read-from-minibuffer'.
     ((and initial-read-fn
           (not (eq (symbol-function 'read-from-minibuffer) initial-read-fn)))
      nil)
     ((or (getenv "NO_COLOR")
          (equal (getenv "TERM") "dumb")
          (equal (getenv "CHE_TTY_STDIN") "0"))
      nil)
     (t
      (not (null (che-tui-screen-detect-tty-device)))))))

(defconst che-tui-screen--perl-bridge-script
  "use strict;
use warnings;
use POSIX;
use IO::Select;
$SIG{TTOU} = 'IGNORE';
$SIG{TTIN} = 'IGNORE';
my $dev = shift || '/dev/tty';
my $ppid = getppid();
open(my $tty, '+<', $dev) or exit 1;
my $fd = fileno($tty);
my $orig = POSIX::Termios->new();
$orig->getattr($fd);
END {
  if (defined $orig && defined $fd) {
    eval { $orig->setattr($fd, POSIX::TCSANOW); };
  }
}
$SIG{TERM} = $SIG{INT} = $SIG{HUP} = $SIG{QUIT} = sub { exit 0 };
my $raw = POSIX::Termios->new();
$raw->getattr($fd);
$raw->setlflag($raw->getlflag() & ~(POSIX::ICANON | POSIX::ECHO | POSIX::ISIG | POSIX::IEXTEN));
$raw->setiflag($raw->getiflag() & ~(POSIX::IXON | POSIX::ICRNL | POSIX::INLCR | POSIX::IGNCR));
$raw->setcc(POSIX::VMIN, 1);
$raw->setcc(POSIX::VTIME, 0);
$raw->setattr($fd, POSIX::TCSANOW);
$| = 1;
my $last_sz = '';
my $check_sz = sub {
  my $ws = pack('S4', 0, 0, 0, 0);
  if (ioctl($tty, 0x40087468, $ws) || ioctl($tty, 0x5413, $ws)) {
    my ($r, $c) = unpack('S2', $ws);
    if ($r > 0 && $c > 0) {
      my $cur = \"$r;$c\";
      if ($cur ne $last_sz) {
        $last_sz = $cur;
        syswrite(STDOUT, \"\\e[8;${cur}t\");
      }
    }
  }
};
$SIG{WINCH} = sub { $check_sz->() };
$check_sz->();
my $sel = IO::Select->new($tty, \\*STDIN);
while (1) {
  exit 0 if getppid() != $ppid;
  my @ready = $sel->can_read(0.20);
  if (@ready) {
    for my $fh (@ready) {
      if ($fh == \\*STDIN) {
        my $n = sysread(STDIN, my $ctrl, 64);
        exit 0 if !defined($n) || $n <= 0 || index($ctrl, 'q') >= 0;
      } else {
        my $n = sysread($tty, my $buf, 4096);
        exit 0 if !defined($n) || $n <= 0;
        syswrite(STDOUT, $buf);
      }
    }
  } else {
    $check_sz->();
  }
}
"
  "Self-restoring Perl POSIX::Termios raw TTY reader and TIOCGWINSZ monitor script.")

(defun che-tui-screen--start-tty-bridge ()
  "Start the raw TTY reader process on the controlling terminal."
  (che-tui-screen--stop-tty-bridge)
  (let ((dev (or che-tui-screen--tty-dev
                 (setq che-tui-screen--tty-dev (che-tui-screen-detect-tty-device)))))
    (when (and dev (executable-find "perl"))
      (let ((proc (make-process
                   :name "che-tui-tty-bridge"
                   :command (list "perl" "-e" che-tui-screen--perl-bridge-script dev)
                   :connection-type 'pipe
                   :noquery t
                   :filter (lambda (_p chunk)
                             (che-tui-screen-feed-raw-input chunk)))))
        (when (fboundp 'set-process-coding-system)
          (ignore-errors (set-process-coding-system proc 'utf-8-unix 'utf-8-unix)))
        (setq che-tui-screen--tty-proc proc)))))

(defun che-tui-screen--stop-tty-bridge ()
  "Stop the raw TTY reader process and restore sane terminal state."
  (when (and che-tui-screen--tty-proc
             (process-live-p che-tui-screen--tty-proc))
    (ignore-errors (process-send-string che-tui-screen--tty-proc "q\n"))
    (ignore-errors (process-send-eof che-tui-screen--tty-proc))
    (let ((deadline (+ (float-time) 0.08)))
      (while (and (process-live-p che-tui-screen--tty-proc)
                  (< (float-time) deadline))
        (accept-process-output nil 0.01)))
    (when (process-live-p che-tui-screen--tty-proc)
      (ignore-errors (delete-process che-tui-screen--tty-proc))))
  (setq che-tui-screen--tty-proc nil))

;; ------------------------------------------------------------------
;; Raw Key, Mouse, Bracketed Paste & Resize Parser
;; ------------------------------------------------------------------

(defun che-tui-screen--enqueue-event (ev)
  "Append EV to `che-tui-screen--key-queue'."
  (setq che-tui-screen--key-queue
        (nconc che-tui-screen--key-queue (list ev))))

(defun che-tui-screen-feed-raw-input (chunk)
  "Parse raw terminal input CHUNK into structured events in `che-tui-screen--key-queue'."
  (when (and (stringp chunk) (> (length chunk) 0))
    (let ((data (concat che-tui-screen--raw-escape-buf chunk))
          (i 0)
          (len 0))
      (setq che-tui-screen--raw-escape-buf ""
            len (length data))
      (while (< i len)
        (if che-tui-screen--in-paste
            (let ((end-idx (string-match "\033\\[201~" data i)))
              (if end-idx
                  (progn
                    (setq che-tui-screen--paste-buf
                          (concat che-tui-screen--paste-buf (substring data i end-idx)))
                    (che-tui-screen--enqueue-event (list :paste che-tui-screen--paste-buf))
                    (setq che-tui-screen--paste-buf ""
                          che-tui-screen--in-paste nil
                          i (+ end-idx 6)))
                (setq che-tui-screen--paste-buf
                      (concat che-tui-screen--paste-buf (substring data i))
                      i len)))
          (let ((ch (aref data i)))
            (cond
             ;; Escape sequence
             ((= ch 27)
              (let ((rem (substring data i)))
                (cond
                 ;; Bracketed paste start: \e[200~
                 ((string-prefix-p "\033[200~" rem)
                  (setq che-tui-screen--in-paste t
                        che-tui-screen--paste-buf ""
                        i (+ i 6)))
                 ;; Window resize report from bridge: \e[8;<rows>;<cols>t
                 ((string-match "\\`\033\\[8;\\([0-9]+\\);\\([0-9]+\\)t" rem)
                  (let ((r (string-to-number (match-string 1 rem)))
                        (c (string-to-number (match-string 2 rem)))
                        (mlen (length (match-string 0 rem))))
                    (setq che-tui-term--live-rows r
                          che-tui-term--live-cols c)
                    (che-tui-screen--enqueue-event (list :resize r c))
                    (setq i (+ i mlen))))
                 ;; SGR Mouse event: \e[<<btn>;<x>;<y>M or m
                 ((string-match "\\`\033\\[<\\([0-9]+\\);\\([0-9]+\\);\\([0-9]+\\)\\([Mm]\\)" rem)
                  (let ((btn (string-to-number (match-string 1 rem)))
                        (mlen (length (match-string 0 rem))))
                    (cond
                     ((= btn 64) (che-tui-screen--enqueue-event :wheel-up))
                     ((= btn 65) (che-tui-screen--enqueue-event :wheel-down)))
                    (setq i (+ i mlen))))
                 ;; Alternate Scroll Mode (DECSET 1007) wheel-up burst: 2+ consecutive Up sequences
                 ((string-match "\\`\\(?:\033\\[A\\|\033OA\\)\\{2,\\}" rem)
                  (let ((mlen (length (match-string 0 rem))))
                    (che-tui-screen--enqueue-event :wheel-up)
                    (setq i (+ i mlen))))
                 ;; Alternate Scroll Mode (DECSET 1007) wheel-down burst: 2+ consecutive Down sequences
                 ((string-match "\\`\\(?:\033\\[B\\|\033OB\\)\\{2,\\}" rem)
                  (let ((mlen (length (match-string 0 rem))))
                    (che-tui-screen--enqueue-event :wheel-down)
                    (setq i (+ i mlen))))
                 ;; Standard CSI sequences: \e[ ... <final>
                 ((string-match "\\`\033\\[\\([0-9;?]*\\)\\([A-Za-z~]\\)" rem)
                  (let ((params (match-string 1 rem))
                        (final (aref (match-string 2 rem) 0))
                        (mlen (length (match-string 0 rem))))
                    (pcase (cons params final)
                      ('("" . ?A) (che-tui-screen--enqueue-event :up))
                      ('("" . ?B) (che-tui-screen--enqueue-event :down))
                      ('("" . ?C) (che-tui-screen--enqueue-event :right))
                      ('("" . ?D) (che-tui-screen--enqueue-event :left))
                      ('("" . ?H) (che-tui-screen--enqueue-event :home))
                      ('("" . ?F) (che-tui-screen--enqueue-event :end))
                      ('("" . ?Z) (che-tui-screen--enqueue-event :shift-tab))
                      ('("1" . ?~) (che-tui-screen--enqueue-event :home))
                      ('("3" . ?~) (che-tui-screen--enqueue-event :delete))
                      ('("4" . ?~) (che-tui-screen--enqueue-event :end))
                      ('("5" . ?~) (che-tui-screen--enqueue-event :page-up))
                      ('("6" . ?~) (che-tui-screen--enqueue-event :page-down))
                      ('("1;2" . ?A) (che-tui-screen--enqueue-event :page-up))
                      ('("1;2" . ?B) (che-tui-screen--enqueue-event :page-down))
                      ('("1;3" . ?A) (che-tui-screen--enqueue-event :page-up))
                      ('("1;3" . ?B) (che-tui-screen--enqueue-event :page-down))
                      (_ nil))
                    (setq i (+ i mlen))))
                 ;; SS3 sequences: \eOA .. \eOF
                 ((string-match "\\`\033O\\([A-Za-z]\\)" rem)
                  (let ((final (aref (match-string 1 rem) 0)))
                    (pcase final
                      (?A (che-tui-screen--enqueue-event :up))
                      (?B (che-tui-screen--enqueue-event :down))
                      (?C (che-tui-screen--enqueue-event :right))
                      (?D (che-tui-screen--enqueue-event :left))
                      (?H (che-tui-screen--enqueue-event :home))
                      (?F (che-tui-screen--enqueue-event :end)))
                    (setq i (+ i 3))))
                 ;; Alt+Enter: \e\r or \e\n
                 ((or (string-prefix-p "\033\r" rem)
                      (string-prefix-p "\033\n" rem))
                  (che-tui-screen--enqueue-event :newline)
                  (setq i (+ i 2)))
                 ;; Alt+v (page up) / Alt+< (top) / Alt+> (bottom)
                 ((string-prefix-p "\033v" rem)
                  (che-tui-screen--enqueue-event :page-up)
                  (setq i (+ i 2)))
                 ((string-prefix-p "\033<" rem)
                  (che-tui-screen--enqueue-event :scroll-top)
                  (setq i (+ i 2)))
                 ((string-prefix-p "\033>" rem)
                  (che-tui-screen--enqueue-event :scroll-bottom)
                  (setq i (+ i 2)))
                 ;; Lone ESC (length 1)
                 ((= (length rem) 1)
                  (che-tui-screen--enqueue-event :escape)
                  (setq i (1+ i)))
                 ;; Incomplete escape prefix at end of chunk
                 ((and (< (length rem) 16)
                       (string-match-p "\\`\033\\(?:\\[[0-9;?<]*\\|O\\)?\\'" rem))
                  (setq che-tui-screen--raw-escape-buf rem
                        i len))
                 (t
                  (che-tui-screen--enqueue-event :escape)
                  (setq i (1+ i))))))
             ;; Control keys
             ((= ch 13) (che-tui-screen--enqueue-event :enter) (setq i (1+ i)))
             ((= ch 10) (che-tui-screen--enqueue-event :newline) (setq i (1+ i)))
             ((= ch 9)  (che-tui-screen--enqueue-event :tab) (setq i (1+ i)))
             ((or (= ch 127) (= ch 8)) (che-tui-screen--enqueue-event :backspace) (setq i (1+ i)))
             ((= ch 1)  (che-tui-screen--enqueue-event :home) (setq i (1+ i)))
             ((= ch 2)  (che-tui-screen--enqueue-event :left) (setq i (1+ i)))
             ((= ch 3)  (che-tui-screen--enqueue-event :ctrl-c) (setq i (1+ i)))
             ((= ch 4)  (che-tui-screen--enqueue-event :ctrl-d) (setq i (1+ i)))
             ((= ch 5)  (che-tui-screen--enqueue-event :end) (setq i (1+ i)))
             ((= ch 6)  (che-tui-screen--enqueue-event :right) (setq i (1+ i)))
             ((= ch 11) (che-tui-screen--enqueue-event :kill-line) (setq i (1+ i)))
             ((= ch 12) (che-tui-screen--enqueue-event :redraw) (setq i (1+ i)))
             ((= ch 14) (che-tui-screen--enqueue-event :down) (setq i (1+ i)))
             ((= ch 15) (che-tui-screen--enqueue-event :expand-last) (setq i (1+ i)))
             ((= ch 16) (che-tui-screen--enqueue-event :up) (setq i (1+ i)))
             ((= ch 21) (che-tui-screen--enqueue-event :ctrl-u) (setq i (1+ i)))
             ((= ch 22) (che-tui-screen--enqueue-event :page-down) (setq i (1+ i)))
             ((= ch 23) (che-tui-screen--enqueue-event :kill-word) (setq i (1+ i)))
             ((< ch 32) (setq i (1+ i)))
             ;; Printable character(s) — coalesce consecutive printable chars
             (t
              (let ((start i))
                (while (and (< i len) (>= (aref data i) 32) (not (= (aref data i) 127)))
                  (setq i (1+ i)))
                (che-tui-screen--enqueue-event (list :text (substring data start i))))))))))))

;; ------------------------------------------------------------------
;; Virtual Scrollback Buffer & ANSI-Aware Line Wrapping
;; ------------------------------------------------------------------

(defun che-tui-screen-unpin-user-message ()
  "Clear the sticky top-pinned user message state."
  (setq che-tui-screen--pinned-user-raw-index nil
        che-tui-screen--pinned-user-raw-count 0
        che-tui-screen--pinned-user-vstart nil
        che-tui-screen--pinned-user-vcount 0))

(defun che-tui-screen-clear-scrollback ()
  "Clear all lines in the virtual scrollback buffer."
  (setq che-tui-screen--raw-lines nil
        che-tui-screen--partial-line ""
        che-tui-screen--wrapped-lines (vector)
        che-tui-screen--wrap-width nil
        che-tui-screen--scroll-offset 0)
  (che-tui-screen-unpin-user-message))

(defun che-tui-screen-pin-user-message (formatted-line)
  "Append FORMATTED-LINE as the latest user message and mark it for top-pinning."
  (let* ((clean (string-trim-right (or formatted-line "") "\n+"))
         (lines (split-string clean "\n")))
    (unless (string-empty-p che-tui-screen--partial-line)
      (che-tui-screen-append-output "\n"))
    (when (> (length che-tui-screen--raw-lines) 0)
      (che-tui-screen-append-output "\n"))
    (setq che-tui-screen--pinned-user-raw-index (length che-tui-screen--raw-lines)
          che-tui-screen--pinned-user-raw-count (length lines)
          che-tui-screen--pinned-user-vstart (length che-tui-screen--wrapped-lines))
    (che-tui-screen-append-output (concat clean "\n"))
    (setq che-tui-screen--pinned-user-vcount
          (- (length che-tui-screen--wrapped-lines)
             che-tui-screen--pinned-user-vstart))))

(defun che-tui-screen-wrap-ansi-line (line max-cols)
  "Wrap a single logical LINE (preserving ANSI SGR codes) to MAX-COLS display width.
Returns a list of 1 or more wrapped strings."
  (let* ((text (or line ""))
         (limit (max 16 max-cols))
         (vis (che-tui--visible-width text)))
    (if (<= vis limit)
        (list text)
      (let ((i 0)
            (len (length text))
            (col 0)
            (active-sgr "")
            (cur "")
            (out nil))
        (while (< i len)
          (cond
           ;; OSC 8 sequence: \033]8;;...\033\\ or \a
           ((and (= (aref text i) 27)
                 (string-match "\\`\033\\]8;;[^\033\a]*\\(?:\033\\\\\\|\a\\)" (substring text i)))
            (let ((seq (match-string 0 (substring text i))))
              (setq cur (concat cur seq)
                    i (+ i (length seq)))))
           ;; CSI sequence: \033[...m or other CSI
           ((and (= (aref text i) 27)
                 (string-match "\\`\033\\[[0-9;?]*[ -/]*[@-~]" (substring text i)))
            (let ((seq (match-string 0 (substring text i))))
              (setq cur (concat cur seq)
                    i (+ i (length seq)))
              (when (string-suffix-p "m" seq)
                (if (or (equal seq "\033[0m") (equal seq "\033[m"))
                    (setq active-sgr "")
                  (setq active-sgr (concat active-sgr seq))))))
           ;; Visible character
           (t
            (let* ((ch (aref text i))
                   (cw (if (fboundp 'char-width) (max 1 (char-width ch)) 1)))
              (when (and (> col 0) (> (+ col cw) limit))
                (push (concat cur (if (string-empty-p active-sgr) "" "\033[0m")) out)
                (setq cur (concat "  " active-sgr)
                      col 2))
              (setq cur (concat cur (char-to-string ch))
                    col (+ col cw)
                    i (1+ i))))))
        (push (concat cur (if (string-empty-p active-sgr) "" "\033[0m")) out)
        (nreverse out)))))

(defun che-tui-screen--pad-or-truncate-ansi (line target-cols)
  "Pad or truncate LINE (preserving ANSI escapes) to exactly TARGET-COLS display columns."
  (let* ((text (or line ""))
         (vis (che-tui--visible-width text))
         (reset (if (string-match-p "\033\\[" text) "\033[0m" "")))
    (cond
     ((= vis target-cols) (concat text reset))
     ((< vis target-cols)
      (concat text reset (make-string (- target-cols vis) ?\s)))
     (t
      (let ((wrapped (che-tui-screen-wrap-ansi-line text target-cols)))
        (let* ((first (or (car wrapped) ""))
               (fvis (che-tui--visible-width first))
               (freset (if (string-match-p "\033\\[" first) "\033[0m" "")))
          (if (< fvis target-cols)
              (concat first freset (make-string (- target-cols fvis) ?\s))
            (concat first freset))))))))

(defun che-tui-screen--rebuild-wrapped-lines (inner-cols)
  "Rebuild `che-tui-screen--wrapped-lines' for INNER-COLS when width changed."
  (let ((acc nil)
        (raw-idx 0)
        (vcount 0)
        (new-vstart nil)
        (new-vcount 0)
        (pin-start che-tui-screen--pinned-user-raw-index)
        (pin-end (and (integerp che-tui-screen--pinned-user-raw-index)
                      (+ che-tui-screen--pinned-user-raw-index
                         (max 1 che-tui-screen--pinned-user-raw-count)))))
    (dolist (raw che-tui-screen--raw-lines)
      (when (and (integerp pin-start) (= raw-idx pin-start))
        (setq new-vstart vcount))
      (let ((wrapped (che-tui-screen-wrap-ansi-line raw inner-cols)))
        (dolist (w wrapped)
          (push w acc)
          (setq vcount (1+ vcount)))
        (when (and (integerp pin-start) (>= raw-idx pin-start) (< raw-idx pin-end))
          (setq new-vcount (+ new-vcount (length wrapped)))))
      (setq raw-idx (1+ raw-idx)))
    (setq che-tui-screen--wrapped-lines (vconcat (nreverse acc))
          che-tui-screen--wrap-width inner-cols
          che-tui-screen--pinned-user-vstart new-vstart
          che-tui-screen--pinned-user-vcount new-vcount)))

(defun che-tui-screen-append-output (text)
  "Append raw output TEXT (from `princ' or streaming chunks) to the virtual scrollback."
  (when (and (stringp text) (> (length text) 0))
    (let* ((combined (concat che-tui-screen--partial-line text))
           (parts (split-string combined "\n"))
           (complete (butlast parts))
           (tail (car (last parts)))
           ;; Handle carriage return `\r' in partial line (e.g. inline progress replacement)
           (clean-tail (if (string-match "^.*\r\\([^\r]*\\)\\'" tail)
                           (match-string 1 tail)
                         tail))
           (inner-cols (or che-tui-screen--wrap-width
                           (max 20 (- (che-tui-term-width) 3))))
           (new-wrapped nil)
           (was-scrolled (> che-tui-screen--scroll-offset 0)))
      (setq che-tui-screen--partial-line clean-tail)
      (when complete
        (dolist (raw complete)
          (let ((clean-raw (if (string-match "^.*\r\\([^\r]*\\)\\'" raw)
                               (match-string 1 raw)
                             raw)))
            (setq che-tui-screen--raw-lines
                  (nconc che-tui-screen--raw-lines (list clean-raw)))
            (dolist (w (che-tui-screen-wrap-ansi-line clean-raw inner-cols))
              (push w new-wrapped))))
        (when new-wrapped
          (let ((added (nreverse new-wrapped)))
            (setq che-tui-screen--wrapped-lines
                  (vconcat che-tui-screen--wrapped-lines added))
            ;; If user scrolled up in history, keep their view locked by increasing offset
            (when was-scrolled
              (setq che-tui-screen--scroll-offset
                    (+ che-tui-screen--scroll-offset (length added))))))
        ;; Enforce max history limit
        (when (> (length che-tui-screen--raw-lines) che-tui-screen-max-history-lines)
          (let ((drop (- (length che-tui-screen--raw-lines)
                         che-tui-screen-max-history-lines)))
            (setq che-tui-screen--raw-lines (nthcdr drop che-tui-screen--raw-lines))
            (when (integerp che-tui-screen--pinned-user-raw-index)
              (let ((adj (- che-tui-screen--pinned-user-raw-index drop)))
                (if (< adj 0)
                    (che-tui-screen-unpin-user-message)
                  (setq che-tui-screen--pinned-user-raw-index adj))))
            (che-tui-screen--rebuild-wrapped-lines inner-cols)))))))

(defun che-tui-screen--all-visual-lines (inner-cols)
  "Return vector of all visual lines (committed + partial streaming line) for INNER-COLS."
  (unless (and che-tui-screen--wrapped-lines
               (eql che-tui-screen--wrap-width inner-cols))
    (che-tui-screen--rebuild-wrapped-lines inner-cols))
  (if (string-empty-p che-tui-screen--partial-line)
      che-tui-screen--wrapped-lines
    (vconcat che-tui-screen--wrapped-lines
             (che-tui-screen-wrap-ansi-line che-tui-screen--partial-line inner-cols))))

(defun che-tui-screen-scroll (delta-lines &optional inner-cols viewport-rows)
  "Scroll viewport by DELTA-LINES (positive = scroll up into history, negative = down)."
  (let* ((ic (or inner-cols (max 20 (- (che-tui-term-width) 3))))
         (vrows (or viewport-rows (max 4 (- (che-tui-term-height) 7))))
         (total (length (che-tui-screen--all-visual-lines ic)))
         (max-off (max 0 (- total vrows))))
    (setq che-tui-screen--scroll-offset
          (max 0 (min max-off (+ che-tui-screen--scroll-offset delta-lines))))))

(defmacro che-tui-screen-with-output-capture (&rest body)
  "Execute BODY capturing `princ'/`terpri' output into the virtual scrollback buffer."
  `(if che-tui-screen--active
       (let ((standard-output
              (lambda (ch)
                (che-tui-screen-append-output (char-to-string ch)))))
         ,@body)
     (progn ,@body)))

;; ------------------------------------------------------------------
;; Live Floating `/` Command & `@` File Mention Overlays
;; ------------------------------------------------------------------

(defconst che-tui-screen--slash-catalog
  '(("/help"     . "Show command reference or /help <cmd>")
    ("/mode"     . "Switch or inspect mode: /mode [act|plan]")
    ("/plan"     . "Manage structured Plan: /plan [show|on|approve|reject|cancel]")
    ("/approve"  . "Set tool approval policy: /approve [safe|confirm-mutations|dangerous]")
    ("/diff"     . "Show changed files & colored git diff: /diff [path]")
    ("/rewind"   . "Roll back code/conversation to checkpoint: /rewind [id] [code|conv|both]")
    ("/undo"     . "Rewind code and conversation to latest checkpoint")
    ("/context"  . "Inspect context token budget dashboard")
    ("/compact"  . "Compact conversation history: /compact [focus]")
    ("/model"    . "Switch or interactively pick provider/model")
    ("/session"  . "Inspect current session metadata & statistics")
    ("/resume"   . "Interactively pick and switch to a saved session")
    ("/new"      . "Start a fresh session in current workspace")
    ("/rename"   . "Rename current session: /rename <name>")
    ("/tasks"    . "List background tasks and subagent runs")
    ("/jobs"     . "List active background child processes")
    ("/timers"   . "List active scheduled timers")
    ("/goal"     . "Manage session Goal: /goal [show|set|pause|resume|cancel]")
    ("/skills"   . "List or inspect discovered skills: /skills [id]")
    ("/worktree" . "Manage isolated Git worktree: /worktree [status|enable|release]")
    ("/export"   . "Export session transcript to Markdown: /export [file.md]")
    ("/copy"     . "Copy last reply or code block #N to clipboard: /copy [n]")
    ("/expand"   . "Expand collapsed tool output #N: /expand [n]")
    ("/editor"   . "Compose prompt in external $VISUAL / $EDITOR")
    ("/screen"   . "Switch display mode: /screen [fullscreen|inline]")
    ("/clear"    . "Clear the scrollable viewport history")
    ("/quit"     . "Exit che and print Session ID"))
  "Catalog of slash commands for the live `/` command palette overlay.")

(defun che-tui-screen--active-overlay (session)
  "Compute active overlay plist `(:kind :title :candidates :prefix :replace-bounds)' or nil."
  (when (and (not che-tui-screen--overlay-dismissed)
             (not che-tui-screen--streaming)
             (null che-tui-screen--modal-prompt))
    (let* ((txt che-tui-screen--input-text)
           (pos (min (length txt) (max 0 che-tui-screen--input-pos)))
           (before (substring txt 0 pos)))
      (cond
       ;; 1. Slash command completion when input starts with `/cmd' (no space yet)
       ((string-match "\\`\\(/[a-zA-Z0-9_-]*\\)\\'" before)
        (let* ((prefix (downcase (match-string 1 before)))
               (matches
                (seq-filter
                 (lambda (entry)
                   (string-prefix-p prefix (car entry)))
                 che-tui-screen--slash-catalog)))
          (when (and matches
                     (not (and (= (length matches) 1)
                               (equal (caar matches) prefix)
                               (> (length txt) (length prefix)))))
            (list :kind 'slash
                  :title "Slash Commands (↑/↓ select · Tab complete · Enter run · Esc close)"
                  :candidates matches
                  :replace-start 0
                  :replace-end pos))))
       ;; 2. `@file' workspace mention completion for token before cursor
       ((string-match "\\(?:\\`\\|[[:space:]]\\)@\\([^[:space:]]*\\)\\'" before)
        (let* ((query (match-string 1 before))
               (at-start (- pos (1+ (length query))))
               (root (or (and session (che-session-working-directory session))
                         default-directory))
               (matches (and (fboundp 'che-tui-input-project-files)
                             (che-tui-input-project-files root query 12))))
          (when matches
            (list :kind 'mention
                  :title (format "@File Mentions in %s (↑/↓ select · Tab/Enter insert · Esc close)"
                                 (file-name-nondirectory (directory-file-name root)))
                  :candidates (mapcar (lambda (f) (cons (concat "@" f) "Workspace file")) matches)
                  :replace-start at-start
                  :replace-end pos))))
       (t nil)))))

(defun che-tui-screen--apply-overlay-selection (overlay)
  "Insert the currently selected candidate from OVERLAY into `che-tui-screen--input-text'."
  (let* ((cands (plist-get overlay :candidates))
         (idx (max 0 (min (1- (length cands)) che-tui-screen--overlay-index)))
         (chosen (car (nth idx cands)))
         (rstart (plist-get overlay :replace-start))
         (rend (plist-get overlay :replace-end))
         (replacement (concat chosen " "))
         (before (substring che-tui-screen--input-text 0 rstart))
         (after (substring che-tui-screen--input-text rend)))
    (setq che-tui-screen--input-text (concat before replacement after)
          che-tui-screen--input-pos (+ (length before) (length replacement))
          che-tui-screen--overlay-index 0
          che-tui-screen--overlay-dismissed nil)))

(defun che-tui-screen--render-overlay-lines (overlay width)
  "Render OVERLAY as a list of full-width terminal lines of WIDTH columns."
  (let* ((cands (plist-get overlay :candidates))
         (total (length cands))
         (max-show 6)
         (idx (max 0 (min (1- total) che-tui-screen--overlay-index)))
         (win-start (max 0 (min (- total max-show) (- idx (/ max-show 2)))))
         (shown (seq-take (nthcdr win-start cands) max-show))
         (inner-w (max 20 (- width 4)))
         (title (format " %s [%d/%d] " (plist-get overlay :title) (1+ idx) total))
         (tvis (che-tui--visible-width title))
         (top-dashes (max 1 (- width 3 tvis)))
         (rows nil))
    (push (che-tui-screen--pad-or-truncate-ansi
           (concat (che-tui--bold-cyan "╭─")
                   (che-tui--bold title)
                   (che-tui--bold-cyan (make-string top-dashes ?─))
                   (che-tui--bold-cyan "╮"))
           width)
          rows)
    (cl-loop for item in shown
             for cur-i from win-start
             do (let* ((selected-p (= cur-i idx))
                       (marker (if selected-p (che-tui--bold-cyan "▸ ") "  "))
                       (cmd-str (car item))
                       (desc-str (or (cdr item) ""))
                       (cmd-padded (format "%-16s" cmd-str))
                       (line-body
                        (if selected-p
                            (concat marker
                                    (che-tui--bold-cyan cmd-padded)
                                    " "
                                    (che-tui--bold desc-str))
                          (concat marker
                                  (che-tui--cyan cmd-padded)
                                  " "
                                  (che-tui--dim desc-str))))
                       (clipped (che-tui-screen--pad-or-truncate-ansi line-body inner-w)))
                  (push (concat (che-tui--bold-cyan "│")
                                " "
                                clipped
                                " "
                                (che-tui--bold-cyan "│"))
                        rows)))
    (push (che-tui-screen--pad-or-truncate-ansi
           (concat (che-tui--bold-cyan "╰")
                   (che-tui--bold-cyan (make-string (- width 2) ?─))
                   (che-tui--bold-cyan "╯"))
           width)
          rows)
    (nreverse rows)))

;; ------------------------------------------------------------------
;; 4-Zone Framebuffer Compositor & Diff Renderer
;; ------------------------------------------------------------------

(defun che-tui--runtime-name ()
  "Return the active runtime engine name (`eliscript' or `emacs')."
  (if (or (equal (bound-and-true-p invocation-name) "eliscript")
          (equal (getenv "ELISCRIPT_COMMAND_NAME") "eliscript"))
      "eliscript"
    "emacs"))

(defun che-tui-screen--render-header-rows (session model-label cols total-vlines)
  "Render the 2 pinned top header rows for SESSION and MODEL-LABEL at COLS width."
  (let* ((plan-p (and session (fboundp 'che-plan-mode-active-p)
                      (ignore-errors (che-plan-mode-active-p session))))
         (border-fn (if plan-p #'che-tui--bold-magenta #'che-tui--bold-cyan))
         (mode-badge (if plan-p
                         (che-tui--bold-magenta "[PLAN]")
                       (che-tui--bold-green "[ACT]")))
         (app-mode (or (and session (fboundp 'che-approval-effective-mode)
                            (ignore-errors (che-approval-effective-mode session)))
                       'confirm-mutations))
         (app-str (pcase app-mode
                    ('safe (che-tui--green "Safe"))
                    ('dangerous (che-tui--red "Auto"))
                    (_ (che-tui--yellow "Confirm"))))
         (sname (or (and session (che-session-name session)) "chat"))
         (sid (or (and session (che-session-id session)) ""))
         (short-id (if (> (length sid) 12) (substring sid 0 12) sid))
         (cwd (or (and session (che-session-working-directory session)) default-directory))
         (raw-cwd (abbreviate-file-name (directory-file-name cwd)))
         (short-cwd (if (> (length raw-cwd) 24)
                        (concat "..." (substring raw-cwd (- (length raw-cwd) 21)))
                      raw-cwd))
         (git-info (and (fboundp 'che-tui-render--git-branch-info)
                        (che-tui-render--git-branch-info cwd)))
         (git-part (if git-info
                       (format " │ ⎇ %s%s"
                               (che-tui--magenta (car git-info))
                               (if (cdr git-info) (che-tui--yellow "*") ""))
                     ""))
         (scroll-badge
          (if (> che-tui-screen--scroll-offset 0)
              (che-tui--bold-yellow
               (format " ↑ -%d/%d lines " che-tui-screen--scroll-offset total-vlines))
            (che-tui--bold (format " %d lines · Bottom " total-vlines))))
         (right-vis (+ (che-tui--visible-width scroll-badge) 2))
         (max-left-vis (max 20 (- cols right-vis 1)))
         (runtime (che-tui--runtime-name))
         (left-title-raw
          (concat (funcall border-fn "╭─")
                  (che-tui--bold-cyan " ✦ che ")
                  (che-tui--dim (format "v%s (%s) " (if (fboundp 'che-version) (che-version) "0.1.2") runtime))
                  mode-badge
                  (che-tui--dim "·")
                  app-str
                  (che-tui--dim " │ ")
                  (che-tui--cyan (or model-label "default"))
                  (che-tui--dim " │ ")
                  (che-tui--bold sname)
                  (if (string-empty-p short-id) "" (che-tui--dim (format " (%s)" short-id)))
                  git-part
                  (che-tui--dim (format " │ %s " short-cwd))))
         (left-title
          (if (> (che-tui--visible-width left-title-raw) max-left-vis)
              (car (che-tui-screen-wrap-ansi-line left-title-raw max-left-vis))
            left-title-raw))
         (left-vis (che-tui--visible-width left-title))
         (dashes (max 1 (- cols left-vis right-vis)))
         (row1
          (che-tui-screen--pad-or-truncate-ansi
           (concat left-title
                   (funcall border-fn (make-string dashes ?─))
                   scroll-badge
                   (funcall border-fn "─╮"))
           cols))
         ;; Row 2: Active Goal / Plan progress or shortcut hints (fully closed bottom border with `─')
         (wplan (and session (fboundp 'che-work-plan-current)
                     (ignore-errors (che-work-plan-current session))))
         (goal (and session (fboundp 'che-goal-current)
                    (ignore-errors (che-goal-current session))))
         (sub-content
          (cond
           ((and wplan (che-work-plan-items wplan))
            (let* ((items (che-work-plan-items wplan))
                   (done-n (length (seq-filter (lambda (it)
                                                 (eq (che-work-plan-item-status it) 'completed))
                                               items))))
              (format " 📋 Work Plan: %d/%d steps completed (/plan show)  ·  Shift+Tab: Toggle ACT/PLAN  ·  PgUp/Wheel: Scroll "
                      done-n (length items))))
           ((and goal (not (memq (che-goal-status goal) '(completed cancelled))))
            (format " 🎯 Active Goal [%s]: %s (/goal show) "
                    (che-goal-status goal)
                    (che-goal-objective goal)))
           (t
            " / Commands · @ File · ! Shell · Shift+Tab Mode · PgUp/Wheel Scroll · /copy · Ctrl+D Quit ")))
         (max-sub-vis (max 10 (- cols 6)))
         (sub-styled (che-tui--dim sub-content))
         (sub-trimmed
          (if (> (che-tui--visible-width sub-styled) max-sub-vis)
              (concat (car (che-tui-screen-wrap-ansi-line sub-styled (1- max-sub-vis))) " ")
            sub-styled))
         (sub-vis (che-tui--visible-width sub-trimmed))
         (sub-dashes (max 1 (- cols 4 sub-vis)))
         (row2
          (che-tui-screen--pad-or-truncate-ansi
           (concat (funcall border-fn "╰─")
                   sub-trimmed
                   (funcall border-fn (make-string sub-dashes ?─))
                   (funcall border-fn "─╯"))
           cols)))
    (list row1 row2)))

(defun che-tui-screen--composer-layout (cols)
  "Compute composer visual lines and cursor `(row-offset . col-offset)' for COLS."
  (let* ((inner-w (max 20 (- cols 6)))
         (raw-lines (split-string (or che-tui-screen--input-text "") "\n"))
         (pos (min (length che-tui-screen--input-text) (max 0 che-tui-screen--input-pos)))
         (char-idx 0)
         (vis-rows nil)
         (cursor-r 0)
         (cursor-c 0)
         (found-cursor nil))
    (cl-loop for rline in raw-lines
             for lnum from 0
             do (let* ((llen (length rline))
                       (line-start char-idx)
                       (line-end (+ char-idx llen)))
                  (if (= llen 0)
                      (progn
                        (when (and (not found-cursor) (<= line-start pos) (<= pos line-end))
                          (setq cursor-r (length vis-rows)
                                cursor-c 0
                                found-cursor t))
                        (push (cons (= lnum 0) "") vis-rows))
                    ;; Wrap long input line by display width
                    (let ((i 0)
                          (col 0)
                          (seg "")
                          (first-seg (= lnum 0)))
                      (while (< i llen)
                        (when (and (not found-cursor) (= (+ line-start i) pos))
                          (setq cursor-r (length vis-rows)
                                cursor-c col
                                found-cursor t))
                        (let* ((ch (aref rline i))
                               (cw (if (fboundp 'char-width) (max 1 (char-width ch)) 1)))
                          (when (and (> col 0) (> (+ col cw) inner-w))
                            (push (cons first-seg seg) vis-rows)
                            (setq first-seg nil
                                  seg ""
                                  col 0)
                            (when (and (not found-cursor) (= (+ line-start i) pos))
                              (setq cursor-r (length vis-rows)
                                    cursor-c 0
                                    found-cursor t)))
                          (setq seg (concat seg (char-to-string ch))
                                col (+ col cw)
                                i (1+ i))))
                      (when (and (not found-cursor) (= line-end pos))
                        (setq cursor-r (length vis-rows)
                              cursor-c col
                              found-cursor t))
                      (push (cons first-seg seg) vis-rows)))
                  (setq char-idx (1+ line-end))))
    (setq vis-rows (nreverse vis-rows))
    (unless vis-rows
      (setq vis-rows (list (cons t ""))))
    ;; Cap visible composer height to 4 lines, scrolling around `cursor-r'
    (let* ((max-vis 4)
           (total (length vis-rows))
           (start-r (if (<= total max-vis)
                        0
                      (max 0 (min (- total max-vis) (- cursor-r (1- max-vis))))))
           (slice (seq-take (nthcdr start-r vis-rows) max-vis)))
      (list :rows slice
            :cursor-row (- cursor-r start-r)
            :cursor-col (+ 4 cursor-c)
            :total-rows total))))

(defun che-tui-screen--render-bottom-rows (session model-label cols)
  "Render pinned Composer Box + Status Footer rows and return `(ROWS CURSOR-ROW-OFFSET CURSOR-COL)'."
  (let* ((plan-p (and session (fboundp 'che-plan-mode-active-p)
                      (ignore-errors (che-plan-mode-active-p session))))
         (border-fn (if plan-p #'che-tui--bold-magenta #'che-tui--bold-cyan))
         (prompt-glyph (if plan-p
                           (che-tui--bold-magenta "❯ ")
                         (che-tui--bold-green "❯ ")))
         (cont-glyph (che-tui--dim "· "))
         (comp (che-tui-screen--composer-layout cols))
         (crows (plist-get comp :rows))
         (cur-r (plist-get comp :cursor-row))
         (cur-c (plist-get comp :cursor-col))
         (spinner (aref che-tui-screen--spinner-frames
                        (mod che-tui-screen--spinner-idx
                             (length che-tui-screen--spinner-frames))))
         (header-label
          (cond
           (che-tui-screen--modal-prompt
            (che-tui--bold-yellow (format " ⚠ %s " che-tui-screen--modal-prompt)))
           (che-tui-screen--streaming
            (che-tui--bold-cyan
             (format " %s Generating response... (Esc / Ctrl+C to stop · PgUp/Wheel to scroll) "
                     spinner)))
           (che-tui-screen--status-note
            (che-tui--yellow (format " %s " che-tui-screen--status-note)))
           (plan-p
            (che-tui--bold-magenta " PLAN Prompt (Enter send · Alt+Enter/Ctrl+J newline · /plan approve) "))
           (t
            (che-tui--bold " Prompt (Enter send · Alt+Enter/Ctrl+J newline · ↑/↓ history) "))))
         (hvis (che-tui--visible-width header-label))
         (hdashes (max 1 (- cols 3 hvis)))
         (top-div
          (che-tui-screen--pad-or-truncate-ansi
           (concat (funcall border-fn "╭─")
                   header-label
                   (funcall border-fn (make-string hdashes ?─))
                   (funcall border-fn "╮"))
           cols))
         (inner-w (max 16 (- cols 6)))
         (body-rows
          (mapcar
           (lambda (pair)
             (let* ((first-p (car pair))
                    (text (cdr pair))
                    (padded (che-tui-screen--pad-or-truncate-ansi text inner-w)))
               (concat (funcall border-fn "│")
                       " "
                       (if first-p prompt-glyph cont-glyph)
                       padded
                       " "
                       (funcall border-fn "│"))))
           crows))
         ;; Bottom status bar
         (usage (and session (fboundp 'che-tui-render--get-usage)
                     (che-tui-render--get-usage session)))
         (in-tok (or (plist-get usage :input-tokens) 0))
         (out-tok (or (plist-get usage :output-tokens) 0))
         (ctx-pct (and session (fboundp 'che-tui-render--context-percent)
                       (che-tui-render--context-percent session)))
         (ctx-str (if ctx-pct
                      (format "Ctx: %s %d%% │ "
                              (che-tui-term-progress-bar ctx-pct 8)
                              ctx-pct)
                    ""))
         (tok-str (if (> (+ in-tok out-tok) 0)
                      (format "Tok: %d↑/%d↓ │ " in-tok out-tok)
                    ""))
         (sid (or (and session (che-session-id session)) ""))
         (footer-label
          (format " %s%sSession: %s "
                  ctx-str tok-str
                  (if (> (length sid) 16) (substring sid 0 16) sid)))
         (fvis (che-tui--visible-width footer-label))
         (fdashes (max 1 (- cols 3 fvis)))
         (bot-div
          (che-tui-screen--pad-or-truncate-ansi
           (concat (funcall border-fn "╰─")
                   (che-tui--dim footer-label)
                   (funcall border-fn (make-string fdashes ?─))
                   (funcall border-fn "╯"))
           cols)))
    (list :rows (append (list top-div) body-rows (list bot-div))
          :cursor-row-in-bottom (1+ cur-r)
          :cursor-col (min (- cols 2) (max 5 (1+ cur-c))))))

(defun che-tui-screen--compose-frame (session model-label)
  "Compose a complete full-screen frame vector of `rows' strings for SESSION."
  (let* ((cols (che-tui-term-width))
         (rows (che-tui-term-height))
         (inner-cols (max 20 (- cols 3)))
         (vlines (che-tui-screen--all-visual-lines inner-cols))
         (total-v (length vlines))
         (bottom (che-tui-screen--render-bottom-rows session model-label cols))
         (bottom-rows (plist-get bottom :rows))
         (bottom-h (length bottom-rows))
         (header-h 2)
         (viewport-h (max 3 (- rows header-h bottom-h)))
         (max-off (max 0 (- total-v viewport-h)))
         (_ (setq che-tui-screen--scroll-offset
                  (max 0 (min max-off che-tui-screen--scroll-offset))))
         (header-rows (che-tui-screen--render-header-rows
                       session model-label cols total-v))
         (end-idx (- total-v che-tui-screen--scroll-offset))
         (start-idx (max 0 (- end-idx viewport-h)))
         (visible-count (- end-idx start-idx))
         (pad-top (max 0 (- viewport-h visible-count)))
         (pin-active (and (integerp che-tui-screen--pinned-user-vstart)
                          (> che-tui-screen--pinned-user-vcount 0)
                          (< che-tui-screen--pinned-user-vstart total-v)
                          (> start-idx che-tui-screen--pinned-user-vstart)))
         (pin-h (if pin-active
                    (min che-tui-screen--pinned-user-vcount
                         (min 3 (max 1 (/ viewport-h 3))))
                  0))
         (body-h (- viewport-h pin-h))
         (body-start-idx (if pin-active
                             (max 0 (- end-idx body-h))
                           start-idx))
         (overlay (che-tui-screen--active-overlay session))
         (overlay-lines (and overlay
                             (che-tui-screen--render-overlay-lines overlay cols)))
         (overlay-h (length overlay-lines))
         (overlay-start-row (and overlay-lines
                                 (max 0 (- viewport-h overlay-h))))
         (vp-rows nil))
    (dotimes (r viewport-h)
      (if (and overlay-lines (>= r overlay-start-row))
          (push (nth (- r overlay-start-row) overlay-lines) vp-rows)
        (if (and (= r (1- viewport-h)) (> che-tui-screen--scroll-offset 0))
            ;; Sticky scroll-back indicator bar at bottom of viewport
            (let* ((banner (format " ↑ Viewing history (-%d lines) · Press End / PgDn / Wheel Down for live bottom "
                                   che-tui-screen--scroll-offset))
                   (padded (che-tui-screen--pad-or-truncate-ansi
                            (che-tui--bold-yellow banner)
                            inner-cols)))
              (push (concat " " padded (che-tui--bold-yellow "▼"))
                    vp-rows))
          (let* ((vline
                  (cond
                   (pin-active
                    (if (< r pin-h)
                        (aref vlines (+ che-tui-screen--pinned-user-vstart r))
                      (let ((idx (+ body-start-idx (- r pin-h))))
                        (if (< idx end-idx) (aref vlines idx) ""))))
                   ((< r pad-top) "")
                   (t
                    (let ((idx (+ start-idx (- r pad-top))))
                      (if (< idx end-idx) (aref vlines idx) ""))))))
            ;; Borderless viewport rows without trailing space padding so native mouse
            ;; click-and-drag copies clean multi-line text (`\033[K` clears to EOL).
            (push (if (string-empty-p vline) "" (concat " " vline)) vp-rows)))))
    (setq vp-rows (nreverse vp-rows))
    (let* ((all-rows (vconcat header-rows vp-rows bottom-rows))
           (cursor-row (+ header-h viewport-h (plist-get bottom :cursor-row-in-bottom) 1))
           (cursor-col (plist-get bottom :cursor-col)))
      (list :frame all-rows
            :rows rows
            :cols cols
            :viewport-h viewport-h
            :inner-cols inner-cols
            :cursor-row cursor-row
            :cursor-col cursor-col))))

(defun che-tui-screen-render (&optional force)
  "Render and flush changed rows of the full-screen viewport to the terminal."
  (when (and che-tui-screen--active (not che-tui-screen--suspended))
    (let* ((now (float-time))
           (throttle (and che-tui-screen--streaming (not force)
                          (< (- now che-tui-screen--last-render-time) 0.025))))
      (unless throttle
        (setq che-tui-screen--last-render-time now)
        (when che-tui-screen--streaming
          (setq che-tui-screen--spinner-idx (1+ che-tui-screen--spinner-idx)))
        (let* ((session (plist-get che-tui-screen--active-state :session))
               (model-fn (plist-get che-tui-screen--active-state :model-label-fn))
               (model-label (if (functionp model-fn)
                                (funcall model-fn session)
                              "default"))
               (composed (che-tui-screen--compose-frame session model-label))
               (frame (plist-get composed :frame))
               (nrows (length frame))
               (prev che-tui-screen--prev-frame)
               (full-repaint (or force
                                 (null prev)
                                 (not (= (length prev) nrows))))
               (out-chunks nil))
          ;; Begin Synchronized Update (DECSET 2026) and hide cursor during paint
          (push "\033[?2026h\033[?25l" out-chunks)
          (when full-repaint
            (push "\033[2J" out-chunks))
          (dotimes (r nrows)
            (let ((line (aref frame r)))
              (when (or full-repaint (not (equal line (aref prev r))))
                (push (format "\033[%d;1H\033[0m%s\033[0m\033[K" (1+ r) line)
                      out-chunks))))
          ;; Position cursor inside Composer Box and end Synchronized Update
          (push (format "\033[%d;%dH\033[?25h\033[?2026l"
                        (plist-get composed :cursor-row)
                        (plist-get composed :cursor-col))
                out-chunks)
          (setq che-tui-screen--prev-frame frame)
          (che-tui-term-send-raw (apply #'concat (nreverse out-chunks))))))))

;; ------------------------------------------------------------------
;; Alternate Screen Lifecycle (Enter / Suspend / Resume / Exit)
;; ------------------------------------------------------------------

(defun che-tui-screen-enter (&optional state)
  "Enter the full-screen Alternate Screen Buffer and start the raw TTY bridge."
  (unless che-tui-screen--active
    (setq che-tui-screen--active t
          che-tui-screen--suspended nil
          che-tui-screen--active-state state
          che-tui-screen--prev-frame nil
          che-tui-screen--key-queue nil
          che-tui-screen--raw-escape-buf ""
          che-tui-screen--in-paste nil
          che-tui-screen--paste-buf ""
          che-tui-screen--scroll-offset 0)
    (unless che-tui-screen--raw-lines
      (che-tui-screen-clear-scrollback))
    (add-hook 'kill-emacs-hook #'che-tui-screen-exit)
    (che-tui-screen--start-tty-bridge)
    ;; Give the TTY bridge up to 80ms to set raw mode & report initial window size
    (let ((deadline (+ (float-time) 0.08)))
      (while (and (null che-tui-term--live-cols) (< (float-time) deadline))
        (accept-process-output nil 0.01)))
    ;; Enter Alternate Screen (1049), disable mouse click capture (1000/1002/1003/1006 off)
    ;; so native mouse drag-select & copy works, enable Alternate Scroll Mode (1007) for
    ;; mouse wheel / trackpad scrolling, and enable Bracketed Paste (2004).
    (che-tui-term-send-raw "\033[?1049h\033[?1000l\033[?1002l\033[?1003l\033[?1006l\033[?1007h\033[?2004h\033[2J\033[H")
    (che-tui-screen-render t)))

(defun che-tui-screen-suspend ()
  "Temporarily leave Alternate Screen and raw mode (e.g. before running $EDITOR)."
  (when (and che-tui-screen--active (not che-tui-screen--suspended))
    (setq che-tui-screen--suspended t)
    (che-tui-screen--stop-tty-bridge)
    (che-tui-term-send-raw "\033[?2004l\033[?1007l\033[?1006l\033[?1000l\033[?25h\033[?1049l")))

(defun che-tui-screen-resume ()
  "Re-enter Alternate Screen and raw mode after `che-tui-screen-suspend'."
  (when (and che-tui-screen--active che-tui-screen--suspended)
    (setq che-tui-screen--suspended nil
          che-tui-screen--prev-frame nil)
    (che-tui-screen--start-tty-bridge)
    (che-tui-term-send-raw "\033[?1049h\033[?1000l\033[?1002l\033[?1003l\033[?1006l\033[?1007h\033[?2004h\033[2J\033[H")
    (che-tui-screen-render t)))

(defun che-tui-screen-exit ()
  "Exit the full-screen Alternate Screen Buffer and restore main terminal state."
  (when che-tui-screen--active
    (setq che-tui-screen--active nil
          che-tui-screen--suspended nil
          che-tui-screen--prev-frame nil)
    (che-tui-screen--stop-tty-bridge)
    (che-tui-term-send-raw "\033[?2004l\033[?1007l\033[?1006l\033[?1000l\033[?25h\033[?1049l")
    (remove-hook 'kill-emacs-hook #'che-tui-screen-exit)))

;; ------------------------------------------------------------------
;; Composer Editing & Event Dispatch
;; ------------------------------------------------------------------

(defun che-tui-screen--insert-at-cursor (str)
  "Insert STR at `che-tui-screen--input-pos' in `che-tui-screen--input-text'."
  (let* ((txt che-tui-screen--input-text)
         (pos (min (length txt) (max 0 che-tui-screen--input-pos))))
    (setq che-tui-screen--input-text
          (concat (substring txt 0 pos) str (substring txt pos))
          che-tui-screen--input-pos (+ pos (length str))
          che-tui-screen--overlay-index 0
          che-tui-screen--overlay-dismissed nil
          che-tui-screen--status-note nil)))

(defun che-tui-screen--history-navigate (dir)
  "Navigate composer input history by DIR (`-1' = older/up, `+1' = newer/down)."
  (when che-tui-screen--history
    (let ((total (length che-tui-screen--history)))
      (cond
       ((and (< dir 0) (null che-tui-screen--history-index))
        (setq che-tui-screen--history-stash che-tui-screen--input-text
              che-tui-screen--history-index 0
              che-tui-screen--input-text (nth 0 che-tui-screen--history)
              che-tui-screen--input-pos (length che-tui-screen--input-text)))
       ((< dir 0)
        (let ((next (min (1- total) (1+ che-tui-screen--history-index))))
          (setq che-tui-screen--history-index next
                che-tui-screen--input-text (nth next che-tui-screen--history)
                che-tui-screen--input-pos (length che-tui-screen--input-text))))
       ((and (> dir 0) (integerp che-tui-screen--history-index))
        (if (<= che-tui-screen--history-index 0)
            (setq che-tui-screen--history-index nil
                  che-tui-screen--input-text che-tui-screen--history-stash
                  che-tui-screen--input-pos (length che-tui-screen--input-text))
          (let ((prev (1- che-tui-screen--history-index)))
            (setq che-tui-screen--history-index prev
                  che-tui-screen--input-text (nth prev che-tui-screen--history)
                  che-tui-screen--input-pos (length che-tui-screen--input-text)))))))))

(defun che-tui-screen-drain-events-during-stream ()
  "Process scroll, resize, and cancel events while an LLM turn is streaming."
  (let ((changed nil))
    (while che-tui-screen--key-queue
      (let ((ev (pop che-tui-screen--key-queue))
            (half-page (max 3 (/ (max 6 (- (che-tui-term-height) 7)) 2))))
        (setq changed t)
        (pcase ev
          (`(:resize ,_r ,_c)
           (setq che-tui-screen--wrap-width nil
                 che-tui-screen--prev-frame nil))
          (:wheel-up (che-tui-screen-scroll 3))
          (:wheel-down (che-tui-screen-scroll -3))
          (:page-up (che-tui-screen-scroll half-page))
          (:page-down (che-tui-screen-scroll (- half-page)))
          (:scroll-top (che-tui-screen-scroll 999999))
          (:scroll-bottom (setq che-tui-screen--scroll-offset 0))
          (:up (che-tui-screen-scroll 1))
          (:down (che-tui-screen-scroll -1))
          (:ctrl-u (che-tui-screen-scroll half-page))
          (:redraw (setq che-tui-screen--prev-frame nil))
          ((or :escape :ctrl-c)
           (if (and che-tui-screen--active-run
                    (fboundp 'che-agent-stop))
               (progn
                 (setq che-tui-screen--status-note "Cancelling active turn...")
                 (ignore-errors
                   (che-agent-stop che-tui-screen--active-run "Cancelled by user")))
             (setq che-tui-screen--scroll-offset 0))))))
    (when changed
      (che-tui-screen-render t))))

(defun che-tui-screen-read-input (&optional modal-prompt record-history)
  "Run the full-screen viewport event loop until the user submits a line.
When MODAL-PROMPT is non-nil, displays MODAL-PROMPT in the composer header.
Returns the submitted string, or `:eof' on Ctrl+D with empty input."
  (setq che-tui-screen--input-text ""
        che-tui-screen--input-pos 0
        che-tui-screen--history-index nil
        che-tui-screen--overlay-index 0
        che-tui-screen--overlay-dismissed nil
        che-tui-screen--ctrl-d-pending nil
        che-tui-screen--modal-prompt modal-prompt)
  (che-tui-screen-render t)
  (let ((submitted nil))
    (unwind-protect
        (while (null submitted)
          (unless che-tui-screen--key-queue
            (accept-process-output nil 0.05))
          (while (and che-tui-screen--key-queue (null submitted))
            (let* ((ev (pop che-tui-screen--key-queue))
                   (session (plist-get che-tui-screen--active-state :session))
                   (overlay (che-tui-screen--active-overlay session))
                   (half-page (max 3 (/ (max 6 (- (che-tui-term-height) 7)) 2))))
              (unless (or (eq ev :ctrl-d)
                          (eq ev :redraw)
                          (and (consp ev) (eq (car ev) :resize)))
                (setq che-tui-screen--ctrl-d-pending nil))
              (pcase ev
                (`(:resize ,_r ,_c)
                 (setq che-tui-screen--wrap-width nil
                       che-tui-screen--prev-frame nil))
                (:redraw
                 (setq che-tui-screen--prev-frame nil))
                ;; Viewport scrolling (Mouse wheel & PageUp/PageDown always scroll viewport)
                (:wheel-up (che-tui-screen-scroll 3))
                (:wheel-down (che-tui-screen-scroll -3))
                (:page-up (che-tui-screen-scroll half-page))
                (:page-down (che-tui-screen-scroll (- half-page)))
                (:scroll-top (che-tui-screen-scroll 999999))
                (:scroll-bottom (setq che-tui-screen--scroll-offset 0))
                ;; Shift+Tab: instant Mode toggle (ACT <-> PLAN)
                (:shift-tab
                 (when session
                   (che-tui-screen-with-output-capture
                    (che-tui-workflow-mode session "toggle"))))
                ;; Ctrl+O: expand most recent collapsed tool output card in viewport
                (:expand-last
                 (che-tui-screen-with-output-capture
                  (che-tui-render-expand nil))
                 (setq che-tui-screen--scroll-offset 0))
                ;; Escape: close overlay -> or jump to bottom of scrollback -> or clear note
                (:escape
                 (cond
                  (overlay (setq che-tui-screen--overlay-dismissed t))
                  ((> che-tui-screen--scroll-offset 0)
                   (setq che-tui-screen--scroll-offset 0))
                  (t (setq che-tui-screen--status-note nil))))
                ;; Tab: apply overlay completion
                (:tab
                 (if overlay
                     (che-tui-screen--apply-overlay-selection overlay)
                   (che-tui-screen--insert-at-cursor "  ")))
                ;; Up / Down: navigate overlay -> or scroll viewport if already scrolled -> or multi-line cursor -> or history / viewport
                (:up
                 (cond
                  (overlay
                   (let ((n (length (plist-get overlay :candidates))))
                     (setq che-tui-screen--overlay-index
                           (mod (1- (+ che-tui-screen--overlay-index n)) n))))
                  ((> che-tui-screen--scroll-offset 0)
                   (che-tui-screen-scroll 2))
                  ((string-match-p "\n" (substring che-tui-screen--input-text 0 che-tui-screen--input-pos))
                   (let* ((before (substring che-tui-screen--input-text 0 che-tui-screen--input-pos))
                          (nl (string-match "\n[^\n]*\\'" before)))
                     (setq che-tui-screen--input-pos (or nl 0))))
                  (che-tui-screen--history
                   (che-tui-screen--history-navigate -1))
                  (t
                   (che-tui-screen-scroll 2))))
                (:down
                 (cond
                  (overlay
                   (let ((n (length (plist-get overlay :candidates))))
                     (setq che-tui-screen--overlay-index
                           (mod (1+ che-tui-screen--overlay-index) n))))
                  ((> che-tui-screen--scroll-offset 0)
                   (che-tui-screen-scroll -2))
                  ((string-match "\n" che-tui-screen--input-text che-tui-screen--input-pos)
                   (setq che-tui-screen--input-pos (match-end 0)))
                  (t
                   (che-tui-screen--history-navigate 1))))
                (:left
                 (setq che-tui-screen--input-pos (max 0 (1- che-tui-screen--input-pos))))
                (:right
                 (setq che-tui-screen--input-pos
                       (min (length che-tui-screen--input-text) (1+ che-tui-screen--input-pos))))
                (:home
                 (setq che-tui-screen--input-pos 0))
                (:end
                 (if (and (string-empty-p che-tui-screen--input-text)
                          (> che-tui-screen--scroll-offset 0))
                     (setq che-tui-screen--scroll-offset 0)
                   (setq che-tui-screen--input-pos (length che-tui-screen--input-text))))
                (:backspace
                 (when (> che-tui-screen--input-pos 0)
                   (let ((pos che-tui-screen--input-pos)
                         (txt che-tui-screen--input-text))
                     (setq che-tui-screen--input-text
                           (concat (substring txt 0 (1- pos)) (substring txt pos))
                           che-tui-screen--input-pos (1- pos)
                           che-tui-screen--overlay-index 0
                           che-tui-screen--overlay-dismissed nil))))
                (:delete
                 (let ((pos che-tui-screen--input-pos)
                       (txt che-tui-screen--input-text))
                   (when (< pos (length txt))
                     (setq che-tui-screen--input-text
                           (concat (substring txt 0 pos) (substring txt (1+ pos)))
                           che-tui-screen--overlay-index 0))))
                (:ctrl-u
                 (if (string-empty-p che-tui-screen--input-text)
                     (che-tui-screen-scroll half-page)
                   (setq che-tui-screen--input-text
                         (substring che-tui-screen--input-text che-tui-screen--input-pos)
                         che-tui-screen--input-pos 0
                         che-tui-screen--overlay-index 0)))
                (:kill-line
                 (setq che-tui-screen--input-text
                       (substring che-tui-screen--input-text 0 che-tui-screen--input-pos)))
                (:kill-word
                 (let* ((before (substring che-tui-screen--input-text 0 che-tui-screen--input-pos))
                        (after (substring che-tui-screen--input-text che-tui-screen--input-pos))
                        (trimmed (replace-regexp-in-string "[^[:space:]]+[[:space:]]*\\'" "" before)))
                   (setq che-tui-screen--input-text (concat trimmed after)
                         che-tui-screen--input-pos (length trimmed)
                         che-tui-screen--overlay-index 0)))
                (:ctrl-c
                 (if (not (string-empty-p che-tui-screen--input-text))
                     (setq che-tui-screen--input-text ""
                           che-tui-screen--input-pos 0
                           che-tui-screen--status-note "Cleared input (Press Ctrl+D twice or /quit to exit)")
                   (setq che-tui-screen--status-note "Press Ctrl+D twice or type /quit to exit che")))
                (:ctrl-d
                 (if (string-empty-p che-tui-screen--input-text)
                     (if (or modal-prompt che-tui-screen--ctrl-d-pending)
                         (setq che-tui-screen--ctrl-d-pending nil
                               submitted :eof)
                       (setq che-tui-screen--ctrl-d-pending t
                             che-tui-screen--status-note "Press Ctrl+D again to quit"))
                   (let ((pos che-tui-screen--input-pos)
                         (txt che-tui-screen--input-text))
                     (when (< pos (length txt))
                       (setq che-tui-screen--input-text
                             (concat (substring txt 0 pos) (substring txt (1+ pos))))))))
                (:newline
                 (che-tui-screen--insert-at-cursor "\n"))
                (`(:paste ,pasted)
                 (let ((clean (replace-regexp-in-string "\r\n?" "\n" (or pasted ""))))
                   (che-tui-screen--insert-at-cursor clean)))
                (`(:text ,str)
                 (che-tui-screen--insert-at-cursor str))
                (:enter
                 ;; If an `@file' mention overlay is open, Enter completes the file mention first
                 (if (and overlay (eq (plist-get overlay :kind) 'mention))
                     (che-tui-screen--apply-overlay-selection overlay)
                   ;; If a `/` slash overlay is open and user pressed Enter on a partial prefix,
                   ;; complete to the selected command if it doesn't match an exact command yet.
                   (progn
                     (when (and overlay (eq (plist-get overlay :kind) 'slash))
                       (let* ((cands (plist-get overlay :candidates))
                              (idx (max 0 (min (1- (length cands)) che-tui-screen--overlay-index)))
                              (chosen (car (nth idx cands)))
                              (trimmed (string-trim che-tui-screen--input-text)))
                         (unless (assoc trimmed che-tui-screen--slash-catalog)
                           (setq che-tui-screen--input-text chosen
                                 che-tui-screen--input-pos (length chosen)))))
                     ;; Trailing `\' continues onto a new line
                     (if (string-suffix-p "\\" che-tui-screen--input-text)
                         (setq che-tui-screen--input-text
                               (concat (substring che-tui-screen--input-text 0
                                                  (1- (length che-tui-screen--input-text)))
                                       "\n")
                               che-tui-screen--input-pos (length che-tui-screen--input-text))
                       (let ((final che-tui-screen--input-text))
                         (when (and record-history
                                    (not (string-empty-p (string-trim final))))
                           (che-tui-screen-unpin-user-message)
                           (unless (equal final (car che-tui-screen--history))
                             (push final che-tui-screen--history)))
                         (setq che-tui-screen--input-text ""
                               che-tui-screen--input-pos 0
                               che-tui-screen--scroll-offset 0
                               submitted final))))))))
            (che-tui-screen-render)))
      (setq che-tui-screen--modal-prompt nil))
    submitted))

(provide 'che-tui-screen)
;;; che-tui-screen.el ends here
