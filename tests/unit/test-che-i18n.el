;;; test-che-i18n.el --- Language of what the user reads -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Two things are worth testing here and they are different.
;;
;; One is the mechanism: resolution, fallback, formatting.  A missing key
;; must degrade to readable English rather than to blank, because a
;; half-finished catalog is the normal state of a catalog.
;;
;; The other is that a translation stays in step with what it translates.
;; The help text names keys and slash commands, and a translation that
;; drops one describes a program that does not exist.  That is checked
;; against the English text rather than against a list, so the check
;; cannot go stale.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-i18n)
(require 'che)
(require 'che-code)

;; ------------------------------------------------------------------
;; Resolution
;; ------------------------------------------------------------------

(ert-deftest che-i18n-an-explicit-language-wins ()
  "Setting the language means it, whatever the machine says."
  (let ((che-language 'zh-CN))
    (should (eq (che-i18n-language) 'zh-CN)))
  (let ((che-language 'en))
    (should (eq (che-i18n-language) 'en))))

(ert-deftest che-i18n-an-explicit-language-is-alias-normalized ()
  "A user who writes 'zh-cn or \"zh_CN\" means the zh-CN catalog.
The catalogs are keyed zh-CN; the setting is not the place to learn that
casing."
  (let ((che-language 'zh-cn))
    (should (eq (che-i18n-language) 'zh-CN)))
  (let ((che-language "zh_CN.UTF-8"))
    (should (eq (che-i18n-language) 'zh-CN))))

(ert-deftest che-i18n-auto-reads-the-environment ()
  "`auto' takes what the user already set for everything else."
  (let ((che-language 'auto)
        (current-language-environment "Chinese-GB18030"))
    (should (eq (che-i18n-language) 'zh-CN)))
  (let ((che-language 'auto)
        (current-language-environment "English"))
    (should (eq (che-i18n-language) 'en))))

(ert-deftest che-i18n-auto-falls-back-to-the-locale-variables ()
  "Not every Emacs has a language environment set."
  (let ((che-language 'auto)
        (current-language-environment nil)
        (process-environment (cons "LANG=zh_CN.UTF-8" process-environment)))
    (should (eq (che-i18n-language) 'zh-CN))))

(ert-deftest che-i18n-an-unknown-locale-is-english ()
  "A language with no catalog reads as English, not as nothing.

The locale is pinned rather than inherited: `LANG=zh_CN.UTF-8' on the
machine would otherwise decide this test's result."
  (let ((che-language 'auto)
        (current-language-environment "Klingon")
        (process-environment
         (cons "LANG=Klingon.UTF-8"
               (cl-remove-if
                (lambda (entry)
                  (string-match-p "\\`LC_\\(ALL\\|MESSAGES\\)=" entry))
                process-environment))))
    (should (eq (che-i18n-language) 'en))))

;; ------------------------------------------------------------------
;; Lookup and fallback
;; ------------------------------------------------------------------

(ert-deftest che-i18n-a-missing-key-reads-as-english ()
  "A half-finished catalog is the normal state of a catalog."
  (let ((che-language 'zh-CN))
    (should (equal (che-i18n 'no-such-key-anywhere "the English text")
                   "the English text"))))

(ert-deftest che-i18n-a-translated-key-reads-as-the-translation ()
  (let ((che-language 'zh-CN))
    (should-not (equal (che-i18n 'help-text che-commands-help)
                       che-commands-help))))

(ert-deftest che-i18n-formats-its-arguments ()
  "A catalog entry is a format string, in whichever language."
  (let ((che-language 'en))
    (should (equal (che-i18n 'no-such-key "ran /%s twice" "cmd")
                   "ran /cmd twice")))
  (let ((che-language 'zh-CN))
    (should (string-match-p "cmd" (che-i18n 'auto-claimed "fallback %s" "cmd")))))

(ert-deftest che-i18n-register-adds-and-replaces ()
  "A catalog is assembled by the modules that own the strings."
  (let ((che-i18n-catalogs (copy-tree che-i18n-catalogs)))
    (che-i18n-register 'zh-CN '((probe-key . "first")))
    (should (equal (che-i18n-lookup 'probe-key 'zh-CN) "first"))
    (che-i18n-register 'zh-CN '((probe-key . "second")))
    (should (equal (che-i18n-lookup 'probe-key 'zh-CN) "second"))))

(ert-deftest che-i18n-register-can-open-a-new-language ()
  (let ((che-i18n-catalogs (copy-tree che-i18n-catalogs)))
    (che-i18n-register 'ja '((probe-key . "テスト")))
    (should (equal (che-i18n-lookup 'probe-key 'ja) "テスト"))))

;; ------------------------------------------------------------------
;; Coverage is a number, not a feeling
;; ------------------------------------------------------------------

(ert-deftest che-i18n-coverage-counts-what-is-missing ()
  (let ((che-i18n-catalogs '((en . nil) (zh-CN . ((a . "1") (b . "2"))))))
    (should (= (che-i18n-coverage 'zh-CN) 1.0))
    (should (equal (che-i18n-missing-keys 'zh-CN) nil)))
  (let ((che-i18n-catalogs '((en . ((a . "1") (b . "2") (c . "3")))
                              (zh-CN . ((a . "one"))))))
    (should (equal (che-i18n-missing-keys 'zh-CN) '(b c)))
    (should (< (che-i18n-coverage 'zh-CN) 0.5))))

(ert-deftest che-i18n-english-is-complete-by-definition ()
  "Its text lives at the call sites, so an empty catalog is not a gap.

Reporting English as 0% translated would be reporting that nothing reads
as English, which is backwards."
  (should (= (che-i18n-coverage 'en) 1.0)))

(ert-deftest che-i18n-the-shipped-chinese-catalog-is-complete ()
  "Every key some catalog defines has a Chinese entry.

This is the one shipped translation, so a key added without translating
it should fail here rather than surface as English in a Chinese session."
  (should-not (che-i18n-missing-keys 'zh-CN)))

(ert-deftest che-i18n-the-literal-escape-is-not-doubled ()
  "The help shows what you type, and `\\\\<text>' is not what you type."
  (let ((translated (che-i18n-lookup 'help-text 'zh-CN)))
    (should (string-match-p "\\\\<" translated))
    (should-not (string-match-p "\\\\\\\\<" translated))))

;; ------------------------------------------------------------------
;; A translation has to describe the program that exists
;; ------------------------------------------------------------------

(defun che-i18n-test--keys-in (text)
  "Return the key sequences TEXT names, using the help extraction rules."
  (let ((che-commands-help text))
    (sort (che-test--help-keys) #'string<)))

(defun che-i18n-test--slash-names-in (text)
  "Return the slash command names TEXT names."
  (let ((che-commands-help text))
    (sort (che-test--help-slash-names) #'string<)))

(ert-deftest che-i18n-the-translated-help-names-the-same-keys ()
  "A translation that drops a key documents a program that is not this one.

Checked against the English text rather than a hand-kept list, so the
check cannot go stale as the help changes."
  (let ((translated (che-i18n-lookup 'help-text 'zh-CN)))
    (should translated)
    (should (equal (che-i18n-test--keys-in translated)
                   (che-i18n-test--keys-in che-commands-help)))))

(ert-deftest che-i18n-the-translated-help-names-the-same-commands ()
  "Command names are what you type, so they stay in ASCII and stay whole."
  (let ((translated (che-i18n-lookup 'help-text 'zh-CN)))
    (should translated)
    (should (equal (che-i18n-test--slash-names-in translated)
                   (che-i18n-test--slash-names-in che-commands-help)))))

(ert-deftest che-i18n-the-translated-help-is-actually-translated ()
  "A copy of the English text would pass every check above."
  (let ((translated (che-i18n-lookup 'help-text 'zh-CN)))
    (should (string-match-p "[一-龥]" translated))
    ;; And it is not a token gesture: the prose is translated too, not
    ;; just a heading over English text.
    (should-not (string-match-p "In the chat buffer, type a message" translated))
    (should-not (string-match-p "Plain input runs through one command" translated))))

;; ------------------------------------------------------------------
;; Command names
;; ------------------------------------------------------------------

(ert-deftest che-i18n-a-translated-command-name-reaches-the-handler ()
  "`/自动' and `/auto' are one command, so it is declared once."
  (should (equal (che-i18n-resolve-alias "自动") "auto"))
  (should (eq (che-ui--command-handler "自动")
              (che-ui--command-handler "auto")))
  (should (eq (che-ui--command-handler "发送")
              (che-ui--command-handler "send")))
  ;; Including the properties, which is the reason for resolving rather
  ;; than for a second table.
  (should (che-ui--command-repeatable-p "命令"))
  (should (eq (che-ui--command-default-effect "快问") 'reset)))

(ert-deftest che-i18n-a-translated-name-parses-and-dispatches ()
  "The whole path, not just the lookup: parse, resolve, run."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Alias" 'kimi))
          (shell-calls nil))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (cl-letf (((symbol-function 'che-ui--handle-shell-command)
                  (lambda (command) (push command shell-calls))))
         (che-ui--dispatch-command (che-command-parse "/命令 ls"))
         (should (equal shell-calls '("ls")))
         ;; And it claimed plain input under its canonical name, so the
         ;; state does not depend on which spelling was typed.
         (should (equal (che-ui-default-command) "cmd")))))))

(ert-deftest che-i18n-an-alias-is-accepted-whatever-the-language ()
  "Refusing a name the user knows, to be consistent about locale, is
pedantry with no upside."
  (let ((che-language 'en))
    (should (eq (che-ui--command-handler "自动")
                (che-ui--command-handler "auto")))))

(ert-deftest che-i18n-no-alias-shadows-a-command ()
  "An alias that collided with a real name would silently redirect it."
  (dolist (catalog che-i18n-aliases)
    (dolist (alias (cdr catalog))
      (should-not (seq-find (lambda (entry)
                              (equal (plist-get entry :name) (car alias)))
                            che-ui--command-table))
      ;; And it has to point at something that exists.
      (should (seq-find (lambda (entry)
                          (equal (plist-get entry :name) (cdr alias)))
                        che-ui--command-table)))))

(ert-deftest che-i18n-an-alias-name-has-no-whitespace ()
  "A name is read up to the first space, so one with a space in it could
never be typed."
  (dolist (catalog che-i18n-aliases)
    (dolist (alias (cdr catalog))
      (should-not (string-match-p "[ \t\u3000]" (car alias))))))

(ert-deftest che-i18n-completion-offers-the-language-in-use ()
  "The translation is a convenience; the canonical name is the name.

Offering only the translation made completion useless to a reader who types the
name the command is registered under -- the list was Chinese and the prefix was
not, so `/cm' found nothing and TAB offered nothing.  Every language's aliases at
once would still be noise, so what is offered is the canonical name plus the
current language's translation of it, and no other language's translation."
  (let ((che-language 'zh-CN))
    (let ((offered (che-ui--command-completion-table)))
      (should (member "自动" offered))
      (should (member "auto" offered))))
  (let ((che-language 'en))
    (let ((offered (che-ui--command-completion-table)))
      (should (member "auto" offered))
      (should-not (member "自动" offered)))))

(ert-deftest che-i18n-the-shipped-aliases-cover-every-command ()
  "A half-translated command list is worse than an English one: the
reader cannot tell which names have a translation and which do not."
  (let (untranslated)
    (dolist (entry che-ui--command-table)
      (let ((name (plist-get entry :name)))
        (unless (che-i18n-localized-name name 'zh-CN)
          (push name untranslated))))
    (should-not untranslated)))

(ert-deftest che-i18n-the-first-alias-declared-is-the-one-offered ()
  "Where a command has two names, which one is shown is not arbitrary.

Built with `push', the list handed back whichever synonym happened to be
declared last -- which is how `提问' came to be offered for /send in place
of `发送'."
  (should (equal (che-i18n-localized-name "send" 'zh-CN) "发送"))
  (let ((che-i18n-aliases (copy-tree che-i18n-aliases)))
    (che-i18n-register-aliases 'probe-lang '(("first" . "send")
                                              ("second" . "send")))
    (should (equal (che-i18n-localized-name "send" 'probe-lang) "first"))
    ;; Re-registering replaces in place rather than shuffling the order.
    (che-i18n-register-aliases 'probe-lang '(("first" . "send")))
    (should (equal (che-i18n-localized-name "send" 'probe-lang) "first"))))

(ert-deftest che-i18n-english-aliases-are-spellings-not-translations ()
  "`?' is another way to write `/quick', so completion still offers
`quick': the canonical name is the one the rest of the surface uses."
  (should (equal (che-i18n-resolve-alias "?") "quick"))
  (should-not (che-i18n-localized-name "quick" 'en))
  (let ((che-language 'en))
    (should (equal (che-ui--display-command-name "quick") "quick"))))

;; ------------------------------------------------------------------
;; What the model is told
;; ------------------------------------------------------------------

(ert-deftest che-reply-language-follows-the-interface-by-default ()
  (let ((che-reply-language 'follow)
        (che-language 'zh-CN))
    (should (equal (che-reply-language-name) "Simplified Chinese")))
  (let ((che-reply-language 'follow)
        (che-language 'en))
    (should (equal (che-reply-language-name) "English"))))

(ert-deftest che-reply-language-can-be-pinned-or-silenced ()
  "A language with no catalog can still be asked for; nil says nothing."
  (let ((che-reply-language 'en)
        (che-language 'zh-CN))
    (should (equal (che-reply-language-name) "English")))
  (let ((che-reply-language "Japanese"))
    (should (equal (che-reply-language-name) "Japanese")))
  (let ((che-reply-language nil))
    (should-not (che-reply-language-name))))

(ert-deftest che-reply-language-reaches-the-system-prompt ()
  "Stated to the model rather than inferred from how the user phrased it."
  (let ((che-reply-language 'zh-CN))
    (let ((prompt (che-tool-caller-build-system-prompt "Base.")))
      (should (string-match-p "Simplified Chinese" prompt))
      ;; And it says not to translate the things that have to stay
      ;; searchable, which is the failure mode of asking for a language.
      (should (string-match-p "file paths" prompt))))
  (let* ((che-reply-language 'en)
         (language-note (che-tool-caller--reply-language-note)))
    (should (stringp language-note))
    (should (string-match-p
             (regexp-quote language-note)
             (che-tool-caller-build-system-prompt "Base.")))
    (let ((che-reply-language nil))
      (should-not (che-tool-caller--reply-language-note))
      ;; Other instructions can contain "Answer in" without naming a language.
      (should-not (string-match-p
                   (regexp-quote language-note)
                   (che-tool-caller-build-system-prompt "Base."))))))

(ert-deftest che-prompt-language-is-a-separate-switch ()
  "What the user reads is cosmetic.  What the model reads is not."
  (let ((che-language 'zh-CN)
        (che-prompt-language 'follow))
    (should (eq (che-prompt-language-resolved) 'zh-CN)))
  (let ((che-language 'zh-CN)
        (che-prompt-language 'en))
    (should (eq (che-prompt-language-resolved) 'en))
    ;; Pinned to English, a Chinese interface still sends English
    ;; instructions -- which is the point of having the switch.
    (should (equal (che-i18n-prompt 'assistant-persona "You are helpful.")
                   "You are helpful."))))

(ert-deftest che-prompt-language-falls-back-per-key ()
  "A catalog that translates half the prompts leaves the other half in
English rather than dropping back wholesale."
  (let ((che-prompt-language 'zh-CN))
    (should (string-match-p "[一-龥]"
                            (che-i18n-prompt 'assistant-persona "You are helpful.")))
    (should (equal (che-i18n-prompt 'no-such-prompt-key "untranslated")
                   "untranslated"))))

(ert-deftest che-prompt-language-leaves-the-contracts-alone ()
  "Tool names and MDP keys are matched literally by a parser.

A translated prompt that renamed them would break tool calling, which is
why only prose is in the prompt catalog."
  (let ((che-language 'zh-CN)
        (che-prompt-language 'zh-CN))
    (let ((prompt (che-tool-caller-build-system-prompt "Base.")))
      (should (string-match-p "tool_call" prompt))
      (should (string-match-p "apply_patch" prompt))
      (should (string-match-p "\\*\\*\\* Begin Patch" prompt)))))

(ert-deftest che-prompt-a-customized-prompt-wins-over-its-translation ()
  "A value the user set is not a default to be localized away."
  (let ((che-prompt-language 'zh-CN)
        (che-code-system-prompt "Only do what I said."))
    (should (equal (che-code--persona-prompt) "Only do what I said."))))

(ert-deftest che-prompt-highest-priority-rules-follow-the-language ()
  "The interaction rules are pure prose, so they ship translated.
Unlike the technical rule lists, nothing in them is matched literally
by a parser."
  (let ((che-prompt-language 'zh-CN))
    (let ((prompt (che-code--compose-system-prompt)))
      (should (string-match-p "最高优先级任务规则：" prompt))
      Prioritize clear, accurate, verifiable task execution.
  (let ((che-prompt-language 'en))
    (should (string-prefix-p "Highest-priority task rules:\n- Indulging"
                             (che-code--compose-system-prompt)))))

(ert-deftest che-prompt-matches-a-single-value-request-in-each-language ()
  "Every shipped prompt tells the model not to inflate a narrow answer."
  (let ((che-prompt-language 'zh-CN))
    (let ((prompt (che-code--compose-system-prompt)))
      (should (string-match-p "只询问一个路径、数值、状态或事实" prompt))
      (should (string-match-p "不得扩展成报告" prompt))))
  (let ((che-prompt-language 'en))
    (let ((prompt (che-code--compose-system-prompt)))
      (should (string-match-p "asks for one path, value, status, or fact" prompt))
      (should (string-match-p "do not expand it into a report" prompt)))))

(ert-deftest che-prompt-customized-rules-win-over-their-translation ()
  "A rule list the user set is not a default to be localized away."
  (let ((che-prompt-language 'zh-CN)
        (che-code-highest-priority-rules '("My own rule.")))
    (should (string-prefix-p "Highest-priority task rules:\n- My own rule."
                             (che-code--compose-system-prompt)))))

(ert-deftest che-help-text-follows-the-language ()
  "The surface shows the catalog entry, not the English constant."
  (let ((che-language 'zh-CN))
    (should (equal (che-help-text) (che-i18n-lookup 'help-text 'zh-CN))))
  (let ((che-language 'en))
    (should (equal (che-help-text) che-commands-help))))

(provide 'test-che-i18n)
;;; test-che-i18n.el ends here
