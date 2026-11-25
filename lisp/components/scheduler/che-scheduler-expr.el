;;; che-scheduler-expr.el --- Extended Cron, Calendar Recurrence & Safe DSL -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements 5/6-field extended Cron (`L', `W', `#'), calendar recurrence
;; (`monthly', `bysetpos', `offset_workdays') with roll rules, schedule set
;; algebra (`union', `intersect', `exclude'), and a strict non-`eval' AST
;; sandbox for declarative date formulas and async runtime conditions.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-types)
(require 'che-scheduler-calendar)

(defconst che-scheduler-expr--dow-aliases
  '(("SUN" . 0) ("MON" . 1) ("TUE" . 2) ("WED" . 3)
    ("THU" . 4) ("FRI" . 5) ("SAT" . 6))
  "Three-letter weekday aliases normalized to 0..6.")

(defun che-scheduler-expr--parse-num (tok &optional min-v max-v)
  "Parse integer or weekday alias TOK clamped between MIN-V and MAX-V."
  (let* ((u (upcase (string-trim tok)))
         (hit (assoc u che-scheduler-expr--dow-aliases))
         (n (if hit (cdr hit)
              (unless (string-match-p "\\`[0-9]+\\'" u)
                (error "Invalid cron token: %s" tok))
              (string-to-number u))))
    (when (= n 7) (setq n 0))
    (when (and min-v (< n min-v)) (error "Cron token %s < %d" tok min-v))
    (when (and max-v (> n max-v)) (error "Cron token %s > %d" tok max-v))
    n))

(defun che-scheduler-expr--expand-num-field (field min-v max-v)
  "Expand simple range/step/list cron FIELD over [MIN-V, MAX-V]."
  (let ((vals nil))
    (dolist (part (split-string field "," t))
      (let* ((slash (string-search "/" part))
             (base (if slash (substring part 0 slash) part))
             (step (if slash (max 1 (string-to-number (substring part (1+ slash)))) 1))
             (rng (cond
                   ((string= base "*") (cons min-v max-v))
                   ((string-match "\\`\\([^-]+\\)-\\([^-]+\\)\\'" base)
                    (cons (che-scheduler-expr--parse-num (match-string 1 base) min-v max-v)
                          (che-scheduler-expr--parse-num (match-string 2 base) min-v max-v)))
                   (t
                    (let ((n (che-scheduler-expr--parse-num base min-v max-v)))
                      (cons n n))))))
        (let ((cur (car rng)))
          (while (<= cur (cdr rng))
            (cl-pushnew cur vals)
            (setq cur (+ cur step))))))
    (sort vals #'<)))

(defun che-scheduler-expr--match-dom-p (field y m d cal)
  "Return non-nil if day D of (Y M) satisfies extended DOM cron FIELD."
  (let ((dim (che-scheduler-cal-days-in-month y m)))
    (cl-some
     (lambda (part)
       (let ((u (upcase (string-trim part))))
         (cond
          ((string= u "L") (= d dim))
          ((string-match "\\`\\([0-9]+\\)W\\'" u)
           (let* ((target (min dim (max 1 (string-to-number (match-string 1 u)))))
                  (days (che-scheduler-cal-ymd-to-days y m target))
                  (dow (mod (+ days 4) 7))
                  (nearest
                   (cond
                    ((and (> dow 0) (< dow 6)) target)
                    ((= dow 6) (if (> target 1) (1- target) (+ target 2)))
                    (t (if (< target dim) (1+ target) (- target 2))))))
             (ignore cal)
             (= d nearest)))
          (t
           (memq d (che-scheduler-expr--expand-num-field u 1 31))))))
     (split-string field "," t))))

(defun che-scheduler-expr--match-dow-p (field y m d)
  "Return non-nil if (Y M D) satisfies extended DOW cron FIELD (`5L', `5#3')."
  (let* ((dim (che-scheduler-cal-days-in-month y m))
         (days (che-scheduler-cal-ymd-to-days y m d))
         (dow (mod (+ days 4) 7)))
    (cl-some
     (lambda (part)
       (let ((u (upcase (string-trim part))))
         (cond
          ((string-match "\\`\\([0-7A-Z]+\\)L\\'" u)
           (let ((want (che-scheduler-expr--parse-num (match-string 1 u) 0 7)))
             (and (= dow want)
                  (> (+ d 7) dim))))
          ((string-match "\\`\\([0-7A-Z]+\\)#\\([1-5]\\)\\'" u)
           (let ((want (che-scheduler-expr--parse-num (match-string 1 u) 0 7))
                 (nth-k (string-to-number (match-string 2 u))))
             (and (= dow want)
                  (= (1+ (/ (1- d) 7)) nth-k))))
          (t
           (memq dow (che-scheduler-expr--expand-num-field u 0 7))))))
     (split-string field "," t))))

(defun che-scheduler-expr-parse-cron (expr)
  "Parse 5- or 6-field extended Cron string EXPR into normalized plist."
  (let* ((parts (split-string (string-trim (or expr "")) "[ \t]+" t))
         (n (length parts)))
    (unless (or (= n 5) (= n 6))
      (error "Cron expression must have 5 or 6 fields: %s" expr))
    (let* ((sec-f (if (= n 6) (nth 0 parts) "0"))
           (min-f (if (= n 6) (nth 1 parts) (nth 0 parts)))
           (hr-f  (if (= n 6) (nth 2 parts) (nth 1 parts)))
           (dom-f (if (= n 6) (nth 3 parts) (nth 2 parts)))
           (mon-f (if (= n 6) (nth 4 parts) (nth 3 parts)))
           (dow-f (if (= n 6) (nth 5 parts) (nth 4 parts))))
      (list :seconds (che-scheduler-expr--expand-num-field sec-f 0 59)
            :minutes (che-scheduler-expr--expand-num-field min-f 0 59)
            :hours   (che-scheduler-expr--expand-num-field hr-f 0 23)
            :months  (che-scheduler-expr--expand-num-field mon-f 1 12)
            :dom-raw dom-f
            :dow-raw dow-f
            :sec-step (if (= n 6) 1 60)))))

(defun che-scheduler-expr-cron-matches-p (parsed ts &optional cal)
  "Return non-nil if PARSED cron matches UTC Unix seconds TS under CAL."
  (let* ((p (che-scheduler-cal-ts-to-parts ts))
         (y (plist-get p :year))
         (m (plist-get p :month))
         (d (plist-get p :day))
         (hr (plist-get p :hour))
         (mn (plist-get p :min))
         (sc (plist-get p :sec))
         (dom-raw (plist-get parsed :dom-raw))
         (dow-raw (plist-get parsed :dow-raw))
         (dom-any (string= (string-trim dom-raw) "*"))
         (dow-any (string= (string-trim dow-raw) "*")))
    (and (memq sc (plist-get parsed :seconds))
         (memq mn (plist-get parsed :minutes))
         (memq hr (plist-get parsed :hours))
         (memq m  (plist-get parsed :months))
         (cond
          ((and dom-any dow-any) t)
          (dom-any (che-scheduler-expr--match-dow-p dow-raw y m d))
          (dow-any (che-scheduler-expr--match-dom-p dom-raw y m d cal))
          (t (or (che-scheduler-expr--match-dom-p dom-raw y m d cal)
                 (che-scheduler-expr--match-dow-p dow-raw y m d)))))))

(defun che-scheduler-expr-parse-formula (formula)
  "Parse declarative FORMULA string or list without calling `eval'."
  (cond
   ((listp formula) formula)
   ((stringp formula)
    (let* ((res (read-from-string (string-trim formula)))
           (form (car res))
           (end (cdr res)))
      (when (< end (length (string-trim formula)))
        (error "Unexpected trailing tokens in formula: %s" formula))
      form))
   (t (error "Invalid schedule formula: %S" formula))))

(defun che-scheduler-expr-eval-formula (formula ts cal)
  "Safely evaluate declarative FORMULA AST at UTC TS under CAL (no `eval')."
  (let* ((ast (che-scheduler-expr-parse-formula formula))
         (p (che-scheduler-cal-ts-to-parts ts))
         (ymd (list (plist-get p :year) (plist-get p :month) (plist-get p :day))))
    (cl-labels
        ((eval-node (node)
           (cond
            ((or (numberp node) (memq node '(t nil))) node)
            ((not (consp node))
             (error "Disallowed atom in formula sandbox: %S" node))
            (t
             (let ((op (car node))
                   (args (cdr node)))
               (pcase op
                 ('and (cl-every (lambda (x) (not (null (eval-node x)))) args))
                 ('or  (cl-some (lambda (x) (not (null (eval-node x)))) args))
                 ('not (when (/= (length args) 1) (error "`not' expects 1 arg"))
                       (null (eval-node (car args))))
                 ('=   (apply #'=  (mapcar #'eval-node args)))
                 ('/=  (/= (eval-node (nth 0 args)) (eval-node (nth 1 args))))
                 ('<   (apply #'<  (mapcar #'eval-node args)))
                 ('<=  (apply #'<= (mapcar #'eval-node args)))
                 ('>   (apply #'>  (mapcar #'eval-node args)))
                 ('>=  (apply #'>= (mapcar #'eval-node args)))
                 ('+   (apply #'+  (mapcar #'eval-node args)))
                 ('-   (apply #'-  (mapcar #'eval-node args)))
                 ('*   (apply #'*  (mapcar #'eval-node args)))
                 ('workday? (che-scheduler-cal-workday-p ymd cal))
                 ('holiday? (che-scheduler-cal-holiday-p ymd cal))
                 ('makeup-workday? (che-scheduler-cal-makeup-workday-p ymd cal))
                 ('weekend? (che-scheduler-cal-weekend-p ymd cal))
                 ('day-of-week (plist-get p :dow))
                 ('day-of-month (plist-get p :day))
                 ('month (plist-get p :month))
                 ('year (plist-get p :year))
                 ('hour (plist-get p :hour))
                 ('minute (plist-get p :min))
                 ('workdays-until-month-end
                  (che-scheduler-cal-workdays-until-month-end ymd cal))
                 (_
                  (error "Disallowed expression symbol in sandbox: %s" op))))))))
      (and (eval-node ast) t))))

(defun che-scheduler-expr--parse-at-hms (spec)
  "Parse optional `:at' HH:MM[:SS] string from SPEC into (H M S)."
  (let ((at (or (plist-get spec :at)
                (che-types-alist-get spec 'at)
                "09:00:00")))
    (if (string-match "\\`\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)\\(?::\\([0-9]\\{2\\}\\)\\)?\\'" at)
        (list (string-to-number (match-string 1 at))
              (string-to-number (match-string 2 at))
              (if (match-string 3 at) (string-to-number (match-string 3 at)) 0))
      '(9 0 0))))

(defun che-scheduler-expr--month-target-date (y m spec cal)
  "Compute monthly target (Y M D) for calendar recurrence SPEC under CAL."
  (let* ((freq (or (plist-get spec :freq) (che-types-alist-get spec 'freq) "monthly"))
         (bysetpos (or (plist-get spec :bysetpos) (che-types-alist-get spec 'bysetpos)))
         (day-type (or (plist-get spec :day_type) (che-types-alist-get spec 'day_type) "workday"))
         (offset-wd (or (plist-get spec :offset_workdays)
                        (che-types-alist-get spec 'offset_workdays) 0))
         (roll (or (plist-get spec :roll) (che-types-alist-get spec 'roll) "modified_following"))
         (dim (che-scheduler-cal-days-in-month y m))
         (cands nil))
    (ignore freq)
    (let ((d 1))
      (while (<= d dim)
        (let ((ymd (list y m d)))
          (when (or (equal day-type "day")
                    (che-scheduler-cal-workday-p ymd cal))
            (push ymd cands)))
        (setq d (1+ d))))
    (setq cands (nreverse cands))
    (let* ((picked
            (cond
             ((null cands) nil)
             ((and (integerp bysetpos) (< bysetpos 0))
              (let ((idx (+ (length cands) bysetpos)))
                (when (and (>= idx 0) (< idx (length cands)))
                  (nth idx cands))))
             ((and (integerp bysetpos) (> bysetpos 0))
              (let ((idx (1- bysetpos)))
                (when (< idx (length cands))
                  (nth idx cands))))
             (t (car cands))))
           (shifted
            (if (and picked (/= offset-wd 0))
                (let ((days (che-scheduler-cal-ymd-to-days
                             (nth 0 picked) (nth 1 picked) (nth 2 picked)))
                      (step (if (> offset-wd 0) 1 -1))
                      (rem (abs offset-wd)))
                  (while (> rem 0)
                    (setq days (+ days step))
                    (when (che-scheduler-cal-workday-p
                           (che-scheduler-cal-days-to-ymd days) cal)
                      (setq rem (1- rem))))
                  (che-scheduler-cal-days-to-ymd days))
              picked)))
      (and shifted (che-scheduler-cal-roll shifted cal roll)))))

(defun che-scheduler-expr-next-slots (spec from-ts count cal)
  "Compute up to COUNT deterministic UTC firing timestamps >= FROM-TS for SPEC."
  (let* ((mode (let ((m (or (plist-get spec :mode)
                            (che-types-alist-get spec 'mode)
                            "cron")))
                 (if (symbolp m) (symbol-name m) (format "%s" m))))
         (limit (max 1 (or count 5)))
         (out nil))
    (pcase mode
      ("union"
       (let ((subs (or (plist-get spec :specs) (che-types-alist-get spec 'specs)))
             (all nil))
         (dolist (s subs)
           (dolist (slot (che-scheduler-expr-next-slots s from-ts (* limit 2) cal))
             (cl-pushnew slot all)))
         (setq all (sort all #'<))
         (while (and all (< (length out) limit))
           (push (pop all) out))
         (nreverse out)))
      ("intersect"
       (let* ((subs (or (plist-get spec :specs) (che-types-alist-get spec 'specs)))
              (base (and subs (che-scheduler-expr-next-slots (car subs) from-ts (* limit 4) cal)))
              (rest-sets (mapcar (lambda (s) (che-scheduler-expr-next-slots s from-ts (* limit 4) cal))
                                 (cdr subs))))
         (dolist (slot base)
           (when (and (< (length out) limit)
                      (cl-every (lambda (rs) (memq slot rs)) rest-sets))
             (push slot out)))
         (nreverse out)))
      ("exclude"
       (let* ((base-s (or (plist-get spec :base) (che-types-alist-get spec 'base)))
              (sub-s (or (plist-get spec :exclude) (che-types-alist-get spec 'exclude)))
              (base (and base-s (che-scheduler-expr-next-slots base-s from-ts (* limit 4) cal)))
              (ex (and sub-s (che-scheduler-expr-next-slots sub-s from-ts (* limit 4) cal))))
         (dolist (slot base)
           (when (and (< (length out) limit) (not (memq slot ex)))
             (push slot out)))
         (nreverse out)))
      ("once"
       (let ((at (che-scheduler-cal-parse-date
                  (or (plist-get spec :at) (che-types-alist-get spec 'at) from-ts))))
         (when (and at (>= at from-ts)) (list at))))
      ("interval"
       (let ((iv (max 1 (or (plist-get spec :interval_sec)
                            (che-types-alist-get spec 'interval_sec) 60)))
             (cur from-ts))
         (dotimes (_ limit)
           (push cur out)
           (setq cur (+ cur iv)))
         (nreverse out)))
      ("calendar"
       (let* ((hms (che-scheduler-expr--parse-at-hms spec))
              (p (che-scheduler-cal-ts-to-parts from-ts))
              (y (plist-get p :year))
              (m (plist-get p :month))
              (checked 0))
         (while (and (< (length out) limit) (< checked 120))
           (when-let* ((ymd (che-scheduler-expr--month-target-date y m spec cal)))
             (let ((ts (che-scheduler-cal-parts-to-ts
                        (nth 0 ymd) (nth 1 ymd) (nth 2 ymd)
                        (nth 0 hms) (nth 1 hms) (nth 2 hms))))
               (when (>= ts from-ts)
                 (push ts out))))
           (if (= m 12) (setq m 1 y (1+ y)) (setq m (1+ m)))
           (setq checked (1+ checked)))
         (nreverse out)))
      ("formula"
       (let* ((formula (or (plist-get spec :formula) (che-types-alist-get spec 'formula)))
              (hms (che-scheduler-expr--parse-at-hms spec))
              (p0 (che-scheduler-cal-ts-to-parts from-ts))
              (day-i (che-scheduler-cal-ymd-to-days
                      (plist-get p0 :year) (plist-get p0 :month) (plist-get p0 :day)))
              (checked 0))
         ;; Validate formula syntax immediately so bad/injection formulas fail fast
         (che-scheduler-expr-eval-formula formula from-ts cal)
         (while (and (< (length out) limit) (< checked 730))
           (let* ((ymd (che-scheduler-cal-days-to-ymd day-i))
                  (ts (che-scheduler-cal-parts-to-ts
                       (nth 0 ymd) (nth 1 ymd) (nth 2 ymd)
                       (nth 0 hms) (nth 1 hms) (nth 2 hms))))
             (when (and (>= ts from-ts)
                        (che-scheduler-expr-eval-formula formula ts cal))
               (push ts out)))
           (setq day-i (1+ day-i) checked (1+ checked)))
         (nreverse out)))
      ("cron"
       (let* ((expr (or (plist-get spec :cron) (che-types-alist-get spec 'cron) "* * * * *"))
              (parsed (che-scheduler-expr-parse-cron expr))
              (step (plist-get parsed :sec-step))
              (cur (* (/ (+ from-ts (1- step)) step) step))
              (checked 0)
              (max-steps (if (= step 1) 120000 525600)))
         (while (and (< (length out) limit) (< checked max-steps))
           (when (che-scheduler-expr-cron-matches-p parsed cur cal)
             (push cur out))
           (setq cur (+ cur step) checked (1+ checked)))
         (nreverse out)))
      (_ nil))))

(defun che-scheduler-expr-eval-condition (cond-spec &optional cwd done-fn)
  "Asynchronously evaluate runtime condition COND-SPEC against CWD via DONE-FN."
  (let* ((kind (let ((k (or (plist-get cond-spec :kind) (che-types-alist-get cond-spec 'kind) "")))
                 (if (symbolp k) (symbol-name k) k)))
         (arg (or (plist-get cond-spec :arg) (che-types-alist-get cond-spec 'arg))))
    (pcase kind
      ("file-exists?"
       (let ((ok (and (stringp arg) (file-exists-p (expand-file-name arg (or cwd default-directory))))))
         (when done-fn (funcall done-fn ok))
         ok))
      ("env-set?"
       (let* ((v (and (stringp arg) (getenv arg)))
              (ok (and (stringp v) (not (string-empty-p v)))))
         (when done-fn (funcall done-fn ok))
         ok))
      ("git-dirty?"
       (let ((out nil))
         (che-host-spawn
          (list :argv '("git" "status" "--porcelain")
                :cwd (or cwd default-directory))
          (lambda (c) (push c out))
          #'ignore
          (lambda (code _sig)
            (let ((dirty (and (= (or code 1) 0)
                              (not (string-empty-p
                                    (string-trim (mapconcat #'identity (nreverse out) "")))))))
              (when done-fn (funcall done-fn dirty)))))
         nil))
      (_
       (error "Disallowed runtime condition in sandbox: %s" kind)))))

(provide 'che-scheduler-expr)
;;; che-scheduler-expr.el ends here
