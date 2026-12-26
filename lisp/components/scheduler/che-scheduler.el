;;; che-scheduler.el --- 6-mode persistent calendar/DSL scheduler core -*- lexical-binding: t; -*-

;;; Commentary:
;; Public facade for profile-scoped durable job scheduling:
;;   - 6 modes: `once', `interval', `cron', `calendar', `formula', `condition'
;;   - `expires_at', `max_runs', `jitter_sec', `overlap_policy' (`allow'|`skip'|`coalesce_one')
;;   - Idempotent `last_fired_slot' dedup across daemon restarts via `bot/jobs.jsonl'
;;   - Deterministic `preview', Fiber-owned timers, and `schedule.*' self-actions.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-kernel)
(require 'che-self-model)
(require 'che-telemetry)
(require 'che-scheduler-calendar)
(require 'che-scheduler-expr)

(defvar che-scheduler--active-timers nil
  "Track active scheduler timers across profiles for leak auditing.")

(defun che-scheduler--jobs-path (profile &optional root)
  "Return path to `bot/jobs.jsonl' for PROFILE under ROOT."
  (expand-file-name "jobs.jsonl"
                    (che-config-profile-subdir profile "bot" root)))

(defun che-scheduler--normalize-job (spec)
  "Normalize job alist/plist SPEC into mutable JSON-friendly alist."
  (let* ((get (lambda (k &optional def)
                (or (plist-get spec k)
                    (che-types-alist-get spec (intern (substring (symbol-name k) 1)))
                    def)))
         (id (or (funcall get :id) (che-host-uuid "job")))
         (name (or (funcall get :name) id))
         (mode (let ((m (funcall get :mode "cron")))
                 (if (symbolp m) (symbol-name m) m)))
         (expr (funcall get :spec))
         (cal-name (or (funcall get :calendar) "default"))
         (overlap (or (funcall get :overlap_policy) "allow"))
         (jitter (or (funcall get :jitter_sec) 0))
         (max-runs (funcall get :max_runs))
         (expires (funcall get :expires_at))
         (prompt (or (funcall get :prompt) ""))
         (paused (funcall get :paused nil)))
    `((id . ,id)
      (name . ,name)
      (mode . ,mode)
      (spec . ,(or expr
                   (delq nil
                         (list (cons 'mode mode)
                               (when (funcall get :cron) (cons 'cron (funcall get :cron)))
                               (when (funcall get :formula) (cons 'formula (funcall get :formula)))
                               (when (funcall get :at) (cons 'at (funcall get :at)))
                               (when (funcall get :interval_sec) (cons 'interval_sec (funcall get :interval_sec)))
                               (when (funcall get :bysetpos) (cons 'bysetpos (funcall get :bysetpos)))
                               (when (funcall get :roll) (cons 'roll (funcall get :roll)))))))
      (calendar . ,cal-name)
      (overlap_policy . ,overlap)
      (jitter_sec . ,jitter)
      (max_runs . ,(or max-runs :null))
      (runs_count . ,(or (funcall get :runs_count) 0))
      (last_fired_slot . ,(or (funcall get :last_fired_slot) :null))
      (expires_at . ,(or expires :null))
      (paused . ,(if (and paused (not (eq paused :false))) t :false))
      (prompt . ,prompt))))

(defun che-scheduler-list (profile &optional root)
  "Load latest materialized job records for PROFILE from `bot/jobs.jsonl'."
  (let ((path (che-scheduler--jobs-path profile root))
        (by-id (make-hash-table :test 'equal))
        (order nil))
    (when (file-regular-p path)
      (dolist (ln (split-string (che-host-read-file path) "\n" t))
        (let ((trimmed (string-trim ln)))
          (unless (string-empty-p trimmed)
            (when-let* ((ev (ignore-errors (che-host-json-decode trimmed))))
              (let ((op (che-types-alist-get ev 'op))
                    (id (che-types-alist-get ev 'id)))
                (cond
                 ((equal op "upsert")
                  (let ((job (che-types-alist-get ev 'job)))
                    (unless (gethash id by-id) (push id order))
                    (puthash id job by-id)))
                 ((equal op "remove")
                  (setq order (delete id order))
                  (remhash id by-id)))))))))
    (let ((out nil))
      (dolist (id (nreverse order))
        (when-let* ((j (gethash id by-id)))
          (push j out)))
      (nreverse out))))

(defun che-scheduler--append-event (profile row &optional root)
  "Append JSONL schedule state event ROW into `bot/jobs.jsonl'."
  (che-config-ensure-profile profile root)
  (che-host-append-line (che-scheduler--jobs-path profile root)
                        (che-host-json-encode row)))

(defun che-scheduler-add (profile spec &optional root)
  "Validate, persist, and return scheduled job SPEC for PROFILE."
  (let* ((job (che-scheduler--normalize-job spec))
         (id (che-types-alist-get job 'id))
         (mode (che-types-alist-get job 'mode))
         (cal (che-scheduler-cal-load profile (che-types-alist-get job 'calendar) root)))
    ;; Validate formula / cron expressions eagerly before persisting
    (when (equal mode "formula")
      (che-scheduler-expr-eval-formula
       (che-types-alist-get (che-types-alist-get job 'spec) 'formula) 0 cal))
    (when (equal mode "cron")
      (che-scheduler-expr-parse-cron
       (or (che-types-alist-get (che-types-alist-get job 'spec) 'cron) "* * * * *")))
    (che-scheduler--append-event profile `((op . "upsert") (id . ,id) (job . ,job)) root)
    job))

(defun che-scheduler-remove (profile job-id &optional root)
  "Remove scheduled job JOB-ID from PROFILE."
  (che-scheduler--append-event profile `((op . "remove") (id . ,job-id)) root)
  (list (cons 'removed t) (cons 'id job-id)))

(defun che-scheduler-set-paused (profile job-id paused &optional root)
  "Pause or resume JOB-ID in PROFILE."
  (let ((job (cl-find-if (lambda (j) (equal (che-types-alist-get j 'id) job-id))
                         (che-scheduler-list profile root))))
    (unless job (error "Schedule job not found: %s" job-id))
    (let ((updated (cons (cons 'paused (if paused t :false))
                         (assq-delete-all 'paused (copy-alist job)))))
      (che-scheduler--append-event profile `((op . "upsert") (id . ,job-id) (job . ,updated)) root)
      updated)))

(defun che-scheduler-preview (profile job-or-spec &optional from-ts count root cal-override)
  "Compute deterministic next COUNT firing slots for JOB-OR-SPEC from FROM-TS."
  (let* ((job (if (che-types-alist-get job-or-spec 'spec)
                  job-or-spec
                (che-scheduler--normalize-job job-or-spec)))
         (spec (or (che-types-alist-get job 'spec) job-or-spec))
         (cal (or cal-override
                  (che-scheduler-cal-load profile (che-types-alist-get job 'calendar) root)))
         (t0 (or (che-scheduler-cal-parse-date from-ts) (floor (float-time))))
         (slots (che-scheduler-expr-next-slots spec t0 (or count 5) cal))
         (exp-at (let ((ea (che-types-alist-get job 'expires_at)))
                   (and ea (not (eq ea :null)) (che-scheduler-cal-parse-date ea))))
         (max-r (let ((mr (che-types-alist-get job 'max_runs)))
                  (and (integerp mr) mr)))
         (rcnt (or (che-types-alist-get job 'runs_count) 0))
         (filtered nil))
    (dolist (s slots)
      (when (and (or (null exp-at) (<= s exp-at))
                 (or (null max-r) (< (+ rcnt (length filtered)) max-r)))
        (push s filtered)))
    (mapcar (lambda (s)
              `((epoch_sec . ,s)
                (iso . ,(che-scheduler-cal-iso8601 s))))
            (nreverse filtered))))

(defun che-scheduler-tick (profile now-ts on-fire &optional root cal-override running)
  "Fire due slots in PROFILE.  RUNNING is owned by the scheduler instance.
ON-FIRE may return a run handle with :status and :abort callbacks."
  (let* ((ts (or (che-scheduler-cal-parse-date now-ts) (floor (float-time))))
         (jobs (che-scheduler-list profile root))
         (fired nil)
         (running-map (or running (make-hash-table :test 'equal))))
    (maphash
     (lambda (key state)
       (let ((status (plist-get state :status)))
         (when (and status (memq (funcall status) '(done failed cancelled aborted error max-steps)))
           (if (and (plist-get state :pending)
                    (cl-find key jobs :test #'equal :key (lambda (j) (che-types-alist-get j 'id))))
               (puthash key (list :pending (plist-get state :pending)) running-map)
             (remhash key running-map)))))
     running-map)
    (dolist (job jobs)
      (let* ((id (che-types-alist-get job 'id))
             (paused (eq (che-types-alist-get job 'paused) t))
             (rcnt (or (che-types-alist-get job 'runs_count) 0))
             (max-r (let ((mr (che-types-alist-get job 'max_runs)))
                      (and (integerp mr) mr)))
             (exp-at (let ((ea (che-types-alist-get job 'expires_at)))
                       (and ea (not (eq ea :null)) (che-scheduler-cal-parse-date ea))))
             (last-slot (che-types-alist-get job 'last_fired_slot))
             (overlap (or (che-types-alist-get job 'overlap_policy) "allow"))
             (cal (or cal-override
                      (che-scheduler-cal-load profile (che-types-alist-get job 'calendar) root)))
             (spec (che-types-alist-get job 'spec))
             (jitter (or (che-types-alist-get job 'jitter_sec) 0))
             (mode (che-types-alist-get job 'mode)))
        (when (and (not paused)
                   (or (null max-r) (< rcnt max-r))
                   (or (null exp-at) (<= ts exp-at)))
          (let* ((due-slot
                  (cond
                   ((equal mode "interval")
                    (let* ((iv (max 1 (or (che-types-alist-get spec 'interval_sec) 60)))
                           (base-slot (* (/ ts iv) iv))
                           (id-str (or id ""))
                           (id-hash 0))
                      (dotimes (idx (length id-str))
                        (setq id-hash (logand (+ (* id-hash 31) (aref id-str idx)) #xfffffff)))
                      (let ((slot-ts (+ base-slot (if (> jitter 0) (% id-hash (1+ jitter)) 0))))
                        (when (<= slot-ts ts) base-slot))))
                   (t
                    (let ((next (car (che-scheduler-expr-next-slots spec ts 1 cal))))
                      (when (and next (= next ts)) next))))))
            (let* ((state (gethash id running-map))
                   (pending (plist-get state :pending))
                   (slot (if (and pending (or (not due-slot) (> pending due-slot)))
                             pending due-slot)))
              (when (and slot (or (not (integerp last-slot)) (> slot last-slot)))
                (cond
                 ((and (plist-get state :status) (equal overlap "coalesce_one"))
                  (plist-put state :pending slot))
                 (t
                  (let* ((skip (and (plist-get state :status)
                                    (member overlap '("skip" "skip_if_running"))))
                         (updated (copy-alist job)))
                    (setf (alist-get 'last_fired_slot updated) slot)
                    (unless skip (setf (alist-get 'runs_count updated) (1+ rcnt)))
                    (che-scheduler--append-event
                     profile `((op . "upsert") (id . ,id) (job . ,updated)) root)
                    (unless skip
                      (remhash id running-map)
                      (let ((h (and on-fire (funcall on-fire job slot))))
                        (when (and (not (equal overlap "allow"))
                                   (listp h) (functionp (plist-get h :status)))
                          (puthash id (list :status (plist-get h :status)
                                            :abort (plist-get h :abort) :pending nil)
                                   running-map)))
                      (push (list :id id :slot slot) fired)))))))))))
    (nreverse fired)))

(defun che-scheduler-start-timer (fiber interval-sec fn)
  "Register a Fiber-managed periodic timer tracked for zero-leak cleanup."
  (let ((tmr (che-host-timer-repeat interval-sec fn)))
    (push tmr che-scheduler--active-timers)
    (when fiber
      (che-kernel-effect
       fiber "scheduler-timer"
       (lambda ()
         (che-host-timer-cancel tmr)
         (setq che-scheduler--active-timers (delq tmr che-scheduler--active-timers)))
       'reversible))
    tmr))

(defun che-scheduler-entry (profile &optional root)
  "Return the scheduler service declaration for the assembly loader."
  (list :name 'scheduler
        :provides '(scheduler)
        :requires '(config self-model telemetry)
        :activate
        (lambda (f)
          (let ((running (make-hash-table :test 'equal)))
            (che-kernel-effect
             f "scheduler:runs"
             (lambda ()
               (maphash (lambda (_id state)
                          (when-let* ((abort (plist-get state :abort)))
                            (funcall abort)))
                        running)
               (clrhash running)))
            (list
             (cons 'scheduler
                 (lambda (op &rest args)
                   (pcase op
                     ('add (che-scheduler-add profile (car args) root))
                     ('list (che-scheduler-list profile root))
                     ('remove (che-scheduler-remove profile (car args) root))
                     ('pause (che-scheduler-set-paused profile (car args) t root))
                     ('resume (che-scheduler-set-paused profile (car args) nil root))
                     ('preview (che-scheduler-preview
                                profile (nth 0 args) (nth 1 args) (nth 2 args) root (nth 3 args)))
                     ('tick (che-scheduler-tick profile (nth 0 args) (nth 1 args)
                                                root (nth 2 args) running))
                     ('start-timer (che-scheduler-start-timer f (nth 0 args) (nth 1 args)))
                     (_ (error "Unknown scheduler op: %S" op))))))))))

(defun che-scheduler-register-actions (self-reg profile &optional root)
  "Describe scheduler operations in SELF-REG for PROFILE under ROOT."
  (when self-reg
    (che-self-register
     self-reg
     (che-module-descriptor-create
      :component-id 'scheduler
      :purpose "6-mode calendar, extended cron, and sandboxed DSL scheduler."
      :provides '(scheduler)
      :actions
      (list
       (che-action-descriptor-create
        :name "schedule.add" :component-id 'scheduler
        :description "Add a scheduled job with calendar/cron/formula spec."
        :policy-scope 'default :effect-class 'reversible
        :manual-cli "che schedule add"
        :execute-fn (lambda (_c req)
                      (list :ok t :output (che-scheduler-add profile (plist-get req :params) root))))
       (che-action-descriptor-create
        :name "schedule.list" :component-id 'scheduler
        :description "List persistent scheduled jobs."
        :policy-scope 'readonly :effect-class 'reversible
        :manual-cli "che schedule list"
        :execute-fn (lambda (_c _req)
                      (list :ok t :output (vconcat (che-scheduler-list profile root)))))
       (che-action-descriptor-create
        :name "schedule.preview" :component-id 'scheduler
        :description "Preview next N firing timestamps for a schedule job."
        :policy-scope 'readonly :effect-class 'reversible
        :manual-cli "che schedule preview"
        :execute-fn (lambda (_c req)
                      (let ((p (plist-get req :params)))
                        (list :ok t
                              :output (vconcat
                                       (che-scheduler-preview
                                        profile p
                                        (che-types-alist-get p 'from)
                                        (or (che-types-alist-get p 'count) 5)
                                        root))))))))))
  t)

(provide 'che-scheduler)
;;; che-scheduler.el ends here
