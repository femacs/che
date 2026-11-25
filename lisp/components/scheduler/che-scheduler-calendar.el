;;; che-scheduler-calendar.el --- Pluggable holidays, makeup workdays & roll rules -*- lexical-binding: t; -*-

;;; Commentary:
;; Pure-Elisp UTC civil date arithmetic, profile-configurable holidays,
;; weekend definitions, makeup workdays, closed dates, and 5 workday roll rules
;; (`strict', `skip', `following', `preceding', `modified_following').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-types)
(require 'che-config)

(defun che-scheduler-cal-ymd-to-days (y m d)
  "Convert civil UTC date (Y M D) to integer days since 1970-01-01."
  (let* ((yy (if (<= m 2) (1- y) y))
         (era (/ (if (>= yy 0) yy (- yy 399)) 400))
         (yoe (- yy (* era 400)))
         (doy (+ (/ (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (1- d)))
         (doe (+ (* yoe 365) (/ yoe 4) (- (/ yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defun che-scheduler-cal-days-to-ymd (days)
  "Convert integer DAYS since 1970-01-01 to civil UTC list (Y M D)."
  (let* ((z (+ days 719468))
         (era (/ (if (>= z 0) z (- z 146096)) 146097))
         (doe (- z (* era 146097)))
         (yoe (/ (- (+ doe (/ doe 146096)) (/ doe 1460) (- (/ doe 36524))) 365))
         (y (+ yoe (* era 400)))
         (doy (- doe (+ (* 365 yoe) (/ yoe 4) (- (/ yoe 100)))))
         (mp (/ (+ (* 5 doy) 2) 153))
         (d (+ (- doy (/ (+ (* 153 mp) 2) 5)) 1))
         (m (+ mp (if (< mp 10) 3 -9))))
    (list (+ y (if (<= m 2) 1 0)) m d)))

(defun che-scheduler-cal-ts-to-parts (ts)
  "Decode integer Unix seconds TS to plist with calendar fields."
  (let* ((sec-day 86400)
         (days (floor ts sec-day))
         (rem (- ts (* days sec-day)))
         (hour (/ rem 3600))
         (rem2 (% rem 3600))
         (minute (/ rem2 60))
         (second (% rem2 60))
         (ymd (che-scheduler-cal-days-to-ymd days))
         (dow (mod (+ days 4) 7)))
    (list :year (nth 0 ymd) :month (nth 1 ymd) :day (nth 2 ymd)
          :hour hour :min minute :sec second :dow dow)))

(defun che-scheduler-cal-parts-to-ts (y m d &optional hour minute second)
  "Encode UTC civil (Y M D HOUR MINUTE SECOND) to integer Unix seconds."
  (let ((days (che-scheduler-cal-ymd-to-days y m d)))
    (+ (* days 86400)
       (* (or hour 0) 3600)
       (* (or minute 0) 60)
       (or second 0))))

(defun che-scheduler-cal-iso8601 (ts)
  "Format integer Unix seconds TS as UTC ISO-8601 timestamp."
  (let ((p (che-scheduler-cal-ts-to-parts ts)))
    (format "%04d-%02d-%02dT%02d:%02d:%02dZ"
            (plist-get p :year) (plist-get p :month) (plist-get p :day)
            (plist-get p :hour) (plist-get p :min) (plist-get p :sec))))

(defun che-scheduler-cal-parse-date (str)
  "Parse YYYY-MM-DD or YYYY-MM-DDTHH:MM:SSZ string STR to integer seconds, or nil."
  (cond
   ((integerp str) str)
   ((and (stringp str)
         (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)\\(?:[T ]\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)\\(?::\\([0-9]\\{2\\}\\)\\)?\\)?Z?\\'" (string-trim str)))
    (che-scheduler-cal-parts-to-ts
     (string-to-number (match-string 1 str))
     (string-to-number (match-string 2 str))
     (string-to-number (match-string 3 str))
     (if (match-string 4 str) (string-to-number (match-string 4 str)) 0)
     (if (match-string 5 str) (string-to-number (match-string 5 str)) 0)
     (if (match-string 6 str) (string-to-number (match-string 6 str)) 0)))
   (t nil)))

(defun che-scheduler-cal-days-in-month (y m)
  "Return number of days in month M of year Y."
  (let ((next-m (if (= m 12) 1 (1+ m)))
        (next-y (if (= m 12) (1+ y) y)))
    (- (che-scheduler-cal-ymd-to-days next-y next-m 1)
       (che-scheduler-cal-ymd-to-days y m 1))))

(defun che-scheduler-cal-ymd-string (y m d)
  "Format (Y M D) as `YYYY-MM-DD'."
  (format "%04d-%02d-%02d" y m d))

(defun che-scheduler-cal-load (profile &optional name root)
  "Load calendar NAME (default `default') for PROFILE from calendars/*.json."
  (let* ((cname (or name "default"))
         (dir (che-config-profile-subdir profile "calendars" root))
         (path (expand-file-name (concat cname ".json") dir))
         (raw (when (file-regular-p path)
                (ignore-errors (che-host-json-decode (che-host-read-file path))))))
    (if (listp raw)
        (list :holidays (che-types-alist-get raw 'holidays)
              :makeup_workdays (che-types-alist-get raw 'makeup_workdays)
              :weekend_days (or (che-types-alist-get raw 'weekend_days) '(0 6))
              :custom_closed (che-types-alist-get raw 'custom_closed))
      '(:holidays nil :makeup_workdays nil :weekend_days (0 6) :custom_closed nil))))

(defun che-scheduler-cal-holiday-p (ymd cal)
  "Return non-nil if (Y M D) is a holiday or custom-closed day in CAL."
  (let ((ds (che-scheduler-cal-ymd-string (nth 0 ymd) (nth 1 ymd) (nth 2 ymd))))
    (or (member ds (plist-get cal :holidays))
        (member ds (plist-get cal :custom_closed)))))

(defun che-scheduler-cal-makeup-workday-p (ymd cal)
  "Return non-nil if (Y M D) is a makeup workday in CAL."
  (let ((ds (che-scheduler-cal-ymd-string (nth 0 ymd) (nth 1 ymd) (nth 2 ymd))))
    (and (member ds (plist-get cal :makeup_workdays)) t)))

(defun che-scheduler-cal-weekend-p (ymd cal)
  "Return non-nil if (Y M D) falls on configured weekend days in CAL."
  (let* ((days (che-scheduler-cal-ymd-to-days (nth 0 ymd) (nth 1 ymd) (nth 2 ymd)))
         (dow (mod (+ days 4) 7))
         (wknds (or (plist-get cal :weekend_days) '(0 6))))
    (and (memq dow wknds) t)))

(defun che-scheduler-cal-workday-p (ymd cal)
  "Return non-nil if (Y M D) is an active workday in CAL."
  (and (not (che-scheduler-cal-holiday-p ymd cal))
       (or (che-scheduler-cal-makeup-workday-p ymd cal)
           (not (che-scheduler-cal-weekend-p ymd cal)))))

(defun che-scheduler-cal-workdays-until-month-end (ymd cal)
  "Count workdays strictly after YMD through end of that month in CAL."
  (let* ((y (nth 0 ymd))
         (m (nth 1 ymd))
         (d (nth 2 ymd))
         (dim (che-scheduler-cal-days-in-month y m))
         (cnt 0)
         (cur (1+ d)))
    (while (<= cur dim)
      (when (che-scheduler-cal-workday-p (list y m cur) cal)
        (setq cnt (1+ cnt)))
      (setq cur (1+ cur)))
    cnt))

(defun che-scheduler-cal-roll (ymd cal rule)
  "Apply workday roll RULE to civil date YMD under CAL.
RULE is `strict', `skip', `following', `preceding', or `modified_following'."
  (let ((r (if (symbolp rule) rule (intern (or rule "strict"))))
        (base-days (che-scheduler-cal-ymd-to-days (nth 0 ymd) (nth 1 ymd) (nth 2 ymd)))
        (orig-month (nth 1 ymd)))
    (if (che-scheduler-cal-workday-p ymd cal)
        ymd
      (cl-labels ((step-until (dir)
                    (let ((off dir)
                          (hit nil))
                      (while (and (not hit) (<= (abs off) 366))
                        (let ((cand (che-scheduler-cal-days-to-ymd (+ base-days off))))
                          (if (che-scheduler-cal-workday-p cand cal)
                              (setq hit cand)
                            (setq off (+ off dir)))))
                      hit)))
        (pcase r
          ((or 'strict 'skip) nil)
          ('following (step-until 1))
          ('preceding (step-until -1))
          ('modified_following
           (let ((f (step-until 1)))
             (if (and f (= (nth 1 f) orig-month))
                 f
               (step-until -1))))
          (_ nil))))))

(provide 'che-scheduler-calendar)
;;; che-scheduler-calendar.el ends here
