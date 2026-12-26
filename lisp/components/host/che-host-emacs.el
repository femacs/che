;;; che-host-emacs.el --- Optional Emacs workbench UI primitives -*- lexical-binding: t; -*-

;;; Commentary:
;; Optional Emacs-specific UI helpers (SVG badge probe, safe window scroll
;; lock helper, async timer bounce). Never required on headless Eliscript hosts.

;;; Code:

(require 'cl-lib)

(defun che-host-emacs-svg-available-p ()
  "Return non-nil when Emacs GUI SVG image rendering is supported."
  (and (display-graphic-p)
       (fboundp 'image-type-available-p)
       (image-type-available-p 'svg)))

(defun che-host-emacs-badge-svg (label bg fg)
  "Create SVG image spec string for a crisp status badge LABEL."
  (let ((w (+ 14 (* 7 (length label)))))
    (format "<svg xmlns='http://www.w3.org/2000/svg' width='%d' height='18'><rect rx='4' width='%d' height='18' fill='%s'/><text x='7' y='13' font-family='monospace' font-size='11' fill='%s'>%s</text></svg>"
            w w bg fg label)))

(defun che-host-emacs-status-badge (status)
  "Return propertized Dingbat or inline SVG badge string for STATUS symbol."
  (let ((txt (pcase status
               ('running "⚙ running")
               ('done "✓ done")
               ('error "✖ error")
               ('cancelled "■ stopped")
               (_ (format "• %s" status))))
        (bg (pcase status
              ('running "#1d4ed8")
              ('done "#15803d")
              ('error "#b91c1c")
              (_ "#4b5563")))
        (fg "#ffffff"))
    (cond
     ((che-host-emacs-svg-available-p)
      (let ((svg (che-host-emacs-badge-svg txt bg fg)))
        (propertize txt 'display (create-image svg 'svg t :ascent 'center))))
     ((and (display-graphic-p) (display-color-p))
      (propertize txt 'face (list :background bg :foreground fg)))
     (t
      (propertize txt 'face (pcase status
                              ('done 'success)
                              ('error 'error)
                              ('running 'warning)
                              (_ 'shadow)))))))

(provide 'che-host-emacs)
;;; che-host-emacs.el ends here
