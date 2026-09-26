;;; che-model-event.el --- Normalized model transport events -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: llm, runtime, events

;;; Commentary:

;; Every model transport projects into this event vocabulary.  Raw protocol
;; objects remain adapter-local; the runtime sees stable deltas, usage and
;; terminal outcomes with request identity and ordering.

;;; Code:

(require 'cl-lib)

(defconst che-model-event-types
  '(started text-delta reasoning-delta tool-call-delta usage completed error)
  "Stable model transport event types.")

(cl-defstruct
    (che-model-event
     (:constructor che-model-event-create
                   (&key
                    id type timestamp-ms request-id provider model sequence
                    payload)))
  "One normalized event emitted by a model request."
  id type timestamp-ms request-id provider model sequence payload)

(defun che-model-event--id ()
  "Return a process-local unique model event id."
  (format "model-%x-%x-%x"
          (truncate (* 1000 (float-time)))
          (emacs-pid)
          (random most-positive-fixnum)))

(defun che-model-event-make
    (type provider model request-id sequence &optional payload)
  "Create a normalized TYPE event for PROVIDER, MODEL and REQUEST-ID."
  (unless (memq type che-model-event-types)
    (error "Unknown model event type: %S" type))
  (che-model-event-create
   :id (che-model-event--id)
   :type type
   :timestamp-ms (truncate (* 1000 (float-time)))
   :request-id request-id
   :provider provider
   :model model
   :sequence sequence
   :payload payload))

(defun che-model-event-terminal-p (event)
  "Return non-nil when EVENT closes its model request."
  (memq (che-model-event-type event) '(completed error)))

(defun che-model-event--field (object key)
  "Return KEY from alist or plist OBJECT, accepting string keys."
  (cond
   ((not (listp object)) nil)
   ((keywordp (car-safe object)) (plist-get object key))
   (t (or (alist-get key object)
          (cdr (assoc (symbol-name key) object))))))

(defun che-model-event-normalize-usage (data)
  "Return normalized usage from protocol DATA, or nil.

The result preserves the raw usage object and maps common OpenAI and
Anthropic counters onto one token vocabulary."
  (let* ((message (che-model-event--field data 'message))
         (usage (or (che-model-event--field data 'usage)
                    (che-model-event--field message 'usage)))
         (details (che-model-event--field usage 'prompt_tokens_details))
         (input (or (che-model-event--field usage 'input_tokens)
                    (che-model-event--field usage 'prompt_tokens)))
         (output (or (che-model-event--field usage 'output_tokens)
                     (che-model-event--field usage 'completion_tokens)))
         (total (or (che-model-event--field usage 'total_tokens)
                    (and (numberp input) (numberp output) (+ input output))))
         (cache-read
          (or (che-model-event--field usage 'cache_read_input_tokens)
              (che-model-event--field details 'cached_tokens)))
         (cache-write
          (che-model-event--field usage 'cache_creation_input_tokens)))
    (when usage
      (list :input-tokens input
            :output-tokens output
            :total-tokens total
            :cache-read-tokens cache-read
            :cache-write-tokens cache-write
            :raw usage))))

(provide 'che-model-event)
;;; che-model-event.el ends here
