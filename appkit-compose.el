;;; appkit-compose.el --- Compose sessions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; A compose session gives a client's own editing buffer four things: a
;; semantic generation that tells edits from generated chrome, an immutable
;; capture of the document, one fenced asynchronous operation at a time, and
;; the lifecycle of a submission: frozen while it runs, then accepted,
;; rejected or unknown.
;;
;; Clients own the document's meaning, validation, persistence and transport.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'appkit-core)
(require 'appkit-ui)

(cl-defstruct (appkit-compose-session
               (:constructor appkit-compose--make-session)
               (:copier nil)
               (:conc-name appkit-compose--))
  generation
  snapshot-function
  source-bounds-function
  state-change-function
  operation
  outcome
  notice)

(cl-defstruct (appkit-compose--op
               (:constructor appkit-compose--make-op)
               (:copier nil))
  "One asynchronous operation.  The object itself is the operation's owner."
  buffer
  kind
  cancellation
  cancel-requested-p
  label
  progress
  freezes-p
  submission-p)

(defvar-local appkit-compose--session nil
  "Current buffer's compose editing session.")

(defvar appkit-compose--tracking-inhibited nil
  "Dynamically non-nil while generated edits must not advance a generation.")

(defmacro appkit-compose-without-tracking (&rest body)
  "Run BODY without treating its buffer edits as semantic source changes."
  (declare (indent 0) (debug t))
  `(let ((appkit-compose--tracking-inhibited t))
     ,@body))

(defun appkit-compose--check ()
  "Return the current compose session, or signal an error."
  (or appkit-compose--session
      (error "Appkit compose session is not configured")))

(defun appkit-compose--default-snapshot ()
  "Return an owned plain-text snapshot of the current buffer."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun appkit-compose--notify ()
  "Notify presentation after a compose session state change."
  (let ((session (appkit-compose--check)))
    (force-mode-line-update)
    (when-let* ((function (appkit-compose--state-change-function session)))
      (funcall function session))))

;;;; Source

(defun appkit-compose-generation ()
  "Return the current monotonic semantic source generation."
  (appkit-compose--generation (appkit-compose--check)))

(defun appkit-compose--source-bounds ()
  "Return current source bounds, or nil when the client has no source region."
  (let* ((function (appkit-compose--source-bounds-function
                    (appkit-compose--check)))
         (bounds (if function
                     (funcall function)
                   (cons (point-min) (point-max)))))
    (when bounds
      (unless (and (consp bounds)
                   (integer-or-marker-p (car bounds))
                   (integer-or-marker-p (cdr bounds))
                   (<= (point-min) (car bounds) (cdr bounds) (point-max)))
        (error "Appkit compose source bounds are invalid: %S" bounds))
      bounds)))

(defun appkit-compose-source-bounds ()
  "Return current immutable semantic source bounds, or nil."
  (when-let* ((bounds (appkit-compose--source-bounds)))
    (cons (car bounds) (cdr bounds))))

(defun appkit-compose--change-overlaps-source-p (beg end old-length bounds)
  "Return non-nil when a change at BEG..END touches source BOUNDS.

OLD-LENGTH has the meaning documented for `after-change-functions'."
  (let ((start (car bounds))
        (finish (cdr bounds)))
    (or (and (< beg finish) (> end start))
        (and (= beg end)
             (> (or old-length 0) 0)
             (<= start beg finish)))))

(defun appkit-compose-touch ()
  "Advance the semantic source generation and return its new value.
A rejection described the document as it was, so it is forgotten."
  (let ((session (appkit-compose--check)))
    (cl-incf (appkit-compose--generation session))
    (when (eq (appkit-compose--outcome session) 'rejected)
      (setf (appkit-compose--outcome session) nil
            (appkit-compose--notice session) nil))
    (set-buffer-modified-p t)
    (appkit-compose--notify)
    (appkit-compose--generation session)))

(defun appkit-compose--after-change (beg end old-length)
  "Advance source state after BEG..END replaces OLD-LENGTH characters."
  (unless appkit-compose--tracking-inhibited
    (when-let* ((bounds (appkit-compose--source-bounds))
                ((appkit-compose--change-overlaps-source-p
                  beg end old-length bounds)))
      (appkit-compose-touch))))

(defun appkit-compose-capture ()
  "Return an immutable client value with its exact source generation.

The result is a plist with `:generation' and `:value'."
  (let ((session (appkit-compose--check)))
    (list :generation (appkit-compose--generation session)
          :value (funcall (appkit-compose--snapshot-function session)))))

;;;; Operations

(defun appkit-compose--checked-label (label)
  "Return presentation LABEL, which is nil or non-empty text."
  (unless (or (null label)
              (and (stringp label) (not (string-empty-p label))))
    (error "Appkit compose operation label must be nil or non-empty text"))
  label)

(defun appkit-compose--checked-progress (progress)
  "Return presentation PROGRESS as nil or a float between 0 and 1."
  (unless (or (null progress)
              (and (numberp progress) (<= 0 progress 1)))
    (error "Appkit compose progress must be nil or a 0-1 number"))
  (and progress (float progress)))

(defun appkit-compose--checked-cancellation (object)
  "Return cancellation OBJECT: nil, a function, or an `appkit-handle'."
  (unless (or (null object) (functionp object) (appkit-handle-p object))
    (error "Appkit compose operation cancellation is invalid: %S" object))
  object)

(defun appkit-compose--invoke-cancellation (operation)
  "Run and forget OPERATION's cancellation."
  (let ((cancellation (appkit-compose--op-cancellation operation)))
    (setf (appkit-compose--op-cancellation operation) nil)
    (cond
     ((appkit-handle-p cancellation) (appkit-cancel-handle cancellation))
     (cancellation (funcall cancellation)))))

(defun appkit-compose--drop-cancellation (operation)
  "Forget OPERATION's cancellation without running its side effect."
  (let ((cancellation (appkit-compose--op-cancellation operation)))
    (setf (appkit-compose--op-cancellation operation) nil)
    (when (appkit-handle-p cancellation)
      (appkit-retire-handle cancellation))))

(defun appkit-compose--detach (session)
  "Detach and return SESSION's operation, restoring editability."
  (when-let* ((operation (appkit-compose--operation session)))
    (setf (appkit-compose--operation session) nil)
    (when (appkit-compose--op-freezes-p operation)
      (setq buffer-read-only
            (eq (appkit-compose--outcome session) 'accepted)))
    operation))

(defun appkit-compose-operation-current-p (owner)
  "Return non-nil while OWNER is the active operation of its live buffer.
This may be called from any buffer."
  (and (appkit-compose--op-p owner)
       (let ((buffer (appkit-compose--op-buffer owner)))
         (and (buffer-live-p buffer)
              (when-let* ((session (buffer-local-value
                                    'appkit-compose--session buffer)))
                (eq owner (appkit-compose--operation session)))))))

(defmacro appkit-compose--with-operation (owner &rest body)
  "Run BODY in OWNER's buffer while OWNER is its current operation."
  (declare (indent 1) (debug t))
  (macroexp-let2 nil owner owner
    `(when (appkit-compose-operation-current-p ,owner)
       (with-current-buffer (appkit-compose--op-buffer ,owner)
         ,@body))))

(defun appkit-compose--current-operation ()
  "Return the current buffer's active operation, or nil."
  (appkit-compose--operation (appkit-compose--check)))

(defun appkit-compose-operation-active-p ()
  "Return non-nil while one compose operation is active."
  (and (appkit-compose--current-operation) t))

(defun appkit-compose-operation-kind ()
  "Return the client-supplied kind of the current operation, or nil."
  (when-let* ((operation (appkit-compose--current-operation)))
    (appkit-compose--op-kind operation)))

(defun appkit-compose-operation-cancel-requested-p ()
  "Return non-nil when cancellation was requested for the current operation."
  (when-let* ((operation (appkit-compose--current-operation)))
    (appkit-compose--op-cancel-requested-p operation)))

(defun appkit-compose-label ()
  "Return the presentation label of the current operation, or nil."
  (when-let* ((operation (appkit-compose--current-operation)))
    (appkit-compose--op-label operation)))

(defun appkit-compose-progress ()
  "Return the presentation progress of the current operation, or nil."
  (when-let* ((operation (appkit-compose--current-operation)))
    (appkit-compose--op-progress operation)))

(cl-defun appkit-compose-operation-begin
    (kind &key label progress cancel-function freeze)
  "Begin one compose operation of KIND and return its owner.

LABEL and PROGRESS are presentation only.  CANCEL-FUNCTION may be nil, an
`appkit-handle', or a zero-argument function.  With FREEZE, the buffer is
read-only until the operation is retired."
  (let ((session (appkit-compose--check)))
    (when (appkit-compose--operation session)
      (user-error "A compose operation is already in progress"))
    (let ((operation
           (appkit-compose--make-op
            :buffer (current-buffer)
            :kind kind
            :label (appkit-compose--checked-label label)
            :progress (appkit-compose--checked-progress progress)
            :cancellation (appkit-compose--checked-cancellation cancel-function)
            :freezes-p (and freeze t))))
      (setf (appkit-compose--operation session) operation)
      (when freeze
        (setq buffer-read-only t))
      (appkit-compose--notify)
      operation)))

(cl-defun appkit-compose-operation-update
    (owner &key (label nil label-p)
           (progress nil progress-p)
           (cancel-function nil cancel-p))
  "Update current operation OWNER with LABEL, PROGRESS, or CANCEL-FUNCTION.

Omitted keyword arguments retain their current values.  A CANCEL-FUNCTION
installed after cancellation was requested runs at once.  Return non-nil when
OWNER was current; a stale owner has no effect."
  (appkit-compose--with-operation owner
    (when label-p
      (setf (appkit-compose--op-label owner)
            (appkit-compose--checked-label label)))
    (when progress-p
      (setf (appkit-compose--op-progress owner)
            (appkit-compose--checked-progress progress)))
    (when cancel-p
      (appkit-compose--drop-cancellation owner)
      (setf (appkit-compose--op-cancellation owner)
            (appkit-compose--checked-cancellation cancel-function))
      (when (appkit-compose--op-cancel-requested-p owner)
        (appkit-compose--invoke-cancellation owner)))
    (appkit-compose--notify)
    t))

(defun appkit-compose-operation-finish (owner)
  "Retire current operation OWNER without recording an outcome.

Return non-nil only when OWNER was current; stale or duplicate callbacks are
inert."
  (appkit-compose--with-operation owner
    (appkit-compose--drop-cancellation
     (appkit-compose--detach (appkit-compose--check)))
    (appkit-compose--notify)
    t))

(defun appkit-compose-operation-callback (owner function)
  "Return a function that calls FUNCTION in OWNER's buffer while OWNER is current.
A call that arrives after OWNER was retired does nothing."
  (lambda (&rest arguments)
    (appkit-compose--with-operation owner
      (apply function arguments))))

;;;; Submission

(defun appkit-compose-outcome ()
  "Return the last submission outcome: nil, `accepted', `rejected' or `unknown'."
  (appkit-compose--outcome (appkit-compose--check)))

(defun appkit-compose-notice ()
  "Return the presentation notice of the last submission, or nil."
  (appkit-compose--notice (appkit-compose--check)))

(cl-defun appkit-compose-submission-begin
    (&key label cancel-function
          (repeat-prompt
           "The previous submission may have succeeded; submit again? "))
  "Begin a submission and return the operation that owns it.

Signal a `user-error' while another operation is active and after the
document was accepted.  When the previous outcome is unknown, ask
REPEAT-PROMPT and quit if the user declines.  The buffer is read-only until
the submission is retired with `appkit-compose-operation-settle' or
`appkit-compose-operation-finish'.

Capture and validate the document before calling this; the submission then
works from that capture alone."
  (let ((session (appkit-compose--check)))
    (when (appkit-compose--operation session)
      (user-error "A compose operation is already in progress"))
    (pcase (appkit-compose--outcome session)
      ('accepted (user-error "This document was already accepted"))
      ('unknown (unless (yes-or-no-p repeat-prompt)
                  (signal 'quit nil))))
    (setf (appkit-compose--outcome session) nil
          (appkit-compose--notice session) nil)
    (let ((operation
           (appkit-compose-operation-begin
            'submitting
            :label label :cancel-function cancel-function :freeze t)))
      (setf (appkit-compose--op-submission-p operation) t)
      operation)))

(defun appkit-compose-operation-settle (owner outcome &optional notice)
  "Retire submission OWNER with OUTCOME and presentation NOTICE.

OUTCOME is `accepted', `rejected' or `unknown'.  An accepted document stays
read-only and cannot be submitted again; the other outcomes return it to
editing.  Return non-nil only when OWNER was current."
  (unless (memq outcome '(accepted rejected unknown))
    (error "Appkit compose outcome is invalid: %S" outcome))
  (appkit-compose--with-operation owner
    (let ((session (appkit-compose--check)))
      (setf (appkit-compose--outcome session) outcome
            (appkit-compose--notice session) notice)
      (appkit-compose--drop-cancellation (appkit-compose--detach session)))
    (appkit-compose--notify)
    t))

(defun appkit-compose-cancel-operation (&optional notice)
  "Request cancellation of the current operation; return it, or nil when idle.

The operation's cancel handle or function runs once.  A submission that is
still current afterwards is settled as `unknown' with NOTICE, because its
request may have reached the server.  Any other operation stays current until
its client retires it."
  (when-let* ((operation (appkit-compose--current-operation)))
    (when (appkit-compose--op-cancel-requested-p operation)
      (user-error "The current compose operation is already being canceled"))
    (setf (appkit-compose--op-cancel-requested-p operation) t)
    (appkit-compose--invoke-cancellation operation)
    (if (appkit-compose--op-submission-p operation)
        (appkit-compose-operation-settle operation 'unknown notice)
      (when (appkit-compose-operation-current-p operation)
        (appkit-compose--notify)))
    operation))

;;;; Presentation

(defun appkit-compose-progress-bar (progress &optional width)
  "Return a fixed presentation bar for PROGRESS using WIDTH columns."
  (appkit-ui-progress-bar progress width '(?= . ?>) ?\s))

(defun appkit-compose-status-text ()
  "Return presentation text for the session, or nil.
An active operation shows its label and progress; an idle session shows the
notice of its last submission."
  (let* ((session (appkit-compose--check))
         (operation (appkit-compose--operation session)))
    (if (null operation)
        (appkit-compose--notice session)
      (let ((label (if (appkit-compose--op-cancel-requested-p operation)
                       "Cancelling..."
                     (appkit-compose--op-label operation)))
            (progress (appkit-compose--op-progress operation)))
        (cond
         ((null label) nil)
         (progress
          (format "%s  [%s]  %d%%"
                  label
                  (appkit-compose-progress-bar progress 10)
                  (round (* 100 progress))))
         (t label))))))

(defun appkit-compose--field-text (field)
  "Return display text for status FIELD."
  (let ((label (plist-get field :label))
        (value (plist-get field :value)))
    (unless (stringp label)
      (error "Appkit compose status field needs a string label: %S" field))
    (if (null value) label (format "%s: %s" label value))))

(defun appkit-compose-status-field-string (field)
  "Return one propertized protocol-neutral compose status FIELD."
  (unless (listp field)
    (error "Appkit compose status field must be a plist: %S" field))
  (let ((text (appkit-compose--field-text field))
        (action (plist-get field :action))
        (face (plist-get field :face))
        (help-echo (plist-get field :help-echo)))
    (when (and action (not (appkit-ui-action-p action)))
      (error "Appkit compose status field action is not callable: %S" field))
    (let ((map (and action (make-sparse-keymap))))
      (when action
        (define-key map [header-line down-mouse-1] #'ignore)
        (define-key map [header-line mouse-1]
                    (lambda () (interactive) (appkit-ui-call-action action))))
      (apply #'propertize text
             (append (and face (list 'face face))
                     (and help-echo (list 'help-echo help-echo))
                     (and map (list 'local-map map
                                    'mouse-face 'mode-line-highlight)))))))

(defun appkit-compose-status-fields-string (fields)
  "Return compose status FIELDS as one generated line."
  (unless (or (null fields) (listp fields))
    (error "Appkit compose status fields must be a list: %S" fields))
  (mapconcat #'appkit-compose-status-field-string fields "   "))

;;;; Session

(defun appkit-compose--shutdown ()
  "Invalidate and cancel the current operation."
  (when-let* ((session appkit-compose--session)
              (operation (appkit-compose--detach session)))
    (appkit-compose--invoke-cancellation operation)))

(cl-defun appkit-compose-reset (&key (generation 0))
  "Load another document: reset the current session to source GENERATION.

Any active operation is invalidated and canceled first, and the previous
submission outcome is forgotten."
  (unless (natnump generation)
    (error "Appkit compose generation must be non-negative"))
  (appkit-compose--shutdown)
  (let ((session (appkit-compose--check)))
    (setf (appkit-compose--generation session) generation
          (appkit-compose--outcome session) nil
          (appkit-compose--notice session) nil)
    (set-buffer-modified-p nil)
    (appkit-compose--notify)
    session))

(cl-defun appkit-compose-setup
    (&key (snapshot-function #'appkit-compose--default-snapshot)
          source-bounds-function state-change-function
          (generation 0))
  "Configure a compose session in the current buffer.

SNAPSHOT-FUNCTION returns an owned client document; it defaults to the buffer
text.  SOURCE-BOUNDS-FUNCTION optionally returns the editable source bounds;
the whole buffer is used by default.  STATE-CHANGE-FUNCTION receives the
session after generation, operation or outcome changes.  GENERATION
establishes the initial source generation."
  (unless (natnump generation)
    (error "Appkit compose initial generation is invalid"))
  (appkit-compose--shutdown)
  (setq-local
   appkit-compose--session
   (appkit-compose--make-session
    :generation generation
    :snapshot-function snapshot-function
    :source-bounds-function source-bounds-function
    :state-change-function state-change-function))
  (appkit-compose-session-mode 1)
  (set-buffer-modified-p nil)
  (appkit-compose--notify)
  appkit-compose--session)

(define-minor-mode appkit-compose-session-mode
  "Attach a compose session to the current buffer."
  :init-value nil
  :lighter nil
  (if appkit-compose-session-mode
      (progn
        (unless appkit-compose--session
          (setq-local
           appkit-compose--session
           (appkit-compose--make-session
            :generation 0
            :snapshot-function #'appkit-compose--default-snapshot)))
        (add-hook 'after-change-functions #'appkit-compose--after-change nil t)
        (add-hook 'kill-buffer-hook #'appkit-compose--shutdown nil t))
    (remove-hook 'after-change-functions #'appkit-compose--after-change t)
    (remove-hook 'kill-buffer-hook #'appkit-compose--shutdown t)
    (appkit-compose--shutdown)
    (setq-local appkit-compose--session nil)))

(provide 'appkit-compose)

;;; appkit-compose.el ends here
