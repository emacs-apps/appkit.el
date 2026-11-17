;;; appkit-input-object.el --- Objects embedded in editable text  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; An input object is a run of editable text that carries an opaque payload
;; and is edited as one unit: a mention, a custom emoji, an attachment.
;;
;; Each occurrence has its own identity, so equal payloads side by side stay
;; separate.  It remembers its visible text, and it ends in a boundary space
;; that keeps text typed after it ordinary.  An occurrence whose boundary or
;; text was edited is no longer an object; `appkit-input-object-prune'
;; removes it.
;;
;; The functions work on strings and on any buffer.
;; `appkit-input-object-mode' keeps the objects of a buffer whole while the
;; user edits it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defface appkit-input-object
  '((t :inherit shadow))
  "Face used for input objects."
  :group 'appkit)

(defconst appkit-input-object-property 'appkit-input-object
  "Text property holding the payload of an input object.")

(defconst appkit-input-object-span-property 'appkit-input-object-span
  "Text property identifying one occurrence of an input object.

Its value is unique for every occurrence.  Adjacent occurrences may carry the
same payload, so payload equality does not delimit them.")

(defconst appkit-input-object-start-property 'appkit-input-object-start
  "Text property marking the first character of an input object.")

(defconst appkit-input-object-end-property 'appkit-input-object-end
  "Text property marking the boundary space that ends an input object.")

(defconst appkit-input-object-text-property 'appkit-input-object-text
  "Text property holding the visible text an input object was created with.")

;;;; Strings

(cl-defun appkit-input-object-string (content payload &key properties)
  "Return CONTENT as one input object carrying PAYLOAD.

The result ends in the object's boundary space.  PROPERTIES are additional
text properties for the whole occurrence."
  (unless (and (stringp content) (not (string-empty-p content)) payload)
    (user-error "An input object needs visible text and a payload"))
  (dolist (property (list appkit-input-object-property
                          appkit-input-object-span-property
                          appkit-input-object-text-property
                          appkit-input-object-start-property
                          appkit-input-object-end-property))
    (when (plist-member properties property)
      (user-error "%S is a reserved input object property" property)))
  (let* ((text (concat content " "))
         (body-end (1- (length text))))
    (add-text-properties
     0 (length text)
     (append
      (list 'face 'appkit-input-object)
      properties
      (list appkit-input-object-property payload
            appkit-input-object-span-property
            (make-symbol "appkit-input-object-span")
            appkit-input-object-text-property (substring-no-properties content)
            'cursor-intangible t))
     text)
    (add-text-properties
     0 1 (list appkit-input-object-start-property t) text)
    (add-text-properties
     body-end (length text)
     (list appkit-input-object-end-property t
           'rear-nonsticky t
           'cursor-intangible nil)
     text)
    text))

(defun appkit-input-object-at (&optional position string)
  "Return the payload of the input object at POSITION, or nil.
POSITION defaults to point.  With STRING, look there instead of the buffer."
  (get-text-property (or position (point)) appkit-input-object-property string))

(defun appkit-input-object-in-string-p (value)
  "Return non-nil when VALUE is a string containing input objects."
  (and (stringp value)
       (text-property-not-all
        0 (length value) appkit-input-object-property nil value)))

(defun appkit-input-object-in-region-p (beg end)
  "Return non-nil when the buffer contains input objects between BEG and END."
  (text-property-not-all beg end appkit-input-object-property nil))

(defun appkit-input-object--next-start (position string limit)
  "Return the next object-start sentinel after POSITION in STRING, or LIMIT."
  (let ((cursor position)
        found)
    (while (and (< cursor limit) (not found))
      (setq cursor
            (or (next-single-property-change
                 cursor appkit-input-object-start-property string limit)
                limit))
      (when (and (< cursor limit)
                 (get-text-property
                  cursor appkit-input-object-start-property string))
        (setq found cursor)))
    (or found limit)))

(defun appkit-input-object-next-change (position &optional string limit)
  "Return the next input object boundary after POSITION.

STRING is an optional string; nil means the current buffer.  LIMIT defaults to
the end of STRING or of the buffer.  Boundaries follow the occurrence identity;
payload changes and start sentinels delimit objects that carry none."
  (let ((finish (or limit (if (stringp string) (length string) (point-max)))))
    (min (or (next-single-property-change
              position appkit-input-object-span-property string finish)
             finish)
         (or (next-single-property-change
              position appkit-input-object-property string finish)
             finish)
         (appkit-input-object--next-start position string finish))))

(defun appkit-input-object-segments (string)
  "Return the runs of STRING as a list of (PAYLOAD START . END).
PAYLOAD is nil for ordinary text and the payload of one occurrence otherwise."
  (let ((finish (length string))
        (start 0)
        segments)
    (while (< start finish)
      (let ((end (appkit-input-object-next-change start string finish)))
        (push (cons (appkit-input-object-at start string) (cons start end))
              segments)
        (setq start end)))
    (nreverse segments)))

(defun appkit-input-object-split (string)
  "Split STRING into substrings of ordinary text and single input objects."
  (mapcar (pcase-lambda (`(,_payload ,start . ,end))
            (substring string start end))
          (appkit-input-object-segments string)))

;;;; Buffers

(defun appkit-input-object--start (position lower)
  "Return the start of the input object at POSITION, searching back to LOWER."
  (let ((after (min (point-max) (1+ position))))
    (if (get-text-property position appkit-input-object-span-property)
        (or (previous-single-property-change
             after appkit-input-object-span-property nil lower)
            lower)
      ;; An object without an occurrence identity starts at its sentinel.
      (let ((cursor after)
            (found (and (get-text-property
                         position appkit-input-object-start-property)
                        position)))
        (while (and (> cursor lower) (not found))
          (setq cursor
                (or (previous-single-property-change
                     cursor appkit-input-object-start-property nil lower)
                    lower))
          (when (get-text-property cursor appkit-input-object-start-property)
            (setq found cursor)))
        (or found
            (previous-single-property-change
             after appkit-input-object-property nil lower)
            lower)))))

(defun appkit-input-object-bounds (&optional position lower)
  "Return (START . END) of the input object at POSITION, or nil.
POSITION defaults to point.  LOWER bounds the search for START and defaults to
the beginning of the accessible buffer."
  (let ((position (or position (point))))
    (when (appkit-input-object-at position)
      (cons (appkit-input-object--start position (or lower (point-min)))
            (appkit-input-object-next-change position)))))

(defun appkit-input-object-leave ()
  "Move point out of the interior of an input object, to its end.
Point at the exact start of an object is the boundary before it and stays."
  (when-let* ((bounds (appkit-input-object-bounds)))
    (unless (= (point) (car bounds))
      (goto-char (cdr bounds)))))

(cl-defun appkit-input-object-insert (content payload &key properties)
  "Insert CONTENT at point as one input object carrying PAYLOAD.
Point first leaves the interior of an existing object.  PROPERTIES are
additional text properties for the whole occurrence."
  (appkit-input-object-leave)
  (insert (appkit-input-object-string content payload :properties properties)))

(defun appkit-input-object-delete-region (beg end)
  "Delete BEG through END, widened to whole input objects at both edges."
  (when (< beg end)
    (delete-region
     (or (car (appkit-input-object-bounds beg)) beg)
     (or (cdr (appkit-input-object-bounds (1- end))) end))))

(defun appkit-input-object-delete-before ()
  "Delete the input object that ends at point.
Return non-nil when there was one."
  (when-let* (((> (point) (point-min)))
              (bounds (appkit-input-object-bounds (1- (point)))))
    (delete-region (car bounds) (cdr bounds))
    t))

(defun appkit-input-object-delete-after ()
  "Delete the input object that starts at point.
Return non-nil when there was one."
  (when-let* ((bounds (appkit-input-object-bounds)))
    (delete-region (car bounds) (cdr bounds))
    t))

(defun appkit-input-object--intact-p (start end)
  "Return non-nil when START..END is still the input object it was created as."
  (and (get-text-property start appkit-input-object-start-property)
       (get-text-property (1- end) appkit-input-object-end-property)
       (let ((text (get-text-property start appkit-input-object-text-property)))
         (or (not (stringp text))
             (equal text (buffer-substring-no-properties start (1- end)))))))

(defun appkit-input-object-prune (&optional beg end)
  "Delete input objects between BEG and END that are no longer intact.
BEG and END default to the accessible buffer."
  (let ((lower (or beg (point-min)))
        (limit (copy-marker (or end (point-max)) t))
        (inhibit-read-only t))
    (let ((position lower))
      (while (< position limit)
        (if (not (appkit-input-object-at position))
            (setq position (appkit-input-object-next-change position nil limit))
          (let ((start (appkit-input-object--start position lower))
                (end (appkit-input-object-next-change position nil limit)))
            (if (appkit-input-object--intact-p start end)
                (setq position end)
              (delete-region start end)
              (setq position start))))))
    (set-marker limit nil)))

;;;; Minor mode

(defun appkit-input-object--repair ()
  "Remove the damaged input objects of the current buffer."
  (when (appkit-input-object-in-region-p (point-min) (point-max))
    (appkit-input-object-prune)))

(define-minor-mode appkit-input-object-mode
  "Keep the input objects of the current buffer whole.

After each command, an object whose boundary or text was edited is removed,
so deleting into an object deletes all of it.  Point does not rest inside an
object."
  :lighter nil
  (if appkit-input-object-mode
      (progn
        (add-hook 'post-command-hook #'appkit-input-object--repair nil t)
        (cursor-intangible-mode 1))
    (remove-hook 'post-command-hook #'appkit-input-object--repair t)
    (cursor-intangible-mode -1)))

(provide 'appkit-input-object)

;;; appkit-input-object.el ends here
