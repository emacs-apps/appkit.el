;;; appkit-chat-ins.el --- Shared insert/render leaf helpers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; Shared insertion helpers for chat-like renderers.  This module is the
;; owner for small render leaves and formatting primitives; room/root EWOC and
;; timeline orchestration should stay with their UI facades.

;;; Code:

(require 'cl-lib)
(require 'button)
(require 'subr-x)
(require 'appkit-media-card)
(require 'appkit-ui)
(require 'appkit-geometry)

(defface appkit-chat-heading
  '((((class color) (background light))
     :background "gray90" :extend t)
    (((class color) (background dark))
     :background "gray20" :extend t)
    (t :inherit widget-single-line-field :extend t))
  "Full-width background for chat sender headings.
Author colors and subdued timestamps take precedence over this base face."
  :group 'appkit)

(defface appkit-chat-inline-reply
  '((t :inherit (appkit-chat-heading shadow) :extend t))
  "Subdued reply context joined visually to a chat heading."
  :group 'appkit)

(defface appkit-chat-reaction
  '((t :inherit shadow))
  "Default face of a reaction chip the current account has not chosen."
  :group 'appkit)

(defface appkit-chat-reaction-selected
  '((t :inherit (success bold)))
  "Default face of a reaction chip the current account has chosen."
  :group 'appkit)

(defface appkit-chat-reply-author
  '((t :inherit bold))
  "Emphasis for the original author within an inline reply.
The client's stable author color takes precedence over this face."
  :group 'appkit)

(cl-defun appkit-chat-ins-insert-reply-preview
    (preview width &key prefix properties action help-echo)
  "Insert one shared inline reply PREVIEW bounded to WIDTH columns.
PREVIEW is an `appkit-ui-one-line-preview'.  Its label is the original
author; preserve its identity face above the subdued body and emphasize it.
The container owns the reply arrow and separator.  Its display-only border
replaces the trailing column of PREFIX, like other Appkit cards; it does not
take a column from WIDTH.  ACTION opens the exact original.  PROPERTIES retain
client-owned identity.  Return the span including its terminating newline."
  (let* ((model (copy-appkit-ui-one-line-preview preview))
         (start (point)))
    (setf (appkit-ui-one-line-preview-separator model) ">")
    (let* ((fragment
            (appkit-ui-render-one-line-preview
             model (max 0 (- width 2))
             :face 'appkit-chat-inline-reply))
           (author-length
            (length (appkit-ui-one-line-text (appkit-ui-one-line-preview-label model)))))
      (add-face-text-property
       0 (min author-length (length fragment)) 'appkit-chat-reply-author 'append fragment)
      (let ((label (concat (propertize (truncate-string-to-width "↩ " (max 0 width))
                                       'face 'appkit-chat-inline-reply)
                           fragment)))
        (if action
            (appkit-ui-insert-action-button label action :help-echo help-echo)
          (insert label))))
    (insert (propertize "\n" 'face 'appkit-chat-inline-reply))
    (let ((appkit-ui-card-indent-prefix-state prefix))
      (appkit-ui-apply-line-prefix
       start (point)
       (appkit-ui-card-prefix-state
        :face 'appkit-chat-inline-reply
        :indent (appkit-ui-prefix-string prefix nil ""))))
    (when properties
      (add-text-properties start (point) properties))
    (add-text-properties start (point) '(rear-nonsticky t))
    (cons start (point))))

(defface appkit-chat-selection-marker
  '((t :inherit region))
  "Face for the continuous strip beside selected chat messages."
  :group 'appkit)

(defconst appkit-chat-ins--selection-prefix
  (propertize " " 'face 'appkit-chat-selection-marker)
  "Shared display-only prefix for a selected message's visual lines.")

(defun appkit-chat-ins-apply-message-selection (start end)
  "Decorate a freshly rendered selected message between START and END.

Apply once, after inserting the message body and its existing prefixes.
The caller supplies the message bounds, excluding date and unread dividers.
The strip covers both logical and wrapped lines, preserving avatars,
content faces and buffer text.  Selection ownership remains with the caller."
  (appkit-ui-apply-line-prefix start end appkit-chat-ins--selection-prefix))

(defun appkit-chat-ins--current-line-prefix-width ()
  "Return the display prefix width already attached to the current line."
  (let ((prefix (or (get-text-property (line-beginning-position) 'line-prefix)
                    (get-text-property (line-beginning-position) 'wrap-prefix))))
    (if (stringp prefix) (string-width prefix) 0)))

(cl-defun appkit-chat-ins-insert-right-aligned-text
    (text target-width &key face (right-align-p t) left-prefix-width
     right-edge-margin (minimum-gap 2) (overflow-newline-p t))
  "Insert TEXT at the right edge of TARGET-WIDTH and return its span.

FACE styles TEXT.  When RIGHT-ALIGN-P is nil, insert one ordinary separating
space instead.  LEFT-PREFIX-WIDTH reserves a display-only prefix which the
caller will apply after insertion.  RIGHT-EDGE-MARGIN, when numeric, keeps
TEXT that many current-face character widths from the window's right edge.
MINIMUM-GAP is the required gap between existing line content and TEXT.  If
the line cannot fit and OVERFLOW-NEWLINE-P is non-nil, place TEXT on a new
right-aligned line."
  (let* ((raw (or text ""))
         (rendered (if face (propertize raw 'face face) raw))
         (target-width (max 0 (or target-width 0)))
         (prefix-width (+ (max 0 (or left-prefix-width 0))
                          (appkit-chat-ins--current-line-prefix-width)))
         (start (point)))
    (if right-align-p
        (let* ((tail-width (string-width raw))
               (target-column (max 0 (- target-width tail-width)))
               (current-column (+ prefix-width
                                  (appkit-geometry-current-column))))
          (when (and overflow-newline-p
                     (> current-column
                        (max 0 (- target-column
                                  (max 0 (or minimum-gap 0))))))
            (insert "\n")
            (setq start (point)))
          (if (numberp right-edge-margin)
              (insert
               (propertize
                " " 'display
                `(space :align-to
                        (- right
                           (,(+ tail-width
                                (max 0 right-edge-margin))
                            . width)))))
            (appkit-geometry-insert-alignment-space target-column)))
      (insert " "))
    (insert rendered)
    (cons start (point))))

(defun appkit-chat-ins-insert-full-width-divider (label face target-width
                                                  &optional properties)
  "Insert a centered divider for LABEL spanning TARGET-WIDTH columns.

FACE is applied to the entire inserted span.  PROPERTIES is an optional plist
of additional text properties.  Return the inserted span as (START . END)."
  (let* ((open "( ")
         (close " )")
         (inner-width (+ (string-width open)
                         (string-width label)
                         (string-width close)))
         (fill-col (max 0 (or target-width 0)))
         (total-bar (max 4 (- fill-col inner-width)))
         (left-bars (/ total-bar 2))
         (right-bars (- total-bar left-bars))
         (start (point)))
    (insert (make-string left-bars ?─)
            open label close
            (make-string right-bars ?─)
            "\n")
    (add-face-text-property start (point) face t)
    (when properties
      (add-text-properties start (point) properties))
    (cons start (point))))

(defun appkit-chat-ins-insert-divider-row (text face target-width &optional properties)
  "Insert read-only divider row TEXT using FACE across TARGET-WIDTH.

PROPERTIES is appended before the standard read-only divider properties.
Return the inserted span as (START . END)."
  (appkit-chat-ins-insert-full-width-divider
   text face target-width
   (append properties
           '(read-only t
             front-sticky (read-only)
             rear-nonsticky (read-only)))))

(cl-defun appkit-chat-ins-insert-tip-row
    (text face target-width &key time time-face properties)
  "Insert a gray-tip row for TEXT in FACE across TARGET-WIDTH columns.

Without TIME this is `appkit-chat-ins-insert-divider-row'.  With TIME, as
telega's and QQ's service rows, TEXT is centered as `( TEXT )' between bars
and TIME sits at the right edge in TIME-FACE; TEXT is elided before it could
collide with TIME.  PROPERTIES apply to the whole read-only row.  Return the
inserted span as (START . END)."
  (if (not (and (stringp time) (not (string-empty-p time))))
      (appkit-chat-ins-insert-divider-row text face target-width properties)
    (let* ((width (max 0 (or target-width 0)))
           (time-width (string-width time))
           (content (truncate-string-to-width
                     text (max 1 (- width time-width 12)) nil nil "…"))
           (core (concat "( " content " )"))
           (bars (make-string
                  (max 0 (floor (- width (string-width core) time-width 8) 2)) ?─))
           (start (point)))
      (insert bars " " core " " bars)
      (add-face-text-property start (point) face t)
      (appkit-chat-ins-insert-right-aligned-text
       time width
       :face (or time-face face)
       :overflow-newline-p nil)
      (insert "\n")
      (add-text-properties
       start (point)
       (append properties
               '(read-only t front-sticky (read-only) rear-nonsticky (read-only))))
      (cons start (point)))))

(cl-defun appkit-chat-ins-insert-reaction-line
    (reactions &key prefix selected-face unselected-face line-face
     label-function selected-p-function action-function
     help-echo-function)
  "Insert one reaction chip line for REACTIONS.

PREFIX is applied with `appkit-ui-apply-line-prefix'.  SELECTED-FACE and
UNSELECTED-FACE style each reaction chip, defaulting to
`appkit-chat-reaction-selected' and `appkit-chat-reaction'.  LINE-FACE
applies to the whole inserted span.

LABEL-FUNCTION must format one reaction.  SELECTED-P-FUNCTION identifies the
current account's reactions, ACTION-FUNCTION makes chips clickable and is
called with the selected reaction, and HELP-ECHO-FUNCTION supplies hover
text.  Return the inserted span as (START . END), or nil when REACTIONS is
empty."
  (when reactions
    (unless (functionp label-function)
      (error "Appkit reaction LABEL-FUNCTION must be a function"))
    (let ((line-start (point))
          (first t))
      (dolist (reaction reactions)
        (unless first
          (insert " "))
        (setq first nil)
        (let* ((item reaction)
               (chip (funcall label-function item))
               (selected-p (and selected-p-function
                                (funcall selected-p-function item)))
               (face (if selected-p
                         (or selected-face 'appkit-chat-reaction-selected)
                       (or unselected-face 'appkit-chat-reaction)))
               (help-echo (and help-echo-function
                               (funcall help-echo-function item))))
          (if action-function
              (insert-text-button
               chip
               'follow-link t
               'face face
               'help-echo help-echo
               'action
               (lambda (_button)
                 (funcall action-function item)))
            (insert (propertize chip 'face face)))))
      (insert "\n")
      (appkit-ui-apply-line-prefix line-start (point) (or prefix "    "))
      (when line-face
        (add-face-text-property line-start (point) line-face nil))
      (cons line-start (point)))))

(defun appkit-chat-ins-media-prefix-state (prefix border-face)
  "Return effective attachment prefix state from PREFIX and BORDER-FACE."
  (cond
   ((appkit-ui-prefix-state-p prefix) prefix)
   ((stringp prefix) (appkit-ui-make-prefix-state prefix prefix))
   (t (appkit-ui-card-prefix-state :face border-face))))

(cl-defun appkit-chat-ins-insert-prefixed-line (text &key prefix face properties
                                                action help-echo)
  "Insert TEXT as one prefixed line and return its span.

PREFIX controls the display prefix.  FACE and PROPERTIES style the line.
ACTION makes its content interactive, with HELP-ECHO as the description."
  (let ((start (point)))
    (insert (or text "") "\n")
    (when (and (appkit-ui-action-p action)
               (> (point) start))
      (appkit-media-add-action-properties
       start
       (max start (1- (point)))
       action help-echo))
    (appkit-ui-apply-line-prefix start (point) (or prefix "    "))
    (when properties
      (add-text-properties start (point) properties))
    (when face
      (appkit-ui-append-face start (point) face))
    (cons start (point))))

(defun appkit-chat-ins-format-duration (seconds)
  "Format non-negative SECONDS as compact media duration text.

The value is rounded down because playback progress describes elapsed time,
not the next second.  Return \"--:--\" when SECONDS is not a finite
non-negative number."
  (if (and (numberp seconds)
           (>= seconds 0)
           (= seconds seconds))
      (let* ((whole (truncate seconds))
             (hours (/ whole 3600))
             (minutes (% (/ whole 60) 60))
             (seconds (% whole 60)))
        (if (> hours 0)
            (format "%d:%02d:%02d" hours minutes seconds)
          (format "%d:%02d" minutes seconds)))
    "--:--"))

(defun appkit-chat-ins--voice-note-state-icon (state)
  "Return the protocol-neutral control icon for voice-note STATE."
  (pcase state
    ('preparing "⋯")
    ('playing "⏸")
    ((or 'finished 'failed) "↻")
    (_ "▶")))

(defun appkit-chat-ins--voice-note-progress-bar
    (played-seconds duration-seconds width)
  "Return a WIDTH-column voice-note progress bar.

PLAYED-SECONDS is clamped to DURATION-SECONDS.  WIDTH is at least one column.
Unknown or zero durations produce an empty track."
  (let* ((width (max 1 (or width 12)))
         (duration (and (numberp duration-seconds)
                        (> duration-seconds 0)
                        (float duration-seconds)))
         (played (if (and duration (numberp played-seconds))
                     (min duration (max 0.0 (float played-seconds)))
                   0.0))
         (filled (if duration
                     (min width
                          (max 0
                               (round (* width (/ played duration)))))
                   0)))
    (concat (make-string filled ?━)
            (make-string (- width filled) ?─))))

(cl-defun appkit-chat-ins-voice-note-text
    (&key state duration-seconds played-seconds status-text (bar-width 12))
  "Return backend-neutral voice-note control text.

STATE is one of `idle', `preparing', `playing', `paused', `finished', or
`failed'.  DURATION-SECONDS and PLAYED-SECONDS describe playback progress.
STATUS-TEXT is optional adapter-supplied presentation text.  BAR-WIDTH
controls only the visual track width."
  (unless (memq state '(nil idle preparing playing paused finished failed))
    (error "Appkit voice-note state is invalid: %S" state))
  (let* ((duration (and (numberp duration-seconds)
                        (>= duration-seconds 0)
                        duration-seconds))
         (played
          (cond
           ((and (eq state 'finished) duration) duration)
           ((and (numberp played-seconds) (>= played-seconds 0))
            (if duration (min played-seconds duration) played-seconds))
           (t 0)))
         (base
          (format "%s %s %s / %s"
                  (appkit-chat-ins--voice-note-state-icon (or state 'idle))
                  (appkit-chat-ins--voice-note-progress-bar
                   played duration bar-width)
                  (appkit-chat-ins-format-duration played)
                  (appkit-chat-ins-format-duration duration))))
    (if (and (stringp status-text) (not (string-empty-p status-text)))
        (concat base "  " status-text)
      base)))

(cl-defun appkit-chat-ins-insert-voice-note
    (&key state duration-seconds played-seconds status-text (bar-width 12)
     prefix face properties action help-echo)
  "Insert one protocol-neutral interactive voice-note control.

The backend supplies semantic STATE, DURATION-SECONDS, PLAYED-SECONDS, and an
ACTION.  Appkit owns the control icon, BAR-WIDTH progress track, duration
formatting, click target, PREFIX, and FACE styling.  STATUS-TEXT is optional
presentation text for states such as preparation or failure.  PROPERTIES and
HELP-ECHO decorate the inserted span.  Return the inserted span."
  (appkit-chat-ins-insert-prefixed-line
   (appkit-chat-ins-voice-note-text
    :state state
    :duration-seconds duration-seconds
    :played-seconds played-seconds
    :status-text status-text
    :bar-width bar-width)
   :prefix prefix
   :face face
   :properties properties
   :action action
   :help-echo help-echo))

(defun appkit-chat-ins-media-kind-tag (kind)
  "Return human-oriented header tag string for attachment KIND."
  (pcase kind
    ((or 'photo 'image) "[image]")
    ('video "[video]")
    ('audio "[audio]")
    ('sticker "[sticker]")
    ('forward "[forward]")
    (_ "[file]")))

(defun appkit-chat-ins-media-detail-text (details)
  "Return formatted header detail string for DETAILS list."
  (if details
      (format " (%s)" (string-join details ", "))
    ""))

(defun appkit-chat-ins--byte-count (value)
  "Return VALUE as a non-negative integer byte count, or nil."
  (cond
   ((and (integerp value) (>= value 0)) value)
   ((and (numberp value) (>= value 0) (= value value))
    (truncate value))
   ((and (stringp value) (string-match-p "\\`[0-9]+\\'" value))
    (string-to-number value))
   (t nil)))

(defun appkit-chat-ins-transfer-measure (progress bytes-done bytes-total)
  "Return compact transfer measure text, or nil.

BYTES-DONE and BYTES-TOTAL may be integers or decimal strings.  When both
are known the text is `DONE/TOTAL'.  PROGRESS is used as a 0-1 percent
only when byte counts are absent."
  (let ((done (or (appkit-chat-ins--byte-count bytes-done)
                  (and (stringp bytes-done)
                       (not (string-empty-p bytes-done))
                       bytes-done)))
        (total (or (appkit-chat-ins--byte-count bytes-total)
                   (and (stringp bytes-total)
                        (not (string-empty-p bytes-total))
                        bytes-total))))
    (cond
     ((and done total) (format "%s/%s" done total))
     (done (format "%s" done))
     ((and (numberp progress) (<= 0 progress) (<= progress 1))
      (format "%d%%" (round (* 100 progress)))))))

(defun appkit-chat-ins--transfer-ratio (progress bytes-done bytes-total)
  "Return a 0-1 ratio from BYTES-DONE/BYTES-TOTAL or PROGRESS."
  (or (let ((done (appkit-chat-ins--byte-count bytes-done))
            (total (appkit-chat-ins--byte-count bytes-total)))
        (when (and done total (> total 0))
          (min 1.0 (max 0.0 (/ (float done) (float total))))))
      (and (numberp progress)
           (<= 0 progress)
           (<= progress 1)
           (float progress))))

(cl-defun appkit-chat-ins-transfer-text
    (&key direction state progress bytes-done bytes-total (bar-width 10))
  "Return protocol-neutral transfer control text, or nil.

DIRECTION is `upload' or `download'.  STATE is `idle', `active',
`paused', or `failed'.  PROGRESS is an optional 0-1 float.  BYTES-DONE
and BYTES-TOTAL are optional integer or decimal-string counts.  BAR-WIDTH
is the track width.  The bar uses `+' for upload and `=' for download; a
paused transfer uses a pause tip.  Clients own what the ratio means."
  (unless (memq direction '(upload download))
    (error "Appkit transfer direction is invalid: %S" direction))
  (unless (memq state '(nil idle active paused failed))
    (error "Appkit transfer state is invalid: %S" state))
  (let* ((state (or state 'idle))
         (ratio (appkit-chat-ins--transfer-ratio
                 progress bytes-done bytes-total))
         (measure (appkit-chat-ins-transfer-measure
                   progress bytes-done bytes-total))
         (show-bar (memq state '(active paused)))
         (filled (cons (if (eq direction 'upload) ?+ ?=)
                       (if (eq state 'paused) ?⏸ ?>)))
         (bar (and show-bar
                   (appkit-ui-progress-bar ratio bar-width filled ?\s))))
    (cond
     ((and bar measure) (format "[%s] %s" bar measure))
     (bar (format "[%s]" bar))
     (measure measure)
     (t nil))))

(cl-defun appkit-chat-ins-insert-transfer
    (&key direction state progress bytes-done bytes-total
     action action-label help-echo prefix face properties
     (bar-width 10))
  "Insert one protocol-neutral transfer control line.

DIRECTION, STATE, PROGRESS, BYTES-DONE, BYTES-TOTAL, and BAR-WIDTH are
as in `appkit-chat-ins-transfer-text'.  ACTION is an optional
Appkit UI action shown as ACTION-LABEL, defaulting to Cancel when
STATE is `active' and Download otherwise.  PREFIX, FACE, PROPERTIES, and
HELP-ECHO decorate the line.  Return the inserted span, or nil when the
control is empty."
  (let* ((text (appkit-chat-ins-transfer-text
                :direction direction
                :state state
                :progress progress
                :bytes-done bytes-done
                :bytes-total bytes-total
                :bar-width bar-width))
         (label
          (and (appkit-ui-action-p action)
               (or action-label
                   (if (eq state 'active) "Cancel" "Download"))))
         (start (point)))
    (when (or text label)
      (when text
        (insert text))
      (when label
        (when text
          (insert "  "))
        (appkit-ui-insert-action-button
         (format "[%s]" label)
         action
         :face face
         :help-echo (or help-echo label)))
      (insert "\n")
      (appkit-ui-apply-line-prefix start (point) (or prefix "    "))
      (when properties
        (add-text-properties start (point) properties))
      (when (and face text)
        (appkit-ui-append-face start (+ start (length text)) face))
      (cons start (point)))))

(defun appkit-chat-ins-media-transfer-status-text (state)
  "Return compact transfer status text for normalized media STATE.

STATE uses the shared `:status', `:path', and `:error' plist shape already
returned by both client media adapters.  Ordinary remote media has
no status line; only active, local, or failed transfer state occupies timeline
space."
  (let ((status (plist-get state :status))
        (path (plist-get state :path))
        (error-text (plist-get state :error)))
    (pcase status
      ('downloading "downloading…")
      ('downloaded
       (if (and (stringp path) (not (string-empty-p path)))
           (format "local: %s" (file-name-nondirectory path))
         "downloaded"))
      ('error
       (if (and (stringp error-text) (not (string-empty-p error-text)))
           (format "download failed: %s"
                   (truncate-string-to-width error-text 68 nil nil t))
         "download failed"))
      (_ nil))))

(cl-defun appkit-chat-ins-insert-media-status-line (status &key prefix face)
  "Insert compact media STATUS using PREFIX and FACE."
  (when (and (stringp status) (not (string-empty-p status)))
    (appkit-chat-ins-insert-prefixed-line
     status
     :prefix (or prefix "    ")
     :face face)))

(cl-defun appkit-chat-ins-insert-media-card
    (&key kind title details meta status transfer prefix border-face
     title-face meta-face properties context open-action
     open-help-echo body-inserter body-before-status)
  "Insert one backend-neutral compact media card.

KIND, TITLE, DETAILS, META, and STATUS describe presentation only.
TRANSFER is an optional plist for `appkit-chat-ins-insert-transfer'.
CONTEXT is a `appkit-media-card-context-create' value stored as a text
property across the card, so message transients can target the exact
attachment/segment at point.  PREFIX supplies a string or mutable prefix
state; BORDER-FACE styles the default card border when PREFIX is absent.
TITLE-FACE and META-FACE style the corresponding rows.
OPEN-ACTION defaults to the context's open callback.  BODY-INSERTER, when
non-nil, receives the mutable prefix-state and inserts previews, captions, or
stateful controls owned by the client adapter.  PROPERTIES are applied across
the final card span.  With BODY-BEFORE-STATUS, insert the body ahead of
the transfer and status rows."
  (let* ((card-start (point))
         (prefix-state (appkit-chat-ins-media-prefix-state prefix border-face))
         (details (delq nil (copy-sequence (or details '()))))
         (meta-text (cond
                     ((stringp meta) meta)
                     ((listp meta) (string-join (delq nil (copy-sequence meta)) "  "))
                     (t nil)))
         (action (or open-action (plist-get context :open-action))))
    (appkit-chat-ins-insert-prefixed-line
     (format "%s %s%s"
             (appkit-chat-ins-media-kind-tag kind)
             (or title "media")
             (appkit-chat-ins-media-detail-text details))
     :prefix prefix-state
     :face title-face
     :action action
     :help-echo (or open-help-echo "Open media"))
    (when (and (stringp meta-text) (not (string-empty-p meta-text)))
      (appkit-chat-ins-insert-prefixed-line
       meta-text
       :prefix prefix-state
       :face meta-face))
    (when (and body-before-status body-inserter)
      (funcall body-inserter prefix-state))
    (when (and transfer (listp transfer))
      (apply #'appkit-chat-ins-insert-transfer
             :prefix prefix-state :face meta-face transfer))
    (appkit-chat-ins-insert-media-status-line
     status
     :prefix prefix-state
     :face meta-face)
    (when (and (not body-before-status) body-inserter)
      (funcall body-inserter prefix-state))
    (when properties
      (add-text-properties card-start (point) properties))
    (when context
      (add-text-properties
       card-start (point)
       (list appkit-media-card-context-property context)))
    (cons card-start (point))))

(provide 'appkit-chat-ins)

;;; appkit-chat-ins.el ends here
