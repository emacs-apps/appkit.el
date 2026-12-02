;;; appkit-chat-avatar.el --- Shared one- and two-line chat avatars  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; Telega renders a chat avatar as two image slices: the upper slice prefixes
;; the sender heading and the lower slice prefixes the first content row.  This
;; module exposes that geometry as protocol-neutral prefix strings so chat
;; clients can share the same layout through `appkit-ui' prefix states.
;; Single-line identity images use character-relative sizing for lists, prompts,
;; and annotations, independently of their cached acquisition geometry.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'appkit-media-image)
(require 'appkit-geometry)

(defun appkit-chat-avatar-line-pixel-height ()
  "Return current line height including buffer or frame line spacing."
  (appkit-geometry-default-line-pixel-height t))


(defun appkit-chat-avatar--render-frame ()
  "Return an image-capable frame used to render avatars."
  (or (appkit-media-image-capable-frame (current-buffer))
      (appkit-geometry-display-frame (current-buffer))
      (selected-frame)))

(defun appkit-chat-avatar-two-line-pixel-size ()
  "Return the pixel size of an avatar occupying exactly two text lines."
  (* 2 (appkit-chat-avatar-line-pixel-height)))

(defun appkit-chat-avatar--pixel-size-p (size)
  "Whether SIZE is a positive integer pixel pair."
  (and (consp size)
       (integerp (car size)) (integerp (cdr size))
       (> (min (car size) (cdr size)) 0)))

(defun appkit-chat-avatar--size (image &optional aspect-only)
  "Return IMAGE's (WIDTH . HEIGHT) on its render frame, or nil.
When ASPECT-ONLY is non-nil, only the ratio of the two axes is needed."
  (when (eq (car-safe image) 'image)
    (let* ((frame (appkit-chat-avatar--render-frame))
           (props (cdr image))
           (intrinsic (plist-get props :appkit-media-intrinsic-size))
           (width (plist-get props :width))
           (height (plist-get props :height)))
      (cond
       ((and intrinsic
             (not (and (appkit-media-inline-image-rendering-available-p frame)
                       (image-type-available-p (plist-get props :type)))))
        nil)
       ((and (appkit-chat-avatar--pixel-size-p intrinsic)
             (equal (plist-get props :scale) 1.0)
             (not (or (plist-get props :crop) (plist-get props :margin) (plist-get props :relief)
                      (plist-get props :rotation) (plist-get props :max-width)
                      (plist-get props :max-height)))
             (or aspect-only (and (null width) (null height))
                 (appkit-chat-avatar--pixel-size-p (cons width height))))
        (if (and width (not aspect-only)) (cons width height) intrinsic))
       (t (let ((size (ignore-errors (image-size image t frame))))
            (and (appkit-chat-avatar--pixel-size-p size) size)))))))

(defun appkit-chat-avatar--with-height (image height)
  "Return IMAGE at HEIGHT, or nil if its backing pixels are unavailable."
  (when (eq (car-safe image) 'image)
    ;; Snapshotting a static Canvas requires a live native pixel store.
    (ignore-errors (appkit-media-image-with-height image height))))

(defun appkit-chat-avatar--square-image (image pixel-size)
  "Size both axes of IMAGE to PIXEL-SIZE, preserving its Canvas pixels."
  (when-let* ((sized (appkit-chat-avatar--with-height image pixel-size)))
    (setf (plist-get (cdr sized) :width) pixel-size
          (plist-get (cdr sized) :ascent) 'center)
    sized))

(defun appkit-chat-avatar-resize-image (image pixel-size)
  "Return renderable IMAGE normalized to square PIXEL-SIZE.
Both axes are set so non-square avatars cannot destabilize row geometry."
  (when-let* ((sized (appkit-chat-avatar--square-image image pixel-size))
              ((appkit-chat-avatar--size sized)))
    sized))

(defun appkit-chat-avatar--fit-text (text width)
  "Return TEXT truncated or padded to exactly WIDTH columns."
  (let* ((target (max 1 width))
         (trimmed (truncate-string-to-width (or text "") target nil nil ""))
         (trim-width (string-width trimmed)))
    (if (< trim-width target)
        (concat trimmed (make-string (- target trim-width) ?\s))
      trimmed)))

(defun appkit-chat-avatar-image-char-width (image &optional pixel-width)
  "Return IMAGE's rendered width in text columns, using PIXEL-WIDTH if known."
  (let ((declared (plist-get (cdr-safe image) :appkit-chat-avatar-char-width)))
    (if (and (integerp declared) (> declared 0))
        declared
      (let ((pixels (or pixel-width (car-safe (appkit-chat-avatar--size image)) 0)))
        (max 1 (ceiling pixels (appkit-geometry-column-pixel-width)))))))

(defun appkit-chat-avatar-one-line-string (image fallback)
  "Return avatar IMAGE displayed at one current text line, or FALLBACK.

Character-relative sizing follows text zoom without changing the cached
descriptor.  Preserve the source aspect ratio and fit the underlying text
to the rendered width; add no visible padding or separator."
  (or (when-let* ((render-image (appkit-chat-avatar--with-height image (appkit-media-ch-height-spec 1))))
        (let ((properties (cdr render-image)))
          (dolist (property '(:width :max-width :max-height :appkit-chat-avatar-char-width))
            (cl-remf properties property))
          (setq properties (plist-put properties :scale 1.0))
          (setcdr render-image properties)
          (when-let* ((size (appkit-chat-avatar--size render-image t)))
            ;; `image-size' measures ch units at frame scale, not text zoom.
            (let ((columns (max 1 (ceiling (* (car size) (appkit-geometry-default-line-pixel-height))
                                           (* (cdr size) (appkit-geometry-column-pixel-width))))))
              (appkit-media-image-display-string
               render-image (appkit-chat-avatar--fit-text fallback columns))))))
      fallback))

(defun appkit-chat-avatar--slice-string (image text top height)
  "Display HEIGHT pixels of IMAGE starting at TOP in TEXT."
  (propertize text 'display (list (list 'slice 0 top 1.0 height) image)
              'rear-nonsticky '(display)))

(defun appkit-chat-avatar--pixel-spacer-string (columns pixel-width)
  "Return fallback text spanning COLUMNS columns.

On graphical displays it occupies exactly PIXEL-WIDTH pixels."
  (let ((text (make-string (max 1 columns) ?\u00a0)))
    (if (and (display-graphic-p (appkit-chat-avatar--render-frame))
             (numberp pixel-width)
             (> pixel-width 0))
        (propertize text
                    'display `(space :width (,(round pixel-width)))
                    'rear-nonsticky '(display))
      text)))

(defun appkit-chat-avatar--pad-prefix (prefix width)
  "Right-pad PREFIX so it occupies WIDTH columns."
  (let* ((text (or prefix ""))
         (target (max 0 width))
         (current (max 0 (string-width text))))
    (if (< current target)
        (concat text (make-string (- target current) ?\s))
      text)))

(cl-defun appkit-chat-avatar-prefixes
    (image fallback &key pixel-size resize slice-height)
  "Return telega-style prefixes for a two-line chat avatar.

The result is a plist containing `:header', `:first-body', and `:rest-body'.
IMAGE is split between the heading and first body line; later lines receive a
same-width blank prefix.  FALLBACK occupies the heading while IMAGE is absent.
When RESIZE is non-nil, resize IMAGE to square PIXEL-SIZE before slicing."
  (let* ((fallback-text (if (and (stringp fallback)
                                 (not (string-empty-p fallback)))
                            fallback
                          "@"))
         (sized (if resize
                    (appkit-chat-avatar--square-image
                     image (or pixel-size (appkit-chat-avatar-two-line-pixel-size)))
                  image))
         (size (appkit-chat-avatar--size sized)))
    (if size
        (let* ((pixel-width (car size))
               (height (cdr size))
               (width (appkit-chat-avatar-image-char-width sized pixel-width))
               (split (or slice-height (plist-get (cdr sized) :appkit-chat-avatar-slice-height)
                          (max 1 (floor height 2))))
               (header (concat (appkit-chat-avatar--slice-string
                                sized (appkit-chat-avatar--fit-text fallback-text width) 0 (min split height))
                               " "))
               (first-body (concat (appkit-chat-avatar--slice-string
                                    sized (make-string width ?\u00a0) split (max 1 (min split (- height split))))
                                   " "))
               (normalized-width (max (1+ width)
                                      (string-width header)
                                      (string-width first-body)))
               (rest-body
                (concat
                 (appkit-chat-avatar--pixel-spacer-string width pixel-width)
                 " ")))
          (list :header (appkit-chat-avatar--pad-prefix
                         header normalized-width)
                :first-body (appkit-chat-avatar--pad-prefix
                             first-body normalized-width)
                :rest-body rest-body))
      (let* ((expected-image-width
              (and (numberp pixel-size)
                   (> pixel-size 0)
                   (ceiling (/ (float pixel-size)
                               (float (appkit-geometry-column-pixel-width))))))
             (image-width (max 1
                               (string-width fallback-text)
                               (or expected-image-width 0)))
             (width (1+ image-width))
             (rest-body (make-string width ?\s)))
        (list :header (appkit-chat-avatar--pad-prefix
                       (concat (appkit-chat-avatar--fit-text
                                fallback-text image-width)
                               " ")
                       width)
              :first-body rest-body
              :rest-body rest-body)))))

(provide 'appkit-chat-avatar)
;;; appkit-chat-avatar.el ends here
