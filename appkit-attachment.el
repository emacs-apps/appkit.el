;;; appkit-attachment.el --- Local files staged for sending  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; An attachment is a file a composer intends to send: the local file, the
;; name and media type it goes out under and, once uploaded, the value the
;; server knows it by.  An attachment restored from a server draft may have
;; only the server's value and no local file.
;;
;; A composer holds attachments as the payloads of input objects, so an
;; attachment is removed, moved and restored with ordinary editing commands.
;; The same attachment object stays shared between the draft and a captured
;; submission, which is how an upload done once is remembered for a retry.
;;
;; A file picked by the user stays the user's.  A private copy written from
;; bytes is deleted when its owner ends: the buffer that staged it, or the App
;; or Surface the composer names when its sends outlive the buffer.

;;; Code:

(require 'cl-lib)
(require 'mailcap)
(require 'subr-x)
(require 'appkit-core)
(require 'appkit-input-object)
(require 'appkit-media-image)
(require 'appkit-media-resource)

(cl-defstruct (appkit-attachment
               (:constructor appkit-attachment--create)
               (:copier nil))
  "A file staged for sending."
  (file nil :read-only t :documentation "Absolute local file name, or nil.")
  (name nil :read-only t :documentation "File name it is sent under.")
  (media-type nil :read-only t :documentation "Internet media type.")
  (size nil :read-only t :documentation "Size in bytes, or nil.")
  (width nil :read-only t :documentation "Pixel width of an image, or nil.")
  (height nil :read-only t :documentation "Pixel height of an image, or nil.")
  (description nil :documentation "Alternative text, or nil.")
  (remote nil :documentation "Client value naming the uploaded bytes, or nil.")
  (options nil :documentation "Client property list."))

(defun appkit-attachment-kind (attachment)
  "Return `image', `video', `audio' or `file' for ATTACHMENT's media type."
  (pcase (appkit-attachment-media-type attachment)
    ((rx bos "image/") 'image)
    ((rx bos "video/") 'video)
    ((rx bos "audio/") 'audio)
    (_ 'file)))

;;;; Staging

(cl-defun appkit-attachment-from-file (file &key name media-type)
  "Return an attachment for the readable local FILE.

NAME defaults to FILE's base name.  MEDIA-TYPE defaults to the type found in
an image header, then to the type of NAME's extension, then to
\"application/octet-stream\"."
  (let* ((file (expand-file-name file))
         (name (or name (file-name-nondirectory file))))
    (unless (and (not (file-remote-p file))
                 (appkit-media-readable-file-p file))
      (user-error "Attachment is not a readable local file: %s" name))
    (when (or (string-empty-p name) (string-match-p "[[:cntrl:]]" name))
      (user-error "Attachment file name is invalid"))
    (let* ((media-type
            (or media-type
                (appkit-media-image-mime-type file)
                (mailcap-extension-to-mime
                 (downcase (or (file-name-extension name) "")))
                "application/octet-stream"))
           (dimensions
            (and (string-prefix-p "image/" media-type)
                 (appkit-media--image-header-size file))))
      (appkit-attachment--create
       :file file
       :name name
       :media-type media-type
       :size (file-attribute-size (file-attributes file))
       :width (car dimensions)
       :height (cdr dimensions)))))

(cl-defun appkit-attachment-from-remote
    (remote &key name media-type size width height)
  "Return an attachment the server already stores as REMOTE, with no local file.
NAME, MEDIA-TYPE, SIZE, WIDTH and HEIGHT describe it as far as they are known."
  (appkit-attachment--create
   :remote remote
   :name (or name (format "%s" remote))
   :media-type (or media-type "application/octet-stream")
   :size size
   :width width
   :height height))

(defvar-local appkit-attachment--private-files nil
  "Private attachment files that are deleted with the current buffer.")
(put 'appkit-attachment--private-files 'permanent-local t)

(defun appkit-attachment--delete-private-files ()
  "Delete the private attachment files of the current buffer."
  (mapc #'appkit-attachment--delete-file appkit-attachment--private-files)
  (setq appkit-attachment--private-files nil))

(put 'appkit-attachment--delete-private-files 'permanent-local-hook t)

(defun appkit-attachment--delete-file (file)
  "Delete the private attachment FILE."
  (ignore-errors (delete-file file)))

(cl-defun appkit-attachment-from-bytes (bytes suffix &key name media-type owner)
  "Return an attachment for unibyte BYTES, written to a private file.

The file name ends in SUFFIX.  The file is deleted when OWNER, an App or
Surface, stops.  Without OWNER it belongs to the current buffer and is deleted
when that buffer is killed, after any running operation of the buffer was
cancelled.  NAME and MEDIA-TYPE are as in `appkit-attachment-from-file'."
  (let ((file (make-temp-file "appkit-attachment-" nil suffix))
        (coding-system-for-write 'no-conversion))
    (if owner
        (appkit-register-handle owner 'appkit-attachment file
                                #'appkit-attachment--delete-file)
      (push file appkit-attachment--private-files)
      (add-hook 'kill-buffer-hook #'appkit-attachment--delete-private-files 90 t))
    (write-region bytes nil file nil 'silent)
    (appkit-attachment-from-file file
                                 :name name
                                 :media-type media-type)))

(cl-defun appkit-attachment-clipboard (&key owner)
  "Return the clipboard as a list of attachments.

Clipboard files stay the user's.  A clipboard image becomes one attachment
backed by a private file of OWNER, as in `appkit-attachment-from-bytes'."
  (let ((source (appkit-media-clipboard-source)))
    (if-let* ((files (plist-get source :files)))
        (mapcar #'appkit-attachment-from-file files)
      (let ((suffix (plist-get source :suffix)))
        (list (appkit-attachment-from-bytes
               (plist-get source :data) suffix
               :name (concat "clipboard" suffix)
               :media-type (plist-get source :mime-type)
               :owner owner))))))

;;;; Presentation

(defun appkit-attachment-label (attachment &optional kind)
  "Return a one-line description of ATTACHMENT: kind, name and size.
KIND, a symbol, names the kind the protocol sends it as; it defaults to
`appkit-attachment-kind'."
  (let ((size (appkit-attachment-size attachment)))
    (format "[%s] %s%s"
            (capitalize (symbol-name (or kind (appkit-attachment-kind attachment))))
            (appkit-attachment-name attachment)
            (if size (concat " · " (file-size-human-readable size)) ""))))

(defun appkit-attachment-string (attachment &optional kind)
  "Return the visible text of ATTACHMENT in a composer.
An image shows a one-line thumbnail before its label.  KIND is as in
`appkit-attachment-label'."
  (concat
   (when-let* (((eq (appkit-attachment-kind attachment) 'image))
               (file (appkit-attachment-file attachment))
               (image (appkit-media-one-line-preview-image-from-file file)))
     (concat (appkit-media-one-line-image-display-string image "▧") " "))
   (appkit-attachment-label attachment kind)))

;;;; Input objects

(defun appkit-attachment-insert (attachment)
  "Insert ATTACHMENT at point as an input object."
  (appkit-input-object-insert (appkit-attachment-string attachment) attachment))

(defun appkit-attachment-list (string)
  "Return the attachments among the input objects of STRING, in order."
  (cl-loop for (payload . _) in (appkit-input-object-segments string)
           when (appkit-attachment-p payload)
           collect payload))

(provide 'appkit-attachment)

;;; appkit-attachment.el ends here
