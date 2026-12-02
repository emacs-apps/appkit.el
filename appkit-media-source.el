;;; appkit-media-source.el --- Canonical media resources and source classification  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; Applications adapt their wire objects into a resource containing file,
;; url, name and mime-type. Resolve names and classify sources here.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'appkit-media-file)
(require 'appkit-media-image)

(defconst appkit-media--cache-extensions
  (append (mapcan (lambda (format) (copy-sequence (cddr format)))
                  appkit-media-image-formats)
          '("img"))
  "Media cache extension candidates.")

(defconst appkit-media-resource-keys '(file url name mime-type)
  "Keys accepted in a canonical appkit media resource.")

(defun appkit-media-url-present-p (url)
  "Return non-nil when URL is a non-empty string."
  (and (stringp url)
       (not (string-empty-p url))))

(defun appkit-media-https-url-p (url)
  "Return non-nil when URL is a curl-config-safe HTTPS URL.

The authority must contain a host and no credentials.  Literal whitespace,
control characters, quotes, and backslashes are rejected before URL parsing
because Plz 0.9 serializes request data through curl's stdin config format."
  (and (appkit-media-url-present-p url)
       (not (string-match-p "[[:space:]\"\\\\]" url))
       (condition-case nil
           (let ((parsed (url-generic-parse-url url)))
             (and (string-equal (url-type parsed) "https")
                  (stringp (url-host parsed))
                  (not (string-empty-p (url-host parsed)))
                  (null (url-user parsed))
                  (null (url-password parsed))))
         (error nil))))

(defun appkit-media--local-or-https-source-p (source)
  "Return non-nil when SOURCE is an existing local file or HTTPS URL."
  (or (appkit-media-https-url-p source)
      (appkit-media-file-present-p source)))

(defun appkit-media-url-filename (url)
  "Extract a best-effort filename from URL."
  (let* ((base (car (split-string (or url "") "[?#]")))
         (name (file-name-nondirectory base)))
    (and (appkit-media-url-present-p name) name)))

(defun appkit-media-image-file-name-p (filename)
  "Return non-nil when FILENAME looks like an image file."
  (when (stringp filename)
    (let ((ext (file-name-extension (downcase (car (split-string filename "[?#]"))))))
      (and (not (equal ext "img")) (member ext appkit-media--cache-extensions)))))

(defun appkit-media-video-file-name-p (filename)
  "Return non-nil when FILENAME looks like a video file."
  (and (stringp filename)
       (string-match-p
        (rx "." (or "mp4" "mov" "mkv" "webm" "avi" "flv" "m4v")
            string-end)
        (downcase (car (split-string filename "[?#]"))))))

(defun appkit-media-resource-normalize (resource)
  "Validate RESOURCE and return a fresh canonical media resource.

RESOURCE must be an alist whose keys are drawn exclusively from
`appkit-media-resource-keys'.  Each key may occur at most once and each value
must be nil or a non-empty string.  Nil entries are omitted from the returned
alist.  This function deliberately does not translate backend field names;
applications must perform that adaptation at their protocol boundary."
  (unless (listp resource)
    (error "Appkit media resource must be an alist: %S" resource))
  (let (seen normalized)
    (dolist (entry resource)
      (unless (and (consp entry)
                   (memq (car entry) appkit-media-resource-keys))
        (error "Non-canonical appkit media resource entry: %S" entry))
      (let ((key (car entry))
            (value (cdr entry)))
        (when (memq key seen)
          (error "Duplicate appkit media resource key: %S" key))
        (push key seen)
        (unless (or (null value)
                    (and (stringp value) (not (string-empty-p value))))
          (error "Appkit media resource %S must be a non-empty string: %S"
                 key value))
        (when value
          (push (cons key value) normalized))))
    (setq normalized (nreverse normalized))
    (unless (alist-get 'mime-type normalized)
      (when-let* ((mime (appkit-media--resource-lottie-mime normalized)))
        (setf (alist-get 'mime-type normalized) mime)))
    normalized))

(cl-defun appkit-media-resource-create (&key file url name mime-type)
  "Construct a canonical media resource.

FILE and URL identify local and remote representations.  NAME is a display
and filename hint, and MIME-TYPE is an optional Internet media type.  Values
must be nil or non-empty strings.  At least one source is required only by
operations that transfer or open the resource."
  (appkit-media-resource-normalize
   `((file . ,file)
     (url . ,url)
     (name . ,name)
     (mime-type . ,mime-type))))

(defun appkit-media--resource-lottie-mime (resource)
  "Return the Lottie media type declared or detected for RESOURCE."
  (let* ((mime (downcase (or (alist-get 'mime-type resource) "")))
         (file (alist-get 'file resource))
         (name (or (alist-get 'name resource) (alist-get 'url resource) file "")))
    (cond ((member mime '("application/lottie+json" "application/zip+dotlottie")) mime)
          ((string-match-p "\\.lottie\\(?:[?#].*\\)?\\'" (downcase name))
           "application/zip+dotlottie")
          ((and file (appkit-media-file-present-p file))
           (let ((probe (appkit-media-image-probe file t)))
             (when (eq (plist-get probe :format) 'lottie)
               (plist-get probe :mime)))))))

(defun appkit-media-resource-source-format (resource)
  "Return `lottie' for local Lottie content or declared Lottie RESOURCE."
  (when (appkit-media--resource-lottie-mime resource) 'lottie))

(defun appkit-media-resource-name (resource)
  "Return the best filename hint from canonical RESOURCE."
  (let* ((resource (appkit-media-resource-normalize resource))
         (file (alist-get 'file resource)))
    (or (alist-get 'name resource)
        (and file (file-name-nondirectory file))
        (appkit-media-url-filename (alist-get 'url resource)))))

(defun appkit-media--validate-kind (kind)
  "Return KIND when it is a supported semantic media kind."
  (unless (memq kind '(image video file))
    (error "Appkit media kind must be image, video, or file: %S" kind))
  kind)

(defun appkit-media-resource-kind (resource &optional kind)
  "Return explicit KIND or infer a supported kind from canonical RESOURCE.

The only valid results are `image', `video', and `file'."
  (let* ((resource (appkit-media-resource-normalize resource))
         (name (appkit-media-resource-name resource))
         (mime-type (downcase (or (alist-get 'mime-type resource) ""))))
    (appkit-media--validate-kind
     (or kind
         (cond
          ((appkit-media-resource-source-format resource) 'image)
          ((string-prefix-p "video/" mime-type) 'video)
          ((string-prefix-p "image/" mime-type) 'image)
          ((appkit-media-video-file-name-p name) 'video)
          ((appkit-media-image-file-name-p name) 'image)
          (t 'file))))))

(provide 'appkit-media-source)

;;; appkit-media-source.el ends here
