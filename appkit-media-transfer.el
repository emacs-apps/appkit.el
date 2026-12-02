;;; appkit-media-transfer.el --- Atomic media transfers and file caching  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; Coalesce identical acquisitions, schedule remote requests and publish
;; validated files from private staging directories beside the target.

;;; Code:

(require 'cl-lib)
(require 'plz)
(require 'seq)
(require 'subr-x)
(require 'appkit-media-source)
(require 'video-source)

(defcustom appkit-media-transfer-concurrency 6
  "Maximum number of shared media transfers active at once."
  :type 'integer
  :group 'appkit-media)

(defconst appkit-media-image-accept-headers
  '(("Accept" . "image/png,image/webp,image/*;q=0.8,*/*;q=0.1"))
  "HTTP headers used when acquiring image previews.")

(defvar appkit-media--pending-transfers nil
  "FIFO list of remote media transfers waiting to start.")

(defvar appkit-media--pending-transfer-tail nil
  "Last cons of the pending transfer FIFO.")

(defvar appkit-media--active-transfer-count 0
  "Number of remote media transfers currently active.")

(defvar appkit-media--scheduling-transfers-p nil
  "Non-nil while the shared media transfer scheduler is running.")

(defvar appkit-media--inflight-transfers (make-hash-table :test #'equal)
  "Remote resource transfers indexed by their absolute target filename.")

(cl-defstruct (appkit-media--transfer
               (:constructor appkit-media--transfer-create))
  "One atomic remote transfer and all of its interested callers."
  target
  request
  staging-directory
  part-file
  listeners
  process
  active-p
  done-p)

(cl-defstruct (appkit-media--transfer-handle
               (:constructor appkit-media--transfer-handle-create))
  "One caller's independently cancelable interest in a remote transfer."
  transfer
  success
  error
  done-p)

(defun appkit-media-transfer-p (object)
  "Return non-nil when OBJECT is an appkit media transfer handle."
  (appkit-media--transfer-handle-p object))

(defun appkit-media--validate-headers (headers)
  "Return HEADERS after validating their curl-config-safe syntax."
  (unless (listp headers)
    (error "Appkit media headers must be an alist"))
  (dolist (header headers)
    (let ((name (and (consp header) (car header)))
          (value (and (consp header) (cdr header))))
      (unless (and (stringp name)
                   (string-match-p
                    "\\`[!#$%&'*+.^_`|~0-9A-Za-z-]+\\'" name)
                   (stringp value)
                   (not (string-match-p "[[:cntrl:]\"\\\\]" value)))
        (error "Appkit media header is unsafe: %S" header))))
  headers)

(defun appkit-media-image-cache-existing-file (cache-base)
  "Return an existing image cache file rooted at CACHE-BASE, or nil."
  (seq-find
   #'file-exists-p
   (mapcar (lambda (extension) (format "%s.%s" cache-base extension))
           appkit-media--cache-extensions)))

(defun appkit-media--delete-open-cache-files (cache-base &optional keep)
  "Delete cached media files rooted at CACHE-BASE except KEEP."
  (dolist (extension appkit-media--cache-extensions)
    (let ((file (format "%s.%s" cache-base extension)))
      (when (and (file-exists-p file)
                 (not (and keep
                           (string-equal (expand-file-name file)
                                         (expand-file-name keep)))))
        (ignore-errors (delete-file file))))))

(defun appkit-media--read-file-prefix (file limit)
  "Return up to LIMIT literal bytes from FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 limit)
    (buffer-string)))

(defun appkit-media-transfer-http-status (reason)
  "Return the HTTP status attached to transfer failure REASON, if available."
  (and (stringp reason) (> (length reason) 0)
       (get-text-property 0 'appkit-media-http-status reason)))

(defun appkit-media--async-error-text (error-data)
  "Return a readable message for asynchronous ERROR-DATA."
  (cond
   ((plz-error-p error-data)
    (if-let* ((response (plz-error-response error-data))
              (status (plz-response-status response)))
        (propertize (format "HTTP %s" status) 'appkit-media-http-status status)
      (or (plz-error-message error-data) (format "Transfer failed: %s" (plz-error-curl-error error-data)))))
   ((stringp error-data) error-data)
   (t (condition-case nil
          (error-message-string error-data)
        ((error quit) (format "%s" error-data))))))

(defun appkit-media--transfer-staging (target)
  "Create and return an exclusive staging directory beside TARGET."
  (let* ((directory (or (file-name-directory target) default-directory))
         (prefix (expand-file-name
                  (format ".%s.part-" (file-name-nondirectory target))
                  directory)))
    (make-temp-file prefix t)))

(defun appkit-media--cleanup-transfer (transfer)
  "Delete partial state belonging to TRANSFER."
  (when-let* ((part (appkit-media--transfer-part-file transfer)))
    (when (file-exists-p part)
      (ignore-errors (delete-file part))))
  (when-let* ((directory
               (appkit-media--transfer-staging-directory transfer)))
    (when (file-directory-p directory)
      (ignore-errors (delete-directory directory t)))))

(defun appkit-media--invoke-transfer-callback (callback side value)
  "Invoke CALLBACK for SIDE with VALUE while isolating errors and quits."
  (when (functionp callback)
    (condition-case err
        (funcall callback value)
      ((error quit)
       (message "Appkit media %s callback failed: %s"
                side (appkit-media--async-error-text err))))))

(defun appkit-media--notify-transfer-handle (handle side value)
  "Notify caller HANDLE on SIDE with VALUE exactly once."
  (unless (appkit-media--transfer-handle-done-p handle)
    (setf (appkit-media--transfer-handle-done-p handle) t)
    (let ((callback (if (eq side 'success)
                        (appkit-media--transfer-handle-success handle)
                      (appkit-media--transfer-handle-error handle))))
      (setf (appkit-media--transfer-handle-transfer handle) nil
            (appkit-media--transfer-handle-success handle) nil
            (appkit-media--transfer-handle-error handle) nil)
      (appkit-media--invoke-transfer-callback callback side value))))

(defun appkit-media--add-transfer-handle (transfer success error)
  "Add and return a caller handle on TRANSFER for SUCCESS and ERROR."
  (let ((handle (appkit-media--transfer-handle-create
                 :transfer transfer
                 :success success
                 :error error)))
    (push handle (appkit-media--transfer-listeners transfer))
    handle))

(defun appkit-media--finish-transfer (transfer side value)
  "Finish TRANSFER on SIDE and broadcast VALUE exactly once."
  (unless (appkit-media--transfer-done-p transfer)
    (setf (appkit-media--transfer-done-p transfer) t)
    (let ((target (appkit-media--transfer-target transfer))
          (listeners (nreverse (appkit-media--transfer-listeners transfer))))
      (setf (appkit-media--transfer-listeners transfer) nil)
      (when (eq transfer (gethash target appkit-media--inflight-transfers))
        (remhash target appkit-media--inflight-transfers))
      (appkit-media--cleanup-transfer transfer)
      (dolist (handle listeners)
        (appkit-media--notify-transfer-handle handle side value)))))

(defun appkit-media--commit-transfer (transfer)
  "Atomically commit TRANSFER, or report its commit failure."
  (condition-case err
      (let ((part (appkit-media--transfer-part-file transfer))
            (target (appkit-media--transfer-target transfer)))
        (unless (file-regular-p part)
          (error "Remote transfer produced no regular partial file"))
        (appkit-media--finish-transfer
         transfer 'success
         (appkit-media--publish-file part target (appkit-media--transfer-request transfer))))
    ((error quit)
     (appkit-media--finish-transfer
      transfer 'error (appkit-media--async-error-text err)))))

(defun appkit-media--release-active-transfer (transfer)
  "Release TRANSFER's active scheduler slot exactly once."
  (when (appkit-media--transfer-active-p transfer)
    (setf (appkit-media--transfer-active-p transfer) nil)
    (setq appkit-media--active-transfer-count
          (max 0 (1- appkit-media--active-transfer-count)))))

(defun appkit-media--remote-transfer-succeeded (transfer _file)
  "Finish a successful remote TRANSFER producing _FILE."
  (unless (appkit-media--transfer-done-p transfer)
    (appkit-media--release-active-transfer transfer)
    (appkit-media--commit-transfer transfer))
  (appkit-media--schedule-transfers))

(defun appkit-media--remote-transfer-failed (transfer error-data)
  "Finish a failed remote TRANSFER with ERROR-DATA."
  (unless (appkit-media--transfer-done-p transfer)
    (appkit-media--release-active-transfer transfer)
    (appkit-media--finish-transfer
     transfer 'error (appkit-media--async-error-text error-data)))
  (appkit-media--schedule-transfers))

(defun appkit-media--download (request part success failure)
  "Start the HTTPS GET described by REQUEST and write its response to PART."
  (let* ((redirects (plist-get request :allow-redirects))
         (limit (plist-get request :max-filesize))
         (plz-curl-default-args
          (append '("--disable" "--silent" "--compressed" "--globoff")
                  (when redirects '("--location"))
                  '("--proto" "=https" "--proto-redir" "=https" "--max-redirs")
                  (list (if redirects "5" "0"))
                  (when limit (list "--max-filesize" (number-to-string limit))))))
    (plz 'get (plist-get request :url)
      :headers (copy-tree (plist-get request :headers))
      :as (list 'file part) :noquery t :timeout (plist-get request :max-time)
      :then success :else failure)))

(defun appkit-media--start-transfer (transfer)
  "Start pending remote TRANSFER, containing setup errors locally."
  (setf (appkit-media--transfer-active-p transfer) t)
  (cl-incf appkit-media--active-transfer-count)
  (condition-case err
      (setf (appkit-media--transfer-process transfer)
            (appkit-media--download
             (appkit-media--transfer-request transfer)
             (appkit-media--transfer-part-file transfer)
             (lambda (file) (appkit-media--remote-transfer-succeeded transfer file))
             (lambda (reason) (appkit-media--remote-transfer-failed transfer reason))))
    ((error quit)
     (appkit-media--release-active-transfer transfer)
     (appkit-media--finish-transfer
      transfer 'error (appkit-media--async-error-text err)))))

(defun appkit-media--schedule-transfers ()
  "Start pending media transfers up to the configured global limit."
  (unless appkit-media--scheduling-transfers-p
    (let ((appkit-media--scheduling-transfers-p t)
          (limit (max 1 appkit-media-transfer-concurrency)))
      (while (and appkit-media--pending-transfers
                  (< appkit-media--active-transfer-count limit))
        (let ((transfer (pop appkit-media--pending-transfers)))
          (unless appkit-media--pending-transfers
            (setq appkit-media--pending-transfer-tail nil))
          (unless (appkit-media--transfer-done-p transfer)
            (appkit-media--start-transfer transfer)))))))

(defun appkit-media--enqueue-transfer (transfer)
  "Append remote TRANSFER to the shared scheduler."
  (let ((cell (list transfer)))
    (if appkit-media--pending-transfers
        (setcdr appkit-media--pending-transfer-tail cell)
      (setq appkit-media--pending-transfers cell))
    (setq appkit-media--pending-transfer-tail cell))
  (appkit-media--schedule-transfers))

(defun appkit-media--cancel-underlying-transfer (transfer)
  "Cancel TRANSFER after its last interested caller detached."
  (unless (appkit-media--transfer-done-p transfer)
    (setq appkit-media--pending-transfers
          (delq transfer appkit-media--pending-transfers))
    (when (eq (car appkit-media--pending-transfer-tail) transfer)
      (setq appkit-media--pending-transfer-tail (last appkit-media--pending-transfers)))
    (appkit-media--release-active-transfer transfer)
    (when-let* ((process (appkit-media--transfer-process transfer))
                ((process-live-p process)))
      (delete-process process))
    (appkit-media--finish-transfer transfer 'error "transfer canceled")
    (appkit-media--schedule-transfers)))

(defun appkit-media-cancel-transfer (handle)
  "Cancel one opaque caller HANDLE returned by the transfer API.

Other callers sharing the same byte-identical transfer remain attached.  The
underlying request is canceled only after its final caller detaches."
  (unless (appkit-media--transfer-handle-p handle)
    (error "Appkit media transfer handle is invalid: %S" handle))
  (unless (appkit-media--transfer-handle-done-p handle)
    (let ((transfer (appkit-media--transfer-handle-transfer handle)))
      (when transfer
        (setf (appkit-media--transfer-listeners transfer)
              (delq handle (appkit-media--transfer-listeners transfer))))
      (appkit-media--notify-transfer-handle
       handle 'error "transfer canceled")
      (when (and transfer
                 (null (appkit-media--transfer-listeners transfer)))
        (appkit-media--cancel-underlying-transfer transfer))
      t)))

(defun appkit-media--check-file-limit (file limit)
  (when (and limit (> (file-attribute-size (file-attributes file)) limit))
    (error "Media exceeds the %d byte limit" limit)))

(defun appkit-media--validate-transfer-file (file request)
  (when-let* ((validate (plist-get request :validate-file)))
    (unless (funcall validate file)
      (error "Downloaded content failed validation"))))

(defun appkit-media--publish-file (part target request)
  "Publish staged PART to TARGET according to REQUEST's cache policy."
  (appkit-media--check-file-limit part (plist-get request :max-filesize))
  (appkit-media--validate-transfer-file part request)
  (if-let* ((image-cache (plist-get request :image-cache)))
      (pcase-let* ((`(,base ,fallback ,validate) image-cache)
                   (prefix (appkit-media--normalize-image-cache-file part))
                   (extension (appkit-media-bytes-to-extension prefix fallback))
                   (final (concat base "." extension)))
        (when (and validate (not (appkit-media-image-file-supported-p part)))
          (error "Downloaded content is not a supported image"))
        (rename-file part final t)
        (appkit-media--delete-open-cache-files base final)
        final)
    (rename-file part target t)
    target))

(defun appkit-media--copy-local-resource-atomically (file target request)
  "Stage FILE beside TARGET before applying REQUEST's publication policy."
  (appkit-media--check-file-limit file (plist-get request :max-filesize))
  (if (and (null (plist-get request :image-cache)) (file-exists-p target) (file-equal-p file target))
      (progn (appkit-media--validate-transfer-file target request) target)
    (let* ((directory (appkit-media--transfer-staging target))
           (part (expand-file-name "copy.part" directory)))
      (unwind-protect
          (progn
            (copy-file file part)
            (appkit-media--publish-file part target request))
        (delete-directory directory t)))))

(cl-defun appkit-media-copy-or-download-resource-async
    (resource target success error &key headers max-filesize max-time (allow-redirects t) validate-file)
  "Atomically copy or download canonical RESOURCE into TARGET.

Remote bytes are written to an exclusive partial file beside TARGET and only
become visible at TARGET through an atomic, overwriting rename.  Concurrent
requests share work only when target, source, and headers all match; a
different source targeting an active destination is rejected.  Each caller
receives an independently cancelable handle.  Local copies complete
synchronously and return nil.  SUCCESS receives the completed target path;
ERROR receives a readable reason.  MAX-FILESIZE bounds bytes, MAX-TIME
bounds seconds, and nil ALLOW-REDIRECTS disables all redirect following.
VALIDATE-FILE must accept the staged file before publication when supplied."
  (appkit-media--acquire-file resource target success error headers
                              max-filesize max-time allow-redirects nil validate-file))

(defun appkit-media--queue-remote-resource (target request success error)
  "Stage REQUEST for TARGET and return its first caller's handle."
  (let* ((directory (appkit-media--transfer-staging target))
         (transfer (appkit-media--transfer-create
                    :target target :request request :staging-directory directory
                    :part-file (expand-file-name "download.part" directory)))
         handed-off-p)
    (unwind-protect
        (let ((handle (appkit-media--add-transfer-handle transfer success error)))
          (puthash target transfer appkit-media--inflight-transfers)
          (appkit-media--enqueue-transfer transfer)
          (setq handed-off-p t)
          handle)
      (unless handed-off-p
        ;; The caller reports setup errors after releasing the staging area.
        (setf (appkit-media--transfer-listeners transfer) nil)
        (appkit-media--cancel-underlying-transfer transfer)))))

(defun appkit-media--acquire-file
    (resource target success error headers max-filesize max-time allow-redirects image-cache &optional validate-file)
  "Acquire RESOURCE with the supplied transfer and publication policy."
  (unless (functionp success)
    (error "Appkit media SUCCESS callback must be a function"))
  (unless (functionp error)
    (error "Appkit media ERROR callback must be a function"))
  (appkit-media--validate-headers headers)
  (when (and max-filesize (not (and (integerp max-filesize) (> max-filesize 0))))
    (error "MAX-FILESIZE must be a positive byte count"))
  (when (and max-time (not (and (numberp max-time) (> max-time 0))))
    (error "MAX-TIME must be a positive duration"))
  (let* ((resource (appkit-media-resource-normalize resource))
         (target (expand-file-name target))
         (file (alist-get 'file resource))
         (url (alist-get 'url resource))
         (request (list :url url :headers (copy-tree headers)
                        :max-filesize max-filesize :max-time max-time
                        :allow-redirects allow-redirects :image-cache image-cache
                        :validate-file validate-file))
         (existing (gethash target appkit-media--inflight-transfers)))
    (condition-case err
        (let ((local-p (appkit-media-file-present-p file)))
          (when (and url (not local-p) (not (appkit-media-https-url-p url)))
            (error "Remote media URL must use HTTPS"))
          (make-directory (file-name-directory target) t)
          (cond
           ((not (or local-p url))
            (error "resource has neither local file nor URL"))
           (existing
            (when (or local-p (not (equal request (appkit-media--transfer-request existing))))
              (error "target already has an active transfer from another source"))
            (appkit-media--add-transfer-handle existing success error))
           (local-p
            (appkit-media--invoke-transfer-callback
             success 'success (appkit-media--copy-local-resource-atomically file target request))
            nil)
           (t (appkit-media--queue-remote-resource target request success error))))
      ((error quit)
       (appkit-media--invoke-transfer-callback
        error 'error (appkit-media--async-error-text err))
       nil))))

(defun appkit-media--normalize-image-cache-file (file)
  "Remove a spurious leading newline from staged FILE and return its prefix."
  (let* ((prefix (appkit-media--read-file-prefix file 64))
         (normalized (appkit-media-normalize-image-bytes prefix))
         (skip (- (length prefix) (length normalized))))
    (when (> skip 0)
      (let ((end (file-attribute-size (file-attributes file)))
            (part (make-temp-file (concat file "."))))
        (unwind-protect
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (let ((coding-system-for-write 'binary))
                (while (< skip end)
                  (let ((next (min end (+ skip (* 256 1024)))))
                    (erase-buffer)
                    (insert-file-contents-literally file nil skip next)
                    (write-region (point-min) (point-max) part t 'silent)
                    (setq skip next))))
              (rename-file part file t))
          (when (file-exists-p part) (delete-file part)))))
    normalized))

(defun appkit-media-image-file-supported-p (file)
  "Return non-nil if FILE has an image header supported by a local decoder."
  (let* ((probe (appkit-media-image-probe file t))
         (format (plist-get probe :format))
         (type (plist-get probe :type)))
    (if (eq format 'lottie)
        (ignore-errors (video-source-lottie-metadata file))
      (and (appkit-media-image-decoder type)
           (or (not (memq format '(jpeg png gif webp apng)))
               (and (> (or (plist-get probe :width) 0) 0)
                    (> (or (plist-get probe :height) 0) 0)))))))

(cl-defun appkit-media-cache-image-resource-async
    (resource cache-base success error &key headers max-filesize max-time
              (allow-redirects t) validate-image)
  "Acquire image RESOURCE and publish one file below CACHE-BASE atomically.
SUCCESS receives the final path, ERROR a readable reason.  VALIDATE-IMAGE
requires a supported content header before replacing a cached image.
MAX-FILESIZE, MAX-TIME and ALLOW-REDIRECTS govern the underlying transfer."
  (unless (and (stringp cache-base) (not (string-empty-p cache-base)))
    (error "Appkit media CACHE-BASE must be a non-empty string"))
  (let* ((resource (appkit-media-resource-normalize resource))
         (cache-base (expand-file-name cache-base))
         (name (appkit-media-resource-name resource))
         (hint (downcase (or (and name (file-name-extension name)) "img")))
         (extension (cond ((equal (alist-get 'mime-type resource) "application/zip+dotlottie")
                           "lottie")
                          ((member hint appkit-media--cache-extensions) hint)
                          (t "img"))))
    (appkit-media--acquire-file
     resource (concat cache-base ".img") success error
     (or headers appkit-media-image-accept-headers) max-filesize max-time
     allow-redirects (list cache-base extension validate-image))))

(provide 'appkit-media-transfer)

;;; appkit-media-transfer.el ends here
