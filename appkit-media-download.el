;;; appkit-media-download.el --- User-initiated file acquisitions  -*- lexical-binding: t; -*-

;;; Commentary:

;; Downloads shared across chat views belong to the account.  The caller owns
;; the table and supplies an acquisition Effect starter and change notification.
;; Completed files are rediscovered on disk.  An adapter whose filename can
;; change with newly resolved metadata may also retain the original path.

;;; Code:

(require 'cl-lib)
(require 'appkit-effect)
(require 'appkit-media-file)

(defun appkit-media-download-state (table key path)
  "Return KEY's public download state in TABLE.
PATH is the default file or a function computing it if KEY has no chosen path."
  (let* ((entry (gethash key table))
         (path (or (plist-get entry :path) (if (functionp path) (funcall path) path))))
    (cond
     ((eq (plist-get entry :status) 'downloading)
      (list :status 'downloading :path path :cancel (plist-get entry :cancel)))
     ((appkit-media-file-present-p path) (list :status 'downloaded :path path))
     ((eq (plist-get entry :status) 'error)
      (list :status 'error :path path :error (plist-get entry :error)))
     (t (list :status 'not-downloaded :path path)))))

(defun appkit-media-download-cancellations (table)
  "Return physical cancellation functions for pending acquisitions in TABLE.
The account must clear TABLE before invoking them during teardown."
  (delq nil (mapcar (lambda (entry) (plist-get entry :abort))
                    (hash-table-values table))))

(cl-defun appkit-media-download-start
    (table key path start input notify &key success cancel-error remember-path)
  "Acquire PATH under KEY in TABLE with Effect starter START and INPUT.
NOTIFY receives each new state.  SUCCESS receives the file after notification,
provided the same request still owns KEY.  CANCEL-ERROR, if set, records a
cancellation as that error.  REMEMBER-PATH keeps the chosen filename for
subsequent lookups.  Clearing TABLE revokes all delivery authority."
  (when (eq (plist-get (gethash key table) :status) 'downloading)
    (user-error "Media download already in progress"))
  (let ((entry (list :status 'downloading :path path :cancel nil :abort nil))
        settled started)
    (cl-labels
        ((current-p () (eq (gethash key table) entry))
         (finish (status value &optional canceled)
           (when (current-p)
             (setq settled (not canceled))
             (let ((outcome (list :status status :path path)))
               (when (eq status 'error)
                 (setq outcome (plist-put outcome :error value)))
               (puthash key outcome table)
               (unwind-protect
                   (progn
                     (funcall notify outcome)
                     (when (and success (eq status 'downloaded)
                                (eq outcome (gethash key table)))
                       (funcall success value)))
                 (when (and (not (eq status 'error))
                            (not (and remember-path (eq status 'downloaded)))
                            (eq outcome (gethash key table)))
                   (remhash key table))))))
         (cancel ()
           (when (current-p)
             ;; Revoke first: transport cancellation can synchronously settle.
             (let ((abort (plist-get entry :abort)))
               (unwind-protect
                   (finish (if cancel-error 'error 'not-downloaded) cancel-error t)
                 (when abort (funcall abort))))
             t)))
      (setf (plist-get entry :cancel) #'cancel)
      (puthash key entry table)
      (unwind-protect
          (progn
            (funcall notify (appkit-media-download-state table key path))
            (when (current-p)
              (let ((capability
                     (condition-case condition
                         (funcall start nil input #'ignore
                                  (lambda (file) (finish 'downloaded file))
                                  (lambda (reason) (finish 'error reason)))
                       (error
                        (if (current-p)
                            (finish 'error (error-message-string condition))
                          (signal (car condition) (cdr condition)))
                        nil))))
                (when-let* ((abort (and capability (appkit-cancellation-cancel capability))))
                  (cond ((current-p) (setf (plist-get entry :abort) abort))
                        ;; Reset or cancellation before the starter returned.
                        ((not settled) (funcall abort))))))
            (setq started t))
        (when (and (not started) (current-p))
          (remhash key table))))))

(provide 'appkit-media-download)
;;; appkit-media-download.el ends here
