;;; appkit-media-resource-test.el --- Tests for media resources -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'url-util)
(require 'appkit-media-resource)
(require 'appkit-media-effect)
(require 'appkit-media-download)
(require 'appkit-test-helper)

(ert-deftest appkit-media-download-sync-completion-keeps-the-delivered-file ()
  (let ((table (make-hash-table)) delivered aborted)
    (appkit-media-download-start
     table 'key "target"
     (lambda (_context _input _observe resolve _reject)
       (funcall resolve "target")
       (appkit-cancellation-create :kind 'transport :cancel (lambda () (setq aborted t))))
     nil #'ignore :success (lambda (file) (setq delivered file)))
    (should (equal delivered "target"))
    (should-not aborted)
    (should-not (gethash 'key table))))

(ert-deftest appkit-media-download-interrupted-start-cannot-settle-its-retry ()
  (let ((table (make-hash-table)) stale)
    (catch 'interrupt
      (appkit-media-download-start
       table 'key "target"
       (lambda (_context _input _observe resolve _reject)
         (setq stale resolve)
         (throw 'interrupt t))
       nil #'ignore))
    (should-not (gethash 'key table))
    (appkit-media-download-start
     table 'key "target"
     (lambda (_context _input _observe _resolve reject)
       (funcall stale "old")
       (funcall reject "retry failed")
       nil)
     nil #'ignore)
    (should (equal "retry failed" (plist-get (gethash 'key table) :error)))))

(ert-deftest appkit-media-file-cache-retains-pending-work-while-evicting-completions ()
  (let ((cache (appkit-media-file-cache-create 1))
        (file (make-temp-file "appkit-file-cache-"))
        resolve notified)
    (unwind-protect
        (progn
          (should-not (appkit-media-file-cache-get
                       cache 'pending (lambda (ok _fail) (setq resolve ok) nil)
                       (lambda (key) (push key notified))))
          (appkit-media-file-cache-get
           cache 'missing (lambda (_ok fail) (funcall fail "missing") nil) #'ignore)
          (should (eq 'loading (appkit-media-file-cache-status cache 'pending)))
          (funcall resolve file)
          (should (equal '(pending) notified))
          (should-not (appkit-media-file-cache-status cache 'missing))
          (should (equal file (appkit-media-file-cache-get cache 'pending nil nil)))
          (delete-file file)
          (should-not (appkit-media-file-cache-get cache 'pending nil nil))
          (should-not (appkit-media-file-cache-status cache 'pending)))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest appkit-media-file-cache-interrupted-start-can-retry ()
  (let ((cache (appkit-media-file-cache-create)) stale)
    (should
     (eq 'interrupted
         (condition-case nil
             (appkit-media-file-cache-get
              cache 'key
              (lambda (resolve _reject) (setq stale resolve) (signal 'quit nil))
              (lambda (_) (ert-fail "Retired request published")))
           (quit 'interrupted))))
    (should-not (appkit-media-file-cache-status cache 'key))
    (should (catch 'exit
              (appkit-media-file-cache-get
               cache 'key (lambda (_ok _fail) (throw 'exit t)) #'ignore)))
    (funcall stale "retired")
    (appkit-media-file-cache-get
     cache 'key (lambda (_ok fail) (funcall fail "new attempt") nil) #'ignore)
    (should (eq 'failed (appkit-media-file-cache-status cache 'key)))))

(ert-deftest appkit-media-resource-classifies-canonical-resources ()
  (should (equal "cat%20photo.PNG"
                 (appkit-media-url-filename
                  "https://cdn.example/media/cat%20photo.PNG?token=1#preview")))
  (should (equal "explicit-name.bin"
                 (appkit-media-resource-name
                  '((name . "explicit-name.bin")
                    (url . "https://cdn.example/fallback.png")))))
  (should (equal "local.webp"
                 (appkit-media-resource-name
                  '((file . "/tmp/local.webp")))))
  (should (eq 'video
              (appkit-media-resource-kind
               '((mime-type . "VIDEO/MP4")
                 (name . "opaque.bin")))))
  (should (eq 'image
              (appkit-media-resource-kind
               '((name . "photo.JPEG?download=1")))))
  (should (eq 'video
              (appkit-media-resource-kind
               '((url . "https://cdn.example/clip.webm#fragment")))))
  (should (eq 'file
              (appkit-media-resource-kind
               '((name . "report.pdf")))))
  (should-error
   (appkit-media-resource-kind '((name . "photo.png")) 'custom)))

(ert-deftest appkit-media-resource-construction-is-strict-and-canonical ()
  (should
   (equal '((file . "/tmp/image.png")
            (name . "image.png")
            (mime-type . "image/png"))
          (appkit-media-resource-create
           :file "/tmp/image.png"
           :name "image.png"
           :mime-type "image/png")))
  (let* ((resource '((url . "https://example.invalid/image.png")))
         (normalized (appkit-media-resource-normalize resource)))
    (should (equal resource normalized))
    (should-not (eq resource normalized)))
  (dolist (legacy '(((filename . "legacy.png"))
                    ((file_name . "legacy.png"))
                    ((content_type . "image/png"))))
    (should-error (appkit-media-resource-normalize legacy)))
  (should-error (appkit-media-resource-normalize '((name . ""))))
  (should-error
   (appkit-media-resource-normalize
    '((name . "first") (name . "second")))))

(ert-deftest appkit-media-lottie-metadata-survives-opaque-cache-names ()
  (let ((file (make-temp-file "appkit-lottie-" nil ".json"))
        (archive (make-temp-file "appkit-lottie-" nil ".lottie")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "{\"v\":\"5.12.1\",\"w\":64,\"h\":32,\"fr\":30,"
                    "\"ip\":0,\"op\":60,\"layers\":[]}"))
          (dolist (source (list file archive))
            (let ((resource (appkit-media-resource-create :file source)))
              ;; Acquisition replaces local representation, not source identity.
              (setf (alist-get 'file resource) "/tmp/opaque-content")
              (should (eq (appkit-media-resource-kind resource) 'image))
              (should (eq (appkit-media-resource-source-format resource) 'lottie))))
          (should (eq (appkit-media-resource-kind
                       '((name . "ordinary.json")
                         (mime-type . "application/json")))
                      'file)))
      (delete-file file)
      (delete-file archive))))

(ert-deftest appkit-media-resource-sanitizes-untrusted-filenames ()
  (should (equal "folder_file_name.txt"
                 (appkit-media-sanitize-filename
                  (concat "folder/file" (string ?\n) "name.txt"))))
  (should (equal "media.bin" (appkit-media-sanitize-filename nil)))
  (should (appkit-media-image-file-name-p "photo.WeBp?token=1"))
  (should (appkit-media-video-file-name-p "clip.MP4#play"))
  (should-not (appkit-media-image-file-name-p "archive.png.zip")))

(ert-deftest appkit-media-file-presence-requires-a-regular-file ()
  (let ((directory (make-temp-file "appkit-media-file-" t))
        file)
    (unwind-protect
        (progn
          (setq file (expand-file-name "payload.bin" directory))
          (with-temp-file file (insert "payload"))
          (should (appkit-media-file-present-p file))
          (should (appkit-media-readable-file-p file))
          (should-not (appkit-media-file-present-p directory))
          (should-not (appkit-media-readable-file-p directory)))
      (delete-directory directory t))))

(ert-deftest appkit-media-clipboard-rejects-nonlocal-and-incomplete-file-batches ()
  (let* ((directory (make-temp-file "appkit-clipboard-" t))
         (file (expand-file-name "图片 with spaces.png" directory))
         (uri (concat "file://" (url-encode-url file))))
    (unwind-protect
        (progn
          (with-temp-file file (insert "user-owned"))
          (should (equal (list file)
                         (appkit-media--clipboard-file-paths
                          (concat "# copied files\r\n" uri "\r\n"))))
          (dolist (invalid (list (concat "file://foreign.invalid" file)
                                 (concat "file://" directory)
                                 (concat "file://" file ".missing")
                                 "https://example.invalid/photo.png"))
            (should-error
             (appkit-media--clipboard-file-paths (concat uri "\n" invalid))
             :type 'user-error))
          (should (file-exists-p file)))
      (delete-directory directory t))))

(ert-deftest appkit-media-clipboard-prefers-files-and-preserves-image-bytes ()
  (let ((file (make-temp-file "appkit-clipboard-user-"))
        (bytes (unibyte-string 66 77 0 255 128 10)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'appkit-media--clipboard-selection)
                     (lambda (type)
                       (pcase type
                         ('text/uri-list (concat "file://" file "\r\n"))
                         (_ (ert-fail "File clipboard must precede image reads"))))))
            (should (equal (list :files (list file))
                           (appkit-media-clipboard-source))))
          (cl-letf (((symbol-function 'appkit-media--clipboard-selection)
                     (lambda (type) (and (eq type 'image/bmp) bytes))))
            (let ((source (appkit-media-clipboard-source)))
              (should (equal "image/bmp" (plist-get source :mime-type)))
              (should (equal ".bmp" (plist-get source :suffix)))
              (should-not (multibyte-string-p (plist-get source :data)))
              (should (equal bytes (plist-get source :data)))))
          (should (file-exists-p file)))
      (delete-file file))))

(ert-deftest appkit-media-file-reader-enforces-regular-file-at-both-boundaries ()
  (let* ((directory (make-temp-file "appkit-media-reader-" t))
         (file (expand-file-name "payload.bin" directory))
         reader-arguments)
    (unwind-protect
        (progn
          (with-temp-file file (insert "payload"))
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest arguments)
                       (setq reader-arguments arguments)
                       file)))
            (should
             (equal file
                    (appkit-media-read-file-name
                     "Attachment: " directory)))
            (let ((accept (nth 3 reader-arguments)))
              (should (functionp accept))
              (should (funcall accept file))
              (should-not (funcall accept directory))))
          ;; Recheck the result independently of the reader.  Native graphical
          ;; dialogs are not required to honor the acceptance function.
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest _) directory)))
            (should-error
             (appkit-media-read-file-name "Attachment: " directory)
             :type 'user-error)))
      (delete-directory directory t))))

(ert-deftest appkit-media-local-resource-copy-completes-synchronously ()
  (let* ((directory (make-temp-file "appkit-media-copy" t))
         (source (expand-file-name "source.bin" directory))
         (target (expand-file-name "nested/target.bin" directory))
         success-value
         failure)
    (unwind-protect
        (progn
          (with-temp-file source
            (insert "local media bytes"))
          (appkit-media-copy-or-download-resource-async
           `((file . ,source))
           target
           (lambda (file) (setq success-value file))
           (lambda (reason) (setq failure reason)))
          (should (equal target success-value))
          (should-not failure)
          (should (file-exists-p target))
          (should (equal "local media bytes"
                         (with-temp-buffer
                           (insert-file-contents-literally target)
                           (buffer-string)))))
      (delete-directory directory t))))

(ert-deftest appkit-media-remote-resource-dispatches-through-shared-scheduler ()
  (let* ((directory (make-temp-file "appkit-media-remote" t))
         (target (expand-file-name "nested/report.pdf" directory))
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         plz-arguments
         curl-arguments
         success-value
         failure)
    (unwind-protect
        (progn
          (make-directory (file-name-directory target) t)
          (with-temp-file target (insert "old contents"))
          (cl-letf (((symbol-function 'plz)
                     (lambda (&rest arguments)
                       (setq plz-arguments arguments
                             curl-arguments plz-curl-default-args)
                       :remote-process))
                    ((symbol-function 'url-copy-file)
                     (lambda (&rest _)
                       (ert-fail
                        "generic remote files must use asynchronous plz"))))
            (should
             (appkit-media-transfer-p
              (appkit-media-copy-or-download-resource-async
               '((url . "https://example.invalid/report.pdf"))
               target
               (lambda (file) (setq success-value file))
               (lambda (reason) (setq failure reason)))))
            (should (eq 'get (nth 0 plz-arguments)))
            (should (equal "https://example.invalid/report.pdf"
                           (nth 1 plz-arguments)))
            (should (equal "--disable" (car curl-arguments)))
            (should
             (equal
              '("--proto" "=https" "--proto-redir" "=https"
                "--max-redirs" "5")
              (last curl-arguments 6)))
            (let ((properties (nthcdr 2 plz-arguments)))
              (let ((part (cadr (plist-get properties :as))))
                (should (string-suffix-p "/download.part" part))
                (should (file-directory-p (file-name-directory part)))
                (should-not (file-exists-p part))
                (should (equal "old contents"
                               (with-temp-buffer
                                 (insert-file-contents-literally target)
                                 (buffer-string))))
                (with-temp-file part (insert "new remote contents"))
                (funcall (plist-get properties :then) part)
                (should-not (file-exists-p part))
                (should-not (file-directory-p (file-name-directory part))))
              (should (eq t (plist-get properties :noquery)))
              (should (functionp (plist-get properties :then)))
              (should (functionp (plist-get properties :else)))
              (should (equal "new remote contents"
                             (with-temp-buffer
                               (insert-file-contents-literally target)
                               (buffer-string)))))
            (should (equal target success-value))
            (should-not failure)
            (should (= 0 appkit-media--active-transfer-count))))
      (delete-directory directory t))))

(ert-deftest appkit-media-remote-transfer-deduplicates-and-broadcasts-success ()
  (let* ((directory (make-temp-file "appkit-media-dedupe" t))
         (target (expand-file-name "shared.bin" directory))
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         plz-arguments
         (queue-count 0)
         handles
         successes
         failures)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest arguments)
                     (cl-incf queue-count)
                     (setq plz-arguments arguments)
                     :remote-process)))
          (dolist (id '(first second))
            (push
             (appkit-media-copy-or-download-resource-async
              '((url . "https://example.invalid/shared.bin")) target
              (lambda (file) (setq successes
                                   (append successes (list (cons id file)))))
              (lambda (reason) (push (cons id reason) failures)))
             handles))
          (should (= 1 queue-count))
          (should-not (eq (car handles) (cadr handles)))
          (let* ((properties (nthcdr 2 plz-arguments))
                 (part (cadr (plist-get properties :as))))
            (with-temp-file part (insert "complete"))
            (funcall (plist-get properties :then) part))
          (should (equal `((first . ,target) (second . ,target)) successes))
          (should-not failures)
          (should (= 0 (hash-table-count appkit-media--inflight-transfers))))
      (delete-directory directory t))))

(ert-deftest appkit-media-deduplicated-callers-cancel-independently ()
  (let* ((directory (make-temp-file "appkit-media-caller-cancel" t))
         (target (expand-file-name "shared.bin" directory))
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         plz-arguments
         first-success
         first-error
         second-success
         second-error)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest arguments)
                     (setq plz-arguments arguments)
                     nil)))
          (let ((first
                 (appkit-media-copy-or-download-resource-async
                  '((url . "https://example.invalid/shared.bin")) target
                  (lambda (file) (setq first-success file))
                  (lambda (reason) (setq first-error reason))))
                (second
                 (appkit-media-copy-or-download-resource-async
                  '((url . "https://example.invalid/shared.bin")) target
                  (lambda (file) (setq second-success file))
                  (lambda (reason) (setq second-error reason)))))
            (should-not (eq first second))
            (should (appkit-media-cancel-transfer first))
            (should (equal "transfer canceled" first-error))
            (should-not first-success)
            (let* ((properties (nthcdr 2 plz-arguments))
                   (part (cadr (plist-get properties :as))))
              (with-temp-file part (insert "complete"))
              (funcall (plist-get properties :then) part))
            (should (equal target second-success))
            (should-not second-error)))
      (delete-directory directory t))))

(ert-deftest appkit-media-transfer-rejects-conflicting-source-for-target ()
  (let* ((directory (make-temp-file "appkit-media-conflict" t))
         (target (expand-file-name "shared.bin" directory))
         (local (expand-file-name "local.bin" directory))
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         plz-arguments
         (plz-count 0)
         remote-error
         local-error)
    (unwind-protect
        (progn
          (with-temp-file local (insert "local"))
          (cl-letf (((symbol-function 'plz)
                     (lambda (&rest arguments)
                       (cl-incf plz-count)
                       (setq plz-arguments arguments)
                       nil)))
            (appkit-media-copy-or-download-resource-async
             '((url . "https://example.invalid/first.bin")) target
             #'ignore #'ignore)
            (should-not
             (appkit-media-copy-or-download-resource-async
              '((url . "https://example.invalid/second.bin")) target
              #'ignore (lambda (reason) (setq remote-error reason))))
            (should-not
             (appkit-media-copy-or-download-resource-async
              `((file . ,local)) target
              #'ignore (lambda (reason) (setq local-error reason))))
            (should (= 1 plz-count))
            (should (string-match-p "another source" remote-error))
            (should (string-match-p "another source" local-error))
            (funcall (plist-get (nthcdr 2 plz-arguments) :else)
                     "test cleanup")))
      (delete-directory directory t))))

(ert-deftest appkit-media-transfer-broadcast-survives-caller-quit ()
  (let* ((directory (make-temp-file "appkit-media-callback-quit" t))
         (target (expand-file-name "shared.bin" directory))
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         plz-arguments
         second-called)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest arguments)
                     (setq plz-arguments arguments)
                     nil))
                  ((symbol-function 'message) #'ignore))
          (appkit-media-copy-or-download-resource-async
           '((url . "https://example.invalid/shared.bin")) target
           (lambda (_file) (signal 'quit nil)) #'ignore)
          (appkit-media-copy-or-download-resource-async
           '((url . "https://example.invalid/shared.bin")) target
           (lambda (_file) (setq second-called t)) #'ignore)
          (let* ((properties (nthcdr 2 plz-arguments))
                 (part (cadr (plist-get properties :as))))
            (with-temp-file part (insert "complete"))
            (funcall (plist-get properties :then) part))
          (should second-called))
      (delete-directory directory t))))

(ert-deftest appkit-media-delayed-start-error-finishes-pending-transfer ()
  (let* ((directory (make-temp-file "appkit-media-delayed-error" t))
         (first-target (expand-file-name "first.bin" directory))
         (second-target (expand-file-name "second.bin" directory))
         (appkit-media-transfer-concurrency 1)
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         first-arguments
         (plz-count 0)
         second-error)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest arguments)
                     (cl-incf plz-count)
                     (if (= plz-count 1)
                         (progn (setq first-arguments arguments) nil)
                       (error "delayed setup exploded")))))
          (appkit-media-copy-or-download-resource-async
           '((url . "https://example.invalid/first.bin")) first-target
           #'ignore #'ignore)
          (appkit-media-copy-or-download-resource-async
           '((url . "https://example.invalid/second.bin")) second-target
           #'ignore (lambda (reason) (setq second-error reason)))
          (should (= 1 (length appkit-media--pending-transfers)))
          (let* ((properties (nthcdr 2 first-arguments))
                 (part (cadr (plist-get properties :as))))
            (with-temp-file part (insert "first"))
            (funcall (plist-get properties :then) part))
          (should (string-match-p "delayed setup exploded" second-error))
          (should-not appkit-media--pending-transfers)
          (should (= 0 appkit-media--active-transfer-count))
          (should (= 0 (hash-table-count appkit-media--inflight-transfers))))
      (delete-directory directory t))))

(ert-deftest appkit-media-remote-transfer-else-cleans-partial-and-broadcasts ()
  (let* ((directory (make-temp-file "appkit-media-else" t))
         (target (expand-file-name "shared.bin" directory))
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         plz-arguments
         successes
         failures)
    (unwind-protect
        (progn
          (with-temp-file target (insert "previous complete value"))
          (cl-letf (((symbol-function 'plz)
                     (lambda (&rest arguments)
                       (setq plz-arguments arguments)
                       :remote-process)))
            (dotimes (id 2)
              (appkit-media-copy-or-download-resource-async
               '((url . "https://example.invalid/shared.bin")) target
               (lambda (file) (push (cons id file) successes))
               (lambda (reason) (push (cons id reason) failures))))
            (let* ((properties (nthcdr 2 plz-arguments))
                   (part (cadr (plist-get properties :as)))
                   (staging (file-name-directory part)))
              (with-temp-file part (insert "incomplete"))
              (funcall (plist-get properties :else) "network failed")
              (should-not (file-exists-p part))
              (should-not (file-directory-p staging))))
          (should-not successes)
          (should (= 2 (length failures)))
          (should (seq-every-p
                   (lambda (entry) (equal "network failed" (cdr entry)))
                   failures))
          (should (equal "previous complete value"
                         (with-temp-buffer
                           (insert-file-contents-literally target)
                           (buffer-string))))
          (should (= 0 (hash-table-count appkit-media--inflight-transfers))))
      (delete-directory directory t))))

(ert-deftest appkit-media-remote-transfer-cleans-up-synchronous-enqueue-error ()
  (let* ((directory (make-temp-file "appkit-media-enqueue-error" t))
         (target (expand-file-name "target.bin" directory))
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         part
         success-value
         failure)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest arguments)
                     (setq part (cadr (plist-get (nthcdr 2 arguments) :as)))
                     (with-temp-file part (insert "partial"))
                     (error "enqueue exploded"))))
          (appkit-media-copy-or-download-resource-async
           '((url . "https://example.invalid/target.bin")) target
           (lambda (file) (setq success-value file))
           (lambda (reason) (setq failure reason)))
          (should-not success-value)
          (should (string-match-p "enqueue exploded" failure))
          (should part)
          (should-not (file-exists-p part))
          (should-not (file-directory-p (file-name-directory part)))
          (should-not (file-exists-p target))
          (should (= 0 (hash-table-count appkit-media--inflight-transfers))))
      (delete-directory directory t))))

(ert-deftest appkit-media-transfer-cleans-staging-on-enqueue-construction-error ()
  (let* ((directory (make-temp-file "appkit-media-construction-error" t))
         (target (expand-file-name "target.bin" directory))
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         transfer
         failure)
    (unwind-protect
        (cl-letf (((symbol-function 'appkit-media--enqueue-transfer)
                   (lambda (candidate)
                     (setq transfer candidate)
                     (error "constructor enqueue failed"))))
          (should-not
           (appkit-media-copy-or-download-resource-async
            '((url . "https://example.invalid/target.bin")) target
            #'ignore (lambda (reason) (setq failure reason))))
          (should (string-match-p "constructor enqueue failed" failure))
          (should (appkit-media--transfer-p transfer))
          (should-not
           (file-directory-p
            (appkit-media--transfer-staging-directory transfer)))
          (should-not appkit-media--pending-transfers)
          (should (= 0 appkit-media--active-transfer-count))
          (should (= 0 (hash-table-count
                        appkit-media--inflight-transfers))))
      (delete-directory directory t))))

(ert-deftest appkit-media-remote-transfer-rejects-missing-partial ()
  (let* ((directory (make-temp-file "appkit-media-missing-part" t))
         (target (expand-file-name "target.bin" directory))
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 0)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         plz-arguments
         success-value
         failure)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest arguments)
                     (setq plz-arguments arguments)
                     :remote-process)))
          (appkit-media-copy-or-download-resource-async
           '((url . "https://example.invalid/target.bin")) target
           (lambda (file) (setq success-value file))
           (lambda (reason) (setq failure reason)))
          (let* ((properties (nthcdr 2 plz-arguments))
                 (part (cadr (plist-get properties :as)))
                 (staging (file-name-directory part)))
            (funcall (plist-get properties :then) part)
            (should-not (file-directory-p staging)))
          (should-not success-value)
          (should (string-match-p "no regular partial file" failure))
          (should-not (file-exists-p target)))
      (delete-directory directory t))))

(ert-deftest appkit-media-image-cache-normalizes-sniffs-and-cleans-siblings ()
  (let* ((directory (make-temp-file "appkit-media-image-cache" t))
         (source (expand-file-name "opaque" directory))
         (cache-base (expand-file-name "cache/entry" directory))
         (stale (format "%s.jpg" cache-base))
         final
         failure)
    (unwind-protect
        (progn
          (make-directory (file-name-directory cache-base) t)
          (with-temp-file source
            (set-buffer-multibyte nil)
            (insert "\r\n\x89PNG\r\n\x1a\nimage bytes"))
          (with-temp-file stale (insert "stale"))
          (should-not
           (appkit-media-cache-image-resource-async
            `((file . ,source)) cache-base
            (lambda (file) (setq final file))
            (lambda (reason) (setq failure reason))))
          (should-not failure)
          (should (equal (format "%s.png" cache-base) final))
          (should (file-exists-p final))
          (should-not (file-exists-p stale))
          (should
           (equal "\x89PNG"
                  (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally final nil 0 4)
                    (buffer-string)))))
      (delete-directory directory t))))

(ert-deftest appkit-media-image-cache-isolates-success-callback-errors ()
  (let* ((directory (make-temp-file "appkit-media-image-callback" t))
         (source (expand-file-name "source.png" directory))
         (cache-base (expand-file-name "cache/entry" directory))
         (success-count 0)
         errors)
    (unwind-protect
        (progn
          (with-temp-file source
            (set-buffer-multibyte nil)
            (insert "\x89PNG\r\n\x1a\nimage bytes"))
          (should-not
           (appkit-media-cache-image-resource-async
            `((file . ,source)) cache-base
            (lambda (_file)
              (cl-incf success-count)
              (error "consumer callback failed"))
            (lambda (reason) (push reason errors))))
          (should (= 1 success-count))
          (should-not errors)
          (should (file-exists-p (format "%s.png" cache-base))))
      (delete-directory directory t))))

(ert-deftest appkit-media-remote-transfer-cancel-removes-pending-request ()
  (let* ((directory (make-temp-file "appkit-media-cancel" t))
         (target (expand-file-name "target.bin" directory))
         (appkit-media-transfer-concurrency 1)
         (appkit-media--pending-transfers nil)
         (appkit-media--active-transfer-count 1)
         (appkit-media--scheduling-transfers-p nil)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         success-value
         failures)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _)
                     (ert-fail "pending transfer must not start"))))
          (let ((transfer
                 (appkit-media-copy-or-download-resource-async
                  '((url . "https://example.invalid/target.bin")) target
                  (lambda (file) (setq success-value file))
                  (lambda (reason) (push reason failures)))))
            (should (appkit-media-transfer-p transfer))
            (should (= 1 (length appkit-media--pending-transfers)))
            (should (appkit-media-cancel-transfer transfer))
            (should-not (appkit-media-cancel-transfer transfer))
            (should-not appkit-media--pending-transfers)
            (should-not success-value)
            (should (equal '("transfer canceled") failures))
            (should-not (file-exists-p target))
            (should (= 0 (hash-table-count appkit-media--inflight-transfers)))))
      (delete-directory directory t))))

(ert-deftest appkit-media-video-streams-and-reuses-complete-playback-cache ()
  (ert-with-temp-directory directory
    (let (sessions opened-sources opened-kinds cache-files cache-callbacks closed-players updated)
      (cl-letf (((symbol-function 'video-session-create)
                 (lambda (source &rest arguments)
                   (push source opened-sources)
                   (push (plist-get arguments :kind) opened-kinds)
                   (push (plist-get arguments :cache-file) cache-files)
                   (push (plist-get arguments :cache-complete-function) cache-callbacks)
                   (list 'session source)))
                ((symbol-function 'video-session-live-p)
                 (lambda (session) (and session (not (memq session closed-players)))))
                ((symbol-function 'video-session-close)
                 (lambda (session) (push session closed-players)))
                ((symbol-function 'appkit-media-copy-or-download-resource-async)
                 (lambda (&rest _) (ert-fail "Playback must not start an explicit download"))))
        (unwind-protect
            (progn
              (push (appkit-media-video-session-create
                     (appkit-media-resource-create :url "https://example.invalid/movie.mp4")
                     "test-client"
                     :cache-key "stable-movie"
                     :cache-directory directory
                     :cache-update-function (lambda (resource) (setq updated resource)))
                    sessions)
              (let ((target (car cache-files)) (complete (car cache-callbacks)))
                (should (equal (car opened-sources) "https://example.invalid/movie.mp4"))
                (should (eq (car opened-kinds) 'video))
                (make-directory (file-name-directory target) t)
                (with-temp-file target (insert "complete video"))
                (funcall complete 'player target)
                (should (equal target (alist-get 'file updated)))
                (appkit-media-video-session-close (car sessions))
                (push (appkit-media-video-session-create
                       (appkit-media-resource-create :url "https://example.invalid/rotated.mp4")
                       "test-client"
                       :cache-key "stable-movie"
                       :cache-directory directory)
                      sessions)
                (should (equal (car opened-sources) target))
                (should (eq (car opened-kinds) 'video))
                (should-not (car cache-files))
                (should-not (car cache-callbacks))))
          (mapc #'appkit-media-video-session-close sessions))))))

(ert-deftest appkit-media-video-cache-policy-none-streams-without-destination ()
  (let (opened-source cache-file cache-complete closed)
    (cl-letf (((symbol-function 'video-session-create)
               (lambda (source &rest arguments)
                 (setq opened-source source
                       cache-file (plist-get arguments :cache-file)
                       cache-complete (plist-get arguments :cache-complete-function))
                 'session))
              ((symbol-function 'video-session-live-p)
               (lambda (session) (and session (not closed))))
              ((symbol-function 'video-session-close)
               (lambda (_session) (setq closed t))))
      (let ((session (appkit-media-video-session-create
                      (appkit-media-resource-create :url "https://example.invalid/movie.mp4")
                      "test"
                      :cache-policy 'none)))
        (unwind-protect
            (progn
              (should (equal opened-source "https://example.invalid/movie.mp4"))
              (should-not cache-file)
              (should-not cache-complete))
          (appkit-media-video-session-close session))))))

(ert-deftest appkit-media-video-loopback-stream-plays-directly-without-cache ()
  (let ((url "http://127.0.0.1:41234/media/stream-0123")
        opened-source cache-file)
    (cl-letf (((symbol-function 'video-session-create)
               (lambda (source &rest arguments)
                 (setq opened-source source
                       cache-file (plist-get arguments :cache-file))
                 'session))
              ((symbol-function 'video-session-close) #'ignore))
      (let ((session (appkit-media-video-session-create
                      (appkit-media-resource-create :url url) "test")))
        (unwind-protect
            (progn
              (should (equal opened-source url))
              (should-not cache-file))
          (appkit-media-video-session-close session))))
    (should-error
     (appkit-media-video-session-create
      (appkit-media-resource-create :url url) "test"
      :kind 'image)
     :type 'user-error)))

(ert-deftest appkit-media-image-session-bypasses-video-cache ()
  (ert-with-temp-directory directory
    (let* ((url "https://example.invalid/animated.gif")
           (cache-key "shared-asset")
           (target (appkit-media--video-cache-target cache-key directory))
           opened-source arguments updated)
      (make-directory (file-name-directory target) t)
      (with-temp-file target (insert "old video cache"))
      (cl-letf (((symbol-function 'video-session-create)
                 (lambda (source &rest options)
                   (setq opened-source source arguments options)
                   'image-session))
                ((symbol-function 'video-session-close) #'ignore)
                ((symbol-function 'appkit-media-copy-or-download-resource-async)
                 (lambda (&rest _)
                   (ert-fail "Image playback must not start a transfer"))))
        (let ((session
               (appkit-media-video-session-create
                (appkit-media-resource-create :url url)
                "test"
                :kind 'image
                :muted t
                :cache-key cache-key
                :cache-directory directory
                :cache-update-function (lambda (resource) (setq updated resource)))))
          (unwind-protect
              (progn
                (should (eq (appkit-media-video-session-kind session) 'image))
                (should (equal opened-source url))
                (should (eq (plist-get arguments :kind) 'image))
                (should (plist-get arguments :muted))
                (should-not (plist-get arguments :cache-file))
                (should-not (plist-get arguments :cache-complete-function))
                (should-not updated))
            (appkit-media-video-session-close session)))))))

(ert-deftest appkit-media-inline-and-dedicated-surfaces-share-one-player ()
  (let ((player (list :position 23.5 :desired-state 'playing))
        (create-count 0)
        inline-player
        presented-player
        viewer
        closed
        callback-surface
        (callback-count 0))
    (cl-letf (((symbol-function 'video-session-create)
               (lambda (&rest _)
                 (cl-incf create-count)
                 'video-session))
              ((symbol-function 'video-session-live-p)
               (lambda (candidate)
                 (and (eq candidate 'video-session) (not closed))))
              ((symbol-function 'video-session-close)
               (lambda (candidate)
                 (should (eq candidate 'video-session))
                 (setq closed t)))
              ((symbol-function 'video-session-player)
               (lambda (candidate)
                 (should (eq candidate 'video-session))
                 player))
              ((symbol-function 'video-player-play) #'ignore)
              ((symbol-function 'video-session-inline-create)
               (lambda (candidate _width _height &rest arguments)
                 (should (eq candidate 'video-session))
                 (should (= 3 (plist-get arguments :corner-radius)))
                 (setq inline-player player)
                 (list :closed nil
                       :close-function
                       (plist-get arguments :close-function))))
              ((symbol-function 'video-inline-p) #'listp)
              ((symbol-function 'video-inline-closed)
               (lambda (inline) (plist-get inline :closed)))
              ((symbol-function 'appkit-media-video-inline-closed-p)
               (lambda (surface)
                 (plist-get
                  (appkit-media-video-inline-inline surface) :closed)))
              ((symbol-function 'video-inline-close)
               (lambda (inline)
                 (unless (plist-get inline :closed)
                   (setf (plist-get inline :closed) t)
                   (funcall (plist-get inline :close-function) inline))))
              ((symbol-function 'video-session-present)
               (lambda (candidate &rest arguments)
                 (should (eq candidate 'video-session))
                 (setq presented-player player
                       viewer (plist-get arguments :buffer))
                 (with-current-buffer viewer
                   (add-hook
                    'kill-buffer-hook
                    (lambda () (video-session-close candidate)) nil t))
                 viewer)))
      (let* ((session
              (appkit-media-video-session-create
               '((url . "https://example.invalid/shared.mp4"))
               "test"
               :cache-policy 'none))
             (surface
              (appkit-media-video-inline-create
               session 320 180
               :corner-radius 3
               :close-function
               (lambda (closed-surface)
                 (setq callback-surface closed-surface)
                 (cl-incf callback-count)))))
        (setq viewer
              (appkit-media-present-video-session
               session "test"
               :start nil))
        (should (= create-count 1))
        (should (eq inline-player player))
        (should (eq presented-player player))
        (should (= (plist-get presented-player :position) 23.5))
        (appkit-media-video-inline-close surface)
        (should (eq callback-surface surface))
        (should (= callback-count 1))
        (appkit-media-video-inline-close surface)
        (should (= callback-count 1))
        (should-not closed)
        (kill-buffer viewer)
        (should closed)
        (should-not (appkit-media-video-session-live-p session))))))

(ert-deftest appkit-media-owned-video-buffer-stops-with-app ()
  (ert-with-temp-file source
    :suffix ".mp4"
    (let ((app (appkit-app-start
                appkit-test--app-type
                :identity 'owned))
          viewer
          closed)
      (unwind-protect
          (cl-letf (((symbol-function 'video-session-create)
                     (lambda (&rest _) 'session))
                    ((symbol-function 'video-session-live-p)
                     (lambda (session) (and session (not closed))))
                    ((symbol-function 'video-session-close)
                     (lambda (_session) (setq closed t)))
                    ((symbol-function 'appkit-media-video-session-player)
                     (lambda (_session) 'player))
                    ((symbol-function 'video-player-play) #'ignore)
                    ((symbol-function 'video-session-present)
                     (lambda (session &rest arguments)
                       (setq viewer (plist-get arguments :buffer))

                       viewer)))
            (let ((result
                   (appkit-media-play-video-file
                    source "test"
                    :owner app)))
              (should (eq result viewer)))
            (should (buffer-live-p viewer))

            (appkit-app-close app)
            (should-not (buffer-live-p viewer)))
        (when (appkit-app-live-p app)
          (appkit-app-close app))
        (when (buffer-live-p viewer)
          (kill-buffer viewer))))))

(ert-deftest appkit-media-owned-video-buffer-stops-with-surface ()
  (ert-with-temp-file source
    :suffix ".mp4"
    (let ((app (appkit-app-start
                appkit-test--app-type
                :identity 'surface))
          (buffer (generate-new-buffer " *appkit-media-surface-owner*"))
          viewer
          surface
          closed)
      (unwind-protect
          (progn
            (setq surface
                  (appkit-open-generated-surface
                   appkit-test--surface-type
                   :app app
                   :identity 'video
                   :buffer buffer))
            (cl-letf (((symbol-function 'video-session-create)
                       (lambda (&rest _) 'session))
                      ((symbol-function 'video-session-live-p)
                       (lambda (session) (and session (not closed))))
                      ((symbol-function 'video-session-close)
                       (lambda (_session) (setq closed t)))
                      ((symbol-function 'appkit-media-video-session-player)
                       (lambda (_session) 'player))
                      ((symbol-function 'video-player-play) #'ignore)
                      ((symbol-function 'video-session-present)
                       (lambda (session &rest arguments)
                         (setq viewer (plist-get arguments :buffer))

                         viewer)))
              (let ((result
                     (appkit-media-play-video-file
                      source
                      "test"
                      :owner surface)))
                (should (eq result viewer)))

              (appkit-surface-stop surface)
              (should-not (buffer-live-p viewer))

              (should-not (appkit-surface-live-p surface))))
        (when (appkit-app-live-p app)
          (appkit-app-close app))
        (dolist (candidate (list buffer viewer))
          (when (buffer-live-p candidate)
            (kill-buffer candidate)))))))

(ert-deftest appkit-media-video-buffer-kill-retires-owner ()
  (ert-with-temp-file source
    :suffix ".mp4"
    (let ((app (appkit-app-start
                appkit-test--app-type
                :identity 'buffer-kill))
          viewer
          closed)
      (unwind-protect
          (cl-letf (((symbol-function 'video-session-create)
                     (lambda (&rest _) 'session))
                    ((symbol-function 'video-session-live-p)
                     (lambda (session) (and session (not closed))))
                    ((symbol-function 'video-session-close)
                     (lambda (_session) (setq closed t)))
                    ((symbol-function 'appkit-media-video-session-player)
                     (lambda (_session) 'player))
                    ((symbol-function 'video-player-play) #'ignore)
                    ((symbol-function 'video-session-present)
                     (lambda (session &rest arguments)
                       (setq viewer (plist-get arguments :buffer))

                       viewer)))
            (appkit-media-play-video-file
             source "test"
             :owner app)

            (kill-buffer viewer)
            (should-not (buffer-live-p viewer))

            (should (appkit-app-live-p app)))
        (when (appkit-app-live-p app)
          (appkit-app-close app))
        (when (buffer-live-p viewer)
          (kill-buffer viewer))))))

(ert-deftest appkit-media-video-constructor-error-retires-owner ()
  (ert-with-temp-file source
    :suffix ".mp4"
    (let ((app (appkit-app-start
                appkit-test--app-type
                :identity 'constructor-error))
          viewer
          closed)
      (unwind-protect
          (cl-letf (((symbol-function 'video-session-create)
                     (lambda (&rest _) 'session))
                    ((symbol-function 'video-session-live-p)
                     (lambda (session) (and session (not closed))))
                    ((symbol-function 'video-session-close)
                     (lambda (_session) (setq closed t)))
                    ((symbol-function 'appkit-media-video-session-player)
                     (lambda (_session) 'player))
                    ((symbol-function 'video-player-play) #'ignore)
                    ((symbol-function 'video-session-present)
                     (lambda (_session &rest arguments)
                       (setq viewer (plist-get arguments :buffer))
                       (error "video constructor failed"))))
            (let ((condition
                   (should-error
                    (appkit-media-play-video-file
                     source "test"
                     :owner app))))
              (should
               (equal (error-message-string condition)
                      "video constructor failed")))
            (should closed)
            (should-not (buffer-live-p viewer)))
        (when (appkit-app-live-p app)
          (appkit-app-close app))))))

(ert-deftest appkit-media-video-constructor-throw-retires-owner ()
  (ert-with-temp-file source
    :suffix ".mp4"
    (let ((app (appkit-app-start
                appkit-test--app-type
                :identity 'constructor-throw))
          viewer
          closed)
      (unwind-protect
          (cl-letf (((symbol-function 'video-session-create)
                     (lambda (&rest _) 'session))
                    ((symbol-function 'video-session-live-p)
                     (lambda (session) (and session (not closed))))
                    ((symbol-function 'video-session-close)
                     (lambda (_session) (setq closed t)))
                    ((symbol-function 'appkit-media-video-session-player)
                     (lambda (_session) 'player))
                    ((symbol-function 'video-player-play) #'ignore)
                    ((symbol-function 'video-session-present)
                     (lambda (_session &rest arguments)
                       (setq viewer (plist-get arguments :buffer))
                       (throw 'appkit-media-constructor-exit :escaped))))
            (should
             (eq :escaped
                 (catch 'appkit-media-constructor-exit
                   (appkit-media-play-video-file
                    source "test"
                    :owner app)
                   :returned)))
            (should closed)
            (should-not (buffer-live-p viewer)))
        (when (appkit-app-live-p app)
          (appkit-app-close app))))))

(ert-deftest appkit-media-video-stop-during-open-kills-viewer ()
  (ert-with-temp-file source
    :suffix ".mp4"
    (let ((app (appkit-app-start
                appkit-test--app-type
                :identity 'reentrant))
          viewer
          closed)
      (cl-letf (((symbol-function 'video-session-create)
                 (lambda (&rest _) 'session))
                ((symbol-function 'video-session-live-p)
                 (lambda (session) (and session (not closed))))
                ((symbol-function 'video-session-close)
                 (lambda (_session) (setq closed t)))
                ((symbol-function 'appkit-media-video-session-player)
                 (lambda (_session) 'player))
                ((symbol-function 'video-player-play) #'ignore)
                ((symbol-function 'video-session-present)
                 (lambda (_session &rest arguments)
                   (setq viewer (plist-get arguments :buffer))
                   (appkit-app-close app)
                   viewer)))
        (should-error
         (appkit-media-play-video-file
          source "test"
          :owner app))
        (should closed)
        (should-not (buffer-live-p viewer))))))

(ert-deftest appkit-media-video-dead-owner-never-opens ()
  (ert-with-temp-file source
    :suffix ".mp4"
    (let ((app (appkit-app-start
                appkit-test--app-type
                :identity 'dead))
          opened)
      (appkit-app-close app)
      (cl-letf (((symbol-function 'video-session-create)
                 (lambda (&rest _)
                   (setq opened t))))
        (should-error
         (appkit-media-play-video-file
          source "test"
          :owner app))
        (should-not opened)))))

(ert-deftest appkit-media-video-rejects-invalid-sources ()
  (should-error
   (appkit-media-play-video-file "/definitely/missing/appkit-video.mp4" "client")
   :type 'user-error))

(ert-deftest appkit-media-remote-transfer-rejects-unsafe-url-before-dispatch ()
  (let* ((directory (make-temp-file "appkit-media-url-scheme" t))
         (target (expand-file-name "nested/report.pdf" directory))
         dispatched
         failure)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _)
                     (setq dispatched t))))
          (dolist
              (url
               (list
                "http://example.invalid/report.pdf"
                "https://user@example.invalid/report.pdf"
                (concat "https://example.invalid/report.pdf\""
                        "\n--output \"/tmp/appkit-injected")))
            (setq failure nil)
            (should-not
             (appkit-media-copy-or-download-resource-async
              `((url . ,url))
              target #'ignore (lambda (reason) (setq failure reason))))
            (should (string-match-p "must use HTTPS" failure)))
          (should-not dispatched)
          (should-not (file-directory-p (file-name-directory target))))
      (delete-directory directory t))))

(ert-deftest appkit-media-remote-transfer-rejects-unsafe-headers-before-dispatch ()
  (let* ((directory (make-temp-file "appkit-media-header-safety" t))
         (target (expand-file-name "report.pdf" directory))
         dispatched)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _)
                     (setq dispatched t))))
          (dolist
              (headers
               (list
                `(("X-Test" . ,(concat "safe\"" "\n--output /tmp/injected")))
                `((,(concat "X-Test\"" "\n--output") . "value"))))
            (should-error
             (appkit-media-copy-or-download-resource-async
              '((url . "https://example.invalid/report.pdf"))
              target #'ignore #'ignore
              :headers headers)))
          (should-not dispatched))
      (delete-directory directory t))))

(ert-deftest appkit-media-video-rejects-option-and-unsafe-url-sources ()
  (let (opened)
    (cl-letf (((symbol-function 'video-session-create)
               (lambda (&rest _)
                 (setq opened t))))
      (dolist (source (list "--script=/tmp/evil.lua"
                            "file:///tmp/movie.mp4"
                            "http://example.invalid/movie.mp4"
                            "gopher://example.invalid/movie.mp4"
                            "https://user@example.invalid/movie.mp4"
                            "http://localhost:8080/media/stream"
                            "http://user@127.0.0.1:8080/media/stream"
                            (concat "https://example.invalid/movie.mp4\""
                                    "\n--output /tmp/injected")))
        (should-error
         (appkit-media-video-session-create (appkit-media-resource-create :url source) "test")
         :type 'user-error))
      (should-not opened))))

(ert-deftest appkit-media-transfer-status-is-available-for-http-failures ()
  (let ((reason (appkit-media--async-error-text
                 (make-plz-error :response (make-plz-response :status 429 :body "private response")))))
    (should (= 429 (appkit-media-transfer-http-status reason)))
    (should (equal reason "HTTP 429"))
    (should-not (appkit-media-transfer-http-status (appkit-media--async-error-text '(error "invalid"))))))

(ert-deftest appkit-media-acquisition-rejects-content-before-publishing ()
  (let* ((directory (make-temp-file "appkit-validation" t))
         (source (expand-file-name "source" directory)) (target (expand-file-name "target" directory))
         (input (appkit-media-acquisition-create
                 (appkit-media-resource-create :file source) target
                 :validate-file (lambda (file) (should (file-regular-p file)) nil)))
         reason)
    (unwind-protect
        (progn
          (with-temp-file source (insert "invalid"))
          (with-temp-file target (insert "original"))
          (appkit-media-acquisition-start nil input #'ignore (lambda (_) (ert-fail "Accepted file"))
                                          (lambda (error) (setq reason error)))
          (should (string-match-p "validation" reason))
          (should (equal (with-temp-buffer (insert-file-contents target) (buffer-string)) "original")))
      (delete-directory directory t))))

(ert-deftest appkit-media-acquisition-starter-returns-transport-cancellation ()
  (let* ((resource '((url . "https://example.invalid/file.bin")))
         (input
          (appkit-media-acquisition-create
           resource "/tmp/appkit-media-effect.bin"
           :headers '(("Accept" . "application/octet-stream"))))
         canceled)
    (cl-letf
        (((symbol-function 'appkit-media-copy-or-download-resource-async)
          (lambda (actual target _success _failure &rest keys)
            (should
             (equal (alist-get 'url actual)
                    "https://example.invalid/file.bin"))
            (should (equal target "/tmp/appkit-media-effect.bin"))
            (should
             (equal (plist-get keys :headers)
                    '(("Accept" . "application/octet-stream"))))
            'transfer))
         ((symbol-function 'appkit-media-transfer-p)
          (lambda (object) (eq object 'transfer)))
         ((symbol-function 'appkit-media-cancel-transfer)
          (lambda (object) (setq canceled object))))
      (let ((capability
             (appkit-media-acquisition-start
              'context input #'ignore #'ignore #'ignore)))
        (should (eq (appkit-cancellation-kind capability) 'transport))
        (funcall (appkit-cancellation-cancel capability))
        (should (eq canceled 'transfer))))))

(ert-deftest appkit-media-image-acquisition-uses-ready-cache-synchronously ()
  (let* ((input
          (appkit-media-image-acquisition-create
           '((url . "https://example.invalid/image"))
           "/tmp/appkit-media-image"))
         resolved)
    (cl-letf
        (((symbol-function 'appkit-media-image-cache-existing-file)
          (lambda (_cache-base) "/tmp/appkit-media-image.webp"))
         ((symbol-function 'appkit-media-cache-image-resource-async)
          (lambda (&rest _)
            (ert-fail "Ready image cache must not start transport"))))
      (should-not
       (appkit-media-image-acquisition-start
        'context input #'ignore
        (lambda (file) (setq resolved file))
        #'ignore))
      (should (equal resolved "/tmp/appkit-media-image.webp")))))

(ert-deftest appkit-media-open-file-routes-animation-by-content ()
  (let ((file (make-temp-file "appkit-direct-image-"))
        (header (concat "GIF89a"
                        (unibyte-string 1 0 1 0 128 0 0 0 0 0 255 255 255)))
        (frame (unibyte-string 44 0 0 0 0 1 0 1 0 0 2 2 68 1 0))
        (appkit-media-open-file-function (lambda (_) 'ordinary-file)))
    (unwind-protect
        (cl-letf (((symbol-function 'video-open) (lambda (&rest _) 'native-viewer)))
          ;; Extensionless cache files use native playback only when animated.
          (dolist (frames '(2 1))
            (with-temp-file file
              (set-buffer-multibyte nil)
              (insert header)
              (dotimes (_ frames) (insert frame))
              (insert (unibyte-string 59)))
            (should (eq (appkit-media-open-file file)
                        (if (= frames 2) 'native-viewer 'ordinary-file)))))
      (delete-file file))))

(ert-deftest appkit-media-file-presentation-settles-after-local-open ()
  (let (opened resolved rejected)
    (cl-letf (((symbol-function 'appkit-media-open-file)
               (lambda (file)
                 (setq opened file)
                 'viewer)))
      (should-not
       (appkit-media-file-presentation-start
        'context "/tmp/report.pdf" #'ignore
        (lambda (value) (setq resolved value))
        (lambda (reason) (setq rejected reason))))
      (should (equal opened "/tmp/report.pdf"))
      (should (eq resolved 'viewer))
      (should-not rejected))))

(ert-deftest appkit-media-video-presentation-settles-when-viewer-closes ()
  (let ((input
         (appkit-media-video-presentation-create
          '((url . "https://example.invalid/video.mp4"))
          :label "Effect video"))
        viewer
        resolved
        rejected
        closed)
    (cl-letf
        (((symbol-function 'appkit-media-video-session-create)
          (lambda (&rest _) 'session))
         ((symbol-function 'appkit-media-present-video-session)
          (lambda (&rest _)
            (setq viewer (generate-new-buffer " *media-effect-viewer*"))))
         ((symbol-function 'appkit-media-video-session-live-p)
          (lambda (session) (and session (not closed))))
         ((symbol-function 'appkit-media-video-session-close)
          (lambda (_session) (setq closed t))))
      (unwind-protect
          (let ((capability
                 (appkit-media-video-presentation-start
                  'context input #'ignore
                  (lambda (reason) (setq resolved reason))
                  (lambda (reason) (setq rejected reason)))))
            (should (appkit-cancellation-p capability))
            (should (eq (appkit-cancellation-kind capability) 'logical))
            (should-not resolved)
            (kill-buffer viewer)
            (should (eq resolved 'closed))
            (should-not rejected))
        (when (buffer-live-p viewer)
          (kill-buffer viewer))))))

(ert-deftest appkit-media-video-presentation-cancellation-does-not-settle ()
  (let ((input
         (appkit-media-video-presentation-create
          '((url . "https://example.invalid/video.mp4"))))
        viewer
        resolved
        closed)
    (cl-letf
        (((symbol-function 'appkit-media-video-session-create)
          (lambda (&rest _) 'session))
         ((symbol-function 'appkit-media-present-video-session)
          (lambda (&rest _)
            (setq viewer (generate-new-buffer " *media-effect-cancel*"))))
         ((symbol-function 'appkit-media-video-session-live-p)
          (lambda (session) (and session (not closed))))
         ((symbol-function 'appkit-media-video-session-close)
          (lambda (_session) (setq closed t))))
      (let ((capability
             (appkit-media-video-presentation-start
              'context input #'ignore
              (lambda (&rest _) (setq resolved t))
              #'ignore)))
        (funcall (appkit-cancellation-cancel capability))
        (should closed)
        (should-not (buffer-live-p viewer))
        (should-not resolved)))))

(ert-deftest appkit-media-video-setup-is-cancelled-with-its-viewer ()
  ;; In particular, setup may close its viewer before returning its capability.
  (dolist (ending '(close cancel synchronous-close))
    (let (viewer capability resolved rejected (cancel-count 0))
      (cl-letf (((symbol-function 'appkit-media-video-session-create)
                 (lambda (&rest _) 'session))
                ((symbol-function 'appkit-media-present-video-session)
                 (lambda (&rest _)
                   (setq viewer (generate-new-buffer " *video-setup-test*"))))
                ((symbol-function 'appkit-media-video-session-live-p)
                 (lambda (_) nil)))
        (unwind-protect
            (progn
              (setq capability
                    (appkit-media-video-presentation-start
                     nil
                     (appkit-media-video-presentation-create
                      '((url . "https://example.invalid/video.mp4"))
                      :setup-function
                      (lambda (_session buffer)
                        (when (eq ending 'synchronous-close) (kill-buffer buffer))
                        (appkit-cancellation-create
                         :kind 'logical
                         :cancel (lambda () (cl-incf cancel-count)))))
                     #'ignore
                     (lambda (value) (setq resolved value))
                     (lambda (error) (setq rejected error))))
              (pcase ending
                ('close (kill-buffer viewer))
                ('cancel (funcall (appkit-cancellation-cancel capability))))
              (should-not rejected)
              (should (= cancel-count 1))
              (should-not (buffer-live-p viewer))
              (should (eq resolved (unless (eq ending 'cancel) 'closed)))
              (funcall (appkit-cancellation-cancel capability))
              (should (= cancel-count 1)))
          (when (buffer-live-p viewer) (kill-buffer viewer)))))))

(ert-deftest appkit-media-image-cache-validates-before-publishing ()
  (let* ((directory (make-temp-file "appkit-image-policy-" t))
         (source (expand-file-name "source" directory))
         (base (expand-file-name "entry" directory))
         (final (concat base ".png"))
         (png (base64-decode-string
               "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+j3C8AAAAASUVORK5CYII="))
         published failure)
    (unwind-protect
        (cl-labels ((acquire (&rest options)
                      (setq published nil failure nil)
                      (apply #'appkit-media-cache-image-resource-async
                             (list (cons 'file source)) base
                             (lambda (file) (setq published file))
                             (lambda (reason) (setq failure reason))
                             :validate-image t options)))
          (with-temp-file source (set-buffer-multibyte nil) (insert png))
          (acquire)
          (should (equal published final))
          (acquire :max-filesize 8)
          (should failure)
          (with-temp-file source (insert "<html>login</html>"))
          (acquire)
          (should failure)
          (should-not published)
          (should (equal png (appkit-media--read-file-prefix final 512)))
          (should-not (file-exists-p (concat base ".img"))))
      (delete-directory directory t))))

(ert-deftest appkit-media-image-cache-and-previews-share-decoder-selection ()
  (let ((file (make-temp-file "appkit-image-decoder-"))
        (enabled '(AVIF)))
    (unwind-protect
        (cl-letf (((symbol-function 'image-type-available-p)
                   (lambda (type) (memq type '(png imagemagick))))
                  ((symbol-function 'imagemagick-filter-types) (lambda () enabled))
                  ((symbol-function 'create-image)
                   (lambda (source type _ &rest props)
                     (append (list 'image :type type :file source) props))))
          (with-temp-file file (insert "\0\0\0\034ftypavif\0\0\0\0avif"))
          (should (eq 'png (appkit-media-image-decoder 'png)))
          (should (appkit-media-image-file-supported-p file))
          (dolist (preview (list #'appkit-media-preview-image-from-file
                                 #'appkit-media-one-line-preview-image-from-file))
            (should (eq 'imagemagick (plist-get (cdr (funcall preview file)) :type))))
          (setq enabled nil)
          (should-not (appkit-media-image-file-supported-p file))
          (should-not (appkit-media-preview-image-from-file file))
          (should-not (appkit-media-one-line-preview-image-from-file file)))
      (delete-file file))))

(ert-deftest appkit-media-image-cache-normalizes-large-files-in-bounded-reads ()
  (let* ((file (make-temp-file "appkit-normalize-"))
         (bytes (concat "GIF89a" (make-string (* 600 1024) ?a)))
         (read (symbol-function 'insert-file-contents-literally))
         (coding-system-for-write 'binary))
    (unwind-protect
        (progn
          (write-region (concat "\r\n" bytes) nil file nil 'silent)
          (cl-letf (((symbol-function 'insert-file-contents-literally)
                     (lambda (name visit begin end &rest args)
                       (should (<= (- end begin) (* 256 1024)))
                       (apply read name visit begin end args))))
            (should (string-prefix-p "GIF89a" (appkit-media--normalize-image-cache-file file))))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            (should (equal (buffer-string) bytes))))
      (delete-file file))))

(ert-deftest appkit-media-queued-request-retains-download-policy ()
  (let* ((directory (make-temp-file "appkit-queued-policy-" t))
         (target (expand-file-name "entry" directory))
         (resource '((url . "https://example.invalid/file")))
         (appkit-media--pending-transfers nil)
         (appkit-media--pending-transfer-tail nil)
         (appkit-media--active-transfer-count 1)
         (appkit-media-transfer-concurrency 1)
         (appkit-media--inflight-transfers (make-hash-table :test #'equal))
         conflict used options)
    (unwind-protect
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest args)
                     (setq used plz-curl-default-args options args)
                     nil)))
          (appkit-media-copy-or-download-resource-async
           resource target #'ignore #'ignore :allow-redirects nil :max-time 7 :max-filesize 128)
          (appkit-media-copy-or-download-resource-async
           resource target #'ignore (lambda (reason) (setq conflict reason)))
          (should conflict)
          (should-not used)
          (setq appkit-media--active-transfer-count 0)
          (appkit-media--schedule-transfers)
          (should-not (member "--location" used))
          (should (equal (cadr (member "--max-filesize" used)) "128"))
          (should (= 7 (plist-get options :timeout)))
          (funcall (plist-get options :else) "canceled")
          (should-not (file-exists-p target)))
      (delete-directory directory t))))

(provide 'appkit-media-resource-test)

;;; appkit-media-resource-test.el ends here
