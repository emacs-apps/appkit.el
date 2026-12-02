;;; appkit-media-video-test.el --- Tests for video previews -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'appkit-media-video)

(defun appkit-media-video-test--buffer-generator (preview-buffer)
  "Return a generator reserving only the preview buffer as PREVIEW-BUFFER."
  (let ((original (symbol-function 'generate-new-buffer)))
    (lambda (name &optional inhibit-buffer-hooks)
      (if (equal name " *appkit-media-video-preview*")
          preview-buffer
        (funcall original name inhibit-buffer-hooks)))))

(defun appkit-media-video-test--write-frame (file)
  "Write the header of a 1 by 1 JPEG as simulated extractor output."
  (with-temp-file file
    (set-buffer-multibyte nil)
    (insert (unibyte-string #xff #xd8 #xff #xc0 0 11 8 0 1 0 1 1 1 0 0 #xff #xd9))))

(ert-deftest appkit-media-video-poster-cache-follows-size-not-autoplay ()
  (let ((appkit-media-inline-animation-enabled t)
        (appkit-media-preview-max-width 460)
        (appkit-media-preview-max-height 360))
    (let ((poster-key (appkit-media-video-preview-policy-key)))
      (let ((appkit-media-inline-animation-enabled nil))
        (should (equal poster-key (appkit-media-video-preview-policy-key))))
      (let ((appkit-media-preview-max-width 320))
        (should-not
         (equal poster-key (appkit-media-video-preview-policy-key)))))))

(ert-deftest appkit-media-video-preview-uses-static-poster-source ()
  (let ((appkit-media--video-preview-queue nil)
        (buffer (generate-new-buffer " *appkit-video-static-test*"))
        command
        executable-queries)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find)
                   (lambda (program)
                     (push program executable-queries)
                     (and (equal program "ffmpeg") "/usr/bin/ffmpeg")))
                  ((symbol-function 'generate-new-buffer)
                   (appkit-media-video-test--buffer-generator buffer))
                  ((symbol-function 'make-process)
                   (lambda (&rest properties)
                     (setq command (plist-get properties :command))
                     :static-process))
                  ((symbol-function 'process-status)
                   (lambda (_process) 'run)))
          (appkit-media-start-video-preview
           :key '(disco . "attachment-1")
           :source "https://cdn.example.invalid/long.mp4"
           :preview-source "https://media.example.invalid/poster.jpg"
           :cache-base (expand-file-name "appkit-static-preview" temporary-file-directory)
           :callback #'ignore)
          (should (equal "/usr/bin/ffmpeg" (car command)))
          (should (member "https://media.example.invalid/poster.jpg" command))
          (should-not
           (member "https://cdn.example.invalid/long.mp4" command))
          (should
           (member
            "thumbnail=24,scale=960:-2:force_original_aspect_ratio=decrease"
            command))
          (should (member "-frames:v" command))
          (should (string-suffix-p ".jpg" (car (last command))))
          (should (equal '("ffmpeg") executable-queries)))
      (when appkit-media--video-preview-queue
        (appkit-task-queue-cancel appkit-media--video-preview-queue))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest appkit-media-video-preview-cancels-and-drains-in-order ()
  (let* ((appkit-media--video-preview-queue nil)
         (appkit-media-video-preview-concurrency 1)
         (dir (make-temp-file "appkit-preview-queue" t))
         (target (expand-file-name "poster" dir))
         (source "https://example.invalid/clip.mp4")
         processes sentinels partials delivered)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find) (lambda (_) "ffmpeg"))
                  ((symbol-function 'processp) (lambda (p) (memq p processes)))
                  ((symbol-function 'process-live-p) (lambda (_) t))
                  ((symbol-function 'process-status) (lambda (_) 'run))
                  ((symbol-function 'delete-process)
                   (lambda (_)
                     (should-not (appkit-task-queue-pending-p
                                  appkit-media--video-preview-queue 'first))))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (push (car (last (plist-get args :command))) partials)
                     (push (plist-get args :sentinel) sentinels)
                     (car (push (make-symbol "process") processes))))
                  ((symbol-function 'appkit-media-preview-image-from-file)
                   (lambda (&rest _) (ert-fail "File-only job constructed an image"))))
          (dolist (key '(first skipped last))
            (appkit-media-start-video-preview
             :key key :source source :cache-base target :file-only t
             :callback (lambda (&rest args) (push args delivered))))
          (should (= 1 (length processes)))
          (appkit-media-cancel-video-preview 'skipped)
          (appkit-media-cancel-video-preview 'first)
          (should (= 2 (length processes)))
          (should-not (file-exists-p (cadr partials)))
          (appkit-media-video-test--write-frame (car partials))
          (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
                    ((symbol-function 'process-exit-status) (lambda (_) 0)))
            ;; A late completion from the cancelled job cannot affect the new file.
            (funcall (cadr sentinels) (cadr processes) "finished")
            (funcall (car sentinels) (car processes) "finished"))
          (should-not (appkit-task-queue-pending-p appkit-media--video-preview-queue))
          (should (equal delivered (list (list nil (concat target ".jpg")))))
          (should (file-exists-p (concat target ".jpg")))
          (should-not (file-exists-p (car partials))))
      (when appkit-media--video-preview-queue
        (appkit-task-queue-cancel appkit-media--video-preview-queue))
      (delete-directory dir t))))

(ert-deftest appkit-media-video-preview-extracts-one-frame-without-probe ()
  (let ((appkit-media--video-preview-queue nil)
        (buffer (generate-new-buffer " *appkit-video-poster-test*"))
        executable-queries
        command)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find)
                   (lambda (program)
                     (push program executable-queries)
                     (and (equal program "ffmpeg") "/usr/bin/ffmpeg")))
                  ((symbol-function 'generate-new-buffer)
                   (appkit-media-video-test--buffer-generator buffer))
                  ((symbol-function 'make-process)
                   (lambda (&rest properties)
                     (setq command (plist-get properties :command))
                     :static-process))
                  ((symbol-function 'process-status)
                   (lambda (_process) 'run)))
          (appkit-media-start-video-preview
           :key '(qq . "poster")
           :source "https://example.invalid/clip.mp4"
           :cache-base (expand-file-name "appkit-poster-preview" temporary-file-directory)
           :callback #'ignore)
          (should (equal '("ffmpeg") executable-queries))
          (should (member "-frames:v" command))
          (should (string-suffix-p ".jpg" (car (last command))))
          (should-not (member "-filter_complex" command)))
      (when appkit-media--video-preview-queue
        (appkit-task-queue-cancel appkit-media--video-preview-queue))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest appkit-media-video-preview-immediate-exit-completes-once ()
  (let* ((appkit-media--video-preview-queue nil)
         (directory (make-temp-file "appkit-video-race" t))
         (cache-base (expand-file-name "preview" directory))
         (buffer (generate-new-buffer " *appkit-video-race-test*"))
         (callback-count 0)
         callback-image)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find)
                   (lambda (program)
                     (and (equal program "ffmpeg") "/usr/bin/ffmpeg")))
                  ((symbol-function 'generate-new-buffer)
                   (appkit-media-video-test--buffer-generator buffer))
                  ((symbol-function 'make-process)
                   (lambda (&rest properties)
                     (let* ((command (plist-get properties :command))
                            (target (car (last command)))
                            (sentinel (plist-get properties :sentinel)))
                       (appkit-media-video-test--write-frame target)
                       (funcall sentinel :instant-process "finished\n")
                       :instant-process)))
                  ((symbol-function 'process-status)
                   (lambda (_process) 'exit))
                  ((symbol-function 'process-exit-status)
                   (lambda (_process) 0))
                  ((symbol-function 'process-buffer)
                   (lambda (_process) buffer))
                  ((symbol-function 'appkit-media-preview-image-from-file)
                   (lambda (_file) :preview-image)))
          (appkit-media-start-video-preview
           :key '(disco . "instant")
           :source "https://example.invalid/poster.jpg"
           :cache-base cache-base
           :callback
           (lambda (image _file)
             (setq callback-count (1+ callback-count)
                   callback-image image)))
          (should (= 1 callback-count))
          (should (eq :preview-image callback-image))
          (should-not
           (appkit-task-queue-pending-p appkit-media--video-preview-queue)))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (when (file-directory-p directory) (delete-directory directory t)))))

(ert-deftest appkit-media-video-decoration-shares-artwork-across-playback-slots ()
  (let* ((appkit-media--decoration-cache (make-hash-table :test #'equal))
         (file (make-temp-file "appkit-poster" nil ".svg"
                               "<svg xmlns='http://www.w3.org/2000/svg'/>"))
         (size '(80 . 40))
         (template (list 'image :type 'svg :file file :appkit-media-preview-size size))
         (embed (symbol-function 'svg-embed-base-uri-image))
         (count 0))
    (unwind-protect
        (cl-letf (((symbol-function 'image-type-available-p) (lambda (_) t))
                  ((symbol-function 'svg-embed) nil)
                  ((symbol-function 'image-size)
                   (lambda (&rest _) (ert-fail "Measured a prepared poster")))
                  ((symbol-function 'svg-embed-base-uri-image)
                   (lambda (&rest args) (cl-incf count) (apply embed args))))
          (let* ((first (appkit-media-decorate-preview-image
                         (append template '(:appkit-media-playback first
                                            :appkit-media-slot-key one))
                         :namespace 'preview :play-icon t))
                 (second (appkit-media-decorate-preview-image
                          (append template '(:appkit-media-playback second
                                             :appkit-media-slot-key two))
                          :namespace 'preview :play-icon t)))
            (should (= 1 count))
            (should-not (string-match-p "base64" (image-property first :data)))
            (should (equal (file-name-directory file)
                           (file-name-directory (image-property first :base-uri))))
            (should (eq (plist-get (cdr first) :data) (plist-get (cdr second) :data)))
            (should (equal first second))
            (should-not (appkit-media-image-playback (copy-tree second)))
            (should (eq 'second (appkit-media-image-playback second)))
            (should (eq 'one (appkit-media-image-slot-key first)))
            (should (eq 'two (appkit-media-image-slot-key second)))
            (with-temp-file file (insert "<svg xmlns='http://www.w3.org/2000/svg'> </svg>"))
            (let ((updated (appkit-media-decorate-preview-image template :namespace 'preview :play-icon t)))
              (should-not (equal (image-property first :appkit-media-file-version)
                                 (image-property updated :appkit-media-file-version))))
            (should (= 2 count))))
      (delete-file file))))

(ert-deftest appkit-media-video-decoration-cache-is-namespaced ()
  (let ((appkit-media--decoration-cache
         (make-hash-table :test #'equal)))
    (puthash '(qq source) :qq appkit-media--decoration-cache)
    (puthash '(disco source) :disco appkit-media--decoration-cache)
    (appkit-media-clear-decoration-cache 'qq)
    (should-not (gethash '(qq source)
                         appkit-media--decoration-cache))
    (should (eq :disco
                (gethash '(disco source)
                         appkit-media--decoration-cache)))))

(ert-deftest appkit-media-video-preview-rejects-unsafe-input-protocols ()
  (let ((appkit-media--video-preview-queue nil)
        spawned
        callback-arguments)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_program) "/usr/bin/ffmpeg"))
              ((symbol-function 'make-process)
               (lambda (&rest _)
                 (setq spawned t)
                 :process)))
      (dolist
          (source
           (list
            "file:///etc/passwd"
            "https://user@example.invalid/video.mp4"
            (concat "https://example.invalid/video.mp4\""
                    "\n--output /tmp/injected")))
        (setq callback-arguments nil)
        (appkit-media-start-video-preview
         :key '(test . unsafe)
         :source source
         :cache-base "/tmp/appkit-unsafe-preview"
         :callback (lambda (&rest arguments)
                     (setq callback-arguments arguments)))
        (should (equal '(nil nil) callback-arguments))
        (should-not spawned)
        (should-not
         appkit-media--video-preview-queue)))))

(provide 'appkit-media-video-test)

;;; appkit-media-video-test.el ends here
