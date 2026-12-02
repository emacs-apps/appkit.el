;;; appkit-media-inline-test.el --- Buffer-owned media occurrence tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'appkit-media-inline)
(require 'button)
(require 'appkit-chat-ins)
(require 'appkit-projection)
(require 'appkit-app)

(defun appkit-media-inline-test--image (&rest options)
  "Prepare an inert poster through the public image API with OPTIONS."
  (apply #'appkit-media-image-with-resource
         '(image :type png :width 80 :height 20 :appkit-media-nslices 2)
         nil options))

(defun appkit-media-inline-test--insert (image &optional slices)
  "Insert prepared IMAGE, optionally as SLICES, and return its mounted host."
  (let ((start (point)))
    (if slices
        (appkit-media-insert-image-slices image)
      (insert (appkit-media-image-display-string image "[image]")))
    (appkit-media-inline-mount start (point))
    (appkit-media-inline-host-at-point start)))

(defconst appkit-media-inline-test--surface-type
  (appkit-surface-type-create
   :name 'appkit-inline-test
   :mode #'fundamental-mode
   :init (lambda (_context input)
           (appkit-next
            :model input
            :render (appkit-projection-change-create
                     :full-p t
                     :frame-p t)))
   :update (lambda (_context _model message)
             (appkit-next
              :model message
              :render (appkit-projection-change-create
                       :full-p t
                       :frame-p t)))
   :renderer-factory
   (lambda (_surface)
     (appkit-projection-renderer-create
      :project-all
      (lambda (_surface _app model)
        (when-let* ((body (plist-get model :body)))
          (list (appkit-projection-row-create
                 :key 'row
                 :payload body))))
      :project-frame
      (lambda (_surface _app model)
        (cons (or (plist-get model :header) "")
              (or (plist-get model :footer) "")))
      :printer (lambda (_surface _app row)
                 (insert (appkit-projection-row-payload row)))
      :anchor-property 'row
      :no-separator-p t))))

(defmacro appkit-media-inline-test--with-surface (model &rest body)
  "Run BODY with a real app-owned `surface' displaying MODEL."
  (declare (indent 1) (debug (form body)))
  `(with-temp-buffer
     (let ((app (appkit-app-start
                 (appkit-app-type-create
                  :name 'appkit-inline-test
                  :init (lambda (_context _input)
                          (appkit-next :model nil :render appkit-render-none))
                  :update (lambda (_context _model _message)
                            (appkit-next-reject 'unsupported))
                  :shutdown #'ignore)
                 :identity (make-symbol "inline-test")))
           surface)
       (unwind-protect
           (progn
             (setq surface
                   (appkit-open-generated-surface
                    appkit-media-inline-test--surface-type
                    :app app :identity 'media :input ,model
                    :buffer (current-buffer)))
             ,@body)
         (when (and surface (appkit-surface-alive-p surface))
           (appkit-surface-stop surface))
         (appkit-app-close app)))))

(ert-deftest appkit-media-inline-passive-emoji-preserves-reaction-button ()
  (with-temp-buffer
    (let ((poster (appkit-media-inline-test--image :animated t :interaction nil))
          (reactions 1)
          (last-command-event ?\r))
      (appkit-chat-ins-insert-reaction-line
       '(wave)
       :label-function
       (lambda (_)
         (concat "[" (appkit-media-image-display-string poster ":wave:") " 1]"))
       :action-function (lambda (_) (cl-incf reactions)))
      (appkit-media-inline-mount (point-min) (point-max))
      (let ((host (appkit-media-inline-host-at-point 2))
            (source (buffer-string)))
        (should host)
        (goto-char 3)
        (call-interactively
         (lookup-key (get-char-property (point) 'keymap) (kbd "RET")))
        (should (= reactions 2))
        (appkit-media--inline-show-canvas
         host nil '(image :type canvas :width 80 :height 20))
        (call-interactively
         (lookup-key (get-char-property (point) 'keymap) (kbd "RET")))
        (should (= reactions 3))
        (should (equal-including-properties source (buffer-string)))))))

(ert-deftest appkit-media-inline-styling-preserves-host-until-text-replacement ()
  (with-temp-buffer
    (let* ((host (appkit-media-inline-test--insert
                  (appkit-media-inline-test--image)))
           (end (point)))
      (add-text-properties 1 end '(face shadow message-id "42"))
      (should (appkit-media-inline-host-live-p host))
      (goto-char 3)
      (delete-char 1)
      (insert "x")
      (should-not (appkit-media-inline-host-live-p host))
      (should-not (appkit-media-inline-host-at-point 1)))))

(ert-deftest appkit-media-inline-canvas-slices-preserve-row-geometry ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'appkit-media-image-object-valid-p)
               (lambda (&rest _) t))
              ((symbol-function 'appkit-geometry-default-line-pixel-height)
               (lambda () 10)))
      (let* ((rows (appkit-media-image-slice-rows
                    (appkit-media-inline-test--image)))
             (canvas '(image :type canvas :width 80 :height 20)))
        ;; A layout may put unrelated text between slices of the same image.
        (insert (car rows) " caption\n" (cadr rows))
        (let ((host (car (appkit-media-inline-mount 1 (point-max))))
              (source (buffer-string)))
          (should (eq host (appkit-media-inline-host-at-point (1- (point-max)))))
          (appkit-media--inline-show-canvas host nil canvas)
          (should (equal (get-char-property 1 'display)
                         (list '(slice 0 0 1.0 10) canvas)))
          (should (equal (get-char-property (1- (point-max)) 'display)
                         (list '(slice 0 10 1.0 10) canvas)))
          (should (equal-including-properties source (buffer-string)))
          (delete-region (1- (point-max)) (point-max))
          (should-not (appkit-media-inline-host-at-point 1)))))))

(ert-deftest appkit-media-inline-unsliced-canvas-keeps-full-image-height ()
  (with-temp-buffer
    (let* ((image (appkit-media-image-with-resource
                   '(image :type png :width 64 :height 64) nil))
           (host (appkit-media-inline-test--insert image))
           (canvas '(image :type canvas :width 64 :height 64)))
      (appkit-media--inline-show-canvas host nil canvas)
      (should (equal (get-char-property 1 'display)
                     (list '(slice 0 0 1.0 1.0) canvas))))))

(ert-deftest appkit-media-inline-visibility-rejects-hidden-and-iconified-frames ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((host (appkit-media-inline-test--insert
                   (appkit-media-inline-test--image :kind 'video)))
            (visibility t)
            (visible-start 1))
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                  ((symbol-function 'window-start) (lambda (_) visible-start))
                  ((symbol-function 'window-end) (lambda (&rest _) (point-max)))
                  ((symbol-function 'pos-visible-in-window-p)
                   (lambda (&rest _) (ert-fail "Visibility forced pixel layout")))
                  ((symbol-function 'frame-visible-p) (lambda (_) visibility)))
          (should (eq (appkit-media--inline-visible-p host) (selected-window)))
          (setq visibility nil)
          (should-not (appkit-media--inline-visible-p host))
          (setq visibility 'icon)
          (should-not (appkit-media--inline-visible-p host))
          (setq visibility t visible-start (point-max))
          (should-not (appkit-media--inline-visible-p host)))))))

(defconst appkit-media-inline-test--png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAIAAAABCAIAAAB7QOjdAAAADUlEQVR4nGP4zwAE/wEHAAH/4iOeWQAAAABJRU5ErkJggg==")
  "A 2×1 PNG for the native viewport geometry tests.")

(ert-deftest appkit-media-inline-target-tracks-scaled-poster-geometry ()
  "Text-scaled slices and their native viewport retain the same aspect."
  (skip-unless (and (display-graphic-p)
                    (image-type-available-p 'canvas)
                    (image-type-available-p 'png)))
  (require 'face-remap)
  (let ((file (make-temp-file "appkit-inline-geometry-" nil ".png"))
        (original-players (copy-sequence video--players)))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region
             appkit-media-inline-test--png
             nil file nil 'silent))
          (save-window-excursion
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (dolist (rows '(2 1))
                (let ((image (appkit-media-image-with-resource
                              (create-image file 'png nil
                                            :height (cons rows 'ch)
                                            :appkit-media-nslices rows :scale 1.0)
                              (appkit-media-resource-create :file file))))
                  (dolist (scale '(0 3 -2 0))
                    (text-scale-set scale)
                    (erase-buffer)
                    (let* ((height (* rows (appkit-geometry-default-line-pixel-height)))
                           (host (appkit-media-inline-test--insert image t))
                           (lease (appkit-media--inline-ensure host))
                           (inline (appkit-media-video-inline-inline lease)))
                      (video-inline-prepare inline)
                      (let ((target (video-inline-target inline)))
                        (should (= (video-target-width target) (* 2 height)))
                        (should (= (video-target-height target) height))
                        (should (equal (image-size (video-target-canvas target) t)
                                       (cons (* 2 height) height))))))))
              (erase-buffer)
              (text-scale-set 3)
              (let* ((image (appkit-media-image-with-resource
                             (create-image file 'png nil :height 64 :scale 1.0)
                             (appkit-media-resource-create :file file)))
                     (host (appkit-media-inline-test--insert image))
                     (lease (appkit-media--inline-ensure host))
                     (inline (appkit-media-video-inline-inline lease)))
                (video-inline-prepare inline)
                (should (equal
                         (image-size (video-target-canvas
                                      (video-inline-target inline)) t)
                         '(128 . 64)))))))
      (dolist (player (copy-sequence video--players))
        (unless (memq player original-players) (video-player-close player)))
      (delete-file file))))

(ert-deftest appkit-media-inline-unsliced-animation-follows-buffer-zoom ()
  (skip-unless (and (display-graphic-p) (image-type-available-p 'canvas)
                    (image-type-available-p 'png)))
  (let ((file (make-temp-file "appkit-inline-zoom-" nil ".png" appkit-media-inline-test--png)))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-scale-set 2)
            (let* ((poster (create-image file 'png nil :height '(0.8 . ch) :scale 1.0))
                   (image (appkit-media-image-with-resource
                           poster (appkit-media-resource-create :file file)
                           :animated t :autoplay nil))
                   (original (copy-tree image)))
              ;; The first glyph stays static, providing Emacs's actual glyph
              ;; size in the same window and face as the playing occurrence.
              (insert (appkit-media-image-display-string poster "x") "\n")
              (let* ((start (point))
                     (host (appkit-media-inline-test--insert image))
                     (inline (appkit-media-video-inline-inline
                              (appkit-media--inline-ensure host))))
                (cl-flet ((pixels (position)
                            (posn-object-width-height (posn-at-point position))))
                  (redisplay t)
                  (should (equal (pixels 1) (pixels start)))
                  (video-inline-prepare inline)
                  (let* ((target (video-inline-target inline))
                         (canvas (video-target-canvas target)))
                    ;; Deliver the native first-frame callback synchronously.
                    (funcall (video-target-present-function target) target)
                    (dolist (scale '(2 -2 0 3))
                      (text-scale-set scale)
                      (redisplay t)
                      (let ((size (pixels 1)))
                        (should (eq canvas (posn-image (posn-at-point start))))
                        (should (equal size (pixels start)))
                        (appkit-media--inline-placed host)
                        (should (equal size (cons (video-target-width target)
                                                  (video-target-height target))))
                        (should (eq canvas (video-target-canvas target))))))
                  (should (equal image original)))))))
      (delete-file file))))

(ert-deftest appkit-media-inline-adjacent-edits-preserve-exact-ownership ()
  (with-temp-buffer
    (let ((host (appkit-media-inline-test--insert
                 (appkit-media-inline-test--image))))
      (goto-char 1)
      (insert "prefix\n")
      (should (eq host (appkit-media-inline-host-at-point 8)))
      (should-not (appkit-media-inline-host-at-point 7))
      (goto-char (point-max))
      (insert "\ndraft")
      (should (appkit-media-inline-host-live-p host))
      (should-not (appkit-media-inline-host-at-point (- (point-max) 6)))
      (fundamental-mode)
      (should-not (appkit-media-inline-host-live-p host)))))

(ert-deftest appkit-media-inline-property-only-retirement-removes-old-actions ()
  (dolist (replacement '(removed passive))
    (with-temp-buffer
      (let ((host (appkit-media-inline-test--insert
                   (appkit-media-inline-test--image))))
        (with-silent-modifications
          (if (eq replacement 'removed)
              (remove-text-properties 1 (point-max) '(appkit-media-occurrence nil))
            (let ((text (appkit-media-image-display-string
                         (appkit-media-inline-test--image :interaction nil)
                         "[image]")))
              (set-text-properties 1 (point-max) (text-properties-at 0 text)))))
        (appkit-media-inline-mount 1 (point-max))
        (should-not (appkit-media-inline-host-live-p host))
        (should-not (appkit-media-inline-host-at-point 1))
        (should-not (get-char-property 1 'keymap))))))

(ert-deftest appkit-media-inline-reprint-keeps-host-owner-and-live-geometry ()
  (let* ((prepare (lambda (height source)
                    (appkit-media-image-display-string
                     (appkit-media-image-with-resource
                      (list 'image :type 'png :width 80 :height height)
                      (list (cons 'file source))
                      :kind 'video
                      :slot-key 'canvas)
                     (format "preview-%s" height))))
         (native (video--make-inline
                  :width 80
                  :height 20))
         (lease (appkit-media--video-inline-create :inline native))
         closed)
    (cl-letf (((symbol-function 'appkit-media-video-inline-close)
               (lambda (inline) (push inline closed)))
              ((symbol-function 'appkit-media-video-inline-bind-controls) #'ignore)
              ((symbol-function 'image-size) (lambda (image &rest _) (cons 80 (plist-get (cdr image) :height)))))
      (appkit-media-inline-test--with-surface (list :body (funcall prepare 20 "/same.webm"))
        (let* ((host (appkit-media-inline-host-at-point 1))
               (handle (appkit-media-inline-host-owner-handle host)))
          (setf (video-inline-buffer native) (current-buffer)
                (appkit-media-inline-host-inline host) lease)
          (appkit-surface-send surface (list :body (funcall prepare 40 "/same.webm")))
          (should (eq host (appkit-media-inline-host-at-point 1)))
          (should (eq handle (appkit-media-inline-host-owner-handle host)))
          (should (appkit-handle-alive-p handle))
          (should (eq lease (appkit-media-inline-host-inline host)))
          (should (= (video-inline-height native) 40))
          (should (eq (video-inline-anchor native) (car (appkit-media-inline-host-overlays host))))
          (should-not closed)
          ;; The same presentation slot with different media is a new instance.
          (appkit-surface-send surface (list :body (funcall prepare 60 "/different.webm")))
          (should-not (eq host (appkit-media-inline-host-at-point 1)))
          (should-not (appkit-handle-alive-p handle))
          (should (equal closed (list lease)))
          (should-not appkit-media--inline-parked))))))

(ert-deftest appkit-media-inline-pending-resolution-survives-park-and-adopt ()
  (let* (resolve cancelled used
         (image (appkit-media-inline-test--image
                 :slot-key 'canvas :cache-key 'content
                 :resolve-function (lambda (ready _reject)
                                     (setq resolve ready)
                                     (lambda () (setq cancelled t)))))
         (text (appkit-media-image-display-string image "preview")))
    (appkit-media-inline-test--with-surface (list :body text)
      (let* ((host (appkit-media-inline-host-at-point 1))
             (handle (appkit-media-inline-host-owner-handle host)))
        (appkit-media--inline-use host 'inline)
        (let ((request (appkit-media-inline-host-pending host)))
          (appkit-surface-send surface (list :body (concat text "!")))
          (should (eq request (appkit-media-inline-host-pending host)))
          (should (eq host (appkit-media-inline-host-at-point 1))))
        (cl-letf (((symbol-function 'appkit-media--inline-ensure)
                   (lambda (current)
                     (should (appkit-media-inline-host-live-p current))
                     (should (eq current host))
                     'lease))
                  ((symbol-function 'appkit-media-video-inline-play)
                   (lambda (lease) (push lease used))))
          (appkit-with-content-update surface
            (erase-buffer)
            (should (appkit-media-inline-host-parked host))
            (should (appkit-media--inline-alive-p host))
            (funcall resolve '((file . "/resolved.webm")))
            (should-not used)
            (should (appkit-media-inline-host-resume host))
            (insert text))
          (should (equal used '(lease))))
        (should (eq handle (appkit-media-inline-host-owner-handle host)))
        (should-not (appkit-media-inline-host-pending host))
        (should-not (appkit-media-inline-host-resume host))
        (should-not cancelled)
        (should-not appkit-media--inline-parked)))))

(ert-deftest appkit-media-inline-removal-fences-parked-resolver-callback ()
  (let* (resolve (cancelled 0)
         (image (appkit-media-inline-test--image
                 :slot-key 'canvas :cache-key 'content
                 :resolve-function
                 (lambda (ready _reject)
                   (setq resolve ready)
                   (lambda ()
                     (cl-incf cancelled)
                     (funcall ready '((file . "/late.webm")))))))
         (text (appkit-media-image-display-string image "preview")))
    (appkit-media-inline-test--with-surface (list :body text)
      (let ((host (appkit-media-inline-host-at-point 1)))
        (appkit-media--inline-use host 'inline)
        (appkit-with-content-update surface
          (erase-buffer)
          (should (appkit-media-inline-host-parked host)))
        (should (= cancelled 1))
        (should-not (appkit-media--inline-alive-p host))
        (should-not (appkit-media-inline-host-resource host))
        (funcall resolve '((file . "/later.webm")))
        (should-not (appkit-media-inline-host-resource host))
        (should-not appkit-media--inline-hosts)
        (should-not appkit-media--inline-parked)))))

(ert-deftest appkit-media-inline-failed-adoption-releases-all-parked-hosts ()
  (let* ((first (appkit-media-image-display-string
                 (appkit-media-inline-test--image :slot-key 'first :cache-key 'a) "one"))
         (second (appkit-media-image-display-string
                  (appkit-media-inline-test--image :slot-key 'second :cache-key 'b) "two"))
         (closed 0))
    (appkit-media-inline-test--with-surface (list :body (concat first "\n" second))
      (let* ((hosts (copy-sequence appkit-media--inline-hosts))
             (handles (mapcar #'appkit-media-inline-host-owner-handle hosts)))
        (dolist (host hosts)
          (setf (appkit-media-inline-host-cancel host) (lambda () (cl-incf closed))))
        (cl-letf (((symbol-function 'appkit-media--inline-placed)
                   (lambda (_) (error "Layout failed"))))
          (should-error
           (appkit-with-content-update surface
             (erase-buffer)
             (insert first "\n" second))))
        (should (= closed 2))
        (should-not (cl-some #'appkit-handle-alive-p handles))
        (should-not appkit-media--inline-hosts)
        (should-not appkit-media--inline-parked)))))

(ert-deftest appkit-media-inline-owner-stop-during-park-releases-pending-work ()
  (let* (resolve (cancelled 0)
         (image (appkit-media-inline-test--image
                 :slot-key 'canvas :cache-key 'content
                 :resolve-function (lambda (ready _reject)
                                     (setq resolve ready)
                                     (lambda () (cl-incf cancelled))))))
    (appkit-media-inline-test--with-surface
        (list :body (appkit-media-image-display-string image "preview"))
      (let ((host (appkit-media-inline-host-at-point 1)))
        (appkit-media--inline-use host 'inline)
        (appkit-with-content-update surface
          (erase-buffer)
          (appkit-surface-stop surface)
          (funcall resolve '((file . "/late.webm"))))
        (should (= cancelled 1))
        (should-not (appkit-media-inline-host-resource host))
        (should-not (appkit-media--inline-alive-p host))
        (should-not appkit-media--inline-parked)))))

(ert-deftest appkit-media-inline-stale-resolution-is-cancelled-and-ignored ()
  (with-temp-buffer
    (let (success failure cancelled)
      (let ((host
             (appkit-media-inline-test--insert
              (appkit-media-inline-test--image
               :resolve-function
               (lambda (ready reject)
                 (setq success ready failure reject)
                 (lambda () (setq cancelled t)))))))
        (cl-letf (((symbol-function 'appkit-media--inline-canvas-p) (lambda (_) t)))
          (appkit-media-inline-host-activate host))
        (delete-region 1 (point-max))
        (should cancelled)
        (funcall success '((url . "https://example.invalid/stale")))
        (funcall failure "late error")
        (should-not (appkit-media-inline-host-resource host))
        (should-not (appkit-media-inline-host-live-p host))))))

(ert-deftest appkit-media-inline-deferred-animation-directive-selects-presentation ()
  (pcase-dolist (`(,directive ,detected ,presentation ,expected)
                 '((t nil nil inline) (nil t nil viewer)
                   (auto t nil inline) (auto nil nil viewer)
                   (t nil inline inline)))
    (with-temp-buffer
      (let* (resolve actions
             (host
              (appkit-media-inline-test--insert
               (appkit-media-inline-test--image
                :animated directive
                :resolve-function (lambda (ready _reject) (setq resolve ready) nil))))
             (lease (appkit-media--video-inline-create :inline (video--make-inline))))
        ;; Isolate native presentation effects, not source or ownership logic.
        (cl-letf (((symbol-function 'appkit-media--file-animated-p)
                   (lambda (_) detected))
                  ((symbol-function 'appkit-media--inline-ensure) (lambda (_) lease))
                  ((symbol-function 'appkit-media-video-inline-play)
                   (lambda (_) (push 'inline actions)))
                  ((symbol-function 'appkit-media-present-video-inline)
                   (lambda (&rest _) (push 'viewer actions))))
          (appkit-media--inline-use host presentation)
          (funcall resolve '((file . "/resolved/media")))
          (should (equal actions (list expected))))))))

(ert-deftest appkit-media-inline-reused-string-has-independent-occurrences ()
  (with-temp-buffer
    (let ((text (appkit-media-image-display-string
                 (appkit-media-inline-test--image) ":x:")))
      (insert text text)
      (let ((hosts (appkit-media-inline-mount (point-min) (point-max))))
        (should (= (length hosts) 2))
        (should-not (eq (car hosts) (cadr hosts)))
        (appkit-media-inline-mount (point-min) (point-max))
        (should (eq (car hosts) (appkit-media-inline-host-at-point 1)))
        (delete-region 1 4)
        (should-not (appkit-media-inline-host-live-p (car hosts)))
        (should (eq (cadr hosts) (appkit-media-inline-host-at-point 1)))))))

(ert-deftest appkit-media-inline-copied-input-does-not-borrow-runtime-state ()
  (let ((first (generate-new-buffer " *appkit-media-source*"))
        (second (generate-new-buffer " *appkit-media-destination*"))
        original copied)
    (unwind-protect
        (let ((text (appkit-media-image-display-string
                     (appkit-media-inline-test--image) ":x:")))
          (with-current-buffer first
            (insert text)
            (setq original (car (appkit-media-inline-mount 1 (point-max))))
            (appkit-media--inline-show-canvas
             original nil '(image :type canvas :width 80 :height 20))
            (setq copied (buffer-string))
            (should (equal-including-properties text copied)))
          (with-current-buffer second
            (insert copied)
            (let ((destination (car (appkit-media-inline-mount 1 (point-max)))))
              (should-not (eq original destination))
              (kill-buffer first)
              (should-not (appkit-media-inline-host-live-p original))
              (should (appkit-media-inline-host-live-p destination)))))
      (when (buffer-live-p first) (kill-buffer first))
      (when (buffer-live-p second) (kill-buffer second)))))

(ert-deftest appkit-media-inline-silent-ewoc-deletion-cancels-resolution ()
  (let* (resolve cancelled
         (image (appkit-media-inline-test--image
                 :resolve-function
                 (lambda (ready _reject)
                   (setq resolve ready)
                   (lambda () (setq cancelled t)))))
         (text (appkit-media-image-display-string image "preview")))
    (appkit-media-inline-test--with-surface (list :body text)
      (let ((host (appkit-media-inline-host-at-point (point-min))))
        (cl-letf (((symbol-function 'appkit-media--inline-canvas-p) (lambda (_) t)))
          (appkit-media-inline-host-activate host))
        (appkit-surface-send surface nil)
        (should cancelled)
        (should-not (appkit-media-inline-host-live-p host))
        (should-not appkit-media--inline-hosts)
        (funcall resolve '((url . "https://example.invalid/late")))
        (should-not (appkit-media-inline-host-resource host))))))

(ert-deftest appkit-media-inline-initial-surface-mount-keeps-owner-fence ()
  (let ((text (appkit-media-image-display-string
               (appkit-media-inline-test--image) "[image]")))
    (appkit-media-inline-test--with-surface (list :body text)
      (let ((host (appkit-media-inline-host-at-point (point-min))))
        (should (appkit-media-inline-host-live-p host))
        (should (eq (appkit-media-inline-host-owner host) surface))
        (appkit-surface-stop surface)
        (should (buffer-live-p (current-buffer)))
        (should-not (appkit-media-inline-host-live-p host))))))

(ert-deftest appkit-media-inline-owner-retirement-fences-reentrant-resolution ()
  (let* (resolve
         (image (appkit-media-inline-test--image
                 :resolve-function
                 (lambda (ready _reject)
                   (setq resolve ready)
                   (lambda ()
                     (funcall ready '((url . "https://example.invalid/late"))))))))
    (appkit-media-inline-test--with-surface
        (list :body (appkit-media-image-display-string image "preview"))
      (let ((host (appkit-media-inline-host-at-point (point-min))))
        (cl-letf (((symbol-function 'appkit-media--inline-canvas-p) (lambda (_) t)))
          (appkit-media-inline-host-activate host))
        (should resolve)
        (appkit-surface-stop surface)
        (should-not (appkit-media-inline-host-live-p host))
        (should-not (appkit-media-inline-host-resource host))))))

(ert-deftest appkit-media-inline-header-only-render-is-mounted-and-retired ()
  (let ((text (appkit-media-image-display-string
               (appkit-media-inline-test--image) "[image]")))
    (appkit-media-inline-test--with-surface (list :header text)
      (let ((host (appkit-media-inline-host-at-point (point-min))))
        (should (appkit-media-inline-host-live-p host))
        (appkit-surface-send surface (list :footer text))
        (should-not (appkit-media-inline-host-live-p host))
        (should (appkit-media-inline-host-live-p
                 (appkit-media-inline-host-at-point (point-min))))))))

(ert-deftest appkit-media-inline-failed-initial-presentation-releases-handles ()
  (with-temp-buffer
    (let* ((app (appkit-app-start
                 (appkit-app-type-create
                  :name 'appkit-inline-test
                  :init (lambda (_context _input)
                          (appkit-next
                           :model nil
                           :render appkit-render-none))
                  :update (lambda (_context _model _message)
                            (appkit-next-reject 'unsupported))
                  :shutdown #'ignore)
                 :identity (make-symbol "inline-failure")))
           cancelled host
           (image (appkit-media-inline-test--image
                   :resolve-function
                   (lambda (_ready _reject)
                     (lambda () (setq cancelled t)))))
           (complete (symbol-function 'appkit-media--render-complete)))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'appkit-media--render-complete)
                       (lambda (owner start end success)
                         (funcall complete owner start end success)
                         (when success
                           (setq host (appkit-media-inline-host-at-point start))
                           (appkit-media--inline-use host nil)
                           (error "Presentation failed after acquiring a handle")))))
              (should-error
               (appkit-open-generated-surface
                appkit-media-inline-test--surface-type
                :app app
                :identity 'media
                :buffer (current-buffer)
                :input (list :body (appkit-media-image-display-string image "[image]")))))
            ;; Check before buffer death or app shutdown could hide a leak.
            (should (buffer-live-p (current-buffer)))
            (should cancelled)
            (should-not (appkit-media-inline-host-live-p host))
            (should-not appkit-media--inline-hosts))
        (appkit-app-close app)))))

(defun appkit-media-inline-test--thumbnail (&optional animated)
  "Prepare a known-geometry thumbnail without starting native work."
  (let* ((poster (list 'image :type 'canvas :width '(2.0 . ch) :height '(1 . ch)))
         (thumbnail (appkit-media--thumbnail-create
                     :source "/poster.png"
                     :width 40
                     :height 20
                     :fit 'cover
                     :background "#ffffff"
                     :poster poster)))
    (appkit-media-image-with-resource
     (list 'image :type 'pbm :data "P1\n1 1\n0\n"
           :width 40 :height 20 :appkit-media-nslices 1
           :appkit-media-thumbnail thumbnail)
     '((file . "/poster.png"))
     :interaction nil
     :animated animated
     :fit 'cover)))

(ert-deftest appkit-media-inline-static-and-disabled-autoplay-mount-without-player ()
  (dolist (animated '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((appkit-media-inline-animation-enabled nil))
          (cl-letf (((symbol-function 'video-inline-request-visibility-update) #'ignore)
                    ((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                    ((symbol-function 'image-type-available-p) (lambda (_) t))
                    ((symbol-function 'appkit-media--inline-visible-p) (lambda (_) t))
                    ((symbol-function 'video-background-color) (lambda (&rest _) "#ffffff"))
                    ((symbol-function 'appkit-media--inline-ensure)
                     (lambda (&rest _) (ert-fail "Created static native pipeline")))
                    ((symbol-function 'window-end) (lambda (&rest _) (point-max))))
            (let* ((image (appkit-media-inline-test--thumbnail animated))
                   (text (appkit-media-one-line-image-display-string image "[image]"))
                   (canvas (appkit-media--image-poster image)))
              (insert text text)
              (let ((hosts (appkit-media-inline-mount 1 (point-max))))
                (should (= 2 (length hosts)))
                (should-not (eq (car hosts) (cadr hosts)))
                (appkit-media--inline-start-visible)
                (appkit-media--inline-start-visible)
                (should (eq canvas (cadr (get-char-property 1 'display))))
                (should-not (appkit-media-inline-host-inline (car hosts)))
                (should-not (appkit-media-inline-host-map (car hosts)))
                (delete-region 1 (1+ (length text)))
                (should-not (appkit-media-inline-host-live-p (car hosts)))
                (should (appkit-media-inline-host-live-p (cadr hosts)))))))))))

(ert-deftest appkit-media-inline-thumbnail-background-refresh-does-not-mutate-plan ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'video-inline-request-visibility-update) #'ignore))
      (let* ((image (appkit-media-inline-test--thumbnail))
             (thumbnail (plist-get (cdr image) :appkit-media-thumbnail))
             (host (appkit-media-inline-test--insert image))
             (replacement (appkit-media--thumbnail-create
                           :source "/poster.png"
                           :width 40
                           :height 20
                           :fit 'cover
                           :background "#000000"
                           :poster (list 'image :type 'canvas :width 40 :height 20)))
             (requests 0))
        (cl-letf (((symbol-function 'appkit-media--inline-visible-p) (lambda (_) t))
                  ((symbol-function 'video-background-color) (lambda (&rest _) "#000000"))
                  ((symbol-function 'appkit-media--thumbnail-get)
                   (lambda (source width height fit background)
                     (should (equal (list source width height fit background)
                                    '("/poster.png" 40 20 cover "#000000")))
                     (cl-incf requests)
                     replacement)))
          (appkit-media--inline-refresh-thumbnail host)
          (appkit-media--inline-refresh-thumbnail host)
          (should (= 1 requests))
          (should (eq thumbnail (plist-get (cdr image) :appkit-media-thumbnail)))
          (should (eq replacement (appkit-media-inline-host-thumbnail host)))
          (should (eq (appkit-media--thumbnail-poster replacement)
                      (cadr (get-char-property 1 'display)))))))))

(ert-deftest appkit-media-inline-thumbnail-activation-uses-known-scaled-geometry ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'video-inline-request-visibility-update) #'ignore))
      (let* ((image (appkit-media-inline-test--thumbnail t))
             (host (appkit-media-inline-test--insert image))
             (lease (appkit-media--video-inline-create :inline (video--make-inline)))
             dimensions arguments closed)
        (cl-letf (((symbol-function 'image-size)
                   (lambda (&rest _) (ert-fail "Decoded known thumbnail geometry")))
                  ((symbol-function 'appkit-geometry-default-line-pixel-height) (lambda () 30))
                  ((symbol-function 'appkit-media-video-session-create)
                   (lambda (resource &rest _)
                     (should (equal resource '((file . "/poster.png"))))
                     'session))
                  ((symbol-function 'appkit-media-video-inline-create)
                   (lambda (_session width height &rest args)
                     (setq dimensions (cons width height) arguments args)
                     lease))
                  ((symbol-function 'appkit-media-video-inline-close)
                   (lambda (inline) (should (eq inline lease)) (setq closed t))))
          (should (eq lease (appkit-media--inline-ensure host)))
          (should (equal '(60 . 30) dimensions))
          (should (= 6.0 (plist-get arguments :corner-radius)))
          (should (eq 'cover (plist-get arguments :fit)))
          (should-not (plist-get arguments :controls-p))
          (let ((canvas (list 'image :type 'canvas :width 60 :height 30)))
            (funcall (plist-get arguments :activate-function) lease canvas)
            (should (equal '(2.0 . ch) (plist-get (cdr canvas) :width)))
            (should (equal '(1 . ch) (plist-get (cdr canvas) :height)))
            (should-not (eq canvas (appkit-media--image-poster image))))
          (delete-region 1 (point-max))
          (should closed)
          (funcall (plist-get arguments :activate-function)
                   lease '(image :type canvas :width 60 :height 30))
          (should-not appkit-media--inline-hosts))))))

(ert-deftest appkit-media-inline-video-autoplay-is-an-explicit-plan-policy ()
  (dolist (inline-autoplay '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let* ((appkit-media-inline-animation-enabled t)
               (played 0)
               (lease (appkit-media--video-inline-create :inline (video--make-inline))))
          (cl-letf (((symbol-function 'video-inline-request-visibility-update) #'ignore)
                    ((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                    ((symbol-function 'image-type-available-p) (lambda (_) t))
                    ((symbol-function 'appkit-media--inline-visible-p) (lambda (_) t))
                    ((symbol-function 'window-end) (lambda (&rest _) (point-max)))
                    ((symbol-function 'appkit-media--inline-ensure)
                     (lambda (_host) lease))
                    ((symbol-function 'video-inline-target) (lambda (_inline) nil))
                    ((symbol-function 'appkit-media-video-inline-play)
                     (lambda (_inline) (cl-incf played))))
            (let* ((image
                    (appkit-media-image-with-resource
                     '(image :type png :width 80 :height 20)
                     '((url . "https://cdn.example/canvas.mp4"))
                     :kind 'video
                     :interaction 'media
                     :inline-autoplay inline-autoplay
                     :muted t
                     :loop t))
                   (host (appkit-media-inline-test--insert image)))
              (should host)
              (appkit-media--inline-start-visible)
              (should (= played (if inline-autoplay 1 0)))
              (appkit-media--inline-release-all))))))))

(ert-deftest appkit-media-inline-hidden-images-release-playback-and-can-reopen ()
  (let ((appkit-media--inline-image-sessions (make-hash-table :test #'equal))
        (appkit-media--inline-image-hosts nil)
        (visible t)
        players)
    (with-temp-buffer
      (cl-letf (((symbol-function 'video-inline-request-visibility-update) #'ignore)
                ((symbol-function 'appkit-media--inline-visible-p)
                 (lambda (_) visible))
                ((symbol-function 'video-native-close) #'ignore)
                ((symbol-function 'appkit-media-video-session-create)
                 (lambda (resource _label &rest options)
                   (let* ((kind (plist-get options :kind))
                          (player (video--make-player
                                   :source "/poster.png"
                                   :kind kind
                                   :handle (make-symbol "native-player")))
                          (session (video--make-session
                                    :player player
                                    :auto-close t)))
                     (setf (video-player-session player) session)
                     (push player players)
                     (appkit-media--video-session-create
                      :resource resource
                      :source "/poster.png"
                      :kind kind
                      :video-session session)))))
        (let* ((host (appkit-media-inline-test--insert
                      (appkit-media-inline-test--thumbnail t)))
               (first (appkit-media--inline-ensure host))
               (player (car players)))
          (should (memq host appkit-media--inline-image-hosts))
          (appkit-media--inline-release-hidden)
          (should (video-player-live-p player))
          ;; Parking is a transient render transaction, not a hidden viewport.
          (setq visible nil)
          (setf (appkit-media-inline-host-parked host) t)
          (appkit-media--inline-release-hidden)
          (should (video-player-live-p player))
          (setf (appkit-media-inline-host-parked host) nil)
          ;; Window changes must also release a buffer no longer selected.
          (with-temp-buffer (appkit-media--inline-release-hidden))
          (should (video-player-closed player))
          (should (appkit-media-video-inline-closed-p first))
          (should (appkit-media-inline-host-live-p host))
          (should-not (appkit-media-inline-host-inline host))
          (should-not appkit-media--inline-image-hosts)
          (setq visible t)
          (should-not (eq first (appkit-media--inline-ensure host)))
          (should (= 2 (length players)))
          (should (video-player-live-p (car players)))
          (appkit-media--inline-close host)
          (should (video-player-closed (car players)))
          (should-not appkit-media--inline-image-hosts))
        ;; Explicit video playback keeps its paused session and position.
        (let ((host (appkit-media-inline-test--insert
                     (appkit-media-inline-test--thumbnail t))))
          (setf (appkit-media-playback-kind
                 (appkit-media-inline-host-plan host)) 'video)
          (let ((inline (appkit-media--inline-ensure host)))
            (setq visible nil)
            (appkit-media--inline-release-hidden)
            (should (video-player-live-p (car players)))
            (should (eq inline (appkit-media-inline-host-inline host)))
            (appkit-media--inline-close host)
            (should (video-player-closed (car players)))))))))

(ert-deftest appkit-media-inline-auto-images-share-only-compatible-sessions ()
  (let ((appkit-media--inline-image-hosts nil)
        (appkit-media--inline-image-sessions (make-hash-table :test #'equal))
        (first-buffer (generate-new-buffer " *inline shared first*"))
        (second-buffer (generate-new-buffer " *inline shared second*"))
        players)
    (cl-letf (((symbol-function 'video-inline-request-visibility-update) #'ignore)
              ((symbol-function 'video-native-close) #'ignore)
              ((symbol-function 'appkit-media-video-session-create)
               (lambda (resource _label &rest options)
                 (let* ((player (video--make-player
                                 :source "https://example.invalid/animation.gif"
                                 :kind 'image
                                 :handle (make-symbol "native-player")))
                        (session (video--make-session
                                  :player player
                                  :auto-close t)))
                   (setf (video-player-session player) session)
                   (push player players)
                   (appkit-media--video-session-create
                    :resource resource
                    :kind (plist-get options :kind)
                    :video-session session)))))
      (unwind-protect
          (cl-labels ((host (buffer)
                        (with-current-buffer buffer
                          (let ((host (appkit-media-inline-test--insert
                                       (appkit-media-inline-test--thumbnail t))))
                            (setf (appkit-media-inline-host-resource host)
                                  '((url . "https://example.invalid/animation.gif")))
                            host))))
            (let* ((first (host first-buffer))
                   (second (host second-buffer))
                   (first-inline (appkit-media--inline-ensure first))
                   (second-inline (appkit-media--inline-ensure second))
                   (session (appkit-media-video-inline-session first-inline))
                   (player (car players)))
              (should-not (eq first-inline second-inline))
              (should (eq session (appkit-media-video-inline-session second-inline)))
              (should (= 1 (length players)))
              (appkit-media--inline-close first)
              (should (video-player-live-p player))
              (should (= 1 (video-session-presentation-count
                            (appkit-media-video-session-video-session session))))
              ;; A failed second presentation must not close another lease.
              (let ((failed (host first-buffer)))
                (cl-letf (((symbol-function 'appkit-media-video-inline-create)
                           (lambda (&rest _) (error "Cannot create this presentation"))))
                  (should-error (appkit-media--inline-ensure failed)))
                (should (video-player-live-p player))
                (should (= 1 (length players))))
              (let ((once (host first-buffer))
                    (headers (host first-buffer)))
                (setf (appkit-media-playback-animation-loop-policy
                       (appkit-media-inline-host-plan once)) 'once
                       (appkit-media-playback-request-headers
                        (appkit-media-inline-host-plan headers))
                       '(("Authorization" . "different-account")))
                (appkit-media--inline-ensure once)
                (appkit-media--inline-ensure headers)
                (should (= 3 (length players))))
              (appkit-media-video-inline-close second-inline)
              (should (video-player-closed player))
              (appkit-media--inline-ensure second)
              (should (= 4 (length players)))
              (should (video-player-live-p (car players)))))
        (kill-buffer first-buffer)
        (kill-buffer second-buffer))
      (should (cl-every #'video-player-closed players))
      (should-not appkit-media--inline-image-hosts))))

(provide 'appkit-media-inline-test)
;;; appkit-media-inline-test.el ends here
