;;; appkit-media-effect.el --- Managed media Effect adapters  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;;; Commentary:

;; Closed Effect starters for media acquisition and video presentation.
;; Transport callbacks only settle Effect gates; presentation lifetime remains
;; owned by the Effect instance that opened it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'appkit-effect)
(require 'appkit-media-playback)
(require 'appkit-media-resource)

(cl-defstruct (appkit-media-acquisition
               (:constructor appkit-media--acquisition-create)
               (:copier nil))
  "Owned input for one atomic media acquisition."
  resource
  target
  headers
  options)

(cl-defun appkit-media-acquisition-create (resource target &key headers validate-file max-time (allow-redirects t))
  "Create owned media acquisition input for RESOURCE at TARGET.

HEADERS are copied and validated by the transport when the Effect starts."
  (appkit-media--acquisition-create
   :resource (copy-tree (appkit-media-resource-normalize resource))
   :target (expand-file-name target)
   :headers (copy-tree headers)
   :options (list :validate-file validate-file :max-time max-time
                  :allow-redirects allow-redirects)))

(defun appkit-media-acquisition-start
    (_context input _observe resolve reject)
  "Start media acquisition INPUT and settle RESOLVE or REJECT.

Return a transport cancellation capability, or nil after synchronous
settlement."
  (let ((transfer
         (apply #'appkit-media-copy-or-download-resource-async
          (appkit-media-acquisition-resource input)
          (appkit-media-acquisition-target input)
          resolve reject
          :headers (appkit-media-acquisition-headers input)
          (appkit-media-acquisition-options input))))
    (when (appkit-media-transfer-p transfer)
      (appkit-cancellation-create
       :kind 'transport
       :cancel (lambda () (appkit-media-cancel-transfer transfer))))))

(defun appkit-media-acquisition-resource-load
    (context input resolve reject)
  "Load media acquisition INPUT for the Resource companion protocol."
  (appkit-media-acquisition-start
   context input #'ignore resolve reject))

(cl-defstruct (appkit-media-image-acquisition
               (:constructor appkit-media--image-acquisition-create)
               (:copier nil))
  "Owned input for one cached image acquisition."
  resource
  cache-base
  headers
  options)

(cl-defun appkit-media-image-acquisition-create
    (resource cache-base &key headers max-filesize max-time (allow-redirects t) validate-image)
  "Create a cached image acquisition with explicit transport and validation policy.
MAX-FILESIZE (bytes) and VALIDATE-IMAGE also apply to ready cache entries."
  (appkit-media--image-acquisition-create
   :resource (copy-tree (appkit-media-resource-normalize resource))
   :cache-base (expand-file-name cache-base)
   :headers (copy-tree headers)
   :options (list :max-filesize max-filesize :max-time max-time
                  :allow-redirects allow-redirects :validate-image validate-image)))

(defun appkit-media-image-acquisition-start
    (_context input _observe resolve reject)
  "Start cached image acquisition INPUT and settle RESOLVE or REJECT."
  (let* ((cache-base (appkit-media-image-acquisition-cache-base input))
         (options (appkit-media-image-acquisition-options input))
         (limit (plist-get options :max-filesize)))
    (if-let* ((cached (appkit-media-image-cache-existing-file cache-base))
              ((or (null limit) (<= (file-attribute-size (file-attributes cached)) limit)))
              ((or (not (plist-get options :validate-image))
                   (appkit-media-image-file-supported-p cached))))
        (progn
          (funcall resolve cached)
          nil)
      (let ((transfer
             (apply #'appkit-media-cache-image-resource-async
              (appkit-media-image-acquisition-resource input)
              cache-base resolve reject
              :headers (appkit-media-image-acquisition-headers input) options)))
        (when (appkit-media-transfer-p transfer)
          (appkit-cancellation-create
           :kind 'transport
           :cancel
           (lambda () (appkit-media-cancel-transfer transfer))))))))

(defun appkit-media-image-resource-load
    (context input resolve reject)
  "Load cached image INPUT for the Resource companion protocol."
  (appkit-media-image-acquisition-start
   context input #'ignore resolve reject))

(defun appkit-media-file-presentation-start
    (_context file _observe resolve reject)
  "Open local FILE after commit and settle the presentation Effect."
  (condition-case condition
      (progn
        (funcall resolve (appkit-media-open-file file))
        nil)
    ((error quit)
     (funcall reject (error-message-string condition))
     nil)))

(cl-defstruct (appkit-media-video-presentation
               (:constructor appkit-media--video-presentation-create)
               (:copier nil))
  "Owned input for one managed video presentation."
  resource
  label
  cache-key
  cache-directory
  cache-policy
  muted
  loop
  live
  request-headers
  buffer
  display-function
  autoplay-p
  setup-function
  observe-player-errors
  kind
  animation-loop-policy)

(cl-defun appkit-media-video-presentation-create
    (resource &key label cache-key cache-directory
     (cache-policy appkit-media-video-cache-policy)
     muted loop live request-headers buffer display-function (start t)
     setup-function observe-player-errors kind
     (animation-loop-policy video-animation-loop-policy))
  "Create owned input for a managed video RESOURCE presentation.
LOOP requests explicit looping and is deferred until the player reports
seekability.  SETUP-FUNCTION, when non-nil, is called with the ready session
and viewer buffer.  It returns nil or an `appkit-cancellation' for auxiliary
work, which is cancelled when the viewer closes or the presentation is
cancelled.  OBSERVE-PLAYER-ERRORS reports the symbol `failed' to OBSERVE
for an error from this player, without including private source URLs."
  (unless (or (null setup-function) (functionp setup-function))
    (error "Video presentation setup must be callable"))
  (appkit-media--video-presentation-create
   :resource (copy-tree (appkit-media-resource-normalize resource))
   :label (or label "media")
   :cache-key cache-key
   :cache-directory cache-directory
   :cache-policy cache-policy
   :muted muted
   :loop loop
   :live live
   :request-headers (copy-tree request-headers)
   :buffer buffer
   :display-function display-function
   :autoplay-p start
   :setup-function setup-function
   :observe-player-errors observe-player-errors
   :kind kind
   :animation-loop-policy animation-loop-policy))

(cl-defun appkit-media-playback-presentation-create
    (playback &key label buffer display-function (start t) setup-function observe-player-errors)
  "Return managed presentation input for PLAYBACK.

The shared playback plan supplies resource, kind, cache identity, mute, loop,
live and request-header policy.  LABEL, BUFFER, DISPLAY-FUNCTION, START, and
SETUP-FUNCTION remain presentation-time choices.  This function creates no
player; start the result with `appkit-media-video-presentation-start' inside a
keyed Effect."
  (unless (appkit-media-playback-p playback)
    (signal 'wrong-type-argument (list 'appkit-media-playback-p playback)))
  (let ((resource (appkit-media-playback-resource playback)))
    (unless resource
      (user-error "Presentation requires an acquired media resource"))
    (appkit-media-video-presentation-create
     resource
     :label (or label (appkit-media-playback-label playback))
     :cache-key (appkit-media-playback-cache-key playback)
     :cache-directory (appkit-media-playback-cache-directory playback)
     :cache-policy (or (appkit-media-playback-cache-policy playback)
                       appkit-media-video-cache-policy)
     :muted (appkit-media-playback-muted playback)
     :loop (and (eq (appkit-media-playback-kind playback) 'video)
                (appkit-media-playback-loop playback))
     :live (appkit-media-playback-live playback)
     :request-headers (appkit-media-playback-request-headers playback)
     :buffer buffer
     :display-function display-function
     :start start
     :setup-function setup-function
     :observe-player-errors observe-player-errors
     :kind (appkit-media-playback-kind playback)
     :animation-loop-policy
     (or (appkit-media-playback-animation-loop-policy playback)
         video-animation-loop-policy))))

(cl-defun appkit-media-playback-session-create
    (playback &key owner)
  "Create one Appkit session owned by PLAYBACK policy.
OWNER optionally fences persistent-cache callbacks.  The returned session is
shared by inline and dedicated presentations; the caller must close it after
the last lease.  This is the plan-based escape hatch for hosts that require an
inline and dedicated viewer to share one exact player."
  (unless (appkit-media-playback-p playback)
    (signal 'wrong-type-argument (list 'appkit-media-playback-p playback)))
  (let ((resource (appkit-media-playback-resource playback)))
    (unless resource
      (user-error "Media session requires an acquired media resource"))
    (appkit-media-video-session-create
     resource
     (appkit-media-playback-label playback)
     :owner owner
     :kind (appkit-media-playback-kind playback)
     :cache-key (appkit-media-playback-cache-key playback)
     :cache-directory (appkit-media-playback-cache-directory playback)
     :cache-policy (or (appkit-media-playback-cache-policy playback)
                       appkit-media-video-cache-policy)
     :muted (appkit-media-playback-muted playback)
     :loop (and (eq (appkit-media-playback-kind playback) 'video)
                (appkit-media-playback-loop playback))
     :live (appkit-media-playback-live playback)
     :request-headers (appkit-media-playback-request-headers playback)
     :animation-loop-policy
     (or (appkit-media-playback-animation-loop-policy playback)
         video-animation-loop-policy))))

(defun appkit-media-video-presentation-start
    (_context input observe resolve reject)
  "Present video INPUT until its viewer closes or the Effect is cancelled."
  (let (session viewer setup-cancellation finished-p player-error-hook)
    (cl-labels
        ((cancel-setup ()
           (when player-error-hook
             (remove-hook 'video-player-error-hook player-error-hook)
             (setq player-error-hook nil))
           (let ((capability setup-cancellation))
             (setq setup-cancellation nil)
             (when-let* ((capability)
                         (cancel (appkit-cancellation-cancel capability)))
               (funcall cancel))))
         (close-presentation ()
           (unless finished-p
             (setq finished-p t)
             (unwind-protect
                 (cancel-setup)
               (when (buffer-live-p viewer) (kill-buffer viewer))
               (when (appkit-media-video-session-live-p session)
                 (appkit-media-video-session-close session)))))
         (viewer-closed ()
           (unless finished-p
             (setq finished-p t)
             (unwind-protect (cancel-setup)
               (funcall resolve 'closed)))))
      (condition-case condition
          (progn
            (setq session
                  (appkit-media-video-session-create
                   (appkit-media-video-presentation-resource input)
                   (appkit-media-video-presentation-label input)
                   :kind (appkit-media-video-presentation-kind input)
                   :animation-loop-policy
                   (appkit-media-video-presentation-animation-loop-policy input)
                   :cache-key (appkit-media-video-presentation-cache-key input)
                   :cache-directory (appkit-media-video-presentation-cache-directory input)
                   :cache-policy (appkit-media-video-presentation-cache-policy input)
                   :muted (appkit-media-video-presentation-muted input)
                   :loop (appkit-media-video-presentation-loop input)
                   :live (appkit-media-video-presentation-live input)
                   :request-headers (appkit-media-video-presentation-request-headers input))
                  viewer
                  (appkit-media-present-video-session
                   session (appkit-media-video-presentation-label input)
                   :buffer (appkit-media-video-presentation-buffer input)
                   :display-function (appkit-media-video-presentation-display-function input)
                   :start (appkit-media-video-presentation-autoplay-p input)))
            (with-current-buffer viewer
              (add-hook 'kill-buffer-hook #'viewer-closed nil t))
            (when-let* ((setup (appkit-media-video-presentation-setup-function input)))
              (let ((capability (funcall setup session viewer)))
                (unless (or (null capability) (appkit-cancellation-p capability))
                  (error "Video setup returned an invalid cancellation capability"))
                (setq setup-cancellation capability)
                ;; Setup can synchronously close the viewer before it returns.
                (when finished-p (cancel-setup))))
            (when (and (not finished-p) observe
                       (appkit-media-video-presentation-observe-player-errors input))
              (let ((player (appkit-media-video-session-player session)))
                (setq player-error-hook
                      (lambda (failed-player _reason)
                        (when (and (not finished-p) (eq failed-player player))
                          (funcall observe 'failed))))
                (add-hook 'video-player-error-hook player-error-hook)
                (when (video-player-error player)
                  (funcall player-error-hook player nil))))
            (appkit-cancellation-create
             :kind 'logical
             :cancel #'close-presentation))
        ((error quit)
         (close-presentation)
         (funcall reject (error-message-string condition))
         nil)))))

(cl-defun appkit-media-open-effect (&key key input success failure)
  "Describe the current stage of a media open owned by KEY.
An acquisition INPUT delivers the acquired path to SUCCESS.  After committing
that result, pass the path or an `appkit-media-video-presentation' as INPUT
to present it.  SUCCESS and FAILURE map settlements to Surface messages."
  (let* ((starter
          (cond ((appkit-media-image-acquisition-p input) #'appkit-media-image-acquisition-start)
                ((appkit-media-acquisition-p input) #'appkit-media-acquisition-start)
                ((appkit-media-video-presentation-p input) #'appkit-media-video-presentation-start)
                ((stringp input) #'appkit-media-file-presentation-start)
                (t (error "Invalid media open input"))))
         (transport (memq starter '(appkit-media-image-acquisition-start
                                    appkit-media-acquisition-start))))
    (appkit-effect-create
     :key key :input input :start starter :success success :failure failure
     :cancellation-requirement (if transport 'transport 'logical))))

(provide 'appkit-media-effect)

;;; appkit-media-effect.el ends here
