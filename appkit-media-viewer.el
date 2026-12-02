;;; appkit-media-viewer.el --- Video sessions and media presentation  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;; Author: 0WD0 <me@0wd0.com>
;; Maintainer: 0WD0 <me@0wd0.com>
;; Keywords: lisp, extensions
;; URL: https://github.com/emacs-apps/appkit.el

;;; Commentary:

;; Adapt canonical resources to video.el sessions shared by inline surfaces
;; and dedicated viewer buffers. Dispatch local file and URL opens here.

;;; Code:

(require 'browse-url)
(require 'cl-lib)
(require 'subr-x)
(require 'appkit-core)
(require 'appkit-media-card)
(require 'appkit-media-source)
(require 'video)

(defcustom appkit-media-video-cache-directory
  (locate-user-emacs-file "appkit-video-cache/")
  "Directory holding complete opportunistic video playback caches.

Remote playback starts immediately.  GStreamer's sparse session cache is
promoted here only if it naturally becomes complete."
  :type 'directory
  :group 'appkit-media)

(defcustom appkit-media-video-cache-policy 'automatic
  "Persistent cache policy for remote video playback.

`automatic' streams immediately and retains the sparse playback cache only
when it becomes complete.  `none' keeps playback buffering session-local."
  :type '(choice (const automatic) (const none))
  :group 'appkit-media)

(defcustom appkit-media-open-file-function #'find-file
  "Function used to open downloaded files and images.

The function receives one local filename."
  :type 'function
  :group 'appkit-media)

(cl-defstruct (appkit-media-video-session
               (:constructor appkit-media--video-session-create))
  "Canonical application resource metadata around one video.el session."
  resource
  label
  source
  kind
  video-session)

(cl-defstruct (appkit-media-video-inline
               (:constructor appkit-media--video-inline-create))
  "One inline surface borrowing an Appkit video session."
  session
  inline)

(defvar-local appkit-media--video-buffer-session nil
  "Appkit video session borrowed by the current dedicated buffer.")

(defvar-local appkit-media--video-buffer-owner-handle nil
  "Lifecycle handle owning the current dedicated video buffer.")

(defun appkit-media--loopback-stream-url-p (url)
  "Return non-nil when URL is a credential-free HTTP URL on loopback.

Local services such as a chat backend's range proxy serve ephemeral
capability URLs there.  They are played directly and never cached."
  (and (appkit-media-url-present-p url)
       (not (string-match-p "[[:space:]\"\\\\]" url))
       (condition-case nil
           (let ((parsed (url-generic-parse-url url)))
             (and (string-equal (url-type parsed) "http")
                  (member (url-host parsed) '("127.0.0.1" "[::1]"))
                  (null (url-user parsed))
                  (null (url-password parsed))))
         (error nil))))

(cl-defun appkit-media-resource-poster
    (resource width height &key fit background)
  "Render canonical RESOURCE's immutable first-frame Canvas poster.
Acquire a remote resource first.  The local content selects the decoder.
WIDTH and HEIGHT are destination pixels."
  (let* ((resource (appkit-media-resource-normalize resource))
         (file (alist-get 'file resource)))
    (unless (appkit-media-readable-file-p file)
      (error "Media poster requires an acquired local resource"))
    (video-source-poster file width height
                         :fit fit
                         :background background)))

(defun appkit-media--video-cache-target (cache-key cache-directory)
  "Return stable video target for CACHE-KEY in CACHE-DIRECTORY."
  (unless (and (stringp cache-directory)
               (not (string-empty-p cache-directory)))
    (user-error "Media: video cache directory is required"))
  (expand-file-name
   (md5 (format "%s" cache-key))
   (expand-file-name "video" cache-directory)))

(defun appkit-media-video-session-live-p (session)
  "Return non-nil when SESSION owns a live video.el session."
  (and (appkit-media-video-session-p session)
       (video-session-live-p
        (appkit-media-video-session-video-session session))))

(defun appkit-media-video-session-player (session)
  "Return SESSION's canonical video.el player."
  (video-session-player
   (appkit-media-video-session-video-session session)))

(defun appkit-media-video-session-close (session)
  "Close SESSION through its video.el presentation lifecycle."
  (when (appkit-media-video-session-p session)
    (video-session-close
     (appkit-media-video-session-video-session session)))
  nil)

(defun appkit-media-video-inline-closed-p (surface)
  "Return non-nil when Appkit video inline SURFACE is closed."
  (or (not (appkit-media-video-inline-p surface))
      (let ((inline (appkit-media-video-inline-inline surface)))
        (or (not (video-inline-p inline))
            (video-inline-closed inline)))))

(defun appkit-media--video-inline-finished
    (surface close-function _inline)
  "Notify CLOSE-FUNCTION after video.el retires Appkit SURFACE."
  (when close-function
    (condition-case error-data
        (funcall close-function surface)
      (error
       (message "Appkit media inline close callback failed: %s"
                (error-message-string error-data))))))

(cl-defun appkit-media-video-inline-create
    (session width height
     &key poster (fit 'contain) buffer anchor
     canvas canvas-width canvas-height
     (destination-x 0) (destination-y 0) (corner-radius 0)
     visible-function alive-function
     activate-function close-function (controls-p t))
  "Create an inline surface borrowing SESSION at WIDTH by HEIGHT.

POSTER, FIT, BUFFER, ANCHOR, CANVAS, CANVAS-WIDTH, CANVAS-HEIGHT,
DESTINATION-X, DESTINATION-Y, CORNER-RADIUS, VISIBLE-FUNCTION,
ALIVE-FUNCTION, and ACTIVATE-FUNCTION carry video.el's presentation contracts.
CONTROLS-P nil leaves Canvas pointer interaction to the host rather than
transport controls.
Audio state remains on SESSION's player.
CLOSE-FUNCTION is called once with the returned surface after it closes."
  (unless (appkit-media-video-session-live-p session)
    (error "Cannot create an inline surface for a closed video session"))
  (when (and close-function (not (functionp close-function)))
    (error "Appkit inline video close function is not callable"))
  (let* ((surface (appkit-media--video-inline-create :session session))
         (video-session
          (appkit-media-video-session-video-session session)))
    (condition-case error-data
        (let ((inline
                (video-session-inline-create
                 video-session width height
                 :poster poster
                 :fit fit
                 :corner-radius corner-radius
                 :controls-p controls-p
                 :buffer buffer
                 :anchor anchor
                 :canvas canvas
                 :canvas-width canvas-width
                 :canvas-height canvas-height
                 :destination-x destination-x
                 :destination-y destination-y
                 :visible-function visible-function
                 :alive-function alive-function
                 :activate-function activate-function
                 :close-function
                 (lambda (inline)
                   (appkit-media--video-inline-finished
                    surface close-function inline)))))
          (setf (appkit-media-video-inline-inline surface) inline)
          surface)
      ((error quit)
       (when (zerop (video-session-presentation-count video-session))
         (video-session-close video-session))
       (signal (car error-data) (cdr error-data))))))

(defun appkit-media-video-inline-play (surface)
  "Start or resume Appkit video inline SURFACE."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-play (appkit-media-video-inline-inline surface))
  surface)

(defun appkit-media-video-inline-toggle (surface)
  "Toggle playback for Appkit video inline SURFACE."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-toggle-occurrence (appkit-media-video-inline-inline surface))
  surface)

(defun appkit-media-video-inline-muted-p (surface)
  "Return Appkit video inline SURFACE's canonical mute state."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-muted-p (appkit-media-video-inline-inline surface)))

(defun appkit-media-video-inline-toggle-muted (surface)
  "Toggle Appkit video inline SURFACE's canonical mute state."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-toggle-muted (appkit-media-video-inline-inline surface))
  surface)

(defun appkit-media-video-inline-toggle-loop (surface)
  "Toggle looping for Appkit video inline SURFACE without changing playback."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-toggle-loop (appkit-media-video-inline-inline surface))
  surface)

(defun appkit-media-video-inline-set-muted (surface muted)
  "Set Appkit video inline SURFACE audio MUTED state."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-set-muted (appkit-media-video-inline-inline surface) muted)
  surface)

(defun appkit-media-video-inline-bind-controls (surface map)
  "Bind Appkit video inline SURFACE transport controls into MAP."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Appkit inline video surface is closed"))
  (video-inline-bind-controls (appkit-media-video-inline-inline surface) map)
  surface)

(defun appkit-media-video-inline-close (surface)
  "Close Appkit video inline SURFACE."
  (when (and (appkit-media-video-inline-p surface)
             (not (appkit-media-video-inline-closed-p surface)))
    (video-inline-close (appkit-media-video-inline-inline surface)))
  nil)

(defun appkit-media--kill-video-buffer (buffer)
  "Kill video viewer BUFFER when it is still live."
  (when (buffer-live-p buffer)
    (kill-buffer buffer)))

(defun appkit-media--release-video-buffer-session ()
  "Release Appkit owner metadata for the current video.el presentation."
  (when-let* ((handle appkit-media--video-buffer-owner-handle))
    (setq appkit-media--video-buffer-owner-handle nil)
    (when (appkit-handle-alive-p handle)
      (appkit-retire-handle handle)))
  (setq appkit-media--video-buffer-session nil))

(cl-defun appkit-media-present-video-session
    (session &optional client-label
     &key owner buffer start display-function)
  "Present SESSION in a dedicated media buffer without replacing its player.

CLIENT-LABEL names a generated BUFFER.  OWNER owns that buffer when non-nil.
START explicitly requests playback; nil preserves the shared player's exact
state.  DISPLAY-FUNCTION is forwarded to video.el."
  (let* ((label (or client-label
                    (appkit-media-video-session-label session)
                    "media"))
         (kind (appkit-media-video-session-kind session))
         handle
         opened-p)
    (unless (or (null owner) (appkit-owner-live-p owner))
      (user-error "%s: media owner is no longer live" label))
    (unless (appkit-media-video-session-live-p session)
      (error "%s: %s session is closed" label kind))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer
                    (format "*%s %s*" label (if (eq kind 'image) "Image" "Video")))))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (if (eq appkit-media--video-buffer-session session)
                (setq handle appkit-media--video-buffer-owner-handle)
              (appkit-media--release-video-buffer-session)))
          (when (and owner (not handle))
            (setq handle
                  (appkit-register-handle
                   owner 'buffer buffer #'appkit-media--kill-video-buffer)))
          (let ((opened
                 (video-session-present
                  (appkit-media-video-session-video-session session)
                  :buffer buffer
                  :display-function display-function)))
            (unless (and (eq opened buffer)
                         (buffer-live-p buffer)
                         (or (null owner) (appkit-owner-live-p owner)))
              (error "%s: video.el did not return its live viewer buffer"
                     label)))
          (with-current-buffer buffer
            (setq-local video-quit-function #'kill-current-buffer
                        appkit-media--video-buffer-session session
                        appkit-media--video-buffer-owner-handle handle)
            (add-hook 'kill-buffer-hook
                      #'appkit-media--release-video-buffer-session nil t)
            (add-hook 'change-major-mode-hook
                      #'appkit-media--release-video-buffer-session nil t))
          (when start
            (video-player-play
             (appkit-media-video-session-player session)))
          (setq opened-p t)
          (if (eq kind 'image)
              (message
               "%s: viewing %s image in Emacs"
               label
               (if (appkit-media-file-present-p
                    (appkit-media-video-session-source session))
                   "local" "remote"))
            (message
             "%s: %s video in Emacs"
             label
             (if (appkit-media-file-present-p
                  (appkit-media-video-session-source session))
                 "playing local"
               "streaming")))
          buffer)
      (unless opened-p
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (when (and handle (appkit-handle-alive-p handle))
          (appkit-retire-handle handle))))))

(cl-defun appkit-media-present-video-inline
    (surface &optional client-label
     &key owner buffer display-function)
  "Present inline SURFACE in a dedicated buffer without changing playback.
Reuse its last presentation while that buffer still shows the same player,
unless BUFFER is supplied.  Prepare the inline target without starting it so
both presentations can display subsequent playback.
CLIENT-LABEL, OWNER, BUFFER, and DISPLAY-FUNCTION have the same meanings as in
`appkit-media-present-video-session'."
  (when (appkit-media-video-inline-closed-p surface)
    (error "Cannot present a closed Appkit inline video surface"))
  (let* ((inline (appkit-media-video-inline-inline surface))
         (session (appkit-media-video-inline-session surface))
         (previous (video-inline-presentation-buffer inline)))
    (video-inline-prepare inline)
    (setq buffer
          (appkit-media-present-video-session
           session client-label
           :owner owner
           :buffer (or buffer
                       (and (buffer-live-p previous)
                            (eq (buffer-local-value 'video--buffer-player previous)
                                (appkit-media-video-session-player session))
                            (eq (buffer-local-value 'video--buffer-session previous)
                                (appkit-media-video-session-video-session session))
                            previous))
           :start nil
           :display-function display-function))
    (setf (video-inline-presentation-buffer inline) buffer)
    buffer))

(cl-defun appkit-media-video-session-create
    (resource &optional client-label
     &key owner cache-key cache-directory cache-update-function
     (cache-policy appkit-media-video-cache-policy) muted loop live
     request-headers kind
     (animation-loop-policy video-animation-loop-policy))
  "Create one Appkit playback session for canonical RESOURCE.

KIND is `video' or `image'; omitted, Lottie selects `image', otherwise `video'.
The local content selects the decoder.  ANIMATION-LOOP-POLICY is captured
by the player; ordinary sources default to their file policy.
CLIENT-LABEL identifies errors and messages.  OWNER limits video cache callbacks
to a live Appkit lifecycle.  CACHE-KEY and CACHE-DIRECTORY select persistent
progressive video playback storage.  Automatic CACHE-POLICY retains only a
complete video cache; none leaves buffering session-local.  Images do not use
the persistent video cache regardless of CACHE-POLICY.  CACHE-UPDATE-FUNCTION
receives a canonical resource copy after a complete video cache is retained.
MUTED controls the initial player audio state.  LOOP requests explicit
looping and is deferred until the player reports seekability.  LIVE enforces
live-stream semantics for videos; REQUEST-HEADERS are transport headers and
do not become part of RESOURCE identity.  Lottie requires an acquired local
FILE.
The caller must promptly create an inline or
dedicated surface, or close the returned session."
  (let* ((label (or client-label "media"))
         (resource (appkit-media-resource-normalize resource))
         (file (alist-get 'file resource))
         (url (alist-get 'url resource))
         (format (appkit-media-resource-source-format resource))
         (kind (or kind (if (eq format 'lottie) 'image 'video)))
         source
         cache-file
         cache-complete-function)
    (unless (memq kind '(image video))
      (user-error "%s: invalid media player kind: %S" label kind))
    (when (and format (not (appkit-media-file-present-p file)))
      (user-error "%s: Lottie playback requires an acquired local file" label))
    (unless (or (null owner) (appkit-owner-live-p owner))
      (user-error "%s: media owner is no longer live" label))
    (unless (memq cache-policy '(automatic none))
      (user-error "%s: invalid video cache policy: %S" label cache-policy))
    (cl-labels
        ((remember-cache
           (_player local-file)
           (when (or (null owner) (appkit-owner-live-p owner))
             (setf (alist-get 'file resource nil nil #'eq) local-file)
             (when (functionp cache-update-function)
               (funcall cache-update-function (copy-tree resource)))
             (message "%s: retained complete video playback cache" label))))
      (cond
       ((appkit-media-file-present-p file)
        (setq source file))
       ((and (eq kind 'video) (appkit-media--loopback-stream-url-p url))
        (setq source url))
       ((appkit-media-https-url-p url)
        (if (or (eq kind 'image) (eq cache-policy 'none))
            (setq source url)
          (setq cache-file
                (appkit-media--video-cache-target
                 (or cache-key (format "video-url:%s" url))
                 (or cache-directory
                     appkit-media-video-cache-directory)))
          (if (appkit-media-file-present-p cache-file)
              (progn
                (remember-cache nil cache-file)
                (setq source cache-file
                      cache-file nil))
            (setq source url
                  cache-complete-function #'remember-cache))))
       (t
        (user-error "%s: %s resource has neither local file nor playable URL"
                    label kind)))
      (appkit-media--video-session-create
       :resource resource
       :label label
       :source source
       :kind kind
       :video-session
       (video-session-create
        source
        :kind kind
        :animation-loop-policy animation-loop-policy
        :muted muted
        :loop loop
        :live live
        :auto-close t
        :request-headers request-headers
        :cache-file cache-file
        :cache-complete-function cache-complete-function)))))

(cl-defun appkit-media-play-video-file
    (path &optional client-label &key owner)
  "Play local PATH for CLIENT-LABEL, optionally lifecycle-owned by OWNER."
  (let ((label (or client-label "media")) session opened-p)
    (unless (appkit-media-file-present-p path)
      (user-error "%s: local video file does not exist: %s" label path))
    (unwind-protect
        (prog1
            (appkit-media-present-video-session
             (setq session
                   (appkit-media-video-session-create
                    (appkit-media-resource-create
                     :file path
                     :name (file-name-nondirectory path))
                    label
                    :owner owner))
             label
             :owner owner
             :start t)
          (setq opened-p t))
      (unless opened-p
        (appkit-media-video-session-close session)))))

(defun appkit-media-open-file (file)
  "Open local FILE, using Canvas for native animation content."
  (unless (appkit-media-file-present-p file)
    (user-error "Media: local file does not exist: %s" file))
  (when-let* ((buffer (get-file-buffer file)))
    (with-current-buffer buffer
      (unless (buffer-modified-p)
        (set-visited-file-modtime))))
  (if (or (video-source-format file)
          (appkit-media--file-animated-p file))
      (video-open file :kind 'image)
    (funcall appkit-media-open-file-function file)))

(defun appkit-media-add-open-url-properties (start end url)
  "Attach mouse and keyboard handlers to open URL between START and END."
  (when (and (appkit-media-url-present-p url)
             (< start end))
    (appkit-media-add-action-properties
     start end
     (lambda () (browse-url url t))
     (format "Open media: %s" url))))

(provide 'appkit-media-viewer)

;;; appkit-media-viewer.el ends here
