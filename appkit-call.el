;;; appkit-call.el --- Shared voice and video call controls  -*- lexical-binding: t; -*-

;;; Commentary:

;; A provider publishes each live call under its application, account and call
;; ID.  All frames share the same state.  The panel and notifications only offer
;; actions supplied by the provider; the provider owns signalling and media.

;;; Code:

(require 'cl-lib)
(require 'appkit-ui)
(require 'xml)
(require 'text-property-search)
(require 'seq)
(require 'appkit-mode-line)

(declare-function notifications-notify "notifications" (&rest params))
(declare-function notifications-close-notification "notifications" (id &optional bus))

(cl-defstruct (appkit-call--session (:constructor appkit-call--create))
  key
  app-name
  peer
  media
  state
  actions
  connected-at
  microphone
  camera
  notified
  notification
  camera-error
  video-uri
  video-session
  video-buffer
  video-opened
  video-frames)

(defvar appkit-call--sessions nil "Live sessions, most recently added first.")
(defvar appkit-call--buffer nil)
(defvar appkit-call--timer nil)
(defvar appkit-call-mode-line nil
  "Clickable status of shared calls, or nil.  Suitable for custom mode lines.")
(put 'appkit-call-mode-line 'risky-local-variable t)

(defconst appkit-call--action-labels
  '((accept . "接听") (decline . "拒接") (mute . "静音") (unmute . "取消静音")
    (show-video . "查看画面") (camera-on . "打开摄像头") (camera-off . "关闭摄像头") (hang-up . "挂断")))

(defun appkit-call--find (key)
  (cl-find key appkit-call--sessions :key #'appkit-call--session-key :test #'equal))

(defun appkit-call--action (session action)
  "Return the current handler for ACTION on this exact live SESSION."
  (when (memq session appkit-call--sessions)
    (if (and (eq action 'show-video) (appkit-call--session-video-uri session))
        (lambda () (appkit-call--show-video session (selected-frame)))
      (alist-get action (appkit-call--session-actions session)))))

(defun appkit-call--act (session action)
  (let ((fn (appkit-call--action session action)))
    (unless fn (user-error "此通话操作已不可用"))
    (funcall fn)))

(defun appkit-call--close-id (id)
  ;; A notification server may reuse IDs.  A late callback cannot close a
  ;; notification that another live call has since claimed.
  (unless (cl-find-if (lambda (s) (eql id (car (appkit-call--session-notification s))))
                      appkit-call--sessions)
    (ignore-errors (notifications-close-notification id))))

(defun appkit-call--close-notification (session)
  (when-let* ((token (appkit-call--session-notification session)))
    ;; Invalidate callbacks before contacting the external service.
    (setf (appkit-call--session-notification session) nil)
    (when (integerp (car token))
      (appkit-call--close-id (car token)))))

(defcustom appkit-call-desktop-notifications t
  "Whether to show desktop alerts for incoming calls across Appkit clients.
Each provider chooses which invitations are eligible.  Turning this off with
Customize or `setopt' closes current desktop alerts.  Shared call controls
and the mode-line indicator remain available."
  :type 'boolean
  :group 'appkit
  :set (lambda (symbol value)
         (set-default symbol value)
         (unless value
           (dolist (session appkit-call--sessions)
             (appkit-call--close-notification session)))))

(defun appkit-call--media-name (session)
  (pcase (appkit-call--session-media session)
    ('audio "语音") ('video "视频") (_ "音视频")))

(defun appkit-call--notify (session &optional replaces-id)
  (let ((token (list nil))
        (actions (cl-loop for (action . label) in appkit-call--action-labels
                          when (and (memq action '(accept decline))
                                    (appkit-call--action session action))
                          append (list (symbol-name action) label))))
    (setf (appkit-call--session-notified session) t
          (appkit-call--session-notification session) token)
    ;; D-Bus is optional and can dispatch events while a request is in flight.
    (condition-case err
        (when-let* ((_ (require 'notifications))
                    (id (notifications-notify
                         :app-name (appkit-call--session-app-name session)
                         :replaces-id replaces-id
                         :title (format "%s来电" (appkit-call--media-name session))
                         :body (xml-escape-string (appkit-call--session-peer session))
                         :category "call.incoming" :transient t :timeout 0
                         :actions actions
                         :on-action
                         (lambda (_id key)
                           (when (and (eq token (appkit-call--session-notification session))
                                      (member key actions))
                             (when-let* ((fn (appkit-call--action session (intern-soft key))))
                               (funcall fn))))
                         :on-close
                         (lambda (_id _reason)
                           (when (eq token (appkit-call--session-notification session))
                             (setf (appkit-call--session-notification session) nil))))))
          (if (eq token (appkit-call--session-notification session))
              (setcar token id)
            (appkit-call--close-id id)))
      (error
       (setf (appkit-call--session-notification session) nil)
       (message "桌面来电通知失败：%s" (error-message-string err))))))

(defun appkit-call--clock (session)
  (when-let* (((eq (appkit-call--session-state session) 'connected))
              (start (appkit-call--session-connected-at session)))
    (let ((s (max 0 (floor (- (float-time) start)))))
      (format "%02d:%02d" (/ s 60) (% s 60)))))

(defun appkit-call--state-label (session)
  (pcase (appkit-call--session-state session)
    ('incoming "来电") ('dialing "呼叫中") ('answering "正在接听")
    ('connected "通话中") ('ending "正在挂断")))

(defun appkit-call--devices (session)
  (delq nil
        (list (pcase (appkit-call--session-microphone session)
                ('on "麦克风开") ('muted "麦克风静音"))
              (pcase (appkit-call--session-camera session)
                ('on "摄像头开") ('off "摄像头关")))))

(defun appkit-call--update-indicator ()
  (let ((session (or (cl-find 'incoming appkit-call--sessions
                              :key #'appkit-call--session-state)
                     (car appkit-call--sessions))))
    (setq appkit-call-mode-line
          (when session
            (appkit-mode-line-indicator
             (mapconcat #'identity
                        (delq nil
                              (append (list (appkit-call--session-app-name session)
                                            (appkit-call--session-peer session)
                                            (if (eq (appkit-call--session-state session) 'incoming)
                                                (concat (appkit-call--media-name session) "来电")
                                              (concat (and (eq (appkit-call--session-media session) 'video) "视频")
                                                      (appkit-call--state-label session)))
                                            (appkit-call--clock session))
                                      (appkit-call--devices session)
                                      (when (cdr appkit-call--sessions)
                                        (list (format "+%d" (1- (length appkit-call--sessions)))))))
                        " · ")
             :prefix " "
             :face (if (eq (appkit-call--session-state session) 'incoming)
                       'warning 'mode-line-emphasis)
             :command #'appkit-call-show
             :help-echo "显示通话控制"))))
  (force-mode-line-update t))

(define-derived-mode appkit-call-mode special-mode "通话"
  "Show voice and video calls from Appkit providers."
  (setq-local truncate-lines nil))

(defun appkit-call--insert-session (session)
  (insert (propertize (appkit-call--session-peer session) 'face 'bold)
          (format "    %s · %s\n" (appkit-call--session-app-name session)
                  (nth 1 (appkit-call--session-key session)))
          (appkit-call--media-name session) " · " (appkit-call--state-label session))
  (when-let* ((clock (appkit-call--clock session)))
    (insert " · " (propertize clock 'appkit-call-clock session)))
  (dolist (device (appkit-call--devices session)) (insert " · " device))
  (when-let* ((reason (appkit-call--session-camera-error session)))
    (insert "\n摄像头：" (string-join (split-string reason "[\r\n]+" t) " ")))
  (let ((separator "\n"))
    (dolist (entry appkit-call--action-labels)
      (when (appkit-call--action session (car entry))
        (insert separator)
        (appkit-ui-insert-action-button (cdr entry) (list #'appkit-call--act session (car entry)) :properties '(follow-link nil))
        (setq separator "    "))))
  (insert "\n"))

(defun appkit-call--render ()
  (when (buffer-live-p appkit-call--buffer)
    (with-current-buffer appkit-call--buffer
      (let ((inhibit-read-only t)
            (position (point)))
        (erase-buffer)
        (if appkit-call--sessions
            (cl-loop for (session . rest) on appkit-call--sessions
                     do (appkit-call--insert-session session)
                     when rest do (insert "\n"))
          (insert "当前没有通话\n"))
        (goto-char (min position (point-max)))
        (set-buffer-modified-p nil)))))

(defun appkit-call--tick ()
  (appkit-call--update-indicator)
  ;; Update the clocks in place so other frames retain their point and buttons.
  (when (buffer-live-p appkit-call--buffer)
    (with-current-buffer appkit-call--buffer
      (save-excursion
        (goto-char (point-min))
        (let ((inhibit-read-only t) match)
          (while (setq match (text-property-search-forward 'appkit-call-clock))
            (let* ((session (prop-match-value match))
                   (clock (appkit-call--clock session))
                   (beg (prop-match-beginning match))
                   (end (prop-match-end match)))
              (when (and clock (not (string= clock (buffer-substring-no-properties beg end))))
                (delete-region beg end)
                (insert (propertize clock 'appkit-call-clock session))))))
        (set-buffer-modified-p nil)))))

(defun appkit-call--refresh (redraw)
  (let ((installed (memq 'appkit-call-mode-line (default-value 'mode-line-misc-info))))
    (cond ((and appkit-call--sessions (not installed))
           (set-default 'mode-line-misc-info
                        (append (default-value 'mode-line-misc-info) '(appkit-call-mode-line))))
          ((and (null appkit-call--sessions) installed)
           (set-default 'mode-line-misc-info
                        (remq 'appkit-call-mode-line (default-value 'mode-line-misc-info))))))
  (let ((timed (seq-some (lambda (s) (and (eq (appkit-call--session-state s) 'connected)
                                          (appkit-call--session-connected-at s)))
                         appkit-call--sessions)))
    (cond ((and timed (null appkit-call--timer))
           (setq appkit-call--timer (run-at-time 1 1 #'appkit-call--tick)))
          ((and (not timed) appkit-call--timer)
           (cancel-timer appkit-call--timer)
           (setq appkit-call--timer nil))))
  (appkit-call--update-indicator)
  (when redraw (appkit-call--render)))

(declare-function video-session-create "video-runtime" (source &rest options))
(declare-function video-session-player "video-runtime" (session))
(declare-function video-session-close "video-runtime" (session))
(declare-function video-session-live-p "video-runtime" (session))
(declare-function video-player-play "video-runtime" (player))
(declare-function video-session-present "video-view" (session &rest options))
(defvar video-display-buffer-noselect)

(defun appkit-call--release-video (session)
  (when-let* ((player (appkit-call--session-video-session session)))
    (setf (appkit-call--session-video-session session) nil)
    (video-session-close player))
  (when-let* ((buffer (appkit-call--session-video-buffer session))
              ((buffer-live-p buffer)))
    (kill-buffer buffer))
  (setf (appkit-call--session-video-buffer session) nil))

(defun appkit-call--show-video (session frame &optional background)
  (unless (and (memq session appkit-call--sessions) (appkit-call--session-video-uri session))
    (user-error "这通通话的视频画面已关闭"))
  (unless (and (frame-live-p frame) (display-graphic-p frame))
    (user-error "请在图形窗口中查看通话画面"))
  (require 'video)
  (let* ((player (appkit-call--session-video-session session))
         (existing (and player (video-session-live-p player)))
         (buffer (appkit-call--session-video-buffer session))
         (video-display-buffer-noselect background))
    (unless existing
      (setq player (video-session-create (appkit-call--session-video-uri session)
                                         :kind 'video
                                         :live t
                                         :muted t))
      (setf (appkit-call--session-video-session session) player))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer (format "*%s · %s · 视频*"
                                                (appkit-call--session-app-name session)
                                                (appkit-call--session-peer session))))
      (setf (appkit-call--session-video-buffer session) buffer))
    (condition-case err
        (with-selected-frame frame
          (video-session-present
           player
           :buffer buffer
           :display-function
           (lambda (buf)
             (or (get-buffer-window buf frame)
                 (display-buffer-in-side-window buf '((side . right) (window-width . 0.45))))))
          (video-player-play (video-session-player player)))
      (error
       (unless existing (appkit-call--release-video session))
       (signal (car err) (cdr err))))))

(cl-defun appkit-call-publish
    (provider account id &key app-name peer media state actions notify connected-at microphone camera
     camera-error remote-video-uri presentation-frame)
  "Publish a complete snapshot for PROVIDER, ACCOUNT and live call ID.
APP-NAME and PEER are display strings.  MEDIA is audio, video or
unspecified.  STATE is incoming, dialing, answering, connected or ending.
ACTIONS maps supported operations to zero-argument provider functions:
accept, decline, hang-up, mute, unmute, camera-on and camera-off.
NOTIFY permits one desktop notification for an incoming call when
`appkit-call-desktop-notifications' is enabled.
CONNECTED-AT is Unix time in seconds, MICROPHONE is on or muted, and
CAMERA is on or off.  CAMERA-ERROR describes a capture problem.  REMOTE-VIDEO-URI supplies a live video source while
connected.  Pass PRESENTATION-FRAME for an explicitly placed or answered
call to open video there once without selecting its window.  A background
or recovered call can be viewed from the panel in any graphical frame.
A provider removes each terminal call using `appkit-call-remove'."
  (unless (and provider account id (stringp app-name) (stringp peer)
               (memq media '(audio video unspecified))
               (memq state '(incoming dialing answering connected ending))
               (or (null remote-video-uri)
                   (and (eq media 'video) (eq state 'connected) (stringp remote-video-uri)))
               (or (null camera-error) (stringp camera-error))
               (or (null connected-at) (numberp connected-at))
               (memq microphone '(nil on muted)) (memq camera '(nil on off))
               (cl-every (lambda (entry) (and (assq (car entry) appkit-call--action-labels)
                                              (functionp (cdr entry)))) actions))
    (error "Invalid Appkit call snapshot for %S" provider))
  (let* ((key (list provider account id))
         (session (or (appkit-call--find key)
                      (let ((new (appkit-call--create :key key)))
                        (push new appkit-call--sessions)
                        new)))
         (replace-alert (and notify (eq state 'incoming)
                             (not (equal (mapcar #'car actions)
                                         (mapcar #'car (appkit-call--session-actions session))))
                             (car (appkit-call--session-notification session))))
         ;; Async providers may supply fresh closures at every status refresh.
         (redraw (not (and (equal peer (appkit-call--session-peer session))
                           (equal app-name (appkit-call--session-app-name session))
                           (eq state (appkit-call--session-state session))
                           (eq media (appkit-call--session-media session))
                           (eq microphone (appkit-call--session-microphone session))
                           (eq camera (appkit-call--session-camera session))
                           (equal camera-error (appkit-call--session-camera-error session))
                           (equal remote-video-uri (appkit-call--session-video-uri session))
                           (equal connected-at (appkit-call--session-connected-at session))
                           (equal (mapcar #'car actions)
                                  (mapcar #'car (appkit-call--session-actions session)))))))
    (setf (appkit-call--session-peer session) peer
          (appkit-call--session-app-name session) app-name
          (appkit-call--session-state session) state
          (appkit-call--session-media session) media
          (appkit-call--session-actions session) actions
          (appkit-call--session-connected-at session) connected-at
          (appkit-call--session-microphone session) microphone
          (appkit-call--session-camera session) camera
          (appkit-call--session-camera-error session) camera-error)
    (unless (equal remote-video-uri (appkit-call--session-video-uri session))
      (when (appkit-call--session-video-uri session)
        (let ((buffer (appkit-call--session-video-buffer session)))
          (setf (appkit-call--session-video-frames session)
                (and (buffer-live-p buffer)
                     (delete-dups (mapcar #'window-frame (get-buffer-window-list buffer nil t)))))))
      (appkit-call--release-video session)
      (setf (appkit-call--session-video-uri session) remote-video-uri)
      (when remote-video-uri
        (dolist (frame (appkit-call--session-video-frames session))
          (when (frame-live-p frame)
            (condition-case err
                (appkit-call--show-video session frame t)
              (error (message "通话画面打开失败：%s" (error-message-string err))))))))
    (when (and remote-video-uri presentation-frame (frame-live-p presentation-frame)
               (display-graphic-p presentation-frame)
               (not (appkit-call--session-video-opened session)))
      (setf (appkit-call--session-video-opened session) t)
      (condition-case err
          (appkit-call--show-video session presentation-frame t)
        (error (message "通话画面打开失败：%s" (error-message-string err)))))
    (appkit-call--refresh redraw)
    (if (and (eq state 'incoming) notify appkit-call-desktop-notifications)
        (cond (replace-alert (appkit-call--notify session replace-alert))
              ((not (appkit-call--session-notified session)) (appkit-call--notify session)))
      (appkit-call--close-notification session))))

(defun appkit-call-remove (provider account id)
  "Remove the live call ID for PROVIDER and ACCOUNT, including its notification."
  (when-let* ((session (appkit-call--find (list provider account id))))
    (setq appkit-call--sessions (delq session appkit-call--sessions))
    (appkit-call--release-video session)
    (appkit-call--close-notification session)
    (appkit-call--refresh t)))

(defun appkit-call-clear (provider &optional account)
  "Remove all PROVIDER calls, optionally restricted to ACCOUNT."
  (dolist (s (copy-sequence appkit-call--sessions))
    (let ((key (appkit-call--session-key s)))
      (when (and (equal provider (car key)) (or (null account) (equal account (nth 1 key))))
        (apply #'appkit-call-remove key)))))

(defun appkit-call--choose-action (action provider account id)
  "Dispatch ACTION, optionally filtering calls by PROVIDER, ACCOUNT and ID."
  (let ((calls (cl-loop for s in appkit-call--sessions
                        for (p a i) = (appkit-call--session-key s)
                        when (and (appkit-call--action s action)
                                  (or (null provider) (equal p provider))
                                  (or (null account) (equal a account))
                                  (or (null id) (equal i id)))
                        collect s)))
    (unless calls (user-error "当前没有可以%s的通话" (alist-get action appkit-call--action-labels)))
    (appkit-call--act
     (if (null (cdr calls)) (car calls)
       (let ((choices (cl-loop for s in calls for n from 1
                               collect (cons (format "%s · %s · %s · %s (%d)"
                                                     (appkit-call--session-peer s)
                                                     (appkit-call--media-name s)
                                                     (appkit-call--session-app-name s)
                                                     (nth 1 (appkit-call--session-key s)) n) s))))
         (cdr (assoc (completing-read
                      (format "%s通话：" (alist-get action appkit-call--action-labels))
                      choices nil t) choices))))
     action)))

;;;###autoload
(defun appkit-call-accept (&optional provider account id)
  "Accept an incoming call from any buffer.
PROVIDER, ACCOUNT and ID optionally restrict matches.  A single match
is accepted directly.  Multiple calls offer a choice."
  (interactive)
  (appkit-call--choose-action 'accept provider account id))

;;;###autoload
(defun appkit-call-decline (&optional provider account id)
  "Decline an incoming call, optionally filtered by PROVIDER, ACCOUNT and ID."
  (interactive)
  (appkit-call--choose-action 'decline provider account id))

;;;###autoload
(defun appkit-call-hang-up (&optional provider account id)
  "Hang up a call, optionally filtered by PROVIDER, ACCOUNT and ID."
  (interactive)
  (appkit-call--choose-action 'hang-up provider account id))

;;;###autoload
(defun appkit-call-show (&optional event)
  "Display the shared call controls using `display-buffer' rules.
For a mouse EVENT, open them from the clicked window's frame."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)))
  (when (and event (window-live-p (posn-window (event-start event))))
    (select-window (posn-window (event-start event))))
  (unless (buffer-live-p appkit-call--buffer)
    (setq appkit-call--buffer (generate-new-buffer "*通话*"))
    (with-current-buffer appkit-call--buffer (appkit-call-mode))
    (appkit-call--render))
  (pop-to-buffer appkit-call--buffer))

(provide 'appkit-call)
;;; appkit-call.el ends here
