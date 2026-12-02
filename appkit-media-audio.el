;;; appkit-media-audio.el --- Exclusive chat audio playback  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 0WD0

;;; Commentary:

;; Each controller owns one preparation or player and retains only display
;; state after it ends.  Clients supply the file acquisition and invalidation.

;;; Code:

(require 'appkit-media-player)

(cl-defstruct (appkit-media-audio (:constructor appkit-media-audio-create))
  current (states (make-hash-table :test #'equal)))

(cl-defstruct (appkit-media-audio-run (:constructor appkit-media-audio--run))
  key duration notify handle cancel session release valid-p)

(defun appkit-media-audio-state (audio key)
  "Return KEY's public voice-note state in AUDIO, or nil for an unplayed key."
  (let* ((run (appkit-media-audio-current audio))
         (session (and run (equal key (appkit-media-audio-run-key run))
                       (appkit-media-audio-run-session run))))
    (when session (appkit-media-player-status session))
    (if (and run (eq run (appkit-media-audio-current audio))
             (equal key (appkit-media-audio-run-key run)))
        (let ((status (and session (appkit-media-player-session-status session))))
          (list :status (if (memq status '(nil starting)) 'preparing status)
                :played-seconds (and session (appkit-media-player-played-seconds session))
                :duration-seconds (appkit-media-audio-run-duration run)))
      (gethash key (appkit-media-audio-states audio)))))

(defun appkit-media-audio--finish (audio run status &optional reason replacement)
  "Detach current RUN from AUDIO before cleaning up and publishing STATUS."
  (when (eq run (appkit-media-audio-current audio))
    (let ((session (appkit-media-audio-run-session run))
          (cancel (appkit-media-audio-run-cancel run))
          (release (appkit-media-audio-run-release run))
          (notify (appkit-media-audio-run-notify run)))
      (setf (appkit-media-audio-current audio) replacement)
      (puthash (appkit-media-audio-run-key run)
               (list :status status :error reason
                     :duration-seconds (appkit-media-audio-run-duration run)
                     :played-seconds (and session (appkit-media-player-played-seconds session)))
               (appkit-media-audio-states audio))
      (appkit-retire-handle (appkit-media-audio-run-handle run))
      ;; A Source may retain its run until it processes the terminal event.
      (setf (appkit-media-audio-run-handle run) nil
            (appkit-media-audio-run-cancel run) nil
            (appkit-media-audio-run-release run) nil
            (appkit-media-audio-run-session run) nil
            (appkit-media-audio-run-valid-p run) nil
            (appkit-media-audio-run-notify run) nil)
      (unwind-protect
          (unwind-protect
              (when cancel (funcall cancel))
            (when (and session (not (appkit-media-player-session-finalized-p session)))
              (appkit-media-player-stop session)))
        (unwind-protect (when release (funcall release))
          (when notify (funcall notify status)))))))

(defun appkit-media-audio-stop (audio &optional run)
  "Stop AUDIO's current playback, optionally only if it is exactly RUN."
  (when-let* ((current (appkit-media-audio-current audio))
              ((or (null run) (eq run current))))
    (appkit-media-audio--finish audio current 'stopped)))

(defun appkit-media-audio-check-access (audio)
  "Stop AUDIO if the client has revoked access to its file."
  (when-let* ((run (appkit-media-audio-current audio))
              (valid-p (appkit-media-audio-run-valid-p run))
              ((not (funcall valid-p))))
    (appkit-media-audio-stop audio run)))

(defun appkit-media-audio-toggle (audio key)
  "Cancel preparation or toggle KEY's live player.  Return nil if KEY was idle."
  (appkit-media-audio-check-access audio)
  (when-let* ((run (appkit-media-audio-current audio))
              ((equal key (appkit-media-audio-run-key run))))
    (pcase (plist-get (appkit-media-audio-state audio key) :status)
      ('preparing (appkit-media-audio-stop audio run) t)
      ((or 'playing 'paused)
       (condition-case err
           (appkit-media-player-toggle (appkit-media-audio-run-session run))
         (error (appkit-media-audio--finish audio run 'failed (error-message-string err))))
       t))))

(defun appkit-media-audio--changed (audio run session)
  "Publish SESSION progress for the exact RUN in AUDIO."
  (when (and (eq run (appkit-media-audio-current audio))
             (eq session (appkit-media-audio-run-session run)))
    (let ((status (appkit-media-player-session-status session)))
      (if (memq status '(finished failed stopped))
          (appkit-media-audio--finish audio run status
                                      (and (eq status 'failed) "Audio player exited abnormally"))
        (when-let* ((notify (appkit-media-audio-run-notify run)))
          (funcall notify (if (eq status 'starting) 'preparing status)))))))

(defun appkit-media-audio--play (audio run owner file release valid-p)
  "Hand FILE access and cleanup to the player for AUDIO's exact RUN."
  (setf (appkit-media-audio-run-cancel run) nil
        (appkit-media-audio-run-release run) release
        (appkit-media-audio-run-valid-p run) valid-p)
  (condition-case err
      (let ((session (appkit-media-player-start-file
                      file :kind 'audio :owner owner
                      :duration-seconds (appkit-media-audio-run-duration run)
                      :on-change (apply-partially #'appkit-media-audio--changed audio run))))
        (if (not (eq run (appkit-media-audio-current audio)))
            (appkit-media-player-stop session)
          (setf (appkit-media-audio-run-session run) session)
          (appkit-retire-handle (appkit-media-audio-run-handle run))
          (setf (appkit-media-audio-run-handle run) nil)
          (appkit-media-audio-check-access audio)
          (appkit-media-audio--changed audio run session)))
    (error (appkit-media-audio--finish audio run 'failed (error-message-string err)))))

(cl-defun appkit-media-audio-start (audio key prepare &key owner duration-seconds on-change)
  "Replace AUDIO's active entry with KEY and return the exact new run.
PREPARE receives (READY FAIL) and may return a cancellation function.
Call READY with (FILE &optional RELEASE VALID-P) to hand off a local file.
RELEASE relinquishes access exactly once, including on late delivery.
FAIL takes a displayable reason.  OWNER owns both preparation and playback.
ON-CHANGE receives a voice-note status on transitions and progress ticks."
  (let ((run (appkit-media-audio--run :key key :duration duration-seconds :notify on-change))
        (previous (appkit-media-audio-current audio))
        settled started)
    (cl-labels ((current-p () (eq run (appkit-media-audio-current audio)))
                (ready (file &optional release valid-p)
                  (if (or settled (not (current-p)))
                      (when release (funcall release))
                    (setq settled t)
                    (appkit-media-audio--play audio run owner file release valid-p)))
                (fail (reason)
                  (unless settled
                    (setq settled t)
                    (setf (appkit-media-audio-run-cancel run) nil)
                    (appkit-media-audio--finish audio run 'failed reason))))
      (unwind-protect
          (condition-case err
              (progn
                (if previous (appkit-media-audio--finish audio previous 'stopped nil run)
                  (setf (appkit-media-audio-current audio) run))
                ;; Cleanup and notification can each replace this reservation.
                (when (current-p)
                  (when owner
                    (setf (appkit-media-audio-run-handle run)
                          (appkit-register-handle
                           owner 'function (lambda () (appkit-media-audio-stop audio run)))))
                  (when on-change (funcall on-change 'preparing)))
                (when (current-p)
                  (let ((cancel (funcall prepare #'ready #'fail)))
                    (unless settled
                      (if (current-p) (setf (appkit-media-audio-run-cancel run) cancel)
                        (when cancel (funcall cancel))))))
                (setq started t))
            (error (appkit-media-audio--finish audio run 'failed (error-message-string err))
                   (signal (car err) (cdr err))))
        (unless started (appkit-media-audio-stop audio run))))
    run))

(provide 'appkit-media-audio)

;;; appkit-media-audio.el ends here
