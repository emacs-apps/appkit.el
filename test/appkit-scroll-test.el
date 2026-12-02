;;; appkit-scroll-test.el --- Tests for window-edge observation -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)

(require 'appkit-test-helper)
(require 'appkit-scroll)

(ert-deftest appkit-scroll-proximity-uses-configurable-character-distance ()
  (should (appkit-scroll-near-start-p 10 1 20))
  (should-not (appkit-scroll-near-start-p 21 1 20))
  (should-not (appkit-scroll-near-start-p 1 1 nil))
  (should (appkit-scroll-near-end-p 95 100 20))
  (should-not (appkit-scroll-near-end-p 80 100 20))
  (should-not (appkit-scroll-near-end-p 100 100 nil))
  (should-not (appkit-scroll-near-start-p 1 1 -1))
  (should-not (appkit-scroll-near-end-p 100 100 -1)))

(ert-deftest appkit-scroll-visible-range-follows-window-and-content-bounds ()
  (with-temp-buffer
    (let ((window 'appkit-scroll-window))
      (cl-letf (((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'window-buffer)
                 (lambda (_window) (current-buffer)))
                ((symbol-function 'window-start)
                 (lambda (_window) 5))
                ((symbol-function 'window-line-height) (lambda (&rest _) nil))
                ((symbol-function 'window-end)
                 (lambda (_window update)
                   (should update)
                   95))
                ((symbol-function 'pos-visible-in-window-p)
                 (lambda (position candidate _partially)
                   (and (eq candidate window) (= position 94)))))
        (should (equal '(10 . 90)
                       (appkit-scroll-window-visible-range window 10 90)))
        (should (equal '(5 . 95)
                       (appkit-scroll-window-visible-range window)))))))

(ert-deftest appkit-scroll-observer-owns-hooks-and-rejects-reentrancy ()
  (appkit-test-with-surface
    (let ((surface appkit-test-surface)
          (buffer appkit-test-buffer)
          (window 'appkit-scroll-window)
          observer
          calls)
      (setq observer
            (appkit-scroll-observer-install
             surface
             :start-boundary-function (lambda () 10)
             :end-boundary-function (lambda () 90)
             :start-function
             (lambda (candidate position boundary)
               (push (list 'start candidate position boundary) calls)
               (appkit-scroll-observer-check observer candidate))
             :end-function
             (lambda (candidate position boundary)
               (push (list 'end candidate position boundary) calls))))
      (should (memq (appkit-scroll-observer-post-command-function observer)
                    post-command-hook))
      (should (memq (appkit-scroll-observer-window-scroll-function observer)
                    window-scroll-functions))
      (cl-letf (((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'window-buffer)
                 (lambda (_window) buffer))
                ((symbol-function 'window-start)
                 (lambda (_window) 5))
                ((symbol-function 'window-line-height) (lambda (&rest _) nil))
                ((symbol-function 'window-end)
                 (lambda (_window update)
                   (should update)
                   95))
                ((symbol-function 'pos-visible-in-window-p)
                 (lambda (position candidate _partially)
                   (and (eq candidate window) (= position 94)))))
        (appkit-scroll-observer-check observer window))
      (should
       (equal '((end appkit-scroll-window 90 90)
                (start appkit-scroll-window 10 10))
              calls))
      (appkit-surface-stop surface)
      (should-not (appkit-scroll-observer-active-p observer))
      (should-not
       (memq (appkit-scroll-observer-post-command-function observer)
             post-command-hook))
      (should-not
       (memq (appkit-scroll-observer-window-scroll-function observer)
             window-scroll-functions)))))

(ert-deftest appkit-scroll-observer-hooks-measure-after-redisplay ()
  (appkit-test-with-surface
    (let ((surface appkit-test-surface)
          (buffer appkit-test-buffer)
          (window 'appkit-scroll-window)
          callback
          callback-arguments
          (scheduled 0)
          (measurement-allowed-p nil)
          (measurements 0)
          calls
          observer)
      (setq observer
            (appkit-scroll-observer-install
             surface
             :end-function
             (lambda (_window position boundary)
               (push (cons position boundary) calls))))
      (cl-letf (((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'window-buffer)
                 (lambda (_window) buffer))
                ((symbol-function 'window-start) (lambda (_window) 1))
                ((symbol-function 'window-line-height) (lambda (&rest _) nil))
                ((symbol-function 'window-end)
                 (lambda (_window update)
                   (should measurement-allowed-p)
                   (should update)
                   (cl-incf measurements)
                   (point-max)))
                ((symbol-function 'pos-visible-in-window-p)
                 (lambda (_position _window _partially) t))
                ((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _arguments) (list window)))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (_seconds _repeat function &rest arguments)
                   (cl-incf scheduled)
                   (setq callback function
                         callback-arguments arguments)
                   'hook-timer)))
        ;; Height-only resize must report the new edge after redisplay,
        ;; without relying on a command or a changed window-start.
        (with-current-buffer buffer
          (let ((window-size-change-functions
                 (remq t window-size-change-functions)))
            (run-hook-with-args 'window-size-change-functions window)))
        (should-not calls)
        (setq measurement-allowed-p t)
        (apply callback callback-arguments)
        (should (equal calls (list (cons (point-max) (point-max)))))
        (setq calls nil callback nil scheduled 0 measurements 0
              measurement-allowed-p nil)
        (funcall
         (appkit-scroll-observer-window-scroll-function observer)
         window 1)
        (funcall
         (appkit-scroll-observer-window-scroll-function observer)
         window 2)
        (funcall
         (appkit-scroll-observer-post-command-function observer))
        (should (= scheduled 1))
        (should (zerop measurements))
        (should-not calls)
        (setq measurement-allowed-p t)
        (apply callback callback-arguments)
        (should (= measurements 1))
        (should (equal calls
                       (list (cons (point-max) (point-max)))))))))

(ert-deftest appkit-scroll-observer-defers-stale-window-end-once ()
  (appkit-test-with-surface
    (let ((surface appkit-test-surface)
          (buffer appkit-test-buffer)
          (window 'appkit-scroll-window)
          callback
          callback-arguments
          (scheduled 0)
          visible-p
          calls
          observer)
      (setq observer
            (appkit-scroll-observer-install
             surface
             :end-function
             (lambda (_window position boundary)
               (push (cons position boundary) calls))))
      (cl-letf (((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'window-buffer)
                 (lambda (_window) buffer))
                ((symbol-function 'window-start) (lambda (_window) 1))
                ((symbol-function 'window-line-height) (lambda (&rest _) nil))
                ((symbol-function 'window-end)
                 (lambda (_window _update) (point-max)))
                ((symbol-function 'pos-visible-in-window-p)
                 (lambda (_position _window _partially) visible-p))
                ((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _arguments) (list window)))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (_seconds _repeat function &rest arguments)
                   (cl-incf scheduled)
                   (setq callback function
                         callback-arguments arguments)
                   'deferred-timer)))
        (appkit-scroll-observer-check observer window)
        (appkit-scroll-observer-check observer window)
        (should (= scheduled 1))
        (should-not calls)
        (setq visible-p t)
        (apply callback callback-arguments)
        (should (equal calls
                       (list (cons (point-max) (point-max)))))
        (should-not
         (appkit-scroll-observer-deferred-check-handle observer))))))

(ert-deftest appkit-scroll-observer-defers-render-pass-callbacks-and-revokes-on-stop ()
  (appkit-test-with-surface
    (let* ((surface appkit-test-surface)
           (buffer appkit-test-buffer)
           (window 'appkit-scroll-window)
           (scheduled 0) (calls 0)
           callback callback-arguments posted observer)
      (setq observer
            (appkit-scroll-observer-install
             surface
             :end-function
             (lambda (&rest _)
               (cl-incf calls)
               (setq posted (appkit-surface-post surface 'next-page)))))
      (setf (appkit-generated-renderer-render (appkit-surface-renderer surface))
            (lambda (&rest _)
              (appkit-scroll-observer-check observer window)
              nil))
      (cl-letf (((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'window-buffer) (lambda (_window) buffer))
                ((symbol-function 'get-buffer-window-list) (lambda (&rest _) (list window)))
                ((symbol-function 'appkit-scroll-window-visible-range)
                 (lambda (&rest _) (cons (point-min) (point-max))))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (_delay _repeat function &rest arguments)
                   (cl-incf scheduled)
                   (setq callback function callback-arguments arguments)
                   'deferred-timer)))
        (appkit-surface-send surface 'refresh)
        (appkit-surface-send surface 'refresh)
        (should (= calls 0))
        (should (= scheduled 1))
        (apply callback callback-arguments)
        (should (= calls 1))
        (should (eq posted 'enqueued))
        (appkit-surface-stop surface)
        (apply callback callback-arguments)
        (should (= calls 1))))))

(ert-deftest appkit-scroll-visibility-tracks-last-window-and-owns-global-hooks ()
  (save-window-excursion
    (appkit-test-with-surface
      (let ((buffer appkit-test-buffer)
            (other (generate-new-buffer " *appkit-visibility-other*"))
            calls callback-buffers observer second)
        (unwind-protect
            (progn
              (switch-to-buffer buffer)
              (setq second (split-window-right))
              (set-window-buffer second buffer)
              (setq observer
                    (appkit-scroll-observer-install
                     appkit-test-surface
                     :visibility-function
                     (lambda (visible)
                       (push visible calls)
                       (push (current-buffer) callback-buffers))))
              (let ((function (appkit-scroll-observer-window-state-function observer)))
                (should (memq function (default-value 'window-state-change-functions)))
                (should (memq function (default-value 'delete-frame-functions))))
              (cl-labels
                  ((redisplay-change ()
                     ;; Exercise the registered Emacs hook before its deferred
                     ;; measurement, as an actual redisplay would do.
                     (run-hook-with-args 'window-state-change-functions (selected-frame))
                     (should (appkit-scroll-observer-deferred-check-handle observer))
                     (appkit-scroll-observer--run-deferred-check observer)))
                (set-window-buffer (selected-window) other)
                (redisplay-change)
                (should-not calls)
                ;; A second window still displays the Surface until it closes.
                (delete-window second)
                (redisplay-change)
                (should (equal calls '(nil)))
                (set-window-buffer (selected-window) buffer)
                (redisplay-change)
                (should (equal calls '(t nil)))
                (should (equal callback-buffers (list buffer buffer))))
              (let ((function (appkit-scroll-observer-window-state-function observer)))
                (appkit-surface-stop appkit-test-surface)
                (should-not (memq function (default-value 'window-state-change-functions)))
                (should-not (memq function (default-value 'delete-frame-functions)))
                (funcall function (selected-frame))
                (should-not (appkit-scroll-observer-deferred-check-handle observer))))
          (when (buffer-live-p other) (kill-buffer other)))))))

(ert-deftest appkit-scroll-visible-property-values-unions-overlapping-windows ()
  (with-temp-buffer
    (insert (propertize "aa" 'row 'one)
            (propertize "bb" 'row 'two)
            (propertize "cc" 'row 'three))
    (cl-letf (((symbol-function 'get-buffer-window-list) (lambda (&rest _) '(first second)))
              ((symbol-function 'appkit-scroll-window-visible-range)
               (lambda (window) (if (eq window 'first) '(2 . 5) '(3 . 7)))))
      (should (equal '(one two three) (appkit-scroll-visible-property-values 'row))))))

(ert-deftest appkit-scroll-observe-property-notifies-on-hide-once ()
  (let ((visible '(one)) check notifications)
    (cl-letf (((symbol-function 'appkit-scroll-visible-property-values) (lambda (_) visible))
              ((symbol-function 'appkit-scroll-observer-install)
               (lambda (_surface &rest options) (setq check (plist-get options :visibility-function)))))
      (appkit-scroll-observe-property 'owner 'row (lambda (owner) (push owner notifications)))
      (funcall check t)
      (should-not notifications)
      (setq visible nil)
      (funcall check nil)
      (funcall check nil)
      (should (equal '(owner) notifications)))))

(ert-deftest appkit-scroll-observer-waits-for-pass-without-polling ()
  (let ((appkit-loop-idle-hook nil))
    (appkit-test-with-surface
      (let* ((surface appkit-test-surface)
             (buffer appkit-test-buffer)
             (window 'appkit-scroll-window)
             (calls 0) timers observer)
        (setq observer
              (appkit-scroll-observer-install
               surface
               :end-function (lambda (&rest _) (cl-incf calls))
               :visibility-function (lambda (&rest _) (cl-incf calls))))
        (cl-letf (((symbol-function 'window-live-p) (lambda (_) t))
                  ((symbol-function 'window-buffer) (lambda (_) buffer))
                  ((symbol-function 'get-buffer-window-list) (lambda (&rest _) (list window)))
                  ((symbol-function 'appkit-scroll-window-visible-range)
                   (lambda (&rest _) (cons 1 10)))
                  ((symbol-function 'run-at-time)
                   (lambda (&rest _) (ert-fail "Waiting for a pass must not poll")))
                  ((symbol-function 'run-with-idle-timer)
                   (lambda (delay repeat function &rest args)
                     (should-not appkit-loop--active-loop)
                     (should (= delay 0))
                     (should-not repeat)
                     (let ((timer (timer-create)))
                       (timer-set-function timer function args)
                       (push timer timers)
                       timer))))
          ;; An existing idle check fires inside a file-size prompt in an Effect.
          (let ((appkit-loop--active-loop (appkit-surface-loop surface)))
            (appkit-scroll-observer--run-deferred-check observer)
            (appkit-scroll-observer-check observer window)
            (should (= (length appkit-loop-idle-hook) 1))
            (should-not timers)
            (should (= calls 0)))
          ;; Pass completion only schedules a check; measurement waits for redisplay.
          (run-hooks 'appkit-loop-idle-hook)
          (should-not appkit-loop-idle-hook)
          (should (= (length timers) 1))
          (should (= calls 0))
          (appkit-scroll-observer--run-deferred-check observer)
          (should (= calls 2))
          (should-not (appkit-scroll-observer-deferred-check-handle observer))
          ;; Closing while waiting removes the completion hook too.
          (let ((appkit-loop--active-loop (appkit-surface-loop surface)))
            (appkit-scroll-observer--run-deferred-check observer))
          (should appkit-loop-idle-hook)
          (let ((late (car appkit-loop-idle-hook)))
            (appkit-scroll-observer-cancel observer)
            (should-not appkit-loop-idle-hook)
            (funcall late))
          (should (= (length timers) 1))
          (should (= calls 2))
          (should-not (appkit-scroll-observer-deferred-check-handle observer)))))))

(ert-deftest appkit-scroll-visible-end-reuses-completed-redisplay ()
  (with-temp-buffer
    (let ((window 'appkit-scroll-window))
      (cl-letf (((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'window-buffer)
                 (lambda (_window) (current-buffer)))
                ((symbol-function 'window-line-height)
                 (lambda (_line _window) '(20 0 0 0)))
                ((symbol-function 'window-end)
                 (lambda (_window &optional update)
                   (should-not update)
                   95))
                ((symbol-function 'pos-visible-in-window-p)
                 (lambda (&rest _) (ert-fail "Redundant window layout"))))
        (should (= 95 (appkit-scroll-window-visible-end-position window)))
        (should (= 90 (appkit-scroll-window-visible-end-position window 90)))))))

(ert-deftest appkit-scroll-observe-property-scans-once-per-window-check ()
  (appkit-test-with-surface
    (let ((window 'appkit-scroll-window)
          (buffer appkit-test-buffer)
          (scans 0)
          (visible '(one))
          notifications)
      (cl-letf (((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'window-buffer) (lambda (_) buffer))
                ((symbol-function 'appkit-scroll-window-visible-range)
                 (lambda (&rest _) '(1 . 10)))
                ((symbol-function 'appkit-scroll-visible-property-values)
                 (lambda (_) (cl-incf scans) visible)))
        (let ((observer
               (appkit-scroll-observe-property
                appkit-test-surface 'row
                (lambda (_) (push visible notifications)))))
          (setq scans 0 visible '(one two))
          (appkit-scroll-observer-check observer window)
          (should (= scans 1))
          (should (equal '((one two)) notifications))
          (setq scans 0)
          (appkit-scroll-observer-check observer window)
          (should (= scans 1))
          (should (equal '((one two)) notifications)))))))

(ert-deftest appkit-scroll-observed-media-use-painted-rows-during-render ()
  (appkit-test-with-surface
    (let ((inhibit-read-only t) (windows '(test-window)) (range '(1 . 2)) notifications)
      (erase-buffer)
      (insert (propertize "a" 'row 'one) (propertize "b" 'row 'two))
      (cl-letf (((symbol-function 'get-buffer-window-list) (lambda (&rest _) windows))
                ((symbol-function 'window-live-p) (lambda (w) (eq w 'test-window)))
                ((symbol-function 'window-buffer) (lambda (_) appkit-test-buffer))
                ((symbol-function 'appkit-scroll-window-visible-range)
                 (lambda (&rest _) (should-not appkit-surface--rendering) range)))
        (let ((observer (appkit-scroll-observe-property
                         appkit-test-surface 'row
                         (lambda (_) (push (appkit-scroll-visible-property-values 'row)
                                           notifications)))))
          (setq range '(2 . 3))
          (let ((appkit-surface--rendering appkit-test-surface))
            (should (equal '(one) (appkit-scroll-visible-property-values 'row)))
            (should (appkit-scroll-observer-deferred-check-handle observer)))
          (appkit-scroll-observer--run-deferred-check observer)
          (should (equal '((two)) notifications))
          (let ((appkit-surface--rendering appkit-test-surface))
            (should (equal '(two) (appkit-scroll-visible-property-values 'row)))
            (setq windows nil)
            (should-not (appkit-scroll-visible-property-values 'row)))
          (appkit-scroll-observer-cancel observer)
          (should-not appkit-scroll--property-views))))))

(ert-deftest appkit-scroll-observe-property-ignores-window-traversal-order ()
  (with-temp-buffer
    (insert (propertize "one" 'row '(session "one"))
            (propertize "two" 'row '(session "two")))
    (let ((windows '(left right)) check notifications)
      (cl-letf (((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _) windows))
                ((symbol-function 'appkit-scroll-window-visible-range)
                 (lambda (window &rest _)
                   (if (eq window 'left) '(1 . 4) '(4 . 7))))
                ((symbol-function 'appkit-scroll-observer-install)
                 (lambda (_owner &rest options)
                   (setq check (plist-get options :start-function)))))
        (appkit-scroll-observe-property
         'owner 'row
         (lambda (_) (push (appkit-scroll-visible-property-values 'row)
                           notifications)))
        ;; Selecting a different frame rotates `get-buffer-window-list'.
        ;; The visible set has not changed, so no render should be requested.
        (setq windows '(right left))
        (funcall check)
        (setq windows '(left right))
        (funcall check)
        (should-not notifications)
        ;; Equal keys need not be the same object.
        (put-text-property 1 4 'row (list 'session (copy-sequence "one")))
        (funcall check)
        (should-not notifications)
        ;; A replacement with the same cardinality must still be reported.
        (put-text-property 4 7 'row '(session "three"))
        (funcall check)
        (should (equal notifications '(((session "one") (session "three")))))
        (setq windows nil)
        (funcall check)
        (should (= (length notifications) 2))
        (should-not (car notifications))))))

(provide 'appkit-scroll-test)

;;; appkit-scroll-test.el ends here
