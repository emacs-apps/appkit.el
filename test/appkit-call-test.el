;;; appkit-call-test.el --- Shared call presentation tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'appkit-call)

(defmacro appkit-call-test--with-calls (&rest body)
  (declare (indent 0))
  `(let ((appkit-call--sessions nil) (appkit-call-mode-line nil)
         (appkit-call--timer nil) (appkit-call--buffer nil)
         (appkit-call-desktop-notifications t)
         (original-misc (default-value 'mode-line-misc-info)))
     (save-window-excursion
       (unwind-protect (progn ,@body)
         (when appkit-call--timer (cancel-timer appkit-call--timer))
         (when (buffer-live-p appkit-call--buffer) (kill-buffer appkit-call--buffer))
         (set-default 'mode-line-misc-info original-misc)))))

(ert-deftest appkit-call-notifies-once-and-ignores-retired-notification-actions ()
  (appkit-call-test--with-calls
    (require 'notifications)
    (let ((next-id 0) (accepted 0) notifications closed)
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest args) (push args notifications) (cl-incf next-id)))
                ((symbol-function 'notifications-close-notification)
                 (lambda (id) (push id closed))))
        (let ((snapshot (list 'client "account" 1 :peer "Sam & Lee" :app-name "Example"
                              :media 'video :state 'incoming :notify t
                              :actions (list (cons 'accept (lambda () (cl-incf accepted)))))))
          (let ((original-window (selected-window))
                (original-buffer (window-buffer)))
            (apply #'appkit-call-publish snapshot)
            (apply #'appkit-call-publish snapshot)
            (should (eq original-window (selected-window)))
            (should (eq original-buffer (window-buffer))))
          (should (= 1 next-id))
          (let* ((args (car notifications))
                 (action (plist-get args :on-action)))
            (should (equal "Sam &amp; Lee" (plist-get args :body)))
            (should (equal '("accept" "接听") (plist-get args :actions)))
            (funcall action 1 "accept")
            (should (= 1 accepted))
            (appkit-call-remove 'client "account" 1)
            (apply #'appkit-call-publish snapshot)
            (funcall action 1 "accept")
            (should (= 1 accepted))
            (should (equal closed '(1)))
            (appkit-call-publish 'client "account" 1
                                 :peer "Sam"
                                 :app-name "Example"
                                 :media 'video
                                 :state 'answering)
            (should (equal closed '(2 1)))
            (funcall (plist-get (car notifications) :on-action) 2 "accept")
            (should (= 1 accepted))))))))

(ert-deftest appkit-call-desktop-preference-closes-alerts-without-losing-calls ()
  (appkit-call-test--with-calls
    (require 'notifications)
    (let ((sent 0) closed answered)
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest _) (cl-incf sent)))
                ((symbol-function 'notifications-close-notification)
                 (lambda (id) (push id closed))))
        (cl-flet ((invite (id notify)
                    (appkit-call-publish
                     'client "work" id
                     :app-name "Client"
                     :peer id
                     :media 'audio
                     :state 'incoming
                     :notify notify
                     :actions (list (cons 'accept (lambda () (setq answered id)))))))
          (invite "one" t)
          (invite "two" t)
          (invite "private" nil)
          (should (= sent 2))
          (setopt appkit-call-desktop-notifications nil)
          (should (equal (sort closed #'<) '(1 2)))
          (invite "three" t)
          (should (= sent 2))
          (should appkit-call-mode-line)
          (appkit-call-accept 'client "work" "three")
          (should (equal answered "three"))
          (setopt appkit-call-desktop-notifications t)
          (invite "one" t)
          (invite "private" nil)
          (invite "four" t)
          (should (= sent 3)))))))

(ert-deftest appkit-call-actions-distinguish-apps-and-accounts ()
  (appkit-call-test--with-calls
    (let (answered)
      (dolist (key '((alpha "a") (alpha "b") (beta "a")))
        (let ((owner key))
          (appkit-call-publish
           (car owner) (cadr owner) "1"
           :app-name "Client"
           :peer "Sam"
           :media 'audio
           :state 'incoming
           :actions (list (cons 'accept (lambda () (push owner answered)))))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ choices &rest _) (should (= (length choices) 3)) (caar choices))))
        (call-interactively #'appkit-call-accept)
        (should (equal answered '((beta "a")))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (ert-fail "A single call should be accepted directly"))))
        (appkit-call-accept 'alpha "b")
        (should (equal (car answered) '(alpha "b"))))
      (appkit-call-clear 'alpha "a")
      (should-error (appkit-call-accept 'alpha "a") :type 'user-error)
      (should (= 2 (length appkit-call--sessions)))
      (appkit-call-clear 'alpha)
      (appkit-call-accept)
      (should (equal (car answered) '(beta "a")))
      (appkit-call-clear 'beta)
      (should-not appkit-call-mode-line)
      (should-not (memq 'appkit-call-mode-line (default-value 'mode-line-misc-info))))))

(ert-deftest appkit-call-panel-reflects-live-capabilities-and-survives-view-closure ()
  (appkit-call-test--with-calls
    (let* ((key '(example "acc" 9))
           (request (append key '(:app-name "Example" :peer "Sam" :media video)))
           (now 100.0) operations)
      (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now)))
        (apply #'appkit-call-publish (append request '(:state dialing)))
        (appkit-call-show)
        (should (derived-mode-p 'appkit-call-mode))
        (should (string-match-p "视频 · 呼叫中" (buffer-string)))
        (should-not (string-match-p "麦克风\\|摄像头" (buffer-string)))
        (apply #'appkit-call-publish
               (append request
                       (list :state 'connected :connected-at 90 :microphone 'muted :camera 'off
                             :actions (list (cons 'unmute (lambda () (push 'unmute operations)))))))
        (should (string-match-p "00:10" appkit-call-mode-line))
        (should (string-match-p "麦克风静音 · 摄像头关" (buffer-string)))
        (should-not (string-match-p "挂断" (buffer-string)))
        (goto-char (point-min))
        (search-forward "取消静音")
        (backward-char)
        (let ((map (get-char-property (point) 'keymap)))
          (should-not (get-char-property (point) 'follow-link))
          (dolist (key (list (kbd "RET") [return]))
            (call-interactively (lookup-key map key)))
          (let ((event (list 'mouse-1 (posn-at-point))))
            (funcall (lookup-key map [mouse-1]) event)))
        (should (equal operations '(unmute unmute unmute)))
        (setq now 166.0)
        (appkit-call--tick)
        (should (string-match-p "01:16" (buffer-string)))
        (should (equal (button-label (button-at (point))) "取消静音"))
        (kill-buffer (current-buffer))
        (should (string-match-p "01:16" appkit-call-mode-line))
        (appkit-call-show)
        (should (string-match-p "01:16" (buffer-string)))
        (apply #'appkit-call-remove key)
        (should-not appkit-call--timer)
        (should (string-match-p "当前没有通话" (buffer-string)))))))

(provide 'appkit-call-test)
;;; appkit-call-test.el ends here
