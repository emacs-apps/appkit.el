;;; appkit-compose-test.el --- Tests for compose primitives -*- lexical-binding: t; -*-

(require 'ert)
(require 'appkit-compose)

(ert-deftest appkit-compose-generation-and-capture-follow-semantic-edits ()
  "Generated edits should not advance the client document generation."
  (with-temp-buffer
    (insert "draft")
    (appkit-compose-setup)
    (goto-char (point-max))
    (insert " one")
    (should (= 1 (appkit-compose-generation)))
    (appkit-compose-without-tracking
      (insert " generated"))
    (should (= 1 (appkit-compose-generation)))
    (should
     (equal '(:generation 1 :value "draft one generated")
            (appkit-compose-capture)))))

(ert-deftest appkit-compose-effect-owner-fences-stale-callbacks ()
  "Only the current effect owner may update or finish a compose session."
  (with-temp-buffer
    (appkit-compose-setup)
    (let ((first (appkit-compose-operation-begin
                  'submitting
                  :label "Sending")))
      (should (appkit-compose-operation-finish first))
      (let ((second (appkit-compose-operation-begin
                     'submitting
                     :label "Retrying")))
        (should-not (appkit-compose-operation-finish first))
        (should (appkit-compose-operation-current-p second))
        (should (equal "Retrying" (appkit-compose-status-text)))
        (should (appkit-compose-operation-finish second))
        (should-not (appkit-compose-operation-active-p))))))

(ert-deftest appkit-compose-cancel-is-a-request-not-an-outcome ()
  "Cancelling an ordinary operation keeps its owner until the client retires it."
  (with-temp-buffer
    (let (cancelled)
      (appkit-compose-setup)
      (let ((owner
             (appkit-compose-operation-begin
              'saving
              :label "Uploading"
              :progress 0.5
              :cancel-function (lambda () (setq cancelled t)))))
        (should (string-match-p "50%" (appkit-compose-status-text)))
        (should (eq owner (appkit-compose-cancel-operation)))
        (should cancelled)
        (should (appkit-compose-operation-current-p owner))
        (should (appkit-compose-operation-cancel-requested-p))
        (should-error (appkit-compose-cancel-operation) :type 'user-error)
        (should (appkit-compose-operation-finish owner))
        (should-not (appkit-compose-operation-active-p))))))

(ert-deftest appkit-compose-reset-invalidates-an-old-effect-owner ()
  "Loading another document should retire previous view-local authority."
  (with-temp-buffer
    (let (cancelled)
      (appkit-compose-setup :generation 4)
      (let ((owner
             (appkit-compose-operation-begin
              'saving
              :cancel-function (lambda () (setq cancelled t)))))
        (appkit-compose-reset :generation 9)
        (should cancelled)
        (should (= 9 (appkit-compose-generation)))
        (should-not (appkit-compose-operation-current-p owner))))))

(ert-deftest appkit-compose-submission-freezes-then-follows-its-outcome ()
  "A submission freezes the buffer; its outcome decides what happens next."
  (with-temp-buffer
    (appkit-compose-setup)
    (let ((owner (appkit-compose-submission-begin :label "Sending")))
      (should buffer-read-only)
      (should-error (appkit-compose-submission-begin) :type 'user-error)
      (should (appkit-compose-operation-settle owner 'rejected "Too long"))
      (should-not buffer-read-only)
      (should (eq 'rejected (appkit-compose-outcome)))
      (should (equal "Too long" (appkit-compose-status-text)))
      (insert "shorter")
      (should-not (appkit-compose-outcome))
      (should-not (appkit-compose-status-text)))
    (let ((owner (appkit-compose-submission-begin)))
      (should-not (appkit-compose-outcome))
      (should-not (appkit-compose-status-text))
      (appkit-compose-operation-settle owner 'unknown)
      (insert " edited")
      (should (eq 'unknown (appkit-compose-outcome))))
    (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
      (should (condition-case nil
                  (ignore (appkit-compose-submission-begin))
                (quit t)))
      (should (eq 'unknown (appkit-compose-outcome))))
    (cl-letf (((symbol-function 'yes-or-no-p) #'always))
      (appkit-compose-operation-settle
       (appkit-compose-submission-begin) 'accepted))
    (should buffer-read-only)
    (should-error (appkit-compose-submission-begin) :type 'user-error)))

(ert-deftest appkit-compose-cancelled-submission-is-unknown ()
  "Abandoning a submission leaves an unknown outcome and inert callbacks."
  (with-temp-buffer
    (appkit-compose-setup)
    (let* ((cancelled nil)
           (delivered nil)
           (compose (current-buffer))
           (owner (appkit-compose-submission-begin
                   :cancel-function (lambda () (setq cancelled t))))
           (callback (appkit-compose-operation-callback
                      owner (lambda (value)
                              (setq delivered (list value (current-buffer)))))))
      (with-temp-buffer
        (funcall callback 'early))
      (should (equal (list 'early compose) delivered))
      (appkit-compose-cancel-operation "Stopped waiting")
      (should cancelled)
      (should-not (appkit-compose-operation-current-p owner))
      (should (eq 'unknown (appkit-compose-outcome)))
      (should (equal "Stopped waiting" (appkit-compose-status-text)))
      (should-not buffer-read-only)
      (funcall callback 'late)
      (should (equal (list 'early compose) delivered)))))

(ert-deftest appkit-compose-status-action-call-runs-only-when-activated ()
  (let* ((result (list nil))
         (text (appkit-compose-status-field-string
                (list :label "Context" :action (list #'setcar result 'opened))))
         (map (get-text-property 0 'local-map text)))
    (should-not (car result))
    (call-interactively (lookup-key map [header-line mouse-1]))
    (should (eq (car result) 'opened))))

(provide 'appkit-compose-test)

;;; appkit-compose-test.el ends here
