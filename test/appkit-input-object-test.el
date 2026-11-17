;;; appkit-input-object-test.el --- Tests for input objects -*- lexical-binding: t; -*-

(require 'ert)
(require 'appkit-input-object)

(ert-deftest appkit-input-object-segments-separate-text-and-occurrences ()
  "Equal payloads side by side stay separate occurrences."
  (let* ((payload '(:kind mention :id "1"))
         (string (concat "hi "
                         (appkit-input-object-string "@Ada" payload)
                         (appkit-input-object-string "@Ada" payload)
                         "bye")))
    (should (equal `((nil 0 . 3) (,payload 3 . 8) (,payload 8 . 13) (nil 13 . 16))
                   (appkit-input-object-segments string)))
    (should (equal '("hi " "@Ada " "@Ada " "bye")
                   (mapcar #'substring-no-properties
                           (appkit-input-object-split string))))
    (should (appkit-input-object-in-string-p string))
    (should-not (appkit-input-object-in-string-p "plain"))))

(ert-deftest appkit-input-object-mode-keeps-objects-whole-in-any-buffer ()
  "Ordinary editing commands delete an object entirely or not at all."
  (with-temp-buffer
    (text-mode)
    (appkit-input-object-mode 1)
    (insert "see ")
    (appkit-input-object-insert "[photo.png]" '(:file "/tmp/photo.png"))
    (insert "now")
    (should (equal "see [photo.png] now" (buffer-string)))
    ;; Text typed after the object is ordinary.
    (should-not (appkit-input-object-at (1- (point))))
    (should (equal '(5 . 17) (appkit-input-object-bounds 8)))
    ;; Inserting inside the object lands after it.
    (goto-char 8)
    (appkit-input-object-insert "[b]" '(:file "/tmp/b"))
    (should (equal "see [photo.png] [b] now" (buffer-string)))
    ;; Deleting the boundary space damages the object; the repair after the
    ;; command removes the rest.
    (goto-char 17)
    (delete-char -1)
    (run-hooks 'post-command-hook)
    (should (equal "see [b] now" (buffer-string)))
    ;; Text forced into the interior stays; the object around it goes.
    (goto-char 6)
    (insert "x")
    (run-hooks 'post-command-hook)
    (should (equal "see xnow" (buffer-string)))))

(ert-deftest appkit-input-object-delete-region-widens-to-whole-objects ()
  (with-temp-buffer
    (insert "a ")
    (appkit-input-object-insert "@Ada" '(:id "1"))
    (insert "b")
    (appkit-input-object-delete-region 4 5)
    (should (equal "a b" (buffer-string)))))

(provide 'appkit-input-object-test)

;;; appkit-input-object-test.el ends here
