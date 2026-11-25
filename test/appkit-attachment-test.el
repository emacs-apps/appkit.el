;;; appkit-attachment-test.el --- Tests for staged attachments -*- lexical-binding: t; -*-

(require 'ert)
(require 'appkit-attachment)

(defconst appkit-attachment-test--png
  (unibyte-string 137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82
                  0 0 0 3 0 0 0 2 8 6 0 0 0)
  "A PNG header declaring a 3 by 2 image.")

(ert-deftest appkit-attachment-from-file-describes-the-file ()
  "The header decides an image's type; the extension decides the rest."
  (let ((image (make-temp-file "appkit-attachment-test-" nil ".bin"))
        (text (make-temp-file "appkit-attachment-test-" nil ".txt")))
    (unwind-protect
        (let ((coding-system-for-write 'no-conversion))
          (write-region appkit-attachment-test--png nil image nil 'silent)
          (write-region "hello" nil text nil 'silent)
          (let ((attachment (appkit-attachment-from-file image :name "cat.png")))
            (should (equal "image/png" (appkit-attachment-media-type attachment)))
            (should (eq 'image (appkit-attachment-kind attachment)))
            (should (equal '(3 . 2)
                           (cons (appkit-attachment-width attachment)
                                 (appkit-attachment-height attachment))))
            (should (string-prefix-p "[Image] cat.png · "
                                     (appkit-attachment-label attachment))))
          (let ((attachment (appkit-attachment-from-file text)))
            (should (equal "text/plain" (appkit-attachment-media-type attachment)))
            (should (eq 'file (appkit-attachment-kind attachment)))
            (should (= 5 (appkit-attachment-size attachment))))
          (should-error (appkit-attachment-from-file (concat text ".missing"))
                        :type 'user-error))
      (delete-file image)
      (delete-file text))))

(ert-deftest appkit-attachment-private-file-lives-and-dies-with-its-buffer ()
  "An attachment removed from the text can come back; its file outlives that."
  (let ((buffer (generate-new-buffer " *appkit-attachment-test*"))
        file)
    (with-current-buffer buffer
      (let ((attachment (appkit-attachment-from-bytes
                         appkit-attachment-test--png ".png"
                         :name "paste.png")))
        (setq file (appkit-attachment-file attachment))
        (insert "look ")
        (appkit-attachment-insert attachment)
        (should (equal (list attachment)
                       (appkit-attachment-list (buffer-string))))
        ;; The upload is remembered on the object the text carries.
        (setf (appkit-attachment-remote attachment) "drive-1")
        (let ((killed (delete-and-extract-region 6 (point-max))))
          (should-not (appkit-attachment-list (buffer-string)))
          (should (file-exists-p file))
          (insert killed))
        (should (equal "drive-1"
                       (appkit-attachment-remote
                        (car (appkit-attachment-list (buffer-string))))))))
    (kill-buffer buffer)
    (should-not (file-exists-p file))))

(provide 'appkit-attachment-test)

;;; appkit-attachment-test.el ends here
