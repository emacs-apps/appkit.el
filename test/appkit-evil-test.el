;;; appkit-evil-test.el --- Tests for Appkit Evil bindings -*- lexical-binding: t; -*-

(require 'ert)
(require 'appkit)
(require 'evil)
(require 'appkit-evil)

(ert-deftest appkit-evil-defers-state-bindings-until-keymap-exists ()
  (let ((symbol 'appkit-evil-test-deferred-mode-map))
    (when (boundp symbol)
      (makunbound symbol))
    (appkit-evil-define-keys 'normal symbol
      "RET" #'ignore)
    (should (assoc symbol
                   (mapcar (lambda (entry)
                             (cons (nth 1 entry) entry))
                           appkit-evil--deferred-bindings)))
    (set symbol (make-sparse-keymap))
    (appkit-evil--after-load "appkit-evil-test-deferred")
    (with-temp-buffer
      (use-local-map (symbol-value symbol))
      (evil-normal-state)
      (should (eq (key-binding (kbd "RET")) #'ignore))
      (should (eq (key-binding (kbd "g g"))
                  #'evil-goto-first-line)))))

(defvar appkit-evil-test-prefix-mode-map (make-sparse-keymap))

(define-minor-mode appkit-evil-test-prefix-mode
  "Test-only global prefixes, as evil-collection's unimpaired binds [ and ]."
  :keymap appkit-evil-test-prefix-mode-map)

(ert-deftest appkit-evil-view-keys-outrank-minor-mode-prefixes ()
  (evil-define-minor-mode-key 'normal 'appkit-evil-test-prefix-mode (kbd "] b") #'ignore)
  (let ((view (make-sparse-keymap)))
    (defvar appkit-evil-test-view-map view)
    (setq appkit-evil-test-view-map view)
    (appkit-evil-define-keys 'normal 'appkit-evil-test-view-map "]" #'forward-line)
    (with-temp-buffer
      (use-local-map appkit-evil-test-view-map)
      (appkit-evil-test-prefix-mode)
      (evil-normal-state)
      (evil-normalize-keymaps)
      (should (eq (key-binding (kbd "]")) #'forward-line))
      (should (eq (key-binding (kbd "j")) #'evil-next-line)))))

(defvar appkit-evil-test-dynamic-mode-map (make-sparse-keymap))

(define-minor-mode appkit-evil-test-dynamic-mode
  "Test-only dynamic application mode."
  :keymap appkit-evil-test-dynamic-mode-map)

(appkit-evil-define-keys 'normal 'appkit-evil-test-dynamic-mode-map
  "RET" #'ignore)
(add-hook 'appkit-evil-test-dynamic-mode-hook
          #'appkit-evil-normalize-keymaps)

(ert-deftest appkit-evil-dynamic-minor-mode-refreshes-state-map ()
  (with-temp-buffer
    (evil-normal-state)
    (should-not (eq (key-binding (kbd "RET")) #'ignore))
    (appkit-evil-test-dynamic-mode 1)
    (should (eq (key-binding (kbd "RET")) #'ignore))
    (appkit-evil-test-dynamic-mode -1)
    (should-not (eq (key-binding (kbd "RET")) #'ignore))))

(ert-deftest appkit-evil-map-groups-maps-and-state-shorthands ()
  (let ((map (make-sparse-keymap))
        (other-map (make-sparse-keymap)))
    (set 'appkit-evil-test-string-mode-map map)
    (set 'appkit-evil-test-other-mode-map other-map)
    (unwind-protect
        (progn
          (appkit-evil-map
            :map appkit-evil-test-string-mode-map
            :nm
            "g r" #'ignore
            "g o" #'beginning-of-buffer
            :n
            "D" #'ignore
            :map appkit-evil-test-other-mode-map
            :i
            "g r" #'forward-char)
          (with-temp-buffer
            (use-local-map map)
            (evil-normal-state)
            (should (eq (key-binding (kbd "g r")) #'ignore))
            (should (eq (key-binding (kbd "g o")) #'beginning-of-buffer))
            (should (eq (key-binding (kbd "D")) #'ignore))
            (should (eq (key-binding (kbd "g g"))
                        #'evil-goto-first-line))
            (evil-motion-state)
            (should (eq (key-binding (kbd "g r")) #'ignore))
            (should (eq (key-binding (kbd "g o")) #'beginning-of-buffer))
            (should-not (eq (key-binding (kbd "D")) #'ignore)))
          (with-temp-buffer
            (use-local-map other-map)
            (evil-normal-state)
            (should-not (eq (key-binding (kbd "D")) #'ignore))
            (should-not (eq (key-binding (kbd "g r")) #'forward-char))
            (evil-motion-state)
            (should-not (eq (key-binding (kbd "g r")) #'ignore))
            (evil-insert-state)
            (should (eq (key-binding (kbd "g r")) #'forward-char))))
      (makunbound 'appkit-evil-test-string-mode-map)
      (makunbound 'appkit-evil-test-other-mode-map))))

(ert-deftest appkit-evil-map-requires-state-after-each-map ()
  (should-error
   (macroexpand
    '(appkit-evil-map
       :map appkit-evil-test-string-mode-map
       :nm "g r" #'ignore
       :map appkit-evil-test-other-mode-map
       "D" #'ignore))))

(ert-deftest appkit-evil-map-rejects-malformed-bindings ()
  (dolist (args '((:map)
                  (:map (make-sparse-keymap) :n "D" ignore)
                  (:n "D" ignore)
                  (:map example-mode-map "D" ignore)
                  (:map example-mode-map :n "D")
                  (:map example-mode-map :n "D" :m "x" ignore)
                  ((:map example-mode-map :n "D" ignore))))
    (should-error (macroexpand (cons 'appkit-evil-map args)))))

(ert-deftest appkit-evil-native-actions-own-both-return-events ()
  (save-window-excursion
    (dolist (kind '(span button row))
      (dolist (state '(normal motion insert emacs))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let ((map (make-sparse-keymap))
                (remaining '(first second))
                (calls nil))
            (define-key map (kbd "RET") #'ignore)
            (define-key map [return] #'ignore)
            (evil-define-key* '(normal motion insert) map
              (kbd "RET") #'ignore [return] #'ignore)
            (use-local-map map)
            (let ((cancel (lambda ()
                            (push (pop remaining) calls))))
              (pcase kind
                ('span
                 (insert "Cancel")
                 (appkit-ui-add-action (point-min) (point) cancel))
                ('button
                 (appkit-ui-insert-action-button "Cancel" cancel))
                ('row
                 (insert "Cancel")
                 (appkit-ui-make-action-row
                  (point-min) (point) cancel))))
            (insert "\nNot an action")
            (evil-local-mode 1)
            (evil-change-state state)
            (dolist (key '("RET" "<return>"))
              (goto-char (point-min))
              (execute-kbd-macro (kbd key)))
            (should (equal calls '(second first)))
            (should-not remaining)
            (goto-char (point-max))
            (dolist (key '("RET" "<return>"))
              (execute-kbd-macro (kbd key)))
            (should (equal calls '(second first)))))))))

(ert-deftest appkit-evil-directory-mark-bindings-follow-mode-toggle ()
  (with-temp-buffer
    (appkit-directory-mode)
    (evil-local-mode 1)
    (evil-normal-state)
    (let ((before (key-binding "m")))
      (should-not (eq before #'appkit-directory-mark))
      (appkit-directory-mark-mode 1)
      (should (eq (key-binding "m") #'appkit-directory-mark))
      (should (eq (key-binding (kbd "M-n")) #'appkit-directory-next-marked))
      (appkit-directory-mark-mode -1)
      (should (eq (key-binding "m") before)))))

(ert-deftest appkit-evil-directory-uses-section-navigation ()
  (appkit-evil-setup)
  (with-temp-buffer
    (appkit-directory-mode)
    (evil-local-mode 1)
    (evil-normal-state)
    (dolist (binding '(("g j" . appkit-directory-forward-sibling)
                       ("g k" . appkit-directory-backward-sibling)
                       ("C-j" . appkit-directory-forward)
                       ("C-k" . appkit-directory-backward)
                       ("] ]" . appkit-directory-forward-sibling)
                       ("z c" . appkit-directory-hide)
                       ("z o" . appkit-directory-show)
                       ("<backtab>" . appkit-directory-toggle-all)))
      (should (eq (key-binding (kbd (car binding))) (cdr binding))))))

(provide 'appkit-evil-test)

;;; appkit-evil-test.el ends here

(ert-deftest
    appkit-evil-normalizes-live-descendants-after-parent-bindings ()
  (let*
      ((parent (make-symbol "appkit-test-parent"))
       (child (make-symbol "appkit-test-child"))
       (parent-map (make-sparse-keymap))
       (child-map (make-sparse-keymap)))
    (put child 'derived-mode-parent parent)
    (set-keymap-parent child-map parent-map)
    (with-temp-buffer
      (setq major-mode child) (use-local-map child-map)
      (evil-local-mode 1) (evil-normal-state)
      (should-not (eq (key-binding (kbd "z Z")) #'ignore))
      (evil-define-key* 'normal parent-map (kbd "z Z") #'ignore)
      (should-not (eq (key-binding (kbd "z Z")) #'ignore))
      (appkit-evil-normalize-buffers (list parent))
      (should (eq (key-binding (kbd "z Z")) #'ignore)))))
