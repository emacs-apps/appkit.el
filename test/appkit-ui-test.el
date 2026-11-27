;;; appkit-ui-test.el --- Shared presentation tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'appkit-ui)
(require 'mouse)
(require 'touch-screen)

(defun appkit-ui-test--primary-click (window position)
  "Return a real primary-click event pair in WINDOW at POSITION."
  (let ((posn (list window position '(0 . 0) 0 nil position)))
    (vector (list 'down-mouse-1 posn)
            (list 'mouse-1 posn))))

(defun appkit-ui-test--touch-gesture (position &optional dy canceled)
  "Dispatch native touch at POSITION and return generated scroll deltas.
Move by DY unless nil.  CANCELED marks a window-system-canceled release."
  (let* ((touch-screen-current-tool nil)
         (touch-screen-aux-tool nil)
         (touch-screen-current-timer nil)
         (touch-screen-simple-mouse-conversion nil)
         (touch-screen-extend-selection nil)
         (touch-screen-precision-scroll nil)
         (start (cons 1 (list (selected-window) position '(20 . 100) 0)))
         (end (cons 1 (list (selected-window) position
                            (cons 20 (+ 100 (or dy 0))) 0)))
         (unread-command-events
          (append (list (list 'touchscreen-begin start))
                  (when dy (list (list 'touchscreen-update (list end))))
                  (list (list 'touchscreen-end end canceled) 0))))
    (unwind-protect
        (let (keys deltas)
          (while (not (equal (setq keys (read-key-sequence-vector nil)) [0]))
            (let ((event (aref keys (1- (length keys)))))
              (when (eq (car-safe event) 'touchscreen-scroll)
                (push (nthcdr 2 event) deltas))
              (funcall (key-binding keys) event)))
          (nreverse deltas))
      (when touch-screen-current-timer
        (cancel-timer touch-screen-current-timer)))))

(ert-deftest appkit-ui-touch-actions-scroll-without-activating ()
  "Headings, card spans and action rows scroll in either direction."
  (dolist (kind '(button span row))
    (with-temp-buffer
      (let ((calls 0))
        (dotimes (index 100)
          (let ((start (point))
                (action (lambda (&rest _) (cl-incf calls))))
            (pcase kind
              ('button
               (appkit-ui-insert-action-button (format "Sender %d" index) action))
              ('span
               (insert (format "Embed %d" index))
               (appkit-ui-add-action start (point) action))
              ('row
               (insert (format "Row %d" index))
               (appkit-ui-make-action-row start (point) (list action index))))
            (insert "\n")))
        (save-window-excursion
          (switch-to-buffer (current-buffer))
          (goto-char (point-min))
          (forward-line 30)
          (set-window-start (selected-window) (point))
          (should (equal (appkit-ui-test--touch-gesture (point) -60)
                         '((0 60))))
          (should (equal (appkit-ui-test--touch-gesture (point) 60)
                         '((0 -60))))
          (should (= calls 0))
          (appkit-ui-test--touch-gesture (point) nil t)
          (should (= calls 0))
          (appkit-ui-test--touch-gesture (point))
          (should (= calls 1)))))))

(ert-deftest appkit-ui-progress-bar-fills-from-ratio-and-glyph ()
  (should (equal (appkit-ui-progress-bar 0 10) "          "))
  (should (equal (appkit-ui-progress-bar 0.5 10) "====>     "))
  (should (equal (appkit-ui-progress-bar 0.5 10 '(?+ . ?>)) "++++>     "))
  (should (equal (length (appkit-ui-progress-bar 1 10)) 10)))

(ert-deftest appkit-ui-add-action-activates-from-ret-and-point ()
  (with-temp-buffer
    (let ((called 0))
      (insert "before ")
      (let ((start (point)))
        (insert "open")
        (appkit-ui-add-action
         start (point)
         (lambda () (setq called (1+ called)))
         :help-echo "Open profile"))
      (insert " after")
      (goto-char (point-min))
      (search-forward "open")
      (goto-char (match-beginning 0))
      (should (functionp (get-text-property (point) appkit-ui-action-property)))
      (should (functionp (appkit-ui-action-at)))
      (should (equal (get-text-property (point) 'help-echo) "Open profile"))
      (should (eq (lookup-key (get-text-property (point) 'keymap) (kbd "RET"))
                  #'appkit-ui-activate))
      (should (appkit-ui-activate-at))
      (should (= called 1))
      (goto-char (point-min))
      (should-not (appkit-ui-activate-at)))))

(ert-deftest appkit-ui-call-values-stay-data-until-activation ()
  (let* ((payload '(error "This is data, not an expression"))
         (action (list #'identity payload)))
    (should (appkit-ui-action-p action))
    (should (eq (appkit-ui-call-action action) payload))
    (should (appkit-ui-action-p #'ignore))
    (should-not (appkit-ui-action-p '(undefined-appkit-action 1)))
    (should-not (appkit-ui-action-p '(ignore . invalid-arguments))))
  (dolist (kind '(span fallback button row))
    (with-temp-buffer
      (let* ((result (list nil))
             (action (list #'setcar result kind)))
        (if (eq kind 'button)
            (appkit-ui-insert-action-button "Run" action)
          (insert "Run")
          (pcase kind
            ('span (appkit-ui-add-action (point-min) (point-max) action))
            ('fallback (appkit-ui-add-fallback-action (point-min) (point-max) action))
            ('row (appkit-ui-make-action-row (point-min) (point-max) action))))
        (should-not (car result))
        (goto-char (point-min))
        (should (appkit-ui-activate-at))
        (should (eq (car result) kind))))))

(ert-deftest appkit-ui-activation-prefers-exact-controls-and-consumes-nil-results ()
  (with-temp-buffer
    (let (calls)
      (insert "inner outer")
      (appkit-ui-make-action-row
       (point-min) (point-max) (lambda () (push 'row calls) nil))
      (appkit-ui-add-action 1 6 (lambda () (push 'inner calls) nil))
      ;; An inner span wins even inside a native whole-row button.
      (should (appkit-ui-activate-at 1))
      (should (equal calls '(inner)))
      ;; The exact row button wins over the span ending just before point.
      (should (appkit-ui-activate-at 6))
      (should (equal calls '(row inner)))))
  (with-temp-buffer
    (let (called)
      (insert "span gap")
      (appkit-ui-add-action 1 5 (lambda () (setq called t) nil))
      (should-not (appkit-ui-activate-at 5 t))
      (should-not called)
      (should (appkit-ui-activate-at 5))
      (should called)
      (should-not (appkit-ui-activate-at (1+ (point-max)))))))

(ert-deftest appkit-ui-action-properties-require-valid-action-and-span ()
  (with-temp-buffer
    (insert "body")
    (appkit-ui-add-action 1 5 nil :properties '(owner invalid))
    (appkit-ui-add-action 1 1 #'ignore :properties '(owner empty))
    (should-not (get-text-property 1 'owner))
    (appkit-ui-add-action 1 5 #'ignore :properties '(owner valid))
    (should (eq (get-text-property 1 'owner) 'valid))))

(ert-deftest appkit-ui-fallback-keeps-nested-controls-and-native-gestures ()
  "Card fallback must not intercept inner Return, primary click or touch."
  (with-temp-buffer
    (let (calls inner-start button-start)
      (insert "outer ")
      (setq inner-start (point))
      (insert "inner")
      (appkit-ui-add-action inner-start (point)
                            (lambda () (push 'inner calls))
                            :help-echo "Inner")
      (insert " ")
      (setq button-start (point))
      (insert-text-button "native"
                          'keymap appkit-ui-button-map
                          'follow-link nil
                          'help-echo "Native"
                          'action (lambda (_) (push 'native calls)))
      (insert " tail")
      (appkit-ui-add-fallback-action
       (point-min) (point-max) (lambda () (push 'outer calls))
       :help-echo "Outer"
       :properties '(fallback-owner outer))
      (should-not (get-text-property inner-start 'fallback-owner))
      (should-not (get-text-property button-start 'fallback-owner))
      (should (equal (get-text-property button-start 'help-echo) "Native"))
      (should (eq (get-text-property button-start 'keymap) appkit-ui-button-map))
      (should-not (get-text-property button-start appkit-ui-action-property))
      (save-window-excursion
        (switch-to-buffer (current-buffer))
        (dolist (position (list (point-min) inner-start button-start))
          (goto-char position)
          (execute-kbd-macro (kbd "RET"))
          (execute-kbd-macro
           (appkit-ui-test--primary-click (selected-window) position))
          (appkit-ui-test--touch-gesture position))
        (should (equal calls '(native native native inner inner inner
                               outer outer outer)))))))

(ert-deftest appkit-ui-fallback-respects-overlay-buttons-and-custom-maps ()
  (with-temp-buffer
    (insert "abcdefghijkl")
    (let ((button (make-button 3 5 'action #'ignore))
          (map (make-sparse-keymap)))
      (put-text-property 7 9 'keymap map)
      (appkit-ui-add-fallback-action 1 13 #'ignore)
      (should (eq (button-at 3) button))
      (should-not (get-text-property 3 appkit-ui-action-property))
      (should-not (get-text-property 7 appkit-ui-action-property))
      (should (eq (get-text-property 7 'keymap) map))
      (dolist (position '(1 5 9 12))
        (should (eq (get-text-property position appkit-ui-action-property)
                    #'ignore))))))

(ert-deftest appkit-ui-action-row-dispatches-ret-and-exact-mouse-position ()
  (with-temp-buffer
    (let* ((buffer (current-buffer))
           (first-object (list :id 'first))
           (second-object (list :id 'second))
           calls
           (first-action (lambda (object)
                           (push (list 'first object) calls)))
           (second-action (lambda (object)
                            (push (list 'second object) calls)))
           first-button
           second-button)
      (let ((start (point)))
        (insert "first\n")
        (setq first-button
              (appkit-ui-make-action-row
               start (point) (list first-action first-object))))
      (let ((start (point)))
        (insert "second\n")
        (setq second-button
              (appkit-ui-make-action-row
               start (point) (list second-action second-object))))
      (should first-button)
      (should second-button)
      (should (eq #'push-button
                  (lookup-key appkit-ui-action-row-map (kbd "RET"))))
      (should (eq #'push-button
                  (lookup-key appkit-ui-action-row-map [mouse-1])))
      (should-not (keymap-parent appkit-ui-action-row-map))
      (should (eq first-object
                  (cadr (button-get first-button 'appkit-ui-button-action))))
      (should (eq first-action
                  (car (button-get first-button 'appkit-ui-button-action))))
      (should (eq second-object
                  (cadr (button-get second-button 'appkit-ui-button-action))))
      (should (eq second-action
                  (car (button-get second-button 'appkit-ui-button-action))))
      (save-window-excursion
        (switch-to-buffer buffer)
        (goto-char first-button)
        (execute-kbd-macro (kbd "RET"))
        (should (equal (pop calls) (list 'first first-object)))
        ;; Point deliberately remains on the first object.  Mouse activation
        ;; must use the exact event position on the adjacent second object.
        (goto-char first-button)
        (let ((mouse-1-click-follows-link 450))
          (execute-kbd-macro
           (appkit-ui-test--primary-click (selected-window) second-button)))
        (should (= (point) first-button)))
      (should (equal (pop calls) (list 'second second-object)))
      (should-not calls))))

(ert-deftest appkit-ui-action-row-excludes-eol-and-skips-empty-lines ()
  (with-temp-buffer
    (let ((called 0)
          button
          newline-position)
      (let ((start (point)))
        (insert "body\n")
        (setq newline-position (1- (point)))
        (setq button
              (appkit-ui-make-action-row
               start (point) (list (lambda (_object) (setq called (1+ called))) 'body))))
      (should button)
      (should-not (button-at newline-position))
      (push-button newline-position)
      (should (= called 0))
      (let ((empty-start (point)))
        (insert "\n")
        (should-not
         (appkit-ui-make-action-row
          empty-start (point) (list (lambda (_object) (setq called (1+ called))) 'empty)))
        (should-not (button-at empty-start)))
      (should (= called 0)))))

(ert-deftest appkit-ui-action-row-hover-is-explicit-and-never-a-follow-link ()
  (with-temp-buffer
    (let (plain-button highlighted-button)
      (let ((start (point)))
        (insert "plain\n")
        (setq plain-button
              (appkit-ui-make-action-row
               start (point) (list #'ignore 'plain)
               :help-echo "Open plain")))
      (let ((start (point)))
        (insert (propertize "highlighted" 'face 'bold) "\n")
        (setq highlighted-button
              (appkit-ui-make-action-row
               start (point) (list #'ignore 'highlighted)
               :help-echo "Open highlighted"
               :mouse-face 'highlight)))
      (should (equal "Open plain" (button-get plain-button 'help-echo)))
      (should-not (button-get plain-button 'mouse-face))
      (should-not (button-type-get 'appkit-ui-action-row-button 'face))
      (should (eq 'bold (button-get highlighted-button 'face)))
      (should (eq 'highlight (button-get highlighted-button 'mouse-face)))
      (should-not (button-get highlighted-button 'follow-link))
      (should-not (lookup-key (button-get highlighted-button 'keymap)
                              [follow-link]))
      (should-not (mouse-on-link-p highlighted-button)))))

(ert-deftest appkit-ui-action-row-rejects-invalid-action-and-empty-span ()
  (with-temp-buffer
    (insert "invalid\n")
    (should-not
     (appkit-ui-make-action-row (point-min) (point) (list 'not-a-function 'object)))
    (should-not (button-at (point-min)))
    (goto-char (point-max))
    (should-not
     (appkit-ui-make-action-row (point) (point) (list #'ignore 'object)))
    (should-not (button-at (point)))))

(ert-deftest appkit-ui-action-row-rejects-multiline-span ()
  (with-temp-buffer
    (let ((called nil)
          (start (point)))
      (insert "first\nsecond\n")
      (should-not
       (appkit-ui-make-action-row
        start (point) (list (lambda (_object) (setq called t)) 'object)))
      (should-not (button-at start))
      (should-not (button-at (line-beginning-position 0)))
      (should-not called))))

(ert-deftest appkit-ui-add-action-explicit-nil-disables-hover-not-activation ()
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (called 0))
      (insert "open")
      (appkit-ui-add-action
       (point-min) (point-max) (lambda () (setq called (1+ called)))
       :mouse-face nil)
      (should-not (text-property-not-all
                   (point-min) (point-max) 'mouse-face nil))
      (save-window-excursion
        (switch-to-buffer buffer)
        (goto-char (point-min))
        (execute-kbd-macro (kbd "RET")))
      (should (= called 1)))))

(ert-deftest appkit-ui-adjacent-action-blocks-have-independent-hover ()
  (with-temp-buffer
    (let ((buffer (current-buffer))
          calls)
      (insert "first\nbody\n")
      (let ((second-start (point)))
        (insert "second\nbody\n")
        (appkit-ui-add-action
         (point-min) second-start (lambda () (push 'first calls))
         :face 'bold)
        (appkit-ui-add-action
         second-start (point-max) (lambda () (push 'second calls))
         :face 'italic)
        ;; Hover uses the contiguous mouse-face run, not the action's bounds.
        (should (eq 'highlight (get-text-property (point-min) 'mouse-face)))
        (should (= (1- second-start)
                   (next-single-property-change (point-min) 'mouse-face)))
        (should-not (get-text-property (1- second-start) 'mouse-face))
        (should (eq 'highlight (get-text-property second-start 'mouse-face)))
        (should (= second-start
                   (previous-single-property-change (1+ second-start) 'mouse-face)))
        (should (= (1- (point-max))
                   (next-single-property-change second-start 'mouse-face)))
        (should (eq 'bold (get-text-property (1- second-start) 'face)))
        (should (eq 'italic (get-text-property (1- (point-max)) 'face)))
        (save-window-excursion
          (switch-to-buffer buffer)
          ;; The unhighlighted final newline still belongs to its action.
          (goto-char (1- second-start))
          (execute-kbd-macro (kbd "RET"))
          (execute-kbd-macro
           (appkit-ui-test--primary-click (selected-window) second-start)))
        (should (equal '(second first) calls))))))

(ert-deftest appkit-ui-clipboard-respects-partial-presentation-boundary ()
  (let ((last-command nil)
        (kill-ring nil)
        (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil)
        (yank-excluded-properties nil))
    (with-temp-buffer
      (insert (propertize ">> quoted\n" 'display "generated" 'face 'bold
                          'line-prefix "outer " 'wrap-prefix "outer "
                          'appkit-ui-source-line-marker t
                          'rear-nonsticky '(display)))
      (let ((boundary (point)))
        (insert (propertize "DRAFT" 'display "editable" 'face 'italic
                            'line-prefix "draft " 'wrap-prefix "draft "
                            'rear-nonsticky '(display)))
        (setq-local filter-buffer-substring-function
                    (lambda (beg end delete)
                      (appkit-ui-buffer-substring-filter beg end delete boundary)))
        ;; A partial copy straddles generated and editable text.  Reversed
        ;; bounds are valid for filter-buffer-substring and must stay so.
        (kill-new (filter-buffer-substring (1- (point-max)) (1+ (point-min))))
        (with-temp-buffer
          (yank)
          (should (equal "> quoted\nDRAF" (buffer-substring-no-properties
                                           (point-min) (point-max))))
          (let ((editable (+ (point-min) 9)))
            (dolist (property '(display line-prefix wrap-prefix
                                appkit-ui-source-line-marker rear-nonsticky))
              (should-not (text-property-not-all (point-min) editable property nil)))
            (should (eq 'bold (get-text-property (point-min) 'face)))
            (should (equal "editable" (get-text-property editable 'display)))
            (should (equal "draft " (get-text-property editable 'line-prefix)))
            (should (equal "draft " (get-text-property editable 'wrap-prefix)))
            (should (equal '(display) (get-text-property editable 'rear-nonsticky)))
            (should (eq 'italic (get-text-property editable 'face)))))
        ;; A copy entirely after the boundary must not clean editable text.
        (kill-ring-save (1+ boundary) (point-max))
        (with-temp-buffer
          (yank)
          (should (equal "RAFT" (buffer-substring-no-properties
                                 (point-min) (point-max))))
          (should (equal "editable" (get-text-property (point-min) 'display))))
        ;; A copy ending before the boundary is cleaned completely.
        (kill-ring-save (point-min) (- boundary 2))
        (with-temp-buffer
          (yank)
          (should (equal ">> quote" (buffer-substring-no-properties
                                     (point-min) (point-max))))
          (should-not (text-property-not-all
                       (point-min) (point-max) 'display nil)))))))

(ert-deftest appkit-ui-cut-captures-presentation-boundary-before-marker-moves ()
  (let ((last-command nil)
        (kill-ring nil)
        (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil)
        (yank-excluded-properties nil))
    (with-temp-buffer
      (insert (propertize "> " 'display "bar"))
      (let ((boundary (copy-marker (point))))
        (unwind-protect
            (progn
              (insert (propertize "draft" 'display "editable"))
              (setq-local filter-buffer-substring-function
                          (lambda (beg end delete)
                            (appkit-ui-buffer-substring-filter beg end delete boundary)))
              (kill-region (point-min) (point-max))
              (should (equal "" (buffer-string)))
              (with-temp-buffer
                (yank)
                (should (equal "> draft" (buffer-substring-no-properties
                                          (point-min) (point-max))))
                (should-not (get-text-property (point-min) 'display))
                (should (equal "editable"
                               (get-text-property (+ (point-min) 2) 'display)))))
          (set-marker boundary nil))))))

(ert-deftest appkit-ui-source-line-prefix-preserves-source-and-columns ()
  (with-temp-buffer
    (setq-local filter-buffer-substring-function
                #'appkit-ui-buffer-substring-filter)
    (insert ">> quoted\n")
    (put-text-property
     (point-min) (point-max) 'line-prefix "outer ")
    (put-text-property
     (point-min) (point-max) 'wrap-prefix "outer ")
    (appkit-ui-apply-source-line-prefix
     (point-min) (point-max) (point-min) (+ (point-min) 3) "││ ")
    (should (equal ">> quoted\n"
                   (buffer-substring-no-properties (point-min) (point-max))))
    (let ((copied (filter-buffer-substring (point-min) (point-max))))
      (should (equal ">> quoted\n" (substring-no-properties copied)))
      (should-not
       (text-property-not-all 0 (length copied) 'display nil copied)))
    (should (equal "│" (get-text-property (point-min) 'display)))
    (should (get-text-property (point-min) 'appkit-ui-source-line-marker))
    ;; Source characters retain one visual column each.  A zero-width hidden
    ;; marker would leave all these positions at column zero and lets modal
    ;; left-motion appear to cross into the preceding line.
    (dotimes (offset 4)
      (goto-char (+ (point-min) offset))
      (should (= offset (current-column))))
    (should (equal "outer "
                   (get-text-property (+ (point-min) 3) 'line-prefix)))
    (should (equal "outer ││ "
                   (get-text-property (+ (point-min) 3) 'wrap-prefix))))
  ;; Graphical bars are represented by a character carrying an image display
  ;; property.  The source character must receive the image itself, not a
  ;; replacement string containing a nested display property (which Emacs does
  ;; not render recursively).
  (with-temp-buffer
    (insert ">")
    (let* ((image '(image :type svg :data "fake"))
           (presentation (propertize " " 'display image)))
      (appkit-ui-apply-source-line-prefix
       (point-min) (point-max) (point-min) (point-max) presentation)
      (should (equal image (get-text-property (point-min) 'display))))))

(ert-deftest appkit-ui-prefix-state-consumes-first-prefix-once ()
  (let ((state (appkit-ui-make-prefix-state "first> " "rest> ")))
    (should (equal "raw> "
                   (appkit-ui-prefix-string "raw> " nil "fallback> ")))
    (should (equal "first> "
                   (appkit-ui-prefix-string state t "fallback> ")))
    (should (equal "rest> "
                   (appkit-ui-prefix-string state nil "fallback> ")))))

(ert-deftest appkit-ui-prefixed-lines-apply-first-and-rest-prefixes ()
  (with-temp-buffer
    (let ((state (appkit-ui-make-prefix-state "A " "B ")))
      (appkit-ui-insert-prefixed-lines state "first\nsecond")
      (goto-char (point-min))
      (should (equal "A " (get-text-property (point) 'line-prefix)))
      (forward-line 1)
      (should (equal "B " (get-text-property (point) 'line-prefix))))))

(ert-deftest appkit-ui-prefix-faces-preserve-nesting-and-clean-copies ()
  (with-temp-buffer
    (let* ((first (propertize "A " 'face 'bold))
           (rest "B ")
           (state (appkit-ui-make-prefix-state first rest)))
      (appkit-ui-insert-prefixed-lines state "first\nsecond"
                                       :face 'italic
                                       :prefix-face 'shadow)
      (appkit-ui-apply-line-prefix (point-min) (point-max) "> " 'success)
      (should (equal (buffer-string) "first\nsecond\n"))
      (should (equal (get-text-property 1 'line-prefix) "> A "))
      (should (equal (get-text-property 1 'wrap-prefix) "> B "))
      (should (equal (get-text-property 7 'line-prefix) "> B "))
      (should (eq (get-text-property 1 'face) 'italic))
      (should (memq 'shadow
                    (ensure-list
                     (get-text-property
                      2 'face (get-text-property 1 'line-prefix)))))
      (should (eq (get-text-property 0 'face first) 'bold))
      (should-not (get-text-property 0 'face rest))
      (let ((copy (appkit-ui-buffer-substring-filter
                   (point-min) (point-max) nil)))
        (should (equal copy "first\nsecond\n"))
        (should-not (text-property-not-all 0 (length copy) 'line-prefix nil copy))
        (should-not (text-property-not-all 0 (length copy) 'wrap-prefix nil copy)))
      (appkit-ui-insert-prefixed-lines state "third" :prefix-face 'shadow)
      (should (equal (get-text-property 14 'line-prefix) "B ")))))

(ert-deftest appkit-ui-card-shares-parent-prefix-and-excludes-only-newline ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'appkit-ui-vbar-string)
               (lambda (face) (propertize "|" 'face face))))
      (let ((prefix (appkit-ui-make-prefix-state "A " "B ")))
        (should
         (equal
          (appkit-ui-insert-card
           (lambda (card-prefix)
             (appkit-ui-insert-prefixed-lines card-prefix "one\ntwo"))
           :prefix prefix
           :border-face 'shadow
           :action #'ignore
           :properties '(card-owner card))
          '(1 . 9)))
        (should (equal (get-text-property 1 'line-prefix) "A|"))
        (should (equal (get-text-property 1 'wrap-prefix) "B|"))
        (should (equal (get-text-property 5 'line-prefix) "B|"))
        (should (eq (get-text-property 8 'card-owner) 'card))
        (should-not (get-text-property 8 appkit-ui-action-property))
        (should (eq (get-text-property 7 appkit-ui-action-property) #'ignore))
        (appkit-ui-insert-prefixed-lines prefix "after")
        (should (equal (get-text-property 9 'line-prefix) "B "))))
    (erase-buffer)
    (should-not (appkit-ui-insert-card #'ignore :action #'ignore))
    (appkit-ui-insert-card (lambda (_) (insert "x")) :action #'ignore)
    (should (eq (get-text-property 1 appkit-ui-action-property) #'ignore))))

(ert-deftest appkit-ui-one-line-preview-normalizes-and-styles-text ()
  (let* ((preview
          (appkit-ui-one-line-preview-create
           :text "hello"
           :label "Alice"
           :separator ":"
           :label-face 'success))
         (rendered
          (appkit-ui-render-one-line-preview preview 20 :face 'shadow)))
    (should (equal "Alice: hello" (substring-no-properties rendered)))
    (should (memq 'shadow
                  (ensure-list (get-text-property 0 'face rendered))))
    (should (memq 'success
                  (ensure-list (get-text-property 0 'face rendered))))
    (should-not
     (memq 'success
           (ensure-list (get-text-property 7 'face rendered))))))

(ert-deftest appkit-ui-one-line-preview-reserves-graphical-visual-columns ()
  (let* ((image '(image :type png :data "bytes"))
         (visual (propertize "fallback" 'display image))
         (preview
          (appkit-ui-one-line-preview-create
           :text "hello"
           :visual visual
           :visual-columns 2))
         elide-width)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'display-images-p) (lambda (&rest _) t)))
      (let ((rendered
             (appkit-ui-render-one-line-preview
              preview 6
              :elide-function
              (lambda (text width _face)
                (setq elide-width width)
                (substring text 0 (min width (length text)))))))
        (should (= 3 elide-width))
        (should (eq image (get-text-property 0 'display rendered)))
        (should (equal "fallback hel"
                       (substring-no-properties rendered)))))))

(ert-deftest appkit-ui-one-line-preview-composes-label-chrome-and-image ()
  (let* ((image '(image :type png :data "bytes"))
         (visual (propertize "fallback" 'display image))
         (preview
          (appkit-ui-one-line-preview-create
           :text "hello"
           :label "Alice"
           :separator ":"
           :visual visual
           :visual-columns 2
           :label-face 'success)))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'display-images-p) (lambda (&rest _) t)))
      (let* ((rendered
              (appkit-ui-render-one-line-preview
               preview 24
               :face 'shadow))
             (image-position
              (text-property-any
               0 (length rendered) 'display image rendered)))
        (should (equal "Alice: fallback hello"
                       (substring-no-properties rendered)))
        (should (= 7 image-position))
        (should
         (eq 'success
             (car (ensure-list
                   (get-text-property 0 'face rendered)))))
        (should-not
         (memq 'success
               (ensure-list
                (get-text-property 5 'face rendered))))
        (should-not
         (memq 'success
               (ensure-list
                (get-text-property
                 (1- (length rendered)) 'face rendered))))))))

(ert-deftest appkit-ui-one-line-preview-bounds-terminal-fallback ()
  (let* ((visual
          (propertize "[image]" 'display '(image :type png :data "bytes")))
         (preview
          (appkit-ui-one-line-preview-create
           :text "caption"
           :visual visual
           :visual-columns 2)))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
      (let ((rendered (appkit-ui-render-one-line-preview preview 11)))
        (should (<= (string-width rendered) 11))
        (should (string-prefix-p "[image] " rendered))))))

(ert-deftest appkit-ui-one-line-preview-drops-oversized-visual-for-text ()
  (let* ((visual
          (propertize "[image]" 'display '(image :type png :data "bytes")))
         (preview
          (appkit-ui-one-line-preview-create
           :text "caption"
           :visual visual
           :visual-columns 9)))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'display-images-p) (lambda (&rest _) t)))
      (should
       (equal "cap…"
              (substring-no-properties
               (appkit-ui-render-one-line-preview preview 4)))))))

(ert-deftest appkit-ui-one-line-preview-requires-width-for-display-visual ()
  (let ((preview
         (appkit-ui-one-line-preview-create :visual (propertize "[image]" 'display '(image :type png)))))
    (should-error
     (appkit-ui-render-one-line-preview preview 20))))

(ert-deftest appkit-ui-nested-card-ignores-outer-indent-prefix ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'appkit-ui-vbar-string)
               (lambda (face) (propertize "|" 'face face))))
      (let* ((prefix (appkit-ui-make-prefix-state "AVATAR " "SPACE  "))
             (appkit-ui-card-indent-prefix-state prefix)
             (appkit-ui-card-indent-prefix "AVATAR "))
        (appkit-ui-insert-card
         (lambda (outer-prefix)
           (appkit-ui-insert-prefixed-lines outer-prefix "outer")
           (let ((nested-start (point)))
             (appkit-ui-insert-card
              (lambda (inner-prefix)
                (appkit-ui-insert-prefixed-lines inner-prefix "inner1\ninner2"))
              :border-face 'shadow)
             (appkit-ui-apply-line-prefix nested-start (point) outer-prefix)))
         :prefix prefix
         :border-face 'shadow)
        (goto-char (point-min))
        (should (equal (get-text-property (point) 'line-prefix) "AVATAR|"))
        (forward-line 1)
        (should (equal (get-text-property (point) 'line-prefix) "SPACE ||"))
        (forward-line 1)
        (should (equal (get-text-property (point) 'line-prefix) "SPACE ||"))))))

(provide 'appkit-ui-test)

;;; appkit-ui-test.el ends here
