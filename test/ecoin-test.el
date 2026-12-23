;;; ecoin-test.el --- Tests for the ecoin core -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercises the core through a stub backend, a test symbol with its own
;; `cl-defmethod's, so nothing here needs a server, the network or the
;; Copilot backend.  Run this file in its own Emacs process: the
;; "Copilot is not loaded" test fails if ecoin-copilot.el was loaded earlier.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ecoin)

(defvar ecoin-test--items nil "Items the stub backend replies with.")
(defvar ecoin-test--defer nil "Non-nil: the stub keeps its callbacks instead of calling them.")
(defvar ecoin-test--callbacks nil "Callbacks held back by the stub, oldest first.")
(defvar ecoin-test--shown nil "Items the stub was told were shown.")
(defvar ecoin-test--accepted nil "(ITEM TEXT PARTIAL) for each accept the stub was told about.")
(defvar ecoin-test--cancelled nil "Handles the stub was asked to cancel.")
(defvar ecoin-test--reason nil "Reason the reason stub gives with its empty answer.")
(defvar ecoin-test--stats-resets 0 "How often the stub's statistics were reset.")

(cl-defmethod ecoin-backend-request ((_backend (eql 'ecoin-test-stub)) _request callback)
  (if ecoin-test--defer
      (setq ecoin-test--callbacks (append ecoin-test--callbacks (list callback)))
    (funcall callback ecoin-test--items))
  'handle)

(cl-defmethod ecoin-backend-cancel ((_backend (eql 'ecoin-test-stub)) handle)
  (push handle ecoin-test--cancelled))

(cl-defmethod ecoin-backend-shown ((_backend (eql 'ecoin-test-stub)) item)
  (push item ecoin-test--shown))

(cl-defmethod ecoin-backend-accepted ((_backend (eql 'ecoin-test-stub)) item text partial)
  (push (list item text partial) ecoin-test--accepted))

(cl-defmethod ecoin-backend-status ((_backend (eql 'ecoin-test-stub)))
  "stub is fine")

(cl-defmethod ecoin-backend-stats-reset ((_backend (eql 'ecoin-test-stub)))
  (cl-incf ecoin-test--stats-resets))

(cl-defmethod ecoin-backend-request ((_backend (eql 'ecoin-test-reason)) _request callback)
  (funcall callback nil ecoin-test--reason)
  nil)

(cl-defmethod ecoin-backend-request ((_backend (eql 'ecoin-test-failing)) _request _callback)
  (error "boom"))

(defun ecoin-test--item (text &optional end)
  "A stub item inserting TEXT, replacing up to END."
  (ecoin-make-item :text text :end end :backend 'ecoin-test-stub))

(defmacro ecoin-test--with-buffer (content &rest body)
  "Run BODY in a buffer holding CONTENT, point at its end, with `ecoin-mode' on."
  (declare (indent 1))
  `(let ((ecoin-backend 'ecoin-test-stub)
         (ecoin-test--items nil) (ecoin-test--defer nil) (ecoin-test--callbacks nil)
         (ecoin-test--shown nil) (ecoin-test--accepted nil) (ecoin-test--cancelled nil))
     (with-temp-buffer
       (insert ,content)
       (ecoin-mode 1)
       (unwind-protect (progn ,@body)
         (ecoin-mode -1)))))

(defun ecoin-test--ghost ()
  "The ghost text on display, or nil."
  (and (ecoin--visible-p) (ecoin--overlay-ghost)))

(defmacro ecoin-test--with-messages (var &rest body)
  "Run BODY with `message' collecting its texts, newest first, into VAR."
  (declare (indent 1))
  `(let ((,var nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) ,var)))))
       ,@body)))

;; The post-command hook must not take the ghost's own invisible overlay for a
;; fold, so these run commands through the real hooks.
(defun ecoin-test--command (command)
  "Call COMMAND between the command hooks, as the command loop does."
  (let ((this-command command) (this-original-command command))
    (run-hooks 'pre-command-hook)
    (call-interactively command)
    (run-hooks 'post-command-hook)))

;;;; Showing

(ert-deftest ecoin-test-request-shows-the-item-as-ghost-text ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "bar")))
    (ecoin--request 'manual)
    (should (equal "bar" (ecoin-test--ghost)))
    (should (equal "foo" (buffer-string)))
    (should ecoin--overlay-active)))

(ert-deftest ecoin-test-no-items-clears-the-ghost ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "bar")))
    (ecoin--request 'manual)
    (setq ecoin-test--items nil)
    (ecoin--request 'manual)
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-empty-text-items-are-not-shown ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "")))
    (ecoin--request 'manual)
    (should-not (ecoin-test--ghost))
    (should-not ecoin-test--shown)))

(ert-deftest ecoin-test-synchronous-callback-is-handled ()
  "The callback runs inside the backend's request, before it returns."
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "bar")))
    (ecoin--request 'auto)
    (should (equal "bar" (ecoin-test--ghost)))
    (should (null ecoin--pending))))

(ert-deftest ecoin-test-deferred-callback-is-handled ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--defer t)
    (ecoin--request 'auto)
    (should-not (ecoin-test--ghost))
    (should ecoin--pending)
    (funcall (car ecoin-test--callbacks) (list (ecoin-test--item "bar")))
    (should (equal "bar" (ecoin-test--ghost)))
    (should (null ecoin--pending))))

(ert-deftest ecoin-test-shown-is-called-once-per-item-and-on-the-items-backend ()
  (ecoin-test--with-buffer "foo"
    (let ((item (ecoin-test--item "bar")))
      (setq ecoin-test--items (list item))
      (ecoin--request 'manual)
      (should (equal (list item) ecoin-test--shown)))))

(ert-deftest ecoin-test-an-item-without-a-backend-gets-the-requested-one ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-make-item :text "bar")))
    (ecoin--request 'manual)
    (should (eq 'ecoin-test-stub
                (ecoin-item-backend (overlay-get ecoin--overlay 'ecoin-item))))))

(ert-deftest ecoin-test-next-and-previous-cycle-and-report-each-show ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "one") (ecoin-test--item "two")))
    (ecoin--request 'manual)
    (ecoin-next)
    (should (equal "two" (ecoin-test--ghost)))
    (ecoin-next)
    (should (equal "one" (ecoin-test--ghost)))
    (ecoin-previous)
    (should (equal "two" (ecoin-test--ghost)))
    (should (= 4 (length ecoin-test--shown)))))

;;;; Stale replies

(ert-deftest ecoin-test-reply-after-point-moved-is-dropped ()
  (ecoin-test--with-buffer "foo bar"
    (setq ecoin-test--defer t)
    (ecoin--request 'auto)
    (goto-char (point-min))
    (funcall (car ecoin-test--callbacks) (list (ecoin-test--item "x")))
    (should-not (ecoin-test--ghost))
    (should-not ecoin-test--shown)))

(ert-deftest ecoin-test-reply-after-an-edit-is-dropped ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--defer t)
    (ecoin--request 'auto)
    (insert "d")
    (funcall (car ecoin-test--callbacks) (list (ecoin-test--item "x")))
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-reply-to-a-superseded-request-is-dropped ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--defer t)
    (ecoin--request 'auto)
    (ecoin--request 'auto)
    (funcall (car ecoin-test--callbacks) (list (ecoin-test--item "old")))
    (should-not (ecoin-test--ghost))
    (funcall (cadr ecoin-test--callbacks) (list (ecoin-test--item "new")))
    (should (equal "new" (ecoin-test--ghost)))))

(ert-deftest ecoin-test-a-new-request-cancels-the-one-in-flight ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--defer t)
    (ecoin--request 'auto)
    (ecoin--request 'auto)
    (should (equal '(handle) ecoin-test--cancelled))))

(ert-deftest ecoin-test-reply-for-a-killed-buffer-is-dropped ()
  (let ((ecoin-backend 'ecoin-test-stub) (ecoin-test--defer t)
        (ecoin-test--callbacks nil) (ecoin-test--shown nil)
        (buf (generate-new-buffer " *ecoin-test*")))
    (with-current-buffer buf
      (ecoin-mode 1)
      (ecoin--request 'auto))
    (kill-buffer buf)
    (funcall (car ecoin-test--callbacks) (list (ecoin-test--item "x")))
    (should-not ecoin-test--shown)))

(ert-deftest ecoin-test-reply-after-the-mode-was-turned-off-is-dropped ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--defer t)
    (ecoin--request 'auto)
    (ecoin-mode -1)
    (funcall (car ecoin-test--callbacks) (list (ecoin-test--item "x")))
    (should-not (ecoin-test--ghost))))

;;;; Accepting

(ert-deftest ecoin-test-accept-inserts-everything-and-reports-a-full-accept ()
  (ecoin-test--with-buffer "foo"
    (let ((item (ecoin-test--item " bar baz")))
      (setq ecoin-test--items (list item))
      (ecoin--request 'manual)
      (ecoin-accept)
      (should (equal "foo bar baz" (buffer-string)))
      (should (equal (list (list item " bar baz" nil)) ecoin-test--accepted))
      (should-not (ecoin-test--ghost)))))

(ert-deftest ecoin-test-accept-replaces-up-to-the-items-end ()
  (ecoin-test--with-buffer "ab XYZ"
    (goto-char 4)
    (setq ecoin-test--items (list (ecoin-test--item "hello" (point-max))))
    (ecoin--request 'manual)
    (ecoin-accept)
    (should (equal "ab hello" (buffer-string)))))

(ert-deftest ecoin-test-accept-word-stops-at-space-and-keeps-the-rest ()
  (ecoin-test--with-buffer ""
    (let ((item (ecoin-test--item "foo bar baz")))
      (setq ecoin-test--items (list item))
      (ecoin--request 'manual)
      (ecoin-accept-word)
      (should (equal "foo" (buffer-string)))
      (should (equal " bar baz" (ecoin-test--ghost)))
      (should (equal (list (list item "foo" t)) ecoin-test--accepted)))))

(ert-deftest ecoin-test-accept-word-single-punctuation-char ()
  (ecoin-test--with-buffer ""
    (setq ecoin-test--items (list (ecoin-test--item ".foo")))
    (ecoin--request 'manual)
    (ecoin-accept-word)
    (should (equal "." (buffer-string)))))

(ert-deftest ecoin-test-accept-word-includes-leading-newline-and-indent ()
  (ecoin-test--with-buffer ""
    (setq ecoin-test--items (list (ecoin-test--item "\n    return value")))
    (ecoin--request 'manual)
    (ecoin-accept-word)
    (should (equal "\n    return" (buffer-string)))))

(ert-deftest ecoin-test-accept-line-takes-one-line ()
  (ecoin-test--with-buffer ""
    (setq ecoin-test--items (list (ecoin-test--item "line one\nline two")))
    (ecoin--request 'manual)
    (ecoin-accept-line)
    (should (equal "line one" (buffer-string)))
    (should (equal (list t) (mapcar #'caddr ecoin-test--accepted)))))

(ert-deftest ecoin-test-accept-line-includes-leading-blank-line ()
  (ecoin-test--with-buffer ""
    (setq ecoin-test--items (list (ecoin-test--item "\nsecond line\nthird line")))
    (ecoin--request 'manual)
    (ecoin-accept-line)
    (should (equal "\nsecond line" (buffer-string)))))

(ert-deftest ecoin-test-partial-then-full-accept-reports-partial-then-full ()
  (ecoin-test--with-buffer "ab XYZ"
    (goto-char 4)
    (setq ecoin-test--items (list (ecoin-test--item "foo bar" (point-max))))
    (ecoin--request 'manual)
    (ecoin-accept-word)
    (should (equal "ab fooXYZ" (buffer-string)))
    (ecoin-accept)
    (should (equal "ab foo bar" (buffer-string)))
    (should (equal '(nil t) (mapcar #'caddr ecoin-test--accepted)))
    (should (equal '(" bar" "foo") (mapcar #'cadr ecoin-test--accepted)))
    ;; Following a partial accept is not a new show.
    (should (= 1 (length ecoin-test--shown)))))

(ert-deftest ecoin-test-accept-without-a-suggestion-is-a-user-error ()
  (ecoin-test--with-buffer "foo"
    (should-error (ecoin-accept) :type 'user-error)))

(ert-deftest ecoin-test-typing-the-next-ghost-char-shrinks-it-without-a-new-show ()
  (ecoin-test--with-buffer "fo"
    (setq ecoin-test--items (list (ecoin-test--item "obar")))
    (ecoin--request 'manual)
    (let ((this-command 'self-insert-command))
      (insert "o")
      (should (ecoin--typed-into-ghost)))
    (should (equal "bar" (ecoin-test--ghost)))
    (should (= 1 (length ecoin-test--shown)))))

;;;; Text the item replaces

(defun ecoin-test--hidden ()
  "The buffer text hidden by the ghost's invisible overlay, or nil."
  (when-let* ((ov (seq-find (lambda (o) (overlay-get o 'invisible))
                            (overlays-in (point-min) (point-max)))))
    (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))))

(ert-deftest ecoin-test-an-item-end-hides-the-replaced-text ()
  (ecoin-test--with-buffer "feat()"
    (goto-char 6)
    (setq ecoin-test--items (list (ecoin-test--item "doom)" (point-max))))
    (ecoin--request 'manual)
    (should (equal ")" (ecoin-test--hidden)))
    (should (equal "feat()" (buffer-string)))
    (should (eq t (ecoin-test--after-string-cursor)))
    ;; An after-string right before invisible text is never drawn.
    (should-not (overlay-get ecoin--overlay 'after-string))
    (should (equal "doom)" (substring-no-properties
                            (overlay-get ecoin--hidden-overlay 'before-string))))))

(ert-deftest ecoin-test-no-end-or-an-end-at-point-hides-nothing ()
  (ecoin-test--with-buffer "feat()"
    (goto-char 6)
    (setq ecoin-test--items (list (ecoin-test--item "x")))
    (ecoin--request 'manual)
    (should-not (ecoin-test--hidden))
    (setq ecoin-test--items (list (ecoin-test--item "x" 6)))
    (ecoin--request 'manual)
    (should-not (ecoin-test--hidden))))

(ert-deftest ecoin-test-an-end-before-line-end-keeps-the-cursor-property ()
  (ecoin-test--with-buffer "ab cd ef"
    (goto-char 4)
    (setq ecoin-test--items (list (ecoin-test--item "X" 6)))
    (ecoin--request 'manual)
    (should (equal "cd" (ecoin-test--hidden)))
    (should (eql 1 (ecoin-test--after-string-cursor)))))

(ert-deftest ecoin-test-accepting-deletes-the-hidden-text ()
  (ecoin-test--with-buffer "feat()"
    (goto-char 6)
    (setq ecoin-test--items (list (ecoin-test--item "doom)" (point-max))))
    (ecoin--request 'manual)
    (ecoin-accept)
    (should (equal "feat(doom)" (buffer-string)))
    (should-not (ecoin-test--hidden))))

(ert-deftest ecoin-test-dismissing-shows-the-replaced-text-again ()
  (ecoin-test--with-buffer "feat()"
    (goto-char 6)
    (setq ecoin-test--items (list (ecoin-test--item "doom)" (point-max))))
    (ecoin--request 'manual)
    (ecoin-dismiss)
    (should-not (ecoin-test--hidden))
    (should-not (cl-some (lambda (o) (overlay-get o 'invisible))
                         (overlays-in (point-min) (point-max))))
    (should (equal "feat()" (buffer-string)))))

(ert-deftest ecoin-test-a-partial-accept-keeps-the-text-hidden ()
  (ecoin-test--with-buffer "feat()"
    (goto-char 6)
    (setq ecoin-test--items (list (ecoin-test--item "doom): x" (point-max))))
    (ecoin--request 'manual)
    (ecoin-accept-word)
    (should (equal "feat(doom)" (buffer-string)))
    (should (equal ")" (ecoin-test--hidden)))
    (should (equal "): x" (ecoin-test--ghost)))
    (ecoin-accept)
    (should (equal "feat(doom): x" (buffer-string)))))

(ert-deftest ecoin-test-accept-word-repeats-while-text-is-hidden ()
  (ecoin-test--with-buffer "feat()"
    (goto-char 6)
    (setq ecoin-test--items (list (ecoin-test--item "a, b): x" (point-max))))
    (ecoin--request 'manual)
    (dolist (step '(("feat(a)" . ", b): x") ("feat(a,)" . " b): x")
                    ("feat(a, b)" . "): x") ("feat(a, b))" . ": x")
                    ("feat(a, b):)" . " x") ("feat(a, b): x" . nil)))
      (ecoin-test--command #'ecoin-accept-word)
      (should (equal (car step) (buffer-string)))
      (should (equal (cdr step) (ecoin-test--ghost)))
      (should (equal (and (cdr step) ")") (ecoin-test--hidden))))))

(ert-deftest ecoin-test-cycling-and-typing-keep-a-ghost-that-hides-text ()
  (ecoin-test--with-buffer "feat()"
    (goto-char 6)
    (setq ecoin-test--items (list (ecoin-test--item "one):" (point-max))
                                  (ecoin-test--item "two):" (point-max))))
    (ecoin--request 'manual)
    (ecoin-test--command #'ecoin-next)
    (should (equal "two):" (ecoin-test--ghost)))
    (let ((last-command-event ?t))
      (ecoin-test--command #'self-insert-command))
    (should (equal "feat(t)" (buffer-string)))
    (should (equal "wo):" (ecoin-test--ghost)))
    (should (equal ")" (ecoin-test--hidden)))))

(ert-deftest ecoin-test-folded-text-at-point-is-still-quiet ()
  (ecoin-test--with-buffer "foo bar"
    (goto-char 4)
    (should (ecoin--allowed-p))
    (let ((fold (make-overlay 4 8)))
      (overlay-put fold 'invisible t)
      (should-not (ecoin--allowed-p))
      (delete-overlay fold))
    (put-text-property 4 8 'invisible t)
    (should-not (ecoin--allowed-p))))

(ert-deftest ecoin-test-typing-the-ghost-keeps-the-text-hidden ()
  (ecoin-test--with-buffer "feat()"
    (goto-char 6)
    (setq ecoin-test--items (list (ecoin-test--item "do)" (point-max))))
    (ecoin--request 'manual)
    (let ((this-command 'self-insert-command))
      (insert "d")
      (should (ecoin--typed-into-ghost)))
    (should (equal "o)" (ecoin-test--ghost)))
    (should (equal ")" (ecoin-test--hidden)))
    (let ((this-command 'self-insert-command))
      (insert "o")
      (should (ecoin--typed-into-ghost)))
    (should (equal ")" (ecoin-test--hidden)))
    ;; Auto-pair overtyping moves over the hidden closer without inserting.
    (let ((this-command 'self-insert-command))
      (forward-char 1)
      (should (ecoin--typed-into-ghost)))
    (should-not (ecoin-test--ghost))
    (should (equal "feat(do)" (buffer-string)))))

;;;; Dispatch and lazy loading

(ert-deftest ecoin-test-status-dispatches-to-the-backend ()
  (ecoin-test--with-buffer "foo"
    (let (msg)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
        (ecoin-status))
      (should (equal "ecoin: stub is fine" msg)))))

(ert-deftest ecoin-test-defaults-are-harmless ()
  (should (null (ecoin-backend-capabilities 'ecoin-test-stub)))
  (should (ecoin-backend-available-p 'ecoin-test-stub))
  (should (null (ecoin-backend-restart 'ecoin-test-stub)))
  (should (null (ecoin-backend-shown 'ecoin-test-other nil)))
  (should (null (ecoin-backend-accepted 'ecoin-test-other nil "x" nil))))

(ert-deftest ecoin-test-request-to-an-unknown-backend-is-reported-not-signalled ()
  (let ((ecoin-backend 'ecoin-test-nonexistent) msg)
    (with-temp-buffer
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
        (ecoin--request 'manual)))
    (should (string-match-p "no backend" msg))))

(ert-deftest ecoin-test-copilot-is-not-loaded-by-a-stub-backend ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "bar")))
    (ecoin--request 'manual)
    (ecoin-accept)
    (should-not (featurep 'ecoin-copilot))
    (should-not (featurep 'jsonrpc))))

;;;; Frontend: evil, popups, exclusions

;; Neither evil nor corfu is installed in CI; these are only declared so the
;; tests can bind them.
(defvar evil-local-mode)
(defvar evil-insert-state-exit-hook)
(defvar corfu--frame)
(defvar company-candidates)
(defvar multiple-cursors-mode)
(defvar so-long-minor-mode)
(defvar isearch-mode)
(defvar yas-overlay-priority)

(defun ecoin-test--show (content ghost &optional pos)
  "In the current buffer insert CONTENT, go to POS (default end), show GHOST."
  (insert content)
  (goto-char (or pos (point-max)))
  (setq ecoin-test--items (list (ecoin-test--item ghost)))
  (ecoin--request 'manual))

(defun ecoin-test--ghost-string ()
  "The ghost string: the after-string, or the hidden overlay's before-string."
  (or (overlay-get ecoin--overlay 'after-string)
      (and ecoin--hidden-overlay (overlay-get ecoin--hidden-overlay 'before-string))))

(defun ecoin-test--after-string-cursor ()
  "The `cursor' property on char 0 of the ghost string."
  (get-text-property 0 'cursor (ecoin-test--ghost-string)))

(ert-deftest ecoin-test-insert-state-p-without-evil ()
  (with-temp-buffer
    (should (ecoin-insert-state-p))))

(ert-deftest ecoin-test-insert-state-p-follows-the-evil-state ()
  (with-temp-buffer
    (let ((evil-local-mode t) (insert nil) (emacs nil))
      (cl-letf (((symbol-function 'evil-insert-state-p) (lambda () insert))
                ((symbol-function 'evil-emacs-state-p) (lambda () emacs)))
        (should-not (ecoin-insert-state-p))
        (setq emacs t)
        (should (ecoin-insert-state-p))
        (setq emacs nil insert t)
        (should (ecoin-insert-state-p))))))

(ert-deftest ecoin-test-no-automatic-request-outside-insert-state ()
  (ecoin-test--with-buffer "foo"
    (let ((evil-local-mode t))
      (cl-letf (((symbol-function 'evil-insert-state-p) (lambda () nil))
                ((symbol-function 'evil-emacs-state-p) (lambda () nil)))
        (should-not (ecoin--allowed-p))))))

(ert-deftest ecoin-test-reply-after-leaving-insert-state-is-dropped ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--defer t)
    (ecoin--request 'auto)
    (let ((evil-local-mode t))
      (cl-letf (((symbol-function 'evil-insert-state-p) (lambda () nil))
                ((symbol-function 'evil-emacs-state-p) (lambda () nil)))
        (funcall (car ecoin-test--callbacks) (list (ecoin-test--item "x")))))
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-evil-insert-exit-hook-hides-the-ghost ()
  (let ((evil-insert-state-exit-hook nil))
    (ecoin-test--with-buffer ""
      (ecoin-test--show "foo" "bar")
      (should (ecoin-test--ghost))
      (should (memq #'ecoin--hide (buffer-local-value 'evil-insert-state-exit-hook
                                                      (current-buffer))))
      (run-hooks 'evil-insert-state-exit-hook)
      (should-not (ecoin-test--ghost)))))

(ert-deftest ecoin-test-overlay-has-the-keymap-window-and-priority ()
  (ecoin-test--with-buffer ""
    (let ((ecoin-overlay-priority 77))
      (ecoin-test--show "foo" "bar"))
    (should (eq ecoin-completion-map (get-pos-property (point) 'keymap)))
    (should (eq (selected-window) (overlay-get ecoin--overlay 'window)))
    (should (= 77 (overlay-get ecoin--overlay 'priority)))
    (should (= 101 (overlay-get ecoin--keymap-overlay 'priority)))
    (should (eq 'ecoin-accept (lookup-key ecoin-completion-map (kbd "TAB"))))
    (should-not (rassq ecoin-completion-map minor-mode-map-alist))))

(ert-deftest ecoin-test-keymap-overlay-is-zero-length-at-the-end-of-the-buffer ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar")
    (should (= 0 (- (overlay-end ecoin--keymap-overlay)
                    (overlay-start ecoin--keymap-overlay))))
    (ecoin-test--show "" "baz" 2)
    (should (= 1 (- (overlay-end ecoin--keymap-overlay)
                    (overlay-start ecoin--keymap-overlay))))))

(ert-deftest ecoin-test-clearing-removes-both-overlays ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar")
    (ecoin-dismiss)
    (should (null (overlays-in (point-min) (1+ (point-max)))))
    (should-not ecoin--overlay-active)))

(ert-deftest ecoin-test-cursor-property-is-t-at-eol-and-1-mid-line ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar")
    (should (eq t (ecoin-test--after-string-cursor)))
    (ecoin-test--show "" "baz" 2)
    (should (eql 1 (ecoin-test--after-string-cursor)))))

(ert-deftest ecoin-test-no-display-property-is-used ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar" 2)
    (should-not (overlay-get ecoin--overlay 'display))
    (should (= (overlay-start ecoin--overlay) (overlay-end ecoin--overlay)))
    (should (equal "foo" (buffer-string)))))

(ert-deftest ecoin-test-leading-newline-gets-a-space-for-the-cursor ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "def f():" "\n    return 1")
    (let ((str (ecoin-test--ghost-string)))
      (should (equal " \n    return 1" (substring-no-properties str)))
      (should (eq t (get-text-property 0 'cursor str))))
    (should (equal "\n    return 1" (ecoin-test--ghost)))))

(ert-deftest ecoin-test-pre-command-hides-the-ghost-for-motion ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar")
    (let ((this-command 'next-line) (this-original-command 'next-line))
      (ecoin--pre-command))
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-pre-command-keeps-the-ghost-for-typing-ecoin-and-prefix-commands ()
  (dolist (cmd '(self-insert-command ecoin-accept ecoin-next ecoin-complete
                 universal-argument digit-argument negative-argument
                 universal-argument-more))
    (ecoin-test--with-buffer ""
      (ecoin-test--show "foo" "bar")
      (let ((this-command cmd) (this-original-command cmd))
        (ecoin--pre-command))
      (should (ecoin-test--ghost)))))

(ert-deftest ecoin-test-prefix-command-keeps-the-ghost-in-post-command ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar")
    (let ((this-command 'universal-argument-more)
          (this-original-command 'universal-argument))
      (ecoin--post-command))
    (should (ecoin-test--ghost))
    (let ((this-command 'next-line) (this-original-command 'next-line))
      (ecoin--post-command))
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-typing-the-last-ghost-char-accepts-it ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "fo" "ob")
    (let ((item (overlay-get ecoin--overlay 'ecoin-item))
          (this-command 'self-insert-command))
      (insert "o")
      (should (ecoin--typed-into-ghost))
      (should (equal "b" (ecoin-test--ghost)))
      (insert "b")
      (should (ecoin--typed-into-ghost))
      (should-not (ecoin-test--ghost))
      (should (= 1 (length ecoin-test--accepted)))
      (should (equal '("b" nil) (cdar ecoin-test--accepted)))
      (should (eq 'ecoin-test-stub (ecoin-item-backend (caar ecoin-test--accepted))))
      (should (eq 'ecoin-test-stub (ecoin-item-backend item))))
    (should-not ecoin--timer)))

(ert-deftest ecoin-test-trigger-on-move-needs-the-capability ()
  (dolist (cap '(nil t))
    (cl-letf (((symbol-function 'ecoin-backend-capabilities)
               (lambda (_backend) (and cap '(:trigger-on-move t)))))
      (ecoin-test--with-buffer "foo bar"
        (ecoin--post-command)
        (goto-char 2)
        (ecoin--post-command)
        (should (eq (and cap t) (and ecoin--timer t)))
        (ecoin--cancel-timer)))))

(ert-deftest ecoin-test-full-accept-requests-the-next-ghost-with-the-capability ()
  (cl-letf (((symbol-function 'ecoin-backend-capabilities)
             (lambda (_backend) '(:trigger-on-move t))))
    ;; Accept command.
    (ecoin-test--with-buffer "foo"
      (setq ecoin-test--items (list (ecoin-test--item "bar")))
      (ecoin--request 'manual)
      (let ((before ecoin--request-counter))
        (setq ecoin-test--items (list (ecoin-test--item "baz")))
        (ecoin-accept)
        (should (= (1+ before) ecoin--request-counter))
        (should (equal "foobar" (buffer-string)))
        (should (equal "baz" (ecoin-test--ghost)))
        ;; The command loop's post-command hook keeps it.
        (let ((this-command 'ecoin-accept)) (ecoin--post-command))
        (should (equal "baz" (ecoin-test--ghost)))))
    ;; Typing the last character.
    (ecoin-test--with-buffer "foo"
      (setq ecoin-test--items (list (ecoin-test--item "b")))
      (ecoin--request 'manual)
      (let ((before ecoin--request-counter))
        (setq ecoin-test--items (list (ecoin-test--item "next")))
        (setq this-command 'self-insert-command)
        (insert "b")
        (ecoin--post-command)
        (should (= (1+ before) ecoin--request-counter))
        (should (equal "next" (ecoin-test--ghost))))))
  ;; Partial accepts do not ask.
  (cl-letf (((symbol-function 'ecoin-backend-capabilities)
             (lambda (_backend) '(:trigger-on-move t))))
    (ecoin-test--with-buffer "foo"
      (setq ecoin-test--items (list (ecoin-test--item "bar baz")))
      (ecoin--request 'manual)
      (let ((before ecoin--request-counter))
        (ecoin-accept-word)
        (should (= before ecoin--request-counter))))))

(ert-deftest ecoin-test-full-accept-sends-nothing-without-the-capability ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "bar")))
    (ecoin--request 'manual)
    (let ((before ecoin--request-counter))
      (ecoin-accept)
      (should (= before ecoin--request-counter))
      (should-not (ecoin-test--ghost)))))

(ert-deftest ecoin-test-an-edit-schedules-a-request-without-the-capability ()
  (ecoin-test--with-buffer "foo"
    (insert "d")
    (ecoin--post-command)
    (should ecoin--timer)
    (ecoin--cancel-timer)))

(ert-deftest ecoin-test-exclusion-regexps ()
  (dolist (file '("/p/.env" "/p/.env.local" "/home/u/.authinfo" "/home/u/.authinfo.gpg"
                  "/home/u/.netrc" "/p/a.gpg" "/p/a.age" "/p/cert.pem" "/p/server.key"
                  "/home/u/.ssh/config" "/home/u/id_rsa" "/home/u/id_ed25519.pub"
                  "/home/u/.aws/credentials" "/home/u/.gnupg/gpg.conf"
                  "/home/u/.password-store/a.txt" "/p/secrets.yml" "/p/secrets.yaml"
                  "/p/secrets.json" "/p/secrets.env"))
    (with-temp-buffer
      (setq buffer-file-name file)
      (should (ecoin--excluded-p))))
  (dolist (file '("/p/main.py" "/p/environment.el" "/p/env.el" "/p/keymap.el"
                  "/p/monkey.el" "/p/secrets.md" "/p/netrc.el" "/p/foo.agent"))
    (with-temp-buffer
      (setq buffer-file-name file)
      (should-not (ecoin--excluded-p))))
  (with-temp-buffer
    (should-not (ecoin--excluded-p))))

(ert-deftest ecoin-test-exclude-functions ()
  (with-temp-buffer
    (let ((ecoin-exclude-functions (list (lambda () t))))
      (should (ecoin--excluded-p)))
    (let ((ecoin-exclude-functions (list (lambda () (error "boom")))))
      (should (ecoin--excluded-p)))))

(ert-deftest ecoin-test-excluded-buffer-never-requests ()
  (ecoin-test--with-buffer "foo"
    (setq buffer-file-name "/p/.env")
    (unwind-protect
        (progn
          (should-not (ecoin--allowed-p))
          (setq ecoin-test--items (list (ecoin-test--item "bar")))
          (let (msg)
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
              (ecoin-complete))
            (should (string-match-p "excluded" msg)))
          (should-not (ecoin-test--ghost))
          (should-not ecoin-test--shown))
      (setq buffer-file-name nil))))

(ert-deftest ecoin-test-completion-in-region-gates-requests-and-hides-the-ghost ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar")
    (should (ecoin--allowed-p))
    (setq-local completion-in-region-mode t)
    (unwind-protect
        (progn
          (should-not (ecoin--allowed-p))
          (let ((this-command 'self-insert-command))
            (ecoin--post-command))
          (should-not (ecoin-test--ghost))
          (should-not ecoin--timer))
      (kill-local-variable 'completion-in-region-mode))))

(ert-deftest ecoin-test-corfu-frame-gates-only-while-visible ()
  (ecoin-test--with-buffer "foo"
    (let ((corfu--frame 'frame))
      (cl-letf (((symbol-function 'frame-live-p) (lambda (f) (eq f 'frame)))
                ((symbol-function 'frame-visible-p) (lambda (_f) nil)))
        (should (ecoin--allowed-p)))
      (cl-letf (((symbol-function 'frame-live-p) (lambda (f) (eq f 'frame)))
                ((symbol-function 'frame-visible-p) (lambda (_f) t)))
        (should-not (ecoin--allowed-p))))))

(ert-deftest ecoin-test-other-quiet-situations ()
  (ecoin-test--with-buffer "foo"
    (should (ecoin--allowed-p))
    (let ((executing-kbd-macro t)) (should-not (ecoin--allowed-p)))
    (let ((company-candidates '("a"))) (should-not (ecoin--allowed-p)))
    (let ((multiple-cursors-mode t)) (should-not (ecoin--allowed-p)))
    (let ((so-long-minor-mode t)) (should-not (ecoin--allowed-p)))
    (cl-letf (((symbol-function 'invisible-p) (lambda (_p) t)))
      (should-not (ecoin--allowed-p)))
    (cl-letf (((symbol-function 'evil-mc-has-cursors-p) (lambda () t)))
      (should-not (ecoin--allowed-p)))))

(ert-deftest ecoin-test-disable-predicates-still-work ()
  (ecoin-test--with-buffer "foo"
    (let ((ecoin-disable-predicates (list (lambda () t))))
      (should-not (ecoin--allowed-p)))))

(ert-deftest ecoin-test-accept-keeps-extra-indentation ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "if x:\n    " "    y")
    (ecoin-accept)
    (should (equal "if x:\n        y" (buffer-string)))))

(ert-deftest ecoin-test-accept-does-not-dedent-after-text ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "  bar")
    (ecoin-accept)
    (should (equal "foo  bar" (buffer-string)))))

(ert-deftest ecoin-test-displayed-ghost-equals-the-accepted-insertion ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "def f():\n    " "return x")
    (let ((shown (substring-no-properties (ecoin-test--ghost-string))))
      (ecoin-accept)
      (should (equal shown (cadar ecoin-test--accepted)))
      (should (equal "def f():\n    return x" (buffer-string))))))

(ert-deftest ecoin-test-log-keeps-buffer-text-out-unless-asked ()
  (cl-letf (((symbol-function 'ecoin-backend-accepted)
             (lambda (&rest _) (signal 'args-out-of-range '("secret buffer text" 1)))))
    (dolist (case '((nil . nil) (t . t)))
      (when (get-buffer "*ecoin-log*") (kill-buffer "*ecoin-log*"))
      (let ((ecoin-log-content (car case)))
        (ecoin--hook #'ecoin-backend-accepted 'ecoin-test-stub nil "x" nil))
      (with-current-buffer "*ecoin-log*"
        (should (eq (cdr case) (and (string-match-p "secret buffer text" (buffer-string)) t)))
        (should (string-match-p "args-out-of-range\\|Args out of range" (buffer-string)))))))

;;;; Fallback

(defvar ecoin-test--primary-up t "Whether the primary stub reports itself available.")
(defvar ecoin-test--requests nil "Backends that were sent a request, newest first.")
(defvar ecoin-test--closed nil "Backends told a buffer closed, newest first.")
(defvar ecoin-test--messages nil "Messages shown, newest first.")

(cl-defmethod ecoin-backend-request ((backend (eql 'ecoin-test-primary)) _r callback)
  (push backend ecoin-test--requests)
  (funcall callback (list (ecoin-make-item :text "from-primary")))
  nil)

(cl-defmethod ecoin-backend-request ((backend (eql 'ecoin-test-fallback)) _r callback)
  (push backend ecoin-test--requests)
  (funcall callback (list (ecoin-make-item :text "from-fallback")))
  nil)

(cl-defmethod ecoin-backend-available-p ((_b (eql 'ecoin-test-primary)))
  ecoin-test--primary-up)

(defvar ecoin-test--stuck nil "Non-nil: the primary reports itself unavailable even when it answers.")

(cl-defmethod ecoin-backend-unavailable-reason ((_b (eql 'ecoin-test-primary)))
  (and (or ecoin-test--stuck (not ecoin-test--primary-up)) "down"))

(cl-defmethod ecoin-backend-shown ((backend (eql 'ecoin-test-fallback)) _item)
  (push (cons 'shown backend) ecoin-test--closed))

(cl-defmethod ecoin-backend-accepted ((backend (eql 'ecoin-test-fallback)) _i _t _p)
  (push (cons 'accepted backend) ecoin-test--closed))

(cl-defmethod ecoin-backend-accepted ((backend (eql 'ecoin-test-primary)) _i _t _p)
  (push (cons 'accepted backend) ecoin-test--closed))

(cl-defmethod ecoin-backend-disable-buffer ((backend (eql 'ecoin-test-primary)))
  (push (cons 'closed backend) ecoin-test--closed))

(cl-defmethod ecoin-backend-disable-buffer ((backend (eql 'ecoin-test-fallback)))
  (push (cons 'closed backend) ecoin-test--closed))

(defmacro ecoin-test--with-fallback (content &rest body)
  "Run BODY in a buffer of CONTENT, primary and fallback stubs configured."
  (declare (indent 1))
  `(let ((ecoin-backend 'ecoin-test-primary)
         (ecoin-fallback-backend 'ecoin-test-fallback)
         (ecoin-test--primary-up t) (ecoin-test--requests nil)
         (ecoin-test--closed nil) (ecoin-test--messages nil)
         (ecoin--fallback-state nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args)
                  (when fmt (push (apply #'format fmt args) ecoin-test--messages)))))
       (with-temp-buffer
         (insert ,content)
         (ecoin-mode 1)
         (unwind-protect (progn ,@body)
           (ecoin-mode -1))))))

(ert-deftest ecoin-test-fallback-switches-with_one_message_each_way ()
  (ecoin-test--with-fallback "foo"
    (ecoin--request 'manual)
    (should (equal "from-primary" (ecoin-test--ghost)))
    (should-not ecoin-test--messages)
    (setq ecoin-test--primary-up nil)
    (ecoin--request 'manual)
    (ecoin--request 'manual)
    (should (equal "from-fallback" (ecoin-test--ghost)))
    (should (equal '("ecoin: ecoin-test-primary unavailable (down); using ecoin-test-fallback")
                   ecoin-test--messages))
    (should (equal " ecoin[ecoin-test-fallback]" (ecoin--lighter)))
    (setq ecoin-test--primary-up t)
    (ecoin--request 'manual)
    (ecoin--request 'manual)
    (should (equal "from-primary" (ecoin-test--ghost)))
    (should (equal "ecoin: ecoin-test-primary is back" (car ecoin-test--messages)))
    (should (= 2 (length ecoin-test--messages)))
    (should (equal " ecoin" (ecoin--lighter)))))

(ert-deftest ecoin-test-fallback-nil-or-equal-to-primary-never-falls-back ()
  (dolist (fallback '(nil ecoin-test-primary))
    (ecoin-test--with-fallback "foo"
      (let ((ecoin-fallback-backend fallback))
        (setq ecoin-test--primary-up nil)
        (ecoin--request 'manual)
        (should (equal "from-primary" (ecoin-test--ghost)))
        (should (equal '(ecoin-test-primary) ecoin-test--requests))
        (should-not ecoin-test--messages)))))

(ert-deftest ecoin-test-fallback-lighter-marks-copilot ()
  (let ((ecoin-backend 'ecoin-test-primary) (ecoin-fallback-backend 'copilot)
        (ecoin--fallback-state '(ecoin-test-primary . copilot)))
    (should (equal " ecoin[cp]" (ecoin--lighter)))))

(ert-deftest ecoin-test-fallback-skips-excluded-buffers ()
  (ecoin-test--with-fallback "foo"
    (setq ecoin-test--primary-up nil)
    (let ((ecoin-exclude-functions (list (lambda () t))))
      (ecoin--request 'manual)
      (ecoin-complete)
      (should-not ecoin-test--requests)
      (should-not (seq-filter (lambda (m) (string-match-p "unavailable" m))
                              ecoin-test--messages))
      (should-not (ecoin-test--ghost)))))

(ert-deftest ecoin-test-fallback-hooks-reach-the-items-own-backend ()
  (ecoin-test--with-fallback "foo"
    (setq ecoin-test--primary-up nil)
    (ecoin--request 'manual)
    (setq ecoin-test--primary-up t)
    (ecoin-accept)
    (should (equal '((accepted . ecoin-test-fallback) (shown . ecoin-test-fallback))
                   (seq-filter (lambda (e) (memq (car e) '(shown accepted)))
                               ecoin-test--closed)))))

(ert-deftest ecoin-test-disable-buffer-reaches-every-serving-backend ()
  (ecoin-test--with-fallback "foo"
    (ecoin--request 'manual)
    (setq ecoin-test--primary-up nil)
    (ecoin--request 'manual)
    (setq ecoin-test--primary-up t)
    (ecoin-mode -1)
    (let ((closed (mapcar #'cdr (seq-filter (lambda (e) (eq (car e) 'closed))
                                            ecoin-test--closed))))
      (should (= 2 (length closed)))
      (should (memq 'ecoin-test-primary closed))
      (should (memq 'ecoin-test-fallback closed)))))

(ert-deftest ecoin-test-status-reports-fallback-without-starting-it ()
  (ecoin-test--with-buffer "foo"
    (let ((ecoin-fallback-backend 'copilot) (ecoin--fallback-state nil) msg)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
        (ecoin-status))
      (should (equal "ecoin: stub is fine; fallback copilot: not started" msg))
      (should-not (featurep 'ecoin-copilot)))))

;;;; Statistics

(defun ecoin-test--events (&optional kind)
  "Recorded events, only of KIND if given; latency only if asked for."
  (seq-filter (lambda (e) (if kind (eq (car e) kind) (not (eq (car e) 'latency))))
              (ecoin--ring-items ecoin--stats)))

(defmacro ecoin-test--with-stats (content &rest body)
  "Like `ecoin-test--with-buffer', with empty statistics."
  (declare (indent 1))
  `(ecoin-test--with-buffer ,content
     (ecoin-stats-reset)
     ,@body))

(ert-deftest ecoin-test-stats-shown-then-dismissed ()
  (ecoin-test--with-stats ""
    (ecoin-test--show "foo " "bar")
    (should (equal '((shown ecoin-test-stub nil)) (ecoin-test--events)))
    (ecoin-dismiss)
    (should (equal '(shown dismissed) (mapcar #'car (ecoin-test--events))))
    ;; Hiding a ghost that is already gone counts nothing.
    (ecoin-dismiss)
    (should (= 2 (length (ecoin-test--events))))))

(ert-deftest ecoin-test-stats-each-accept-kind-counts-once-per-ghost ()
  (dolist (case '((ecoin-accept "bar baz" full)
                  (ecoin-accept-word "bar baz" word)
                  (ecoin-accept-line "bar\nbaz" line)))
    (ecoin-test--with-stats ""
      (ecoin-test--show "x " (nth 1 case))
      (funcall (car case))
      (should (equal (list (nth 2 case))
                     (mapcar #'caddr (ecoin-test--events 'accepted))))
      (should-not (ecoin-test--events 'dismissed))
      ;; A partial accept leaves a ghost: finishing it is no second accept,
      ;; and clearing it afterwards is no dismissal either.
      (when (ecoin--visible-p)
        (ecoin-accept)
        (should (= 1 (length (ecoin-test--events 'accepted)))))
      (ecoin-dismiss)
      (should-not (ecoin-test--events 'dismissed)))))

(ert-deftest ecoin-test-stats-word-that-takes-everything-is-full ()
  (ecoin-test--with-stats ""
    (ecoin-test--show "x " "bar")
    (ecoin-accept-word)
    (should (equal '(full) (mapcar #'caddr (ecoin-test--events 'accepted))))))

(ert-deftest ecoin-test-stats-typed-through-to-the-end-is-an-accept ()
  (ecoin-test--with-stats ""
    (ecoin-test--show "x " "ab")
    (let ((this-command 'self-insert-command))
      (insert "a")
      (should (ecoin--typed-into-ghost))
      (should-not (ecoin-test--events 'accepted))
      (insert "b")
      (should (ecoin--typed-into-ghost)))
    (should (equal '(typed) (mapcar #'caddr (ecoin-test--events 'accepted))))
    (should-not (ecoin-test--events 'dismissed))
    (should-not ecoin--stat-session)))

(ert-deftest ecoin-test-stats-typing-something-else-dismisses ()
  (ecoin-test--with-stats ""
    (ecoin-test--show "x " "ab")
    (let ((this-command 'self-insert-command))
      (insert "z")
      (ecoin--post-command))
    (should (equal '(shown dismissed) (mapcar #'car (ecoin-test--events))))))

(ert-deftest ecoin-test-stats-cycling-is-one-session ()
  (ecoin-test--with-stats ""
    (insert "x ")
    (setq ecoin-test--items (list (ecoin-test--item "a") (ecoin-test--item "b")))
    (ecoin--request 'manual)
    (ecoin-next)
    (should (= 1 (length (ecoin-test--events 'shown))))
    (should-not (ecoin-test--events 'dismissed))
    (ecoin-dismiss)
    (should (= 1 (length (ecoin-test--events 'dismissed))))))

(ert-deftest ecoin-test-stats-latency-runs-from-the-request-to-the-ghost ()
  (ecoin-test--with-stats "x "
    (let ((now 100.0))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now)))
        (setq ecoin-test--defer t
              ecoin-test--items (list (ecoin-test--item "foo")))
        (ecoin--request 'manual)
        (setq now 100.25)
        (funcall (car ecoin-test--callbacks) ecoin-test--items)))
    (should (= 1 (length (ecoin-test--events 'latency))))
    (should (= 1 (length (ecoin-test--events 'shown))))
    (should (< (abs (- 0.25 (caddr (car (ecoin-test--events 'latency))))) 1e-6))))

(ert-deftest ecoin-test-stats-no-latency-for-a-stale-or-empty-answer ()
  (ecoin-test--with-stats "x "
    (setq ecoin-test--items nil)
    (ecoin--request 'manual)
    (should-not (ecoin-test--events 'latency))
    (setq ecoin-test--defer t
          ecoin-test--items (list (ecoin-test--item "foo")))
    (ecoin--request 'manual)
    (insert "y")
    (funcall (car ecoin-test--callbacks) ecoin-test--items)
    (should-not (ecoin-test--events 'latency))
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-stats-ring-keeps-the-newest-500 ()
  (ecoin-stats-reset)
  (dotimes (i 700) (ecoin--stat 'latency 'b (float i)))
  (let ((events (ecoin--ring-items ecoin--stats)))
    (should (= 500 (length events)))
    (should (= 200.0 (caddr (car events))))
    (should (= 699.0 (caddr (car (last events))))))
  (ecoin-stats-reset))

(ert-deftest ecoin-test-stats-reset-clears-everything ()
  (ecoin-test--with-stats ""
    (ecoin-test--show "x " "bar")
    (ecoin-accept)
    (should (ecoin-test--events))
    (let (msg)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
        (ecoin-stats-reset))
      (should msg))
    (should-not (ecoin-test--events))
    (should (string-match-p "No ecoin events" (ecoin--stats-report)))))

(defun ecoin-test--seed-stats ()
  "A scripted history for stub: latencies 0.1..1.0 s and ten ghosts."
  (ecoin-stats-reset)
  (dotimes (i 10)
    (ecoin--stat 'latency 'ecoin-test-stub (* 0.1 (1+ i)))
    (ecoin--stat 'shown 'ecoin-test-stub))
  (dolist (kind '(full full word line))
    (ecoin--stat 'accepted 'ecoin-test-stub kind))
  (dotimes (_ 3) (ecoin--stat 'dismissed 'ecoin-test-stub)))

(ert-deftest ecoin-test-stats-report-has-the-expected-numbers ()
  (ecoin-test--seed-stats)
  (let ((report (ecoin--stats-report)))
    (should (string-match-p "^ecoin-test-stub$" report))
    (should (string-match-p "p50 500 ms, p95 1000 ms (10 ghosts" report))
    (should (string-match-p "shown +10$" report))
    (should (string-match-p "accepted +4 = 40% (full 2, partial 2: word 1, line 1)" report))
    (should (string-match-p "dismissed +3$" report)))
  (ecoin-stats-reset))

(ert-deftest ecoin-test-stats-command-fills-a-read-only-buffer ()
  (ecoin-test--seed-stats)
  (unwind-protect
      (cl-letf (((symbol-function 'display-buffer) #'ignore))
        (ecoin-stats)
        (with-current-buffer "*ecoin-stats*"
          (should buffer-read-only)
          (should (string-match-p "p50 500 ms" (buffer-string)))))
    (kill-buffer "*ecoin-stats*")
    (ecoin-stats-reset)))

(defvar ecoin-test--stats-fail nil "Non-nil: the stub's stats method signals.")

(cl-defmethod ecoin-backend-stats ((_backend (eql 'ecoin-test-stub)))
  (if ecoin-test--stats-fail
      (error "stats boom")
    '(("extra" . "42 things"))))

(ert-deftest ecoin-test-stats-backend-rows-are-appended ()
  (ecoin-test--seed-stats)
  (should (string-match-p "extra +42 things" (ecoin--stats-report)))
  (ecoin-stats-reset))

(ert-deftest ecoin-test-stats-errors-never-escape ()
  (ecoin-test--seed-stats)
  (let ((ecoin-test--stats-fail t))
    ;; A failing backend method costs its rows, not the report.
    (should (string-match-p "shown +10" (ecoin--stats-report))))
  (ecoin-stats-reset)
  ;; Recording into a broken ring is swallowed: it runs inside post-command.
  (let ((ecoin--stats nil))
    (should-not (ecoin--stat 'shown 'b))
    (let ((ecoin--stat-session (cons 'b nil)))
      (should-not (ecoin--stat-accepted 'full)))))

;;;; Requests: feedback and outcomes

(ert-deftest ecoin-test-complete-says-why-when-mode-is-off ()
  (ecoin-test--with-buffer "foo"
    (ecoin-mode -1)
    (setq ecoin-test--defer t)
    (ecoin-test--with-messages msgs
      (ecoin-complete)
      (should (equal '("ecoin: ecoin-mode is off in this buffer") msgs)))
    (should-not ecoin-test--callbacks)))

(ert-deftest ecoin-test-complete-says-why-when-read-only ()
  (ecoin-test--with-buffer "foo"
    (setq buffer-read-only t ecoin-test--defer t)
    (ecoin-test--with-messages msgs
      (ecoin-complete)
      (should (equal '("ecoin: this buffer is read-only") msgs)))
    (should-not ecoin-test--callbacks)))

(ert-deftest ecoin-test-complete-says-why-when-larger-than-max-chars ()
  (ecoin-test--with-buffer "foo"
    (let ((ecoin-max-chars 2))
      (ecoin-test--with-messages msgs
        (ecoin-complete)
        (should (equal 1 (length msgs)))
        (should (string-match-p "ecoin-max-chars" (car msgs)))))))

(ert-deftest ecoin-test-complete-reports-an-empty-answer ()
  (ecoin-test--with-buffer "foo"
    (ecoin-test--with-messages msgs
      (ecoin-complete)
      (should (equal '("ecoin: no suggestion") msgs)))))

(ert-deftest ecoin-test-complete-reports-the-backends-reason ()
  (ecoin-test--with-buffer "foo"
    (let ((ecoin-backend 'ecoin-test-reason) (ecoin-test--reason "server is down"))
      (ecoin-test--with-messages msgs
        (ecoin-complete)
        (should (equal '("ecoin: server is down") msgs))))))

(ert-deftest ecoin-test-complete-says-it-waits-for-a-deferred-answer ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--defer t)
    (ecoin-test--with-messages msgs
      (ecoin-complete)
      (should (equal '("ecoin: waiting for a suggestion...") msgs)))))

(ert-deftest ecoin-test-automatic-request-with-nothing-to-say-shows-no-message ()
  (ecoin-test--with-buffer "foo"
    (ecoin-test--with-messages msgs
      (ecoin--request 'auto)
      (let ((ecoin-backend 'ecoin-test-reason) (ecoin-test--reason "server is down"))
        (ecoin--request 'auto))
      (should-not msgs))))

(ert-deftest ecoin-test-backend-error-is-shown-once-for-automatic-requests ()
  (ecoin-test--with-buffer "foo"
    (let ((ecoin-backend 'ecoin-test-failing) (ecoin--last-error nil))
      (ecoin-test--with-messages msgs
        (ecoin--request 'auto)
        (ecoin--request 'auto)
        (should (equal '("ecoin: boom") msgs))
        (ecoin--request 'manual)
        (should (equal '("ecoin: boom" "ecoin: boom") msgs))))))

(ert-deftest ecoin-test-back-is-not-announced-while-the-reason-remains ()
  (let ((ecoin-test--stuck nil))
    (ecoin-test--with-fallback "foo"
      (setq ecoin-test--primary-up nil)
      (ecoin--request 'manual)
      (setq ecoin-test--primary-up t ecoin-test--stuck t)
      (ecoin--request 'manual)
      (should (equal "from-primary" (ecoin-test--ghost)))
      (should (= 1 (length ecoin-test--messages)))
      (setq ecoin-test--stuck nil)
      (ecoin--request 'manual)
      (should (equal "ecoin: ecoin-test-primary is back" (car ecoin-test--messages)))
      (should (= 2 (length ecoin-test--messages))))))

(ert-deftest ecoin-test-disable-predicate-that-is-not-a-function-is-ignored ()
  (ecoin-test--with-buffer "foo"
    (dolist (entry (list 'no-such-function '(no-such-function)))
      (let ((ecoin-disable-predicates (list entry)))
        (should (ecoin--allowed-p))))))

(ert-deftest ecoin-test-stats-reset-reaches-a-custom-backend ()
  (let ((ecoin-backend 'ecoin-test-stub) (ecoin-test--stats-resets 0))
    (ecoin-test--with-messages msgs
      (ecoin-stats-reset)
      (should (equal '("ecoin: statistics cleared") msgs)))
    (should (= 1 ecoin-test--stats-resets))))

;;;; Exclusion and text the core reads

(ert-deftest ecoin-test-indirect-buffer-of-an-excluded-file-is-excluded ()
  (with-temp-buffer
    (setq buffer-file-name "/p/.env")
    (let ((indirect (clone-indirect-buffer "ecoin-test-indirect" nil)))
      (unwind-protect
          (with-current-buffer indirect
            (setq buffer-file-name nil)
            (should (ecoin--excluded-p)))
        (kill-buffer indirect)))))

(ert-deftest ecoin-test-symlink-to-an-excluded-file-is-excluded ()
  (with-temp-buffer
    (setq buffer-file-name "/p/link.txt" buffer-file-truename "/p/.env")
    (should (ecoin--excluded-p))))

(ert-deftest ecoin-test-backups-of-excluded-files-are-excluded ()
  (dolist (file '("/p/secrets.yml~" "/p/server.pem.~2~"))
    (with-temp-buffer
      (setq buffer-file-name file)
      (should (ecoin--excluded-p))))
  (with-temp-buffer
    (setq buffer-file-name "/p/main.py~")
    (should-not (ecoin--excluded-p))))

(ert-deftest ecoin-test-base-only-exclude-function-excludes-the-indirect-buffer ()
  (with-temp-buffer
    (let ((ecoin-exclude-functions (list (lambda () (null (buffer-base-buffer)))))
          (indirect (clone-indirect-buffer "ecoin-test-indirect" nil)))
      (unwind-protect
          (with-current-buffer indirect (should (ecoin--excluded-p)))
        (kill-buffer indirect)))))

(ert-deftest ecoin-test-json-safe-keeps-the-length-and-json-accepts-it ()
  (skip-unless (and (fboundp 'json-serialize) (fboundp 'json-available-p) (json-available-p)))
  (dolist (raw (list (string #x3fff80) (string #xd800) (unibyte-string 104 233)))
    (let ((safe (ecoin--json-safe raw)))
      (should (= (length raw) (length safe)))
      (should (json-serialize (list :a safe))))))

(ert-deftest ecoin-test-json-safe-returns-text-with-emoji-and-cjk-as-is ()
  (let ((text "h\u00e9llo \u65e5\u672c \U0001F600"))
    (should (eq text (ecoin--json-safe text)))))

(ert-deftest ecoin-test-error-text-hides-buffer-text-unless-asked ()
  (should (equal "args-out-of-range" (ecoin--error-text '(args-out-of-range "secret" 1))))
  (let ((ecoin-log-content t))
    (should (string-match-p "secret" (ecoin--error-text '(args-out-of-range "secret" 1)))))
  (should (equal "boom" (ecoin--error-text '(user-error "boom")))))

;;;; Typing, motion and timers

(ert-deftest ecoin-test-timer-requests-a-ghost-after-typing ()
  (ecoin-test--with-buffer ""
    (setq ecoin-test--items (list (ecoin-test--item "bar")))
    (let ((last-command-event ?x))
      (ecoin-test--command #'self-insert-command))
    (should ecoin--timer)
    (apply (timer--function ecoin--timer) (timer--args ecoin--timer))
    (should (equal "bar" (ecoin-test--ghost)))))

(ert-deftest ecoin-test-timer-requests-nothing-for-an-excluded-or-other-buffer ()
  (ecoin-test--with-buffer ""
    (setq ecoin-test--items (list (ecoin-test--item "bar")))
    (let ((last-command-event ?x))
      (ecoin-test--command #'self-insert-command))
    (let ((origin (current-buffer))
          (fn (timer--function ecoin--timer))
          (args (timer--args ecoin--timer)))
      (setq buffer-file-name "/p/.env")
      (apply fn args)
      (should-not (ecoin-test--ghost))
      (setq buffer-file-name nil)
      (with-temp-buffer (apply fn args))
      (with-current-buffer origin (should-not (ecoin-test--ghost))))))

(ert-deftest ecoin-test-motion-command-hides-the-ghost ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar" 1)
    (ecoin-test--command #'forward-char)
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-window-selection-change-hides-the-ghost ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar")
    (run-hook-with-args 'window-selection-change-functions (selected-window))
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-turning-the-mode-off-cancels-the-timer-and-the-request ()
  (ecoin-test--with-buffer ""
    (insert "x")
    (ecoin--post-command)
    (let ((timer ecoin--timer))
      (should (memq timer timer-idle-list))
      (setq ecoin-test--defer t)
      (ecoin--request 'auto)
      (ecoin-mode -1)
      (should-not ecoin--timer)
      (should-not (memq timer timer-idle-list))
      (funcall (car ecoin-test--callbacks) (list (ecoin-test--item "x")))
      (should-not (ecoin-test--ghost)))))

(ert-deftest ecoin-test-moving-with-trigger-on-move-off-sets-no-timer ()
  (cl-letf (((symbol-function 'ecoin-backend-capabilities)
             (lambda (_backend) '(:trigger-on-move t))))
    (ecoin-test--with-buffer "foo bar"
      (let ((ecoin-trigger-on-move nil))
        (goto-char 2)
        (ecoin--post-command)
        (should-not ecoin--timer))
      (let ((ecoin-trigger-on-move t))
        (goto-char 3)
        (ecoin--post-command)
        (should ecoin--timer)
        (ecoin--cancel-timer)))))

(ert-deftest ecoin-test-full-accept-still-asks-without-move-triggers ()
  (cl-letf (((symbol-function 'ecoin-backend-capabilities)
             (lambda (_backend) '(:trigger-on-move t))))
    (let ((ecoin-trigger-on-move nil))
      (ecoin-test--with-buffer "foo"
        (setq ecoin-test--items (list (ecoin-test--item "bar")))
        (ecoin--request 'manual)
        (let ((before ecoin--request-counter))
          (ecoin-accept)
          (should (= (1+ before) ecoin--request-counter)))))))

(ert-deftest ecoin-test-macros-and-isearch-are-quiet ()
  (ecoin-test--with-buffer "foo"
    (should (ecoin--allowed-p))
    (let ((defining-kbd-macro t)) (should-not (ecoin--allowed-p)))
    (let ((isearch-mode t)) (should-not (ecoin--allowed-p)))))

(ert-deftest ecoin-test-completion-popups-and-company-clear-the-ghost ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar")
    (let ((completion-in-region-mode t))
      (run-hooks 'completion-in-region-mode-hook))
    (should-not (ecoin-test--ghost))
    (ecoin-test--show "" "bar")
    (run-hook-with-args 'company-completion-started-hook nil)
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-snippet-field-lowers-the-keymap-priority ()
  (ecoin-test--with-buffer ""
    (cl-letf (((symbol-function 'yas-active-snippets) (lambda () t)))
      (let ((yas-overlay-priority 100))
        (ecoin-test--show "foo" "bar")
        (should (= 99 (overlay-get ecoin--keymap-overlay 'priority)))))
    (ecoin-dismiss)
    (ecoin-test--show "" "bar")
    (should (= 101 (overlay-get ecoin--keymap-overlay 'priority)))))

(defun ecoin-test--insert-event ()
  "Insert the event that ran it, as `org-self-insert-command' does."
  (interactive)
  (insert last-command-event))

(ert-deftest ecoin-test-command-that-types-the-ghost-char-shrinks-it ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "bar")))
    (ecoin--request 'manual)
    (let ((last-command-event ?b))
      (ecoin-test--command #'ecoin-test--insert-event))
    (should (equal "ar" (ecoin-test--ghost)))))

(ert-deftest ecoin-test-command-that-types-another-char-clears-the-ghost ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "bar")))
    (ecoin--request 'manual)
    (let ((last-command-event ?z))
      (ecoin-test--command #'ecoin-test--insert-event))
    (should-not (ecoin-test--ghost))))

(ert-deftest ecoin-test-auto-paired-closer-is-not-typing-into-the-ghost ()
  (ecoin-test--with-buffer "foo"
    (electric-pair-local-mode 1)
    (unwind-protect
        (progn
          (setq ecoin-test--items (list (ecoin-test--item "(bar)")))
          (ecoin--request 'manual)
          (let ((last-command-event ?\())
            (ecoin-test--command #'self-insert-command))
          (should (equal "foo()" (buffer-string)))
          (should-not (ecoin-test--ghost))
          (should ecoin--timer)
          (ecoin--cancel-timer))
      (electric-pair-local-mode -1))))

(ert-deftest ecoin-test-typed-opener-shrinks-the-ghost-without-auto-pairing ()
  (ecoin-test--with-buffer "foo"
    (setq ecoin-test--items (list (ecoin-test--item "(bar)")))
    (ecoin--request 'manual)
    (let ((last-command-event ?\())
      (ecoin-test--command #'self-insert-command))
    (should (equal "bar)" (ecoin-test--ghost)))))

;;;; Alternatives after a partial accept or typing

(ert-deftest ecoin-test-partial-accept-drops-alternatives-that-disagree ()
  (ecoin-test--with-buffer "x = "
    (setq ecoin-test--items (list (ecoin-test--item "foo(a)") (ecoin-test--item "bar(b)")))
    (ecoin--request 'manual)
    (ecoin-accept-word)
    (should (equal "x = foo" (buffer-string)))
    (ecoin-test--command #'ecoin-next)
    (ecoin-accept)
    (should (equal "x = foo(a)" (buffer-string)))))

(ert-deftest ecoin-test-partial-accept-keeps-alternatives-that-agree ()
  (ecoin-test--with-buffer "x = "
    (setq ecoin-test--items (list (ecoin-test--item "foo(a)") (ecoin-test--item "foo(b)")))
    (ecoin--request 'manual)
    (ecoin-accept-word)
    (ecoin-test--command #'ecoin-next)
    (should (equal "(b)" (ecoin-test--ghost)))
    (ecoin-accept)
    (should (equal "x = foo(b)" (buffer-string)))))

(ert-deftest ecoin-test-partial-accept-with-one-item-has-no-alternative ()
  (ecoin-test--with-buffer "x = "
    (setq ecoin-test--items (list (ecoin-test--item "foo(a)")))
    (ecoin--request 'manual)
    (ecoin-accept-word)
    (ecoin-test--command #'ecoin-next)
    (ecoin-accept)
    (should (equal "x = foo(a)" (buffer-string)))))

(ert-deftest ecoin-test-typed-char-keeps-only-alternatives-that-agree ()
  (ecoin-test--with-buffer ""
    (setq ecoin-test--items (list (ecoin-test--item "ab") (ecoin-test--item "ac")))
    (ecoin--request 'manual)
    (let ((this-command 'self-insert-command) (last-command-event ?a))
      (insert "a")
      (should (ecoin--typed-into-ghost)))
    (ecoin-test--command #'ecoin-next)
    (should (equal "c" (ecoin-test--ghost)))
    (ecoin-accept)
    (should (equal "ac" (buffer-string)))))

(ert-deftest ecoin-test-alternatives-with-an-end-follow-a-partial-accept ()
  (ecoin-test--with-buffer "f()"
    (goto-char 3)
    (setq ecoin-test--items (list (ecoin-test--item "x):" (point-max))
                                  (ecoin-test--item "x);" (point-max))))
    (ecoin--request 'manual)
    (ecoin-accept-word)
    (ecoin-test--command #'ecoin-next)
    (ecoin-accept)
    (should (equal "f(x);" (buffer-string)))))

(ert-deftest ecoin-test-cycling-reports-the-position-or-no-alternative ()
  (ecoin-test--with-buffer "foo bar"
    (goto-char 1)
    (setq ecoin-test--items (list (ecoin-test--item "one") (ecoin-test--item "two")))
    (ecoin--request 'manual)
    (ecoin-test--with-messages msgs
      (ecoin-next)
      (should (string-match-p "2/2" (car msgs))))
    (setq ecoin-test--items (list (ecoin-test--item "one")))
    (ecoin--request 'manual)
    (ecoin-test--with-messages msgs
      (ecoin-next)
      (should (equal '("ecoin: no other suggestion") msgs)))))

(ert-deftest ecoin-test-meta-n-is-next-only-with-alternatives ()
  (ecoin-test--with-buffer "foo bar"
    (goto-char 1)
    (setq ecoin-test--items (list (ecoin-test--item "one")))
    (ecoin--request 'manual)
    (should-not (eq 'ecoin-next (key-binding (kbd "M-n"))))
    (setq ecoin-test--items (list (ecoin-test--item "one") (ecoin-test--item "two")))
    (ecoin--request 'manual)
    (should (eq 'ecoin-next (key-binding (kbd "M-n"))))))

;;;; Accepting and dropping the ghost

(ert-deftest ecoin-test-accept-away-from-the-ghost-is-a-user-error ()
  (ecoin-test--with-buffer ""
    (ecoin-test--show "foo" "bar")
    (goto-char 1)
    (should-error (ecoin-accept) :type 'user-error)
    (should (equal "foo" (buffer-string)))
    (should (equal "bar" (ecoin-test--ghost)))))

(ert-deftest ecoin-test-accept-in-a-read-only-buffer-signals-and-counts-nothing ()
  (ecoin-test--with-stats ""
    (ecoin-test--show "foo" "bar")
    (setq buffer-read-only t)
    (should-error (ecoin-accept) :type 'buffer-read-only)
    (should-not (ecoin-test--events 'accepted))
    (should (equal "foo" (buffer-string)))))

(ert-deftest ecoin-test-turn-on-enables-the-mode-in-a-read-only-buffer ()
  (with-temp-buffer
    (prog-mode)
    (insert "foo")
    (setq buffer-read-only t)
    (ecoin--turn-on)
    (should ecoin-mode)
    (should-not (ecoin--allowed-p))
    (read-only-mode -1)
    (should (ecoin--allowed-p))
    (ecoin-mode -1)))

(ert-deftest ecoin-test-late-reply-is-dropped-once-the-window-shows-another-buffer ()
  (save-window-excursion
    (ecoin-test--with-buffer "foo"
      (switch-to-buffer (current-buffer))
      (setq ecoin-test--defer t)
      (ecoin--request 'auto)
      (let ((other (get-buffer-create " *ecoin-other*")))
        (set-window-buffer (selected-window) other)
        (funcall (car ecoin-test--callbacks) (list (ecoin-test--item "bar")))
        (should-not (ecoin-test--ghost))
        (should-not ecoin-test--shown)
        (kill-buffer other)))))

(ert-deftest ecoin-test-quit-drops-a-request-that-waits ()
  (ecoin-test--with-messages msgs
    (ecoin-test--with-buffer "foo"
      (setq ecoin-test--defer t
            ecoin-test--items (list (ecoin-test--item "bar")))
      (ecoin-complete)
      (let ((this-command 'keyboard-quit) (this-original-command 'keyboard-quit))
        (run-hooks 'pre-command-hook))
      (funcall (car ecoin-test--callbacks) ecoin-test--items)
      (should-not (ecoin-test--ghost))
      ;; Other pre-command hooks, e.g. tooltip-hide, also message.
      (should (equal '("ecoin: waiting for a suggestion...")
                     (seq-filter (lambda (m) (string-prefix-p "ecoin: " m)) msgs))))))

;;;; Long ghosts, stats buffer and restart

(ert-deftest ecoin-test-long-ghost-shows-the-lines-that-fit ()
  (ecoin-test--with-buffer "x"
    (cl-letf (((symbol-function 'ecoin--rows-left) (lambda () 2)))
      (ecoin-test--show "" "a\nb\nc\nd\ne\nf"))
    (should (equal "a\nb (+4 lines)" (substring-no-properties (ecoin-test--ghost-string))))
    (should (equal "a\nb\nc\nd\ne\nf" (ecoin-test--ghost)))
    (ecoin-accept)
    (should (equal "xa\nb\nc\nd\ne\nf" (buffer-string)))))

(ert-deftest ecoin-test-long-ghost-shows-all-lines-when-the-row-is-unknown ()
  (ecoin-test--with-buffer "x"
    (cl-letf (((symbol-function 'ecoin--rows-left) (lambda () nil)))
      (ecoin-test--show "" "a\nb\nc\nd\ne\nf"))
    (should (equal "a\nb\nc\nd\ne\nf" (substring-no-properties (ecoin-test--ghost-string))))))

(ert-deftest ecoin-test-stats-buffer-refreshes-on-revert ()
  (ecoin-test--with-stats ""
    (ecoin-test--show "x " "bar")
    (unwind-protect
        (cl-letf (((symbol-function 'display-buffer) #'ignore))
          (ecoin-stats)
          (ecoin--stat 'shown 'ecoin-test-stub)
          (with-current-buffer "*ecoin-stats*"
            (revert-buffer t t)
            (should (string-match-p "shown +2$" (buffer-string)))))
      (kill-buffer "*ecoin-stats*"))))

(defvar ecoin-test--restarts nil "Backends sent a restart, newest first.")

(cl-defmethod ecoin-backend-restart ((backend (eql 'ecoin-test-primary)))
  (push backend ecoin-test--restarts))

(cl-defmethod ecoin-backend-restart ((backend (eql 'ecoin-test-fallback)))
  (push backend ecoin-test--restarts))

(ert-deftest ecoin-test-restart-reaches-the-primary-and-a-loaded-fallback ()
  (ecoin-test--with-fallback "foo"
    (let ((ecoin-test--restarts nil)
          (ecoin--fallback-state (cons 'ecoin-test-primary 'ecoin-test-fallback)))
      (ecoin-restart)
      (should (equal '(ecoin-test-fallback ecoin-test-primary) ecoin-test--restarts))
      (should-not ecoin--fallback-state))))

(ert-deftest ecoin-test-restart-skips-a-fallback-equal-to-the-primary ()
  (ecoin-test--with-fallback "foo"
    (let ((ecoin-test--restarts nil) (ecoin-fallback-backend 'ecoin-test-primary))
      (ecoin-restart)
      (should (equal '(ecoin-test-primary) ecoin-test--restarts)))))

(defvar hl-line-mode)

(ert-deftest ecoin-test-highlighted-line-continues-over-the-ghost ()
  (ecoin-test--with-buffer "x"
    (let ((hl-line-mode t))
      (ecoin-test--show "" "a\nb"))
    (let ((ghost (ecoin-test--ghost-string)))
      (should (equal '(ecoin-face hl-line) (get-text-property 1 'face ghost)))
      (should (eq 'ecoin-face (get-text-property 2 'face ghost))))))

(ert-deftest ecoin-test-log-drops-its-older-half-when-full ()
  (when (get-buffer "*ecoin-log*") (kill-buffer "*ecoin-log*"))
  (let ((ecoin--log-max-chars 400))
    (dotimes (i 100) (ecoin--log "line %d" i)))
  (with-current-buffer "*ecoin-log*"
    (should (<= (buffer-size) 400))
    (should (string-match-p "\\`\\[[0-9:]+\\] line [0-9]+\n" (buffer-string)))
    (should (string-suffix-p "line 99\n" (buffer-string)))))

(provide 'ecoin-test)
;;; ecoin-test.el ends here
