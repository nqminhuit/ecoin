;;; ecoin-copilot-test.el --- Tests for the ecoin Copilot backend -*- lexical-binding: t; -*-

;;; Commentary:

;; Covers the Copilot backend: helpers, status and failure handling, document
;; sync, requests and sign-in.  Nothing here starts `copilot-language-server' or
;; touches the network: the JSON-RPC calls are stubbed, and tests that need a
;; process run `cat' in its place.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ecoin-copilot)

;; `python-indent-offset' is not bound in a plain `-Q --batch' run (python.el
;; is never loaded), so `let'-binding it without this would create a lexical
;; binding under `lexical-binding: t' -- invisible to `ecoin-copilot--indent-width's
;; `boundp'/`symbol-value' lookup on the real dynamic variable of that name.
(defvar python-indent-offset)

;;;; ecoin-copilot--utf16-length

(ert-deftest ecoin-copilot-test-utf16-length-ascii ()
  (should (= 5 (ecoin-copilot--utf16-length "hello"))))

(ert-deftest ecoin-copilot-test-utf16-length-counts-astral-chars-twice ()
  ;; U+1F600 is outside the BMP, so UTF-16 needs a surrogate pair for it.
  (should (= 2 (ecoin-copilot--utf16-length "\U0001F600"))))

(ert-deftest ecoin-copilot-test-utf16-length-mixed ()
  (should (= 4 (ecoin-copilot--utf16-length "a\U0001F600b"))))

;;;; ecoin-copilot--lsp-position / ecoin-copilot--from-lsp-position

(ert-deftest ecoin-copilot-test-lsp-position-line-and-character ()
  (with-temp-buffer
    (insert "line one\nline two\nline three")
    (goto-char (point-min))
    (forward-line 1)
    (forward-char 5)
    (should (equal (list :line 1 :character 5) (ecoin-copilot--lsp-position)))))

(ert-deftest ecoin-copilot-test-lsp-position-round-trips-through-astral-char ()
  (with-temp-buffer
    (insert "a\U0001F600bc\nsecond line")
    (dolist (pos (list (point-min)
                        (+ (point-min) 1)   ; between "a" and the emoji
                        (+ (point-min) 2)   ; between the emoji and "b"
                        (+ (point-min) 3)   ; between "b" and "c"
                        (+ (point-min) 4)   ; end of the first line
                        (point-max)))
      (should (= pos (ecoin-copilot--from-lsp-position (ecoin-copilot--lsp-position pos)))))))

;;;; ecoin-copilot--language-id / ecoin-copilot-major-mode-alist

(ert-deftest ecoin-copilot-test-language-id-known-mapping ()
  (with-temp-buffer
    (setq major-mode 'emacs-lisp-mode)
    (should (equal "elisp" (ecoin-copilot--language-id)))))

(ert-deftest ecoin-copilot-test-language-id-strips-ts-suffix-then-maps ()
  (with-temp-buffer
    (setq major-mode 'tsx-ts-mode)
    (should (equal "typescriptreact" (ecoin-copilot--language-id)))))

(ert-deftest ecoin-copilot-test-language-id-maps-symbol-heavy-name ()
  (with-temp-buffer
    (setq major-mode 'c++-mode)
    (should (equal "cpp" (ecoin-copilot--language-id)))))

(ert-deftest ecoin-copilot-test-language-id-falls-back-to-mode-name ()
  ;; Not every mode needs a mapping: "python" is already a valid LSP
  ;; languageId, so `ecoin-copilot-major-mode-alist' has no entry for it.
  (with-temp-buffer
    (setq major-mode 'python-mode)
    (should (equal "python" (ecoin-copilot--language-id)))))

;;;; ecoin-copilot--indent-width

(ert-deftest ecoin-copilot-test-indent-width-prefers-language-var-over-standard-indent ()
  (let ((python-indent-offset 7)
        (standard-indent 4))
    (with-temp-buffer
      (should (= 7 (ecoin-copilot--indent-width))))))

(ert-deftest ecoin-copilot-test-indent-width-falls-back-to-standard-indent ()
  (let ((python-indent-offset nil)
        (standard-indent 9))
    (with-temp-buffer
      (should (= 9 (ecoin-copilot--indent-width))))))

(ert-deftest ecoin-copilot-test-indent-width-falls-back-to-tab-width ()
  ;; Forcing `standard-indent' non-integer simulates every var in the
  ;; priority list being absent, so the `or' must reach `tab-width'.
  (let ((python-indent-offset nil)
        (standard-indent nil)
        (tab-width 5))
    (with-temp-buffer
      (should (= 5 (ecoin-copilot--indent-width))))))

;;;; Status notifications
;;
;; Payloads below are copied verbatim from a real copilot-language-server
;; 1.544.0, signed in and signed out.  It sends BOTH shapes for one condition,
;; which is why the handler has to suppress the duplicate.

(defmacro ecoin-copilot-test--with-status (&rest body)
  "Run BODY with the status variables reset, returning the messages it emitted."
  (declare (indent 0))
  `(let ((ecoin-copilot--status nil)
         (ecoin-copilot--status-message nil)
         (ecoin-copilot--status-v2 nil)
         (captured '()))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (push (apply #'format fmt args) captured))))
       ,@body)
     (nreverse captured)))

(defconst ecoin-copilot-test--v2-normal
  '(:statuses [(:category "cls" :kind "Normal" :inactive :json-false)
               (:category "completion" :busy :json-false)]))

(defconst ecoin-copilot-test--v2-auth-error
  '(:statuses [(:category "auth" :kind "Error"
                :message "You are not signed into GitHub."
                :askToReSignin :json-false
                :result (:status "NotSignedIn"))]))

(defconst ecoin-copilot-test--flat-error
  '(:busy :json-false :kind "Error"
    :message "You are not signed into GitHub."))

(ert-deftest ecoin-copilot-test-status-v2-error-is-reported-with-a-login-hint ()
  (let ((msgs (ecoin-copilot-test--with-status
                (ecoin-copilot--handle-notification nil 'didChangeStatus/v2
                                            ecoin-copilot-test--v2-auth-error))))
    (should (= 1 (length msgs)))
    (should (string-match-p "not signed into GitHub" (car msgs)))
    (should (string-match-p "ecoin-login" (car msgs)))))

(ert-deftest ecoin-copilot-test-status-is-reported-once-across-both-shapes ()
  "The server sends v2 and the flat form for one condition; report once."
  (let ((msgs (ecoin-copilot-test--with-status
                (ecoin-copilot--handle-notification nil 'didChangeStatus/v2
                                            ecoin-copilot-test--v2-normal)
                (ecoin-copilot--handle-notification nil 'didChangeStatus
                                            ecoin-copilot-test--flat-error)
                (ecoin-copilot--handle-notification nil 'didChangeStatus/v2
                                            ecoin-copilot-test--v2-auth-error))))
    (should (= 1 (length msgs)))
    (should (string-match-p "ecoin-login" (car msgs)))))

(ert-deftest ecoin-copilot-test-status-flat-form-still-works-without-v2 ()
  "A server that never sends v2 must still surface its errors."
  (let ((msgs (ecoin-copilot-test--with-status
                (ecoin-copilot--handle-notification nil 'didChangeStatus
                                            ecoin-copilot-test--flat-error))))
    (should (= 1 (length msgs)))
    (should (string-match-p "not signed into GitHub" (car msgs)))))

(ert-deftest ecoin-copilot-test-status-normal-is-silent-and-clears-the-error ()
  (let ((msgs (ecoin-copilot-test--with-status
                (ecoin-copilot--handle-notification nil 'didChangeStatus
                                            ecoin-copilot-test--flat-error)
                (ecoin-copilot--handle-notification nil 'didChangeStatus
                                            '(:kind "Normal" :busy :json-false))
                ;; the same error again, now that it has cleared, reports again
                (ecoin-copilot--handle-notification nil 'didChangeStatus
                                            ecoin-copilot-test--flat-error))))
    (should (= 2 (length msgs)))))

(ert-deftest ecoin-copilot-test-status-v2-records-the-auth-result ()
  (ignore
   (ecoin-copilot-test--with-status
     (ecoin-copilot--handle-notification nil 'didChangeStatus/v2 ecoin-copilot-test--v2-auth-error)
     (should (equal "NotSignedIn"
                    (plist-get (plist-get ecoin-copilot--status :result) :status))))))

(ert-deftest ecoin-copilot-test-status-v2-without-an-auth-entry-is-ignored ()
  (let ((msgs (ecoin-copilot-test--with-status
                (ecoin-copilot--handle-notification nil 'didChangeStatus/v2
                                            ecoin-copilot-test--v2-normal))))
    (should (null msgs))))

;;;; ecoin-copilot--conn readiness and connect backoff

(ert-deftest ecoin-copilot-test-conn-withholds-connection-until-ready ()
  "`ecoin-copilot--conn' reports nothing until `initialize' has been answered.
Callers on the typing path must stay quiet rather than send `didOpen'
into a server that has not finished its handshake."
  (let ((ecoin-copilot--connection 'fake)
        (ecoin-copilot--ready nil)
        (ecoin-copilot--last-connect-attempt nil))
    (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_) t))
              ((symbol-function 'ecoin-copilot--connect)
               (lambda () (error "must not reconnect while the process is live"))))
      (should-not (ecoin-copilot--conn))
      (setq ecoin-copilot--ready t)
      (should (eq 'fake (ecoin-copilot--conn))))))

(ert-deftest ecoin-copilot-test-conn-backs-off-after-a-failed-connect ()
  "A server that never comes up is not respawned on every idle tick.
Without the backoff this spawned one node process per keystroke, since
`ecoin-copilot--conn' no longer blocks on the handshake."
  (let ((ecoin-copilot--connection nil)
        (ecoin-copilot--ready nil)
        (ecoin-copilot--last-connect-attempt nil)
        (calls 0))
    (cl-letf (((symbol-function 'ecoin-copilot--connect)
               (lambda () (setq calls (1+ calls)) nil)))
      (dotimes (_ 5) (ecoin-copilot--conn))
      (should (= 1 calls))
      ;; ...but it does try again once the backoff has elapsed.
      (setq ecoin-copilot--last-connect-attempt
            (- (float-time) (1+ ecoin-copilot--connect-backoff)))
      (ecoin-copilot--conn)
      (should (= 2 calls)))))

;;;; ecoin-copilot--purge-stale-cache

;; The guard matters more than the deletion: this runs against a path in the
;; user's config directory, so it must never remove anything real.

(defmacro ecoin-copilot-test--with-fake-cache (&rest body)
  "Run BODY with `ecoin-copilot-purge-path-before-connect' inside a temp directory."
  (declare (indent 0))
  `(let* ((tmp (make-temp-file "ecoin-purge" t))
          (ecoin-copilot-purge-path-before-connect (expand-file-name "github" tmp)))
     (unwind-protect (progn ,@body)
       (delete-directory tmp t))))

(ert-deftest ecoin-copilot-test-purge-removes-empty-directory ()
  (ecoin-copilot-test--with-fake-cache
    (make-directory ecoin-copilot-purge-path-before-connect t)
    (ecoin-copilot--purge-stale-cache)
    (should-not (file-exists-p ecoin-copilot-purge-path-before-connect))))

(ert-deftest ecoin-copilot-test-purge-removes-nested-but-fileless-directories ()
  ;; What the server actually leaves behind: owner/repo/agents, all empty.
  (ecoin-copilot-test--with-fake-cache
    (make-directory (expand-file-name "owner/repo/agents"
                                      ecoin-copilot-purge-path-before-connect)
                    t)
    (ecoin-copilot--purge-stale-cache)
    (should-not (file-exists-p ecoin-copilot-purge-path-before-connect))))

(ert-deftest ecoin-copilot-test-purge-removes-a-plain-file ()
  ;; A file at that path wedges the server just as a directory does.
  (ecoin-copilot-test--with-fake-cache
    (with-temp-file ecoin-copilot-purge-path-before-connect (insert ""))
    (ecoin-copilot--purge-stale-cache)
    (should-not (file-exists-p ecoin-copilot-purge-path-before-connect))))

(ert-deftest ecoin-copilot-test-purge-keeps-a-directory-holding-real-data ()
  (ecoin-copilot-test--with-fake-cache
    (let ((deep (expand-file-name "owner/repo" ecoin-copilot-purge-path-before-connect)))
      (make-directory deep t)
      (with-temp-file (expand-file-name "index.json" deep) (insert "{}"))
      (ecoin-copilot--purge-stale-cache)
      (should (file-exists-p ecoin-copilot-purge-path-before-connect))
      (should (file-exists-p (expand-file-name "index.json" deep))))))

(ert-deftest ecoin-copilot-test-purge-unlinks-a-symlink-without-touching-its-target ()
  (ecoin-copilot-test--with-fake-cache
    (let ((target (expand-file-name
                   "real-data"
                   (file-name-directory ecoin-copilot-purge-path-before-connect))))
      (make-directory target t)
      (with-temp-file (expand-file-name "keep.json" target) (insert "{}"))
      (make-symbolic-link target ecoin-copilot-purge-path-before-connect)
      (ecoin-copilot--purge-stale-cache)
      (should-not (file-exists-p ecoin-copilot-purge-path-before-connect))
      (should (file-exists-p (expand-file-name "keep.json" target))))))

(ert-deftest ecoin-copilot-test-purge-is-a-noop-when-the-path-is-absent ()
  (ecoin-copilot-test--with-fake-cache
    (ecoin-copilot--purge-stale-cache)
    (should-not (file-exists-p ecoin-copilot-purge-path-before-connect))))

(ert-deftest ecoin-copilot-test-purge-respects-the-nil-opt-out ()
  (ecoin-copilot-test--with-fake-cache
    (make-directory ecoin-copilot-purge-path-before-connect t)
    (let ((kept ecoin-copilot-purge-path-before-connect)
          (ecoin-copilot-purge-path-before-connect nil))
      (ecoin-copilot--purge-stale-cache)
      (should (file-exists-p kept)))))

;;;; Fake server

(defvar ecoin-copilot-test--sent nil
  "Messages sent, oldest first, as (KIND METHOD PARAMS . KEYS).")
(defvar ecoin-copilot-test--reply nil "Value the fake `jsonrpc-async-request' returns.")

(defconst ecoin-copilot-test--file "/nonexistent-ecoin/a file.txt")
(defconst ecoin-copilot-test--uri "file:///nonexistent-ecoin/a%20file.txt")

(defmacro ecoin-copilot-test--with-state (&rest body)
  "Run BODY with fresh server state and the JSON-RPC sends recorded."
  (declare (indent 0))
  `(let ((ecoin-copilot--connection nil)
         (ecoin-copilot--ready nil)
         (ecoin-copilot--last-connect-attempt nil)
         (ecoin-copilot--failure nil)
         (ecoin-copilot--status nil)
         (ecoin-copilot--status-message nil)
         (ecoin-copilot--status-v2 nil)
         (ecoin-copilot--workspace-folders nil)
         (ecoin-copilot--incremental t)
         (ecoin-copilot-purge-path-before-connect nil)
         (ecoin-copilot-test--sent nil)
         (ecoin-copilot-test--reply nil)
         (inhibit-message t))
     (cl-letf (((symbol-function 'jsonrpc-notify)
                (lambda (_conn method params)
                  (ecoin-copilot-test--record (list 'notify method params))))
               ((symbol-function 'jsonrpc-async-request)
                (lambda (_conn method params &rest keys)
                  (ecoin-copilot-test--record (cons 'request (cons method (cons params keys))))
                  ecoin-copilot-test--reply))
               ((symbol-function 'project-current) #'ignore))
       ,@body)))

(defmacro ecoin-copilot-test--with-server (&rest body)
  "Run BODY in a file-visiting buffer with a fake ready connection."
  (declare (indent 0))
  `(ecoin-copilot-test--with-state
     (setq ecoin-copilot--connection 'conn
           ecoin-copilot--ready t)
     (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_) t)))
       (with-temp-buffer
         (setq buffer-file-name ecoin-copilot-test--file)
         (unwind-protect (progn ,@body)
           ;; Killing a modified file buffer would prompt.
           (set-buffer-modified-p nil))))))

(defmacro ecoin-copilot-test--with-cat (&rest body)
  "Run BODY with real connections whose server process is `cat'."
  (declare (indent 0))
  `(ecoin-copilot-test--with-state
     (let ((ecoin-copilot-server-command '("cat"))
           (make (symbol-function 'make-process)))
       (cl-letf (((symbol-function 'make-process)
                  (lambda (&rest args)
                    (apply make (plist-put args :command '("cat"))))))
         (unwind-protect (progn ,@body)
           (when ecoin-copilot--connection
             (jsonrpc-shutdown ecoin-copilot--connection)))))))

(defun ecoin-copilot-test--record (entry)
  (setq ecoin-copilot-test--sent (append ecoin-copilot-test--sent (list entry))))

(defun ecoin-copilot-test--request (&optional trigger)
  "Request a completion at point; return (HANDLE . CALLBACK-ARGUMENTS)."
  (let* (got
         (handle (ecoin-backend-request
                  'copilot
                  (ecoin--make-request :buffer (current-buffer) :point (point)
                                       :tick (buffer-chars-modified-tick)
                                       :trigger (or trigger 'auto))
                  (lambda (&rest args) (setq got args)))))
    (cons handle got)))

(defun ecoin-copilot-test--all (method)
  "The recorded messages for METHOD, oldest first."
  (seq-filter (lambda (e) (eq (nth 1 e) method)) ecoin-copilot-test--sent))

(defun ecoin-copilot-test--params (method)
  "Parameters of the last message for METHOD."
  (nth 2 (car (last (ecoin-copilot-test--all method)))))

(defun ecoin-copilot-test--key (method key)
  "The handler KEY given with the last request for METHOD."
  (plist-get (nthcdr 3 (car (last (ecoin-copilot-test--all method)))) key))

(defun ecoin-copilot-test--sync-methods ()
  "The document sync methods sent so far, in order."
  (seq-filter (lambda (m) (memq m '(:textDocument/didOpen :textDocument/didChange
                                    :textDocument/didClose)))
              (mapcar #'cadr ecoin-copilot-test--sent)))

(defun ecoin-copilot-test--uri-of (method)
  (plist-get (plist-get (ecoin-copilot-test--params method) :textDocument) :uri))

;;;; Document sync

(ert-deftest ecoin-copilot-test-request-sync-sequence ()
  (ecoin-copilot-test--with-server
    (insert "one")
    (ecoin-copilot-test--request 'auto)
    (let ((doc (plist-get (ecoin-copilot-test--params :textDocument/didOpen) :textDocument)))
      (should (equal ecoin-copilot-test--uri (plist-get doc :uri)))
      (should (= 0 (plist-get doc :version)))
      (should (equal "one" (plist-get doc :text))))
    (should (< (seq-position (mapcar #'cadr ecoin-copilot-test--sent) :textDocument/didOpen)
               (seq-position (mapcar #'cadr ecoin-copilot-test--sent)
                             :textDocument/inlineCompletion)))
    (should (= 2 (plist-get (plist-get (ecoin-copilot-test--params
                                        :textDocument/inlineCompletion)
                                       :context)
                            :triggerKind)))
    (ecoin-copilot-test--request 'manual)
    (should (= 1 (plist-get (plist-get (ecoin-copilot-test--params
                                        :textDocument/inlineCompletion)
                                       :context)
                            :triggerKind)))
    (should (equal '(:textDocument/didOpen) (ecoin-copilot-test--sync-methods)))
    (insert " two")
    (ecoin-copilot-test--request)
    (should (equal '(:textDocument/didOpen :textDocument/didChange)
                   (ecoin-copilot-test--sync-methods)))
    (should (= 1 (plist-get (plist-get (ecoin-copilot-test--params :textDocument/didChange)
                                       :textDocument)
                            :version)))
    ;; Changed and changed back: nothing to tell the server.
    (insert "x")
    (delete-char -1)
    (ecoin-copilot-test--request)
    (should (= 1 (length (ecoin-copilot-test--all :textDocument/didChange))))))

(ert-deftest ecoin-copilot-test-request-before-ready-sends-nothing-and-says-why ()
  (ecoin-copilot-test--with-server
    (setq ecoin-copilot--ready nil)
    (insert "one")
    (let ((got (cdr (ecoin-copilot-test--request))))
      (should-not ecoin-copilot-test--sent)
      (should (= 2 (length got)))
      (should-not (car got))
      (should (string-match-p "still connecting" (cadr got))))))

(defun ecoin-copilot-test--offset (string position)
  "Index in STRING of the LSP POSITION, counted in UTF-16 units."
  (let ((i 0)
        (units (plist-get position :character)))
    (dotimes (_ (plist-get position :line))
      (setq i (1+ (string-search "\n" string i))))
    (while (> units 0)
      (cl-decf units (if (> (aref string i) #xffff) 2 1))
      (cl-incf i))
    (should (= 0 units))
    i))

(defun ecoin-copilot-test--apply (string change)
  "STRING after the ranged content CHANGE."
  (let ((range (plist-get change :range)))
    (should range)
    (concat (substring string 0 (ecoin-copilot-test--offset string (plist-get range :start)))
            (plist-get change :text)
            (substring string (ecoin-copilot-test--offset string (plist-get range :end))))))

(defvar ecoin-copilot-test--incremental t
  "Whether the server of `ecoin-copilot-test--change' takes ranges.")

(defun ecoin-copilot-test--change (old new)
  "Open a buffer holding OLD, turn it into NEW and return the change sent."
  (ecoin-copilot-test--with-server
    (setq ecoin-copilot--incremental ecoin-copilot-test--incremental)
    (insert old)
    (ecoin-copilot-test--request)
    (erase-buffer)
    (insert new)
    (ecoin-copilot-test--request)
    (let ((changes (plist-get (ecoin-copilot-test--params :textDocument/didChange)
                              :contentChanges)))
      (should (= 1 (length changes)))
      (aref changes 0))))

(ert-deftest ecoin-copilot-test-incremental-change-covers-only-the-edit ()
  (should (equal '(:range (:start (:line 0 :character 5) :end (:line 0 :character 5))
                   :text "X")
                 (ecoin-copilot-test--change "hello world" "helloX world"))))

(ert-deftest ecoin-copilot-test-incremental-change-reproduces-the-new-text ()
  (dolist (case '(("hello world" "hello brave world")
                  ("hello brave world" "hello world")
                  ("aa\nbb\ncc\ndd" "aa\nbX\nY\nZc\ndd")
                  ("body\n" "new body\n")
                  ("body\nlast" "body\nlast and more\n")
                  ("a\U0001F600b" "a\U0001F600Xb")
                  ("x\n\U0001F600\U0001F600 end" "x\n\U0001F600 end")
                  ("aaa" "aaaa")
                  ("aaaa" "aa")
                  ("" "text")
                  ("text" "")))
    (pcase-let ((`(,old ,new) case))
      (should (equal (list old new)
                     (list old (ecoin-copilot-test--apply
                                old (ecoin-copilot-test--change old new))))))))

(ert-deftest ecoin-copilot-test-incremental-change-counts-a-raw-byte-as-one-unit ()
  (let* ((byte (string (unibyte-char-to-multibyte 200)))
         (change (ecoin-copilot-test--change (concat byte "ab") (concat byte "aXb"))))
    (should (equal '(:line 0 :character 2)
                   (plist-get (plist-get change :range) :start)))
    (should (equal "X" (plist-get change :text)))))

(ert-deftest ecoin-copilot-test-change-with-a-carriage-return-sends-the-full-text ()
  (should (equal '(:text "a\r\nbX") (ecoin-copilot-test--change "a\r\nb" "a\r\nbX")))
  (should (equal '(:text "ab") (ecoin-copilot-test--change "a\rb" "ab")))
  (should (equal '(:text "a\rb") (ecoin-copilot-test--change "ab" "a\rb"))))

(ert-deftest ecoin-copilot-test-change-without-incremental-support-sends-the-full-text ()
  (let ((ecoin-copilot-test--incremental nil))
    (should (equal '(:text "helloX world")
                   (ecoin-copilot-test--change "hello world" "helloX world")))))

(ert-deftest ecoin-copilot-test-rename-closes-the-old-document-and-opens-the-new ()
  (ecoin-copilot-test--with-server
    ;; The mode find-file would have chosen, so that renaming keeps it.
    (text-mode)
    (setq buffer-file-name ecoin-copilot-test--file)
    (insert "one")
    (ecoin-copilot-test--request)
    (set-visited-file-name "/nonexistent-ecoin/b.txt")
    (ecoin-copilot-test--request)
    (should (equal '(:textDocument/didOpen :textDocument/didClose :textDocument/didOpen)
                   (ecoin-copilot-test--sync-methods)))
    (should (equal ecoin-copilot-test--uri
                   (ecoin-copilot-test--uri-of :textDocument/didClose)))
    (should (equal "file:///nonexistent-ecoin/b.txt"
                   (ecoin-copilot-test--uri-of :textDocument/didOpen)))))

(ert-deftest ecoin-copilot-test-rename-changing-the-major-mode-closes-the-old-document ()
  (ecoin-copilot-test--with-server
    (text-mode)
    (setq buffer-file-name ecoin-copilot-test--file)
    (insert "one")
    (ecoin-copilot-test--request)
    (set-visited-file-name "/nonexistent-ecoin/b.el")
    (should (eq 'emacs-lisp-mode major-mode))
    (ecoin-copilot-test--request)
    (should (equal '(:textDocument/didOpen :textDocument/didClose :textDocument/didOpen)
                   (ecoin-copilot-test--sync-methods)))))

(ert-deftest ecoin-copilot-test-indirect-clone-leaves-the-base-document-alone ()
  (ecoin-copilot-test--with-server
    (insert "one")
    (ecoin-copilot-test--request)
    (let ((clone (make-indirect-buffer (current-buffer) "ecoin-clone" t)))
      (unwind-protect
          (with-current-buffer clone
            ;; Closed before it ever asked: the inherited state is not its own.
            (ecoin-backend-disable-buffer 'copilot)
            (should-not (ecoin-copilot-test--all :textDocument/didClose)))
        (kill-buffer clone)))
    (let ((clone (make-indirect-buffer (current-buffer) "ecoin-clone" t)))
      (unwind-protect
          (with-current-buffer clone
            (ecoin-copilot-test--request)
            (should (equal '(:textDocument/didOpen :textDocument/didOpen)
                           (ecoin-copilot-test--sync-methods)))
            (ecoin-backend-disable-buffer 'copilot)
            (should-not (equal ecoin-copilot-test--uri
                               (ecoin-copilot-test--uri-of :textDocument/didClose))))
        (kill-buffer clone)))
    (ecoin-copilot-test--request)
    (should (equal '(:textDocument/didOpen :textDocument/didOpen :textDocument/didClose)
                   (ecoin-copilot-test--sync-methods)))))

(ert-deftest ecoin-copilot-test-raw-byte-is-sent-as-valid-json ()
  (ecoin-copilot-test--with-server
    (insert "a" (unibyte-char-to-multibyte 200) "b")
    (ecoin-copilot-test--request)
    (let ((doc (plist-get (ecoin-copilot-test--params :textDocument/didOpen) :textDocument)))
      (should (json-serialize (list :text (plist-get doc :text))))
      (should (equal "a\ufffdb" (plist-get doc :text))))))

(ert-deftest ecoin-copilot-test-failed-did-open-is-sent-again ()
  (ecoin-copilot-test--with-server
    (insert "one")
    (cl-letf (((symbol-function 'jsonrpc-notify)
               (lambda (&rest _) (error "pipe broken"))))
      (ignore-errors (ecoin-copilot-test--request)))
    (ecoin-copilot-test--request)
    (should (equal '(:textDocument/didOpen) (ecoin-copilot-test--sync-methods)))))

(ert-deftest ecoin-copilot-test-crash-makes-the-next-request-open-again ()
  (ecoin-copilot-test--with-server
    (insert "one")
    (ecoin-copilot-test--request)
    (ecoin-copilot--on-shutdown ecoin-copilot--connection)
    (should-not ecoin-copilot--connection)
    (setq ecoin-copilot--connection 'conn
          ecoin-copilot--ready t)
    (ecoin-copilot-test--request)
    (should (equal '(:textDocument/didOpen :textDocument/didOpen)
                   (ecoin-copilot-test--sync-methods)))))

(ert-deftest ecoin-copilot-test-remote-directory-skips-the-project-lookup ()
  (ecoin-copilot-test--with-server
    (let (looked)
      (cl-letf (((symbol-function 'project-current)
                 (lambda (&rest _) (setq looked t) nil)))
        (setq buffer-file-name nil
              default-directory "/ssh:host:/x/")
        (insert "one")
        (ecoin-copilot-test--request))
      (should (ecoin-copilot-test--all :textDocument/didOpen))
      (should-not looked))))

(ert-deftest ecoin-copilot-test-cancel-sends-the-request-id ()
  (ecoin-copilot-test--with-server
    (setq ecoin-copilot-test--reply '(7 nil))
    (ecoin-backend-cancel 'copilot (car (ecoin-copilot-test--request)))
    (should (equal '(:id 7) (ecoin-copilot-test--params :$/cancelRequest)))))

(ert-deftest ecoin-copilot-test-cancel-without-a-request-id-sends-nothing ()
  (ecoin-copilot-test--with-server
    (let ((handle (car (ecoin-copilot-test--request))))
      (should (ecoin-copilot-test--all :textDocument/inlineCompletion))
      (ecoin-backend-cancel 'copilot handle)
      (should-not (ecoin-copilot-test--all :$/cancelRequest)))))

;;;; Failures and availability

(defun ecoin-copilot-test--fail-twice (key args text)
  "Fail `initialize' twice through its handler KEY with ARGS; expect TEXT once."
  (ecoin-copilot-test--with-cat
    (let (shown)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest a) (push (apply #'format fmt a) shown))))
        (dotimes (_ 2)
          (setq ecoin-copilot--last-connect-attempt nil)
          (ecoin-copilot--conn)
          (let ((conn ecoin-copilot--connection))
            (should conn)
            (apply (ecoin-copilot-test--key :initialize key) args)
            (should-not ecoin-copilot--connection)
            (should-not (jsonrpc-running-p conn))
            (should (equal text ecoin-copilot--failure))))
        ;; jsonrpc's own messages about the killed process do not count.
        (let ((ours (seq-filter (lambda (m) (string-prefix-p "ecoin: " m)) shown)))
          (should (equal (list (concat "ecoin: " text)) ours)))
        (setq ecoin-copilot--last-connect-attempt nil)
        (ecoin-copilot--conn)
        (funcall (ecoin-copilot-test--key :initialize :success-fn)
                 '(:capabilities (:textDocumentSync 2)))
        (should-not ecoin-copilot--failure)
        (should (eq ecoin-copilot--connection (ecoin-copilot--conn)))))))

(ert-deftest ecoin-copilot-test-initialize-error-drops-the-connection-and-reports-once ()
  (ecoin-copilot-test--fail-twice :error-fn '((:message "boom"))
                                  "server did not start: boom"))

(ert-deftest ecoin-copilot-test-initialize-timeout-drops-the-connection-and-reports-once ()
  (ecoin-copilot-test--fail-twice :timeout-fn nil
                                  "server did not answer initialize within 30s"))

(ert-deftest ecoin-copilot-test-shutdown-of-a-stale-connection-changes-nothing ()
  (ecoin-copilot-test--with-server
    (insert "one")
    (ecoin-copilot-test--request)
    (ecoin-copilot--on-shutdown 'old)
    (should (eq 'conn ecoin-copilot--connection))
    (should ecoin-copilot--ready)
    (ecoin-copilot-test--request)
    (should (equal '(:textDocument/didOpen) (ecoin-copilot-test--sync-methods)))))

(ert-deftest ecoin-copilot-test-missing-program-is-unavailable-without-signalling ()
  (ecoin-copilot-test--with-state
    (let ((ecoin-copilot-server-command '("ecoin-no-such-program")))
      (should-not (ecoin-backend-available-p 'copilot))
      (should (equal "not installed" (ecoin-backend-unavailable-reason 'copilot)))
      (with-temp-buffer
        (let ((got (cdr (ecoin-copilot-test--request))))
          (should-not (car got))
          (should (string-match-p "not found" (cadr got))))))))

(defvar ecoin-copilot-test--fallback-asked nil)

(cl-defmethod ecoin-backend-request ((_backend (eql 'ecoin-copilot-test-fallback))
                                     _request _callback)
  (setq ecoin-copilot-test--fallback-asked t)
  nil)

(ert-deftest ecoin-copilot-test-missing-program-routes-to-the-fallback ()
  (ecoin-copilot-test--with-state
    (let ((ecoin-copilot-server-command '("ecoin-no-such-program"))
          (ecoin-backend 'copilot)
          (ecoin-fallback-backend 'ecoin-copilot-test-fallback)
          (ecoin--fallback-state nil)
          (ecoin-copilot-test--fallback-asked nil))
      (with-temp-buffer
        (ecoin--request 'manual))
      (should ecoin-copilot-test--fallback-asked))))

(ert-deftest ecoin-copilot-test-signed-out-is-marked-until-an-ok-status ()
  (ecoin-copilot-test--with-state
    (let ((ecoin-copilot-server-command '("cat")))
      (ecoin-copilot--handle-notification nil 'didChangeStatus/v2
                                          ecoin-copilot-test--v2-auth-error)
      (should (equal "not signed in" (ecoin-backend-unavailable-reason 'copilot)))
      (should-not (ecoin-backend-available-p 'copilot))
      (should (equal "[!]" (ecoin-backend-mode-line 'copilot)))
      (ecoin-copilot--handle-notification nil 'didChangeStatus
                                          '(:kind "Normal" :busy :json-false))
      (should-not (ecoin-backend-unavailable-reason 'copilot))
      (should-not (ecoin-backend-mode-line 'copilot)))))

(ert-deftest ecoin-copilot-test-mode-line-does-no-program-lookup ()
  (ecoin-copilot-test--with-state
    (let (looked)
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (&rest _) (setq looked t) nil)))
        (should-not (ecoin-backend-mode-line 'copilot))
        (setq ecoin-copilot--failure "server did not start: boom")
        (should (equal "[!]" (ecoin-backend-mode-line 'copilot))))
      (should-not looked))))

(ert-deftest ecoin-copilot-test-connection-keeps-no-events ()
  ;; Real JSON-RPC sends here: they are what the events buffer would record.
  (let ((make (symbol-function 'make-process))
        (ecoin-copilot--connection nil)
        (ecoin-copilot--ready nil)
        (ecoin-copilot--last-connect-attempt nil)
        (ecoin-copilot-purge-path-before-connect nil)
        (ecoin-copilot-server-command '("cat"))
        (inhibit-message t))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (apply make (plist-put args :command '("cat"))))))
      (ecoin-copilot--connect))
    (let ((conn ecoin-copilot--connection))
      (should conn)
      (unwind-protect
          (progn
            (jsonrpc-notify conn :textDocument/didOpen '(:text "buffer secret"))
            (should (= 0 (buffer-size (jsonrpc-events-buffer conn)))))
        (jsonrpc-shutdown conn)))))

;;;; Account and status commands

(ert-deftest ecoin-copilot-test-login-shows-the-code-even-without-a-browser ()
  (ecoin-copilot-test--with-server
    (let (kill-ring kill-ring-yank-pointer interprogram-cut-function interprogram-paste-function)
      (cl-letf (((symbol-function 'jsonrpc-request)
                 (lambda (&rest _)
                   '(:userCode "AB12-CD34" :verificationUri "https://example.invalid/device")))
                ((symbol-function 'browse-url) (lambda (&rest _) (error "no browser"))))
        (unwind-protect
            (progn
              (ecoin-login)
              (with-current-buffer "*ecoin-login*"
                (should (string-match-p "AB12-CD34" (buffer-string)))
                (should (string-match-p "https://example.invalid/device" (buffer-string))))
              (should (ecoin-copilot-test--all :signInConfirm))
              (funcall (ecoin-copilot-test--key :signInConfirm :success-fn)
                       '(:user "me" :status "OK"))
              (should-not (get-buffer "*ecoin-login*")))
          (when (get-buffer "*ecoin-login*") (kill-buffer "*ecoin-login*")))))))

(ert-deftest ecoin-copilot-test-status-when-signed-out-points-to-login ()
  (ecoin-copilot-test--with-server
    (cl-letf (((symbol-function 'jsonrpc-request)
               (lambda (&rest _) '(:status "NotSignedIn"))))
      (should (string-match-p "ecoin-login" (ecoin-backend-status 'copilot))))))

(defun ecoin-copilot-test--logged (content)
  "Whether a server log line reaches *ecoin-log* with `ecoin-log-content' CONTENT."
  (let ((ecoin-log-content content))
    (when (get-buffer "*ecoin-log*") (kill-buffer "*ecoin-log*"))
    (ecoin-copilot--handle-notification nil 'window/logMessage '(:message "buffer secret"))
    (and (get-buffer "*ecoin-log*")
         (with-current-buffer "*ecoin-log*"
           (string-match-p "buffer secret" (buffer-string))))))

(ert-deftest ecoin-copilot-test-server-log-is-kept-only-with-log-content ()
  (should-not (ecoin-copilot-test--logged nil))
  (should (ecoin-copilot-test--logged t)))

;;;; URIs and option names

(ert-deftest ecoin-copilot-test-file-uri-escapes-spaces-and-non-ascii ()
  (should (equal "file:///tmp/a%20b/%C3%A9.txt"
                 (ecoin-copilot--file-uri "/tmp/a b/\u00e9.txt"))))

(ert-deftest ecoin-copilot-test-file-uri-adds-a-slash-on-windows ()
  (let ((system-type 'windows-nt))
    ;; A drive-letter path is not absolute here, so only the extra slash shows.
    (should (equal "file:////x%20y/f" (ecoin-copilot--file-uri "/x y/f")))))

(ert-deftest ecoin-copilot-test-old-option-names-are-aliases ()
  (should (eq 'ecoin-copilot-server-command (indirect-variable 'ecoin-server-command)))
  (should (eq 'ecoin-copilot-purge-path-before-connect
              (indirect-variable 'ecoin-purge-path-before-connect)))
  (should (eq 'ecoin-copilot-major-mode-alist
              (indirect-variable 'ecoin-major-mode-alist))))

;;;; Item conversion and accept telemetry

(defun ecoin-copilot-test--result (text start-char end-char)
  "An inline-completion result with TEXT replacing START-CHAR..END-CHAR on line 0."
  `(:items [(:insertText ,text
             :range (:start (:line 0 :character ,start-char)
                     :end (:line 0 :character ,end-char)))]))

(ert-deftest ecoin-copilot-test-items-strip-the-typed-prefix ()
  (with-temp-buffer
    (insert "foo(ba")
    (let* ((items (ecoin-copilot--items
                   (ecoin-copilot-test--result "foo(bar)" 0 6)))
           (item (car items)))
      (should (= 1 (length items)))
      (should (equal "r)" (ecoin-item-text item)))
      (should (= (point) (ecoin-item-end item)))
      (should (eq 'copilot (ecoin-item-backend item))))))

(ert-deftest ecoin-copilot-test-items-end-covers-the-replaced-range ()
  (with-temp-buffer
    (insert "ab XYZ")
    (goto-char 3)
    (let ((item (car (ecoin-copilot--items
                      (ecoin-copilot-test--result "ab foo" 0 6)))))
      (should (equal " foo" (ecoin-item-text item)))
      (should (= 7 (ecoin-item-end item))))))

(ert-deftest ecoin-copilot-test-items-drop-those-not-extending-the-buffer ()
  (with-temp-buffer
    (insert "hello")
    (should-not (ecoin-copilot--items (ecoin-copilot-test--result "hello" 0 5)))
    (should-not (ecoin-copilot--items (ecoin-copilot-test--result "other" 0 5)))
    (should-not (ecoin-copilot--items '(:items [])))))

(ert-deftest ecoin-copilot-test-items-drop-a-blank-remainder ()
  (with-temp-buffer
    (insert "foo")
    (should-not (ecoin-copilot--items (ecoin-copilot-test--result "foo   " 0 3)))
    (should-not (ecoin-copilot--items (ecoin-copilot-test--result "foo\n  " 0 3)))))

(ert-deftest ecoin-copilot-test-partial-accept-reports-utf16-length-from-range-start ()
  (with-temp-buffer
    (insert "a\U0001F600b")
    (let* ((item (car (ecoin-copilot--items
                       (ecoin-copilot-test--result "a\U0001F600bcd" 0 4))))
           sent)
      (insert "c")
      (cl-letf (((symbol-function 'ecoin-copilot--notify)
                 (lambda (method params) (setq sent (cons method params)))))
        (ecoin-backend-accepted 'copilot item "c" t))
      (should (eq :textDocument/didPartiallyAcceptCompletion (car sent)))
      ;; "a", the emoji (2 units), "b" and "c".
      (should (= 5 (plist-get (cdr sent) :acceptedLength))))))

(ert-deftest ecoin-copilot-test-full-accept-runs-the-item-command ()
  (let ((item (ecoin-make-item
               :text "x" :backend 'copilot
               :data '(:raw (:command (:command "telemetry" :arguments [1]))
                       :start 1)))
        sent)
    (cl-letf (((symbol-function 'ecoin-copilot--conn) (lambda () 'conn))
              ((symbol-function 'jsonrpc-async-request)
               (lambda (_conn method params &rest _) (setq sent (list method params)))))
      (ecoin-backend-accepted 'copilot item "x" nil))
    (should (eq :workspace/executeCommand (car sent)))
    (should (equal "telemetry" (plist-get (cadr sent) :command)))))

(provide 'ecoin-copilot-test)
;;; ecoin-copilot-test.el ends here
