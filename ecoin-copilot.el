;;; ecoin-copilot.el --- GitHub Copilot backend for ecoin  -*- lexical-binding: t; -*-

;; Version: 0.2.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: convenience, completion
;; URL: https://github.com/nqminhuit/ecoin

;;; Commentary:

;; The GitHub Copilot backend of ecoin.  It talks to the official
;; `copilot-language-server' over JSON-RPC using the built-in `jsonrpc'
;; library.  One server process is shared by all buffers.
;;
;; This file is loaded lazily by `ecoin' when `ecoin-backend' is `copilot'.
;; All LSP knowledge (UTF-16 positions, document sync, telemetry) lives here;
;; the core only sees `ecoin-item' structs.
;;
;; Setup:
;;   npm install -g @github/copilot-language-server
;;   M-x ecoin-login          ; first time only

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'jsonrpc)
(require 'url-util)
(require 'project)
(require 'ecoin)

;;;; Customization

(define-obsolete-variable-alias 'ecoin-server-command
  'ecoin-copilot-server-command "0.3.0")
(defcustom ecoin-copilot-server-command '("copilot-language-server" "--stdio")
  "Command (program and args) that starts the Copilot language server."
  :type '(repeat string)
  :group 'ecoin)

(define-obsolete-variable-alias 'ecoin-purge-path-before-connect
  'ecoin-copilot-purge-path-before-connect "0.3.0")
(defcustom ecoin-copilot-purge-path-before-connect
  (expand-file-name "github-copilot/github"
                    (or (getenv "XDG_CONFIG_HOME") "~/.config"))
  "Path deleted before the server starts, which hangs if it exists; nil keeps it.
A plain file or symlink is deleted, a directory only when it holds no files."
  :type '(choice (const :tag "Leave it alone" nil) directory)
  :group 'ecoin)

(define-obsolete-variable-alias 'ecoin-major-mode-alist
  'ecoin-copilot-major-mode-alist "0.3.0")
(defcustom ecoin-copilot-major-mode-alist
  '(("emacs-lisp" . "elisp") ("lisp-interaction" . "elisp") ("js" . "javascript")
    ("js2" . "javascript") ("rjsx" . "javascriptreact") ("tsx" . "typescriptreact")
    ("typescript-tsx" . "typescriptreact") ("c++" . "cpp") ("objc" . "objective-c")
    ("sh" . "shellscript") ("shell-script" . "shellscript") ("cperl" . "perl")
    ("enh-ruby" . "ruby") ("rustic" . "rust") ("ess-r" . "r") ("nxml" . "xml")
    ("text" . "plaintext") ("conf" . "ini") ("less-css" . "less")
    ("clojurescript" . "clojure") ("clojurec" . "clojure"))
  "Map from major mode name (without \"-mode\") to an LSP languageId."
  :type '(alist :key-type string :value-type string)
  :group 'ecoin)

;;;; State

(defvar ecoin-copilot--connection nil "The `jsonrpc-connection' to the server, or nil.")
(defvar ecoin-copilot--ready nil "Non-nil once the server has answered `initialize'.")
(defvar ecoin-copilot--last-connect-attempt nil
  "`float-time' of the last connection attempt.")
(defvar ecoin-copilot--failure nil
  "Why the server last failed to start, as plain text, or nil.")

;; Without it a server that dies on startup is respawned on every keystroke.
(defconst ecoin-copilot--connect-backoff 5
  "Seconds before retrying a server that failed to come up.")

(defconst ecoin-copilot--signed-out "NotSignedIn"
  "Sign-in status of a user who has to run `ecoin-login'.")

(defvar ecoin-copilot--status nil "Last status the server reported, as a plist.")
(defvar ecoin-copilot--status-message nil
  "Last status message shown, so the same one is not reported twice.")
(defvar ecoin-copilot--status-v2 nil
  "Non-nil once the server has sent `didChangeStatus/v2'.")
(defvar ecoin-copilot--workspace-folders nil "Folder URIs already announced to the server.")

(defvar ecoin-copilot--incremental nil "Non-nil if the server takes incremental changes.")

(defvar-local ecoin-copilot--document nil
  "(BUFFER . URI) of the document opened on the server, or nil.")
(defvar-local ecoin-copilot--synced-text nil "Document text as the server has it.")
(defvar-local ecoin-copilot--version 0 "LSP document version.")
(defvar-local ecoin-copilot--synced-tick nil "`buffer-chars-modified-tick' at last sync.")

;;;; Server connection

(defun ecoin-copilot--signed-out-p ()
  "Non-nil if the last status says nobody is signed in."
  (equal (plist-get (plist-get ecoin-copilot--status :result) :status)
         ecoin-copilot--signed-out))

(defun ecoin-copilot--note-status (status)
  "Record the plist STATUS, and report it once when it is an error."
  (setq ecoin-copilot--status status)
  (let ((msg (plist-get status :message)))
    (cond
     ((not (equal (plist-get status :kind) "Error"))
      (setq ecoin-copilot--status-message nil))
     ;; One condition arrives in both status notifications.
     ((equal msg ecoin-copilot--status-message))
     (t
      (setq ecoin-copilot--status-message msg)
      (ecoin--message "%s%s" msg
                      (if (ecoin-copilot--signed-out-p) "  Run M-x ecoin-login" "")))))
  (force-mode-line-update t))

(defun ecoin-copilot--note-sign-in ()
  "Forget a signed-out status."
  (when (ecoin-copilot--signed-out-p)
    (setq ecoin-copilot--status nil
          ecoin-copilot--status-message nil)
    (force-mode-line-update t)))

(defun ecoin-copilot--record-failure (text)
  "Remember TEXT as why the server is not running; announce it once."
  (unless (equal text ecoin-copilot--failure)
    (setq ecoin-copilot--failure text)
    (ecoin--message "%s" text)
    (force-mode-line-update t)))

(defun ecoin-copilot--handle-notification (_conn method params)
  (pcase method
    ('window/logMessage
     (when ecoin-log-content
       (ecoin--log "%s" (plist-get params :message))))
    ;; v2 carries the sign-in result, so it wins over the flat form.
    ('didChangeStatus/v2
     (setq ecoin-copilot--status-v2 t)
     (when-let* ((auth (seq-find (lambda (s) (equal (plist-get s :category) "auth"))
                                 (append (plist-get params :statuses) nil))))
       (ecoin-copilot--note-status auth)))
    ('didChangeStatus
     (cond ((not ecoin-copilot--status-v2) (ecoin-copilot--note-status params))
           ;; v2 may drop its `auth' entry once signed in.
           ((equal (plist-get params :kind) "Normal") (ecoin-copilot--note-sign-in))))))

(defun ecoin-copilot--handle-request (_conn method params)
  (pcase method
    ('window/showMessageRequest
     (let* ((msg (plist-get params :message))
            (actions (append (plist-get params :actions) nil))
            (titles (mapcar (lambda (a) (plist-get a :title)) actions)))
       (if titles
           (let ((choice (completing-read (concat msg " ") titles nil t)))
             (cl-find choice actions :test #'equal
                      :key (lambda (a) (plist-get a :title))))
         (ecoin--message "%s" msg)
         nil)))
    ('window/showDocument
     (browse-url (plist-get params :uri))
     (list :success t))
    ('workspace/configuration
     (make-vector (length (plist-get params :items)) nil))
    (_ (jsonrpc-error "Method not supported: %s" method))))

(defun ecoin-copilot--on-shutdown (conn)
  "Reset the per-server state if CONN is the current connection, or nil."
  (when (or (null conn) (eq conn ecoin-copilot--connection))
    (setq ecoin-copilot--connection nil
          ecoin-copilot--ready nil
          ecoin-copilot--status nil
          ecoin-copilot--status-message nil
          ecoin-copilot--status-v2 nil
          ecoin-copilot--workspace-folders nil
          ecoin-copilot--incremental nil)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (setq ecoin-copilot--document nil
              ecoin-copilot--synced-text nil)))
    (force-mode-line-update t)))

(defun ecoin-copilot--drop ()
  "Forget the current connection, then shut it down."
  (let ((conn ecoin-copilot--connection))
    ;; Forgotten first, so that its pending handlers see it as stale.
    (ecoin-copilot--on-shutdown nil)
    (when conn (jsonrpc-shutdown conn))))

(defun ecoin-copilot--fail (conn text)
  "Record TEXT and drop CONN, if it is still the current connection."
  (when (eq conn ecoin-copilot--connection)
    (ecoin-copilot--record-failure text)
    (ecoin-copilot--drop)))

(defun ecoin-copilot--purge-stale-cache ()
  "Delete `ecoin-copilot-purge-path-before-connect' unless it holds files."
  (when-let* ((path ecoin-copilot-purge-path-before-connect)
              ((file-exists-p path)))
    ;; Unlinking, not following, a symlink: its target may be real data.
    (if (or (file-symlink-p path) (not (file-directory-p path)))
        (delete-file path)
      (unless (directory-files-recursively path "")
        (delete-directory path t)))))

(defun ecoin-copilot--events-buffer-args ()
  "Initargs that turn off the jsonrpc events buffer, which would keep buffer text."
  (if (slot-exists-p 'jsonrpc-process-connection '-events-buffer-config)
      (list :events-buffer-config '(:size 0 :format full))
    (list :events-buffer-scrollback-size 0)))

(defun ecoin-copilot--incremental-p (result)
  "Non-nil if the `initialize' RESULT asks for incremental document sync."
  (let ((sync (plist-get (plist-get result :capabilities) :textDocumentSync)))
    (eql 2 (if (consp sync) (plist-get sync :change) sync))))

(defun ecoin-copilot--start ()
  "Start the server and begin the LSP handshake without waiting for it."
  ;; Asynchronous, since this is reached from the idle timer while typing.
  (ecoin-copilot--on-shutdown nil)
  (ecoin-copilot--purge-stale-cache)
  (let ((conn (apply
               #'make-instance
               'jsonrpc-process-connection
               :name "ecoin"
               :process (lambda ()
                          (make-process :name "ecoin-server"
                                        :command ecoin-copilot-server-command
                                        :coding 'utf-8-emacs-unix
                                        :connection-type 'pipe
                                        :noquery t
                                        :stderr (get-buffer-create " *ecoin-stderr*")))
               :notification-dispatcher #'ecoin-copilot--handle-notification
               :request-dispatcher #'ecoin-copilot--handle-request
               :on-shutdown #'ecoin-copilot--on-shutdown
               (ecoin-copilot--events-buffer-args))))
    (setq ecoin-copilot--connection conn)
    (jsonrpc-async-request
     conn :initialize
     (list :processId (emacs-pid)
           :clientInfo (list :name "Emacs" :version emacs-version)
           :capabilities (list :workspace (list :workspaceFolders t))
           :initializationOptions
           (list :editorInfo (list :name "Emacs" :version emacs-version)
                 :editorPluginInfo (list :name "ecoin" :version ecoin-version))
           :rootUri nil
           :workspaceFolders [])
     :success-fn
     (lambda (res)
       (when (eq conn ecoin-copilot--connection)
         (jsonrpc-notify conn :initialized (make-hash-table))
         (setq ecoin-copilot--incremental (ecoin-copilot--incremental-p res)
               ecoin-copilot--ready t
               ecoin-copilot--failure nil)
         (force-mode-line-update t)
         (ecoin--message "server ready")))
     ;; Also called when the server dies before it is ready.
     :error-fn
     (lambda (e)
       (ecoin-copilot--fail conn (format "server did not start: %s" (plist-get e :message))))
     :timeout-fn
     (lambda () (ecoin-copilot--fail conn "server did not answer initialize within 30s"))
     :timeout 30)))

(defun ecoin-copilot--installed-p ()
  (executable-find (car ecoin-copilot-server-command)))

(defun ecoin-copilot--connect ()
  "Start the server; record a failure instead of signalling."
  (if (not (ecoin-copilot--installed-p))
      (ecoin-copilot--record-failure
       (format "`%s' not found; install with: npm install -g @github/copilot-language-server"
               (car ecoin-copilot-server-command)))
    (condition-case err
        (ecoin-copilot--start)
      (error
       (ecoin-copilot--record-failure
        (format "server did not start: %s" (ecoin--error-text err)))
       (ecoin-copilot--drop)))))

(defun ecoin-copilot--live-p ()
  (and ecoin-copilot--connection (jsonrpc-running-p ecoin-copilot--connection)))

(defun ecoin-copilot--backing-off-p ()
  (and ecoin-copilot--last-connect-attempt
       (<= (- (float-time) ecoin-copilot--last-connect-attempt)
           ecoin-copilot--connect-backoff)))

(defun ecoin-copilot--conn ()
  "Return a ready connection, or nil if one is not usable yet.
Starts the server when it is not running.  Never blocks, so it is safe
to reach from `post-command-hook' and the idle timer."
  (if (ecoin-copilot--live-p)
      (and ecoin-copilot--ready ecoin-copilot--connection)
    (unless (ecoin-copilot--backing-off-p)
      (setq ecoin-copilot--last-connect-attempt (float-time))
      (ecoin-copilot--connect))
    nil))

(defun ecoin-copilot--conn-sync ()
  "Return a ready connection, waiting for the handshake to finish.
Blocks for up to 30 seconds, so only interactive commands may call this."
  ;; An explicit command does not wait out the backoff.
  (unless (ecoin-copilot--live-p)
    (setq ecoin-copilot--last-connect-attempt nil))
  (or (ecoin-copilot--conn)
      (let ((deadline (+ (float-time) 30)))
        (while (and (not ecoin-copilot--ready) ecoin-copilot--connection (< (float-time) deadline))
          (accept-process-output nil 0.05))
        (unless (and ecoin-copilot--ready ecoin-copilot--connection)
          (user-error "%s" (or (and (not ecoin-copilot--connection) ecoin-copilot--failure)
                               "server did not finish initializing")))
        ecoin-copilot--connection)))

(defun ecoin-copilot--notify (method params)
  "Send METHOD with PARAMS, or do nothing while the server is not ready."
  (when-let* ((conn (ecoin-copilot--conn)))
    (jsonrpc-notify conn method params)))

;;;; Positions, URIs, language ids

(defun ecoin-copilot--utf16-width (char)
  "Number of UTF-16 code units the server holds for CHAR."
  ;; Raw bytes (#x3fff80 up) are sent as U+FFFD, which is one unit.
  (if (< #xffff char #x3fff80) 2 1))

(defun ecoin-copilot--utf16-length (string)
  "Length of STRING in UTF-16 code units."
  (cl-loop for c across string sum (ecoin-copilot--utf16-width c)))

(defun ecoin-copilot--lsp-position (&optional pos)
  "Convert buffer position POS (default point) to an LSP position plist."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (or pos (point)))
      (list :line (1- (line-number-at-pos nil t))
            :character (ecoin-copilot--utf16-length
                        (buffer-substring-no-properties (line-beginning-position) (point)))))))

(defun ecoin-copilot--from-lsp-position (position)
  "Convert LSP POSITION plist to a buffer position."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (forward-line (plist-get position :line))
      (let ((units (plist-get position :character)))
        (while (and (> units 0) (not (eolp)))
          (cl-decf units (ecoin-copilot--utf16-width (char-after)))
          (forward-char 1)))
      (point))))

(defun ecoin-copilot--file-uri (file)
  "The file:// URI of FILE, without any remote prefix."
  (concat "file://"
          (if (eq system-type 'windows-nt) "/" "")
          (url-hexify-string (file-local-name (expand-file-name file))
                             url-path-allowed-chars)))

(defun ecoin-copilot--uri ()
  (if buffer-file-name
      (ecoin-copilot--file-uri buffer-file-name)
    (concat "buffer://" (url-hexify-string (buffer-name)))))

(defun ecoin-copilot--language-id ()
  (let ((name (string-remove-suffix
               "-ts" (string-remove-suffix "-mode" (symbol-name major-mode)))))
    (or (cdr (assoc name ecoin-copilot-major-mode-alist)) name)))

(defun ecoin-copilot--indent-width ()
  "Best guess at the indentation width for this buffer."
  (or (cl-loop for var in '(python-indent-offset js-indent-level typescript-indent-level
                            typescript-ts-mode-indent-offset c-basic-offset rust-indent-offset
                            go-ts-mode-indent-offset ruby-indent-level css-indent-offset
                            sh-basic-offset lisp-indent-offset standard-indent)
               for val = (and (boundp var) (symbol-value var))
               when (integerp val) return val)
      tab-width))

;;;; Document sync

(defun ecoin-copilot--buffer-text ()
  (save-restriction
    (widen)
    (ecoin--json-safe (buffer-substring-no-properties (point-min) (point-max)))))

(defun ecoin-copilot--announce-workspace ()
  "Tell the server about this buffer's project root, once."
  ;; Looking up a remote project would run remote commands from the idle timer.
  (when-let* (((not (file-remote-p default-directory)))
              (proj (project-current))
              (root (project-root proj))
              (uri (ecoin-copilot--file-uri root)))
    (unless (member uri ecoin-copilot--workspace-folders)
      (push uri ecoin-copilot--workspace-folders)
      (ecoin-copilot--notify
       :workspace/didChangeWorkspaceFolders
       (list :event (list :added (vector (list :uri uri
                                               :name (file-name-nondirectory
                                                      (directory-file-name root))))
                          :removed []))))))

(defun ecoin-copilot--common-suffix (old new limit)
  "Length of the common suffix of strings OLD and NEW, at most LIMIT."
  (let ((low 0)
        (high limit)
        (old-length (length old))
        (new-length (length new)))
    (while (< low high)
      (let ((mid (/ (+ low high 1) 2)))
        (if (eq t (compare-strings old (- old-length mid) old-length
                                   new (- new-length mid) new-length))
            (setq low mid)
          (setq high (1- mid)))))
    low))

(defun ecoin-copilot--end-position (start text)
  "The LSP position just after TEXT, when TEXT begins at position START."
  (let ((lines (cl-count ?\n text)))
    (if (zerop lines)
        (list :line (plist-get start :line)
              :character (+ (plist-get start :character)
                            (ecoin-copilot--utf16-length text)))
      (list :line (+ (plist-get start :line) lines)
            :character (ecoin-copilot--utf16-length
                        (substring text (1+ (string-match-p "\n[^\n]*\\'" text))))))))

(defun ecoin-copilot--content-change (old new)
  "The LSP change turning the server's text OLD into NEW, the current buffer's."
  ;; A carriage return ends an LSP line but not ours, so ranges would be off.
  (if (or (not ecoin-copilot--incremental)
          (string-search "\r" old)
          (string-search "\r" new))
      (list :text new)
    (let* ((compared (compare-strings old nil nil new nil nil))
           (prefix (if (eq compared t) (length old) (1- (abs compared))))
           (suffix (ecoin-copilot--common-suffix
                    old new (- (min (length old) (length new)) prefix)))
           (start (ecoin-copilot--lsp-position (1+ prefix))))
      (list :range (list :start start
                         :end (ecoin-copilot--end-position
                               start (substring old prefix (- (length old) suffix))))
            :text (substring new prefix (- (length new) suffix))))))

(defun ecoin-copilot--open (uri)
  "Send `didOpen' for the current buffer as URI."
  (ecoin-copilot--announce-workspace)
  (let ((text (ecoin-copilot--buffer-text)))
    (setq ecoin-copilot--version 0)
    (ecoin-copilot--notify :textDocument/didOpen
                           (list :textDocument (list :uri uri
                                                     :languageId (ecoin-copilot--language-id)
                                                     :version ecoin-copilot--version
                                                     :text text)))
    ;; Only now: a failed `didOpen' has to be sent again.
    (setq ecoin-copilot--document (cons (current-buffer) uri)
          ecoin-copilot--synced-text text
          ecoin-copilot--synced-tick (buffer-chars-modified-tick))
    ;; A mode change wipes this state, so close the document while it is still known.
    (add-hook 'change-major-mode-hook #'ecoin-copilot--close nil t)))

(defun ecoin-copilot--change (uri)
  "Send what changed in the current buffer, opened as URI, since the last sync."
  (unless (eq ecoin-copilot--synced-tick (buffer-chars-modified-tick))
    (let ((text (ecoin-copilot--buffer-text)))
      (unless (string= text ecoin-copilot--synced-text)
        (cl-incf ecoin-copilot--version)
        (ecoin-copilot--notify
         :textDocument/didChange
         (list :textDocument (list :uri uri :version ecoin-copilot--version)
               :contentChanges (vector (ecoin-copilot--content-change
                                        ecoin-copilot--synced-text text)))))
      (setq ecoin-copilot--synced-text text
            ecoin-copilot--synced-tick (buffer-chars-modified-tick)))))

(defun ecoin-copilot--sync ()
  "Make sure the server has the current buffer contents."
  (let ((uri (ecoin-copilot--uri)))
    ;; A renamed buffer is a new document; a clone's inherited state is not its own.
    (unless (equal ecoin-copilot--document (cons (current-buffer) uri))
      (ecoin-copilot--close))
    (if ecoin-copilot--document
        (ecoin-copilot--change uri)
      (ecoin-copilot--open uri))
    (ecoin-copilot--notify :textDocument/didFocus (list :textDocument (list :uri uri)))))

(defun ecoin-copilot--close ()
  "Close the current buffer's document on the server, if it has one."
  (pcase ecoin-copilot--document
    (`(,(pred (eq (current-buffer))) . ,uri)
     (when (ecoin-copilot--live-p)
       (ignore-errors
         (ecoin-copilot--notify :textDocument/didClose
                                (list :textDocument (list :uri uri)))))))
  (setq ecoin-copilot--document nil
        ecoin-copilot--synced-text nil))

;;;; Completion items

(defun ecoin-copilot--items (result)
  "Convert the inline-completion RESULT to a list of `ecoin-item'.
Must run in the request's buffer with point where it was requested.  An
LSP item replaces a range that usually starts before point (the text
already typed), so that prefix is stripped from the ghost text; items that
no longer extend the buffer are dropped."
  (let (out)
    (dolist (item (append (plist-get result :items) nil))
      (let* ((text (plist-get item :insertText))
             (range (plist-get item :range))
             (start (ecoin-copilot--from-lsp-position (plist-get range :start)))
             (end (ecoin-copilot--from-lsp-position (plist-get range :end)))
             (prefix (buffer-substring-no-properties (min start (point)) (point))))
        (when (and (string-prefix-p prefix text)
                   (not (string-blank-p (substring text (length prefix)))))
          (push (ecoin-make-item :text (substring text (length prefix))
                                 :end (max end (point))
                                 :data (list :raw item :start (min start (point)))
                                 :backend 'copilot)
                out))))
    (nreverse out)))

;;;; Backend methods

(cl-defmethod ecoin-backend-request ((_backend (eql 'copilot)) request callback)
  "Ask the server for suggestions for REQUEST at point in the current buffer.
CALLBACK receives the converted items, or nil and a reason."
  (if-let* ((conn (ecoin-copilot--conn)))
      (let* ((buf (ecoin-request-buffer request))
             (pos (ecoin-request-point request))
             (tick (ecoin-request-tick request))
             (fail (lambda (reason)
                     (when (ecoin--unchanged-p buf pos tick)
                       (funcall callback nil reason)))))
        (ecoin-copilot--sync)
        (let ((sent (jsonrpc-async-request
                     conn :textDocument/inlineCompletion
                     (list :textDocument (list :uri (ecoin-copilot--uri)
                                               :version ecoin-copilot--version)
                           :position (ecoin-copilot--lsp-position pos)
                           :context (list :triggerKind
                                          (if (eq (ecoin-request-trigger request) 'manual) 1 2))
                           :formattingOptions
                           (list :tabSize (ecoin-copilot--indent-width)
                                 :insertSpaces (if indent-tabs-mode :json-false t)))
                     :success-fn
                     (lambda (result)
                       ;; The conversion reads point, so the buffer has to be as it was.
                       (when (ecoin--unchanged-p buf pos tick)
                         (with-current-buffer buf
                           (funcall callback (ecoin-copilot--items result)))))
                     :error-fn
                     (lambda (err)
                       (unless (eq (plist-get err :code) -32800) ; RequestCancelled
                         (ecoin--log "completion error: %s" (plist-get err :message))
                         (funcall fail (plist-get err :message))))
                     :timeout-fn (lambda () (funcall fail "Copilot did not answer in time"))
                     :timeout 20)))
          ;; Only newer jsonrpc versions return the request id.
          (and (consp sent) (cons conn (car sent)))))
    (funcall callback nil (or ecoin-copilot--failure
                              "still connecting to the Copilot server; try again in a moment"))
    nil))

(cl-defmethod ecoin-backend-unavailable-reason ((_backend (eql 'copilot)))
  "Why Copilot cannot serve requests, or nil."
  (cond ((not (or (ecoin-copilot--live-p) (ecoin-copilot--installed-p))) "not installed")
        ((ecoin-copilot--signed-out-p) "not signed in")
        (ecoin-copilot--failure "server failed to start")))

(cl-defmethod ecoin-backend-available-p ((_backend (eql 'copilot)))
  "Nil while Copilot is missing, signed out, or backing off after a failure."
  (not (or (ecoin-copilot--signed-out-p)
           (not (or (ecoin-copilot--live-p) (ecoin-copilot--installed-p)))
           (and ecoin-copilot--failure (ecoin-copilot--backing-off-p)))))

(cl-defmethod ecoin-backend-mode-line ((_backend (eql 'copilot)))
  "Mark a failed or signed-out server.  No I/O, since redisplay calls this."
  (and (or ecoin-copilot--failure (ecoin-copilot--signed-out-p)) "[!]"))

(cl-defmethod ecoin-backend-cancel ((_backend (eql 'copilot)) handle)
  "Ask the server to drop the request HANDLE, a (CONNECTION . ID)."
  (when (and handle (eq (car handle) ecoin-copilot--connection) (ecoin-copilot--live-p))
    (jsonrpc-notify (car handle) :$/cancelRequest (list :id (cdr handle)))))

(cl-defmethod ecoin-backend-disable-buffer ((_backend (eql 'copilot)))
  "Tell the server the current buffer is closed."
  (ecoin-copilot--close))

(cl-defmethod ecoin-backend-shown ((_backend (eql 'copilot)) item)
  "Report to the server that ITEM was displayed."
  (ecoin-copilot--notify :textDocument/didShowCompletion
                         (list :item (plist-get (ecoin-item-data item) :raw))))

(cl-defmethod ecoin-backend-accepted ((_backend (eql 'copilot)) item _text partial)
  "Report an accept of ITEM to the server; point is just after the inserted text.
PARTIAL is non-nil when only part of the ghost text was taken."
  (let ((data (ecoin-item-data item)))
    (if partial
        (ecoin-copilot--notify
         :textDocument/didPartiallyAcceptCompletion
         (list :item (plist-get data :raw)
               :acceptedLength (ecoin-copilot--utf16-length
                                (buffer-substring-no-properties
                                 (plist-get data :start) (point)))))
      (when-let* ((cmd (plist-get (plist-get data :raw) :command))
                  (conn (ecoin-copilot--conn)))
        (jsonrpc-async-request conn :workspace/executeCommand
                               (list :command (plist-get cmd :command)
                                     :arguments (plist-get cmd :arguments))
                               :success-fn #'ignore :error-fn #'ignore :timeout-fn #'ignore)))))

(cl-defmethod ecoin-backend-status ((_backend (eql 'copilot)))
  "Return the sign-in status and last server status message."
  (let* ((res (jsonrpc-request (ecoin-copilot--conn-sync) :checkStatus (make-hash-table)
                               :timeout 30))
         (status (plist-get res :status)))
    (format "%s%s%s%s"
            status
            (if-let* ((u (plist-get res :user))) (format " (%s)" u) "")
            (if-let* ((m (plist-get ecoin-copilot--status :message)))
                (if (string-empty-p m) "" (format " — %s" m))
              "")
            (if (equal status ecoin-copilot--signed-out) "; run M-x ecoin-login" ""))))

(cl-defmethod ecoin-backend-restart ((_backend (eql 'copilot)))
  "Kill the server process; it restarts on the next request."
  ;; Reset here only: after a crash the backoff has to hold.
  (setq ecoin-copilot--failure nil
        ecoin-copilot--last-connect-attempt nil)
  (ecoin-copilot--drop)
  (ecoin--message "server stopped"))

;;;; Account commands

(defconst ecoin-copilot--login-buffer "*ecoin-login*")

(defun ecoin-copilot--show-code (code uri)
  "Display the sign-in CODE and the URI where it has to be entered."
  (with-current-buffer (get-buffer-create ecoin-copilot--login-buffer)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "Code: %s\nURL:  %s\n\nThe code is in the kill ring.\n" code uri)))
    (special-mode)
    (goto-char (point-min))
    (display-buffer (current-buffer))))

(defun ecoin-copilot--close-code ()
  "Remove the sign-in buffer and its window."
  (when-let* ((buf (get-buffer ecoin-copilot--login-buffer)))
    (quit-windows-on buf t)
    (when (buffer-live-p buf) (kill-buffer buf))))

;;;###autoload
(defun ecoin-login ()
  "Sign in to GitHub Copilot with the device flow."
  (interactive)
  (let* ((conn (ecoin-copilot--conn-sync))
         (res (jsonrpc-request conn :signInInitiate (make-hash-table) :timeout 30)))
    (if (equal (plist-get res :status) "AlreadySignedIn")
        (progn
          (ecoin-copilot--note-sign-in)
          (ecoin--message "already signed in as %s" (plist-get res :user)))
      (let ((code (plist-get res :userCode))
            (uri (plist-get res :verificationUri)))
        (kill-new code)
        (ecoin-copilot--show-code code uri)
        (condition-case nil
            (browse-url uri)
          (error (ecoin--message "no browser could be opened; open %s by hand" uri)))
        (jsonrpc-async-request
         conn
         (if (plist-get res :command) :workspace/executeCommand :signInConfirm)
         (if-let* ((cmd (plist-get res :command)))
             (list :command (plist-get cmd :command) :arguments (plist-get cmd :arguments))
           (list :userCode code))
         :success-fn (lambda (r)
                       (ecoin-copilot--close-code)
                       (ecoin-copilot--note-sign-in)
                       (ecoin--message "signed in as %s (%s)"
                                       (plist-get r :user) (plist-get r :status)))
         :error-fn (lambda (e)
                     (ecoin-copilot--close-code)
                     (ecoin--message "sign-in failed: %s" (plist-get e :message)))
         :timeout-fn (lambda ()
                       (ecoin-copilot--close-code)
                       (ecoin--message "sign-in timed out"))
         :timeout 600)))))

;;;###autoload
(defun ecoin-logout ()
  "Sign out of GitHub Copilot."
  (interactive)
  (jsonrpc-request (ecoin-copilot--conn-sync) :signOut (make-hash-table) :timeout 30)
  (ecoin--message "signed out"))

(provide 'ecoin-copilot)
;;; ecoin-copilot.el ends here
