;;; ecoin-llama-test.el --- Tests for the ecoin llama backend -*- lexical-binding: t; -*-

;;; Commentary:

;; The transport, state machine and single flight are tested against a fake
;; HTTP server in this file (`make-network-process' with `:server t' on
;; 127.0.0.1) that records the raw request bytes, answers from a script and
;; notices when a client closes early.  Context building and post-processing
;; are tested as pure functions on temp buffers.  No llama-server, GPU or
;; network access is needed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ecoin)
(require 'ecoin-llama)

;;;; Fake server

(defvar ecoin-llama-test--server nil "The listening fake server process.")
(defvar ecoin-llama-test--clients nil "Accepted client processes.")
(defvar ecoin-llama-test--requests nil "Requests seen so far, oldest first.")
(defvar ecoin-llama-test--closed 0 "Clients that closed before being answered.")
(defvar ecoin-llama-test--handler nil
  "Function from a request plist to a reply plist.
Reply keys: :status (default 200), :body (plist or string), :delay (seconds),
:hang (never answer), :close (close without answering).")
(defvar ecoin-llama-test--messages nil "Messages shown, newest first.")
(defvar ecoin-llama-test--calls nil "(PATH TIMEOUT) of each `ecoin-llama--http' call.")

(defconst ecoin-llama-test--props '(:total_slots 1 :is_sleeping :false
                                    :model_alias "test-model")
  "A healthy /props answer.")

(defun ecoin-llama-test--parse-request (raw)
  "Return the request plist in RAW bytes, or nil while it is incomplete."
  (when-let* ((sep (string-search "\r\n\r\n" raw)))
    (let* ((head (substring raw 0 sep))
           (body (substring raw (+ sep 4)))
           (case-fold-search t)
           (len (if (string-match "^content-length: *\\([0-9]+\\)" head)
                    (string-to-number (match-string 1 head))
                  0)))
      (when (and (>= (length body) len)
                 (string-match "\\`\\([A-Z]+\\) \\([^ ]+\\) HTTP/1.1" head))
        (let ((method (match-string 1 head))
              (target (split-string (match-string 2 head) "?")))
          ;; :path has no query, so handlers compare it with the constants.
          (list :method method :path (car target) :query (cadr target)
                :head head :body body :raw raw))))))

(defun ecoin-llama-test--reply-bytes (reply)
  "The HTTP response bytes for the reply plist REPLY; :raw gives them verbatim."
  (if-let* ((raw (plist-get reply :raw)))
      (encode-coding-string raw 'utf-8)
    (ecoin-llama-test--framed-bytes reply)))

(defun ecoin-llama-test--framed-bytes (reply)
  "A Content-Length response for the reply plist REPLY."
  (let* ((status (or (plist-get reply :status) 200))
         (body (plist-get reply :body))
         (payload (cond ((stringp body) (encode-coding-string body 'utf-8))
                        (body (ecoin-llama--encode-body body))
                        (t "")))
         (head (format (concat "HTTP/1.1 %d X\r\nContent-Type: application/json\r\n"
                               "Content-Length: %d\r\nConnection: close\r\n\r\n")
                       status (length payload))))
    (concat (encode-coding-string head 'us-ascii) payload)))

(defun ecoin-llama-test--serve (client request)
  "Answer REQUEST on CLIENT as the handler scripts it."
  (let* ((reply (funcall ecoin-llama-test--handler request))
         (delay (or (plist-get reply :delay) 0))
         (send (lambda ()
                 (when (process-live-p client)
                   (process-put client 'answered t)
                   (process-send-string client
                                        (ecoin-llama-test--reply-bytes reply))
                   (delete-process client)))))
    (cond ((plist-get reply :hang) nil)
          ((plist-get reply :close) (delete-process client))
          ((plist-get reply :split)
           ;; The head and half the body now, the rest after a pause.
           (let* ((bytes (ecoin-llama-test--reply-bytes reply))
                  (head (+ 4 (string-search "\r\n\r\n" bytes)))
                  (cut (+ head (/ (- (length bytes) head) 2))))
             (process-put client 'answered t)
             (process-send-string client (substring bytes 0 cut))
             (run-at-time 0.05 nil
                          (lambda ()
                            (when (process-live-p client)
                              (process-send-string client (substring bytes cut))
                              (delete-process client))))))
          ((> delay 0) (run-at-time delay nil send))
          (t (funcall send)))))

(defun ecoin-llama-test--filter (client string)
  "Collect STRING from CLIENT; serve the request once it is complete."
  (process-put client 'raw (concat (process-get client 'raw) string))
  (unless (process-get client 'seen)
    (when-let* ((request (ecoin-llama-test--parse-request
                          (process-get client 'raw))))
      (process-put client 'seen t)
      (setq ecoin-llama-test--requests
            (append ecoin-llama-test--requests (list request)))
      (ecoin-llama-test--serve client request))))

(defun ecoin-llama-test--sentinel (client _event)
  "Count CLIENT as closed early if it went away unanswered."
  (unless (or (process-live-p client) (process-get client 'answered)
              (process-get client 'counted))
    (process-put client 'counted t)
    (cl-incf ecoin-llama-test--closed)))

(defun ecoin-llama-test--start (handler)
  "Start the fake server with HANDLER; return its port."
  (setq ecoin-llama-test--handler handler
        ecoin-llama-test--requests nil
        ecoin-llama-test--clients nil
        ecoin-llama-test--closed 0
        ecoin-llama-test--server
        (make-network-process
         :name "ecoin-test-server" :server t :host "127.0.0.1" :service t
         :family 'ipv4 :coding 'binary :noquery t
         :log (lambda (_server client _message)
                (push client ecoin-llama-test--clients)
                (set-process-coding-system client 'binary 'binary)
                (set-process-query-on-exit-flag client nil)
                (set-process-filter client #'ecoin-llama-test--filter)
                (set-process-sentinel client #'ecoin-llama-test--sentinel))))
  (process-contact ecoin-llama-test--server :service))

(defun ecoin-llama-test--stop ()
  "Stop the fake server and its clients."
  (dolist (c ecoin-llama-test--clients) (ignore-errors (delete-process c)))
  (when ecoin-llama-test--server (delete-process ecoin-llama-test--server))
  (setq ecoin-llama-test--server nil ecoin-llama-test--clients nil))

(defun ecoin-llama-test--default-handler (request)
  "A healthy server: /props is fine, /infill completes with \"ghost\"."
  (if (equal (plist-get request :path) ecoin-llama--path-props)
      (list :body ecoin-llama-test--props)
    (list :body '(:content "ghost"))))

(defun ecoin-llama-test--wait (predicate &optional timeout)
  "Run the event loop until PREDICATE is non-nil or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) (or timeout 5))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (funcall predicate)))

(defun ecoin-llama-test--settle (&optional seconds)
  "Run the event loop for SECONDS, to show that nothing else happens."
  (ecoin-llama-test--wait #'ignore (or seconds 0.3)))

(defun ecoin-llama-test--http-buffers ()
  "Live buffers of the HTTP client."
  (seq-filter (lambda (b) (string-prefix-p ecoin-llama--http-buffer-name
                                           (buffer-name b)))
              (buffer-list)))

(defun ecoin-llama-test--paths ()
  "Paths of the requests the server has seen, oldest first."
  (mapcar (lambda (r) (plist-get r :path)) ecoin-llama-test--requests))

(defun ecoin-llama-test--count (path)
  "Number of requests to PATH seen so far."
  (seq-count (lambda (p) (equal p path)) (ecoin-llama-test--paths)))

(defun ecoin-llama-test--messages-matching (regexp)
  "Messages shown so far that match REGEXP."
  (seq-filter (lambda (m) (string-match-p regexp m)) ecoin-llama-test--messages))

(defun ecoin-llama-test--prime-ready ()
  "Pretend the server was just seen healthy."
  (setq ecoin-llama--state 'ready
        ecoin-llama--last-ok (float-time)
        ecoin-llama--props ecoin-llama-test--props))

(defmacro ecoin-llama-test--with-server (handler &rest body)
  "Run BODY against a fake server scripted by HANDLER (a function)."
  (declare (indent 1))
  `(let* ((ecoin-llama-test--messages nil)
          (ecoin-llama-test--calls nil)
          (port (ecoin-llama-test--start ,handler))
          (ecoin-llama-url (format "http://127.0.0.1:%d" port))
          (ecoin-llama-api-key nil)
          (ecoin-llama-request-timeout 2)
          (ecoin-llama-retry-delay 0.01)
          (ecoin-llama-prefetch nil)
          (ecoin-llama-model nil)
          (ecoin-llama--last-model nil)
          (ecoin-llama--last-url nil)
          (orig-http (symbol-function 'ecoin-llama--http)))
     (ecoin-llama--reset)
     (unwind-protect
         (cl-letf (((symbol-function 'message)
                    (lambda (fmt &rest args)
                      (when fmt (push (apply #'format fmt args)
                                      ecoin-llama-test--messages))))
                   ((symbol-function 'ecoin-llama--http)
                    (lambda (target method path object timeout callback)
                      (push (list path timeout) ecoin-llama-test--calls)
                      (funcall orig-http target method path object timeout
                               callback))))
           ,@body)
       (ecoin-llama--reset)
       (ecoin-llama-test--stop))
     (should-not (ecoin-llama-test--http-buffers))))

(defmacro ecoin-llama-test--in-buffer (content &rest body)
  "Run BODY in a buffer holding CONTENT, point at its end, `ecoin-mode' on."
  (declare (indent 1))
  `(let ((ecoin-backend 'llama))
     (with-temp-buffer
       (insert ,content)
       (ecoin-mode 1)
       (unwind-protect (progn ,@body)
         (ecoin-mode -1)))))

(defun ecoin-llama-test--ghost ()
  "The ghost on display, or nil."
  (and (ecoin--visible-p) (ecoin--overlay-ghost)))

(defun ecoin-llama-test--request-json (request)
  "The JSON body of the fake server's REQUEST as a plist."
  (ecoin-llama--parse-json (decode-coding-string (plist-get request :body)
                                                 'utf-8)))

;;;; Transport

(ert-deftest ecoin-llama-test-body-is-unibyte-utf-8 ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--in-buffer "# Việt Nam \U0001F600\nfoo("
      (ecoin--request 'manual)
      (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
      (let* ((request (car (last ecoin-llama-test--requests)))
             (body (plist-get request :body))
             (case-fold-search t))
        (should (equal (plist-get request :path) ecoin-llama--path-infill))
        (should-not (multibyte-string-p (plist-get request :raw)))
        (should (decode-coding-string body 'utf-8))
        (should (string-match-p "Việt Nam \U0001F600"
                                (plist-get (ecoin-llama-test--request-json request)
                                           :input_prefix)))
        (string-match "^content-length: *\\([0-9]+\\)" (plist-get request :head))
        (should (= (string-to-number (match-string 1 (plist-get request :head)))
                   (length body)))
        (should (> (length body)
                   (length (decode-coding-string body 'utf-8))))))))

(ert-deftest ecoin-llama-test-request-bytes-are-unibyte ()
  (let* ((ecoin-llama-api-key "abc")
         (target (ecoin-llama--target))
         (request (ecoin-llama--request-bytes
                   target "POST" ecoin-llama--path-infill
                   (ecoin-llama--encode-body '(:prompt "ệ\U0001F600")))))
    (should-not (multibyte-string-p request))
    (should (string-match-p "Authorization: Bearer abc\r\n" request))
    (should (string-match-p "Connection: close\r\n" request))))

(ert-deftest ecoin-llama-test-key-file-with-trailing-newline ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (let ((file (make-temp-file "ecoin-llama-key")))
      (unwind-protect
          (progn
            (with-temp-file file (insert "secret-key\n"))
            (setq ecoin-llama-api-key file)
            (ecoin-llama-test--in-buffer "foo("
              (ecoin--request 'manual)
              (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
              (should (cl-every
                       (lambda (r)
                         (string-match-p "^Authorization: Bearer secret-key\r$"
                                         (plist-get r :head)))
                       ecoin-llama-test--requests))))
        (delete-file file)))))

(ert-deftest ecoin-llama-test-key-function-and-literal ()
  (let ((ecoin-llama-api-key (lambda () "  from-fn  ")))
    (should (equal "from-fn" (ecoin-llama--api-key))))
  (let ((ecoin-llama-api-key "literal-key"))
    (should (equal "literal-key" (ecoin-llama--api-key))))
  (let ((ecoin-llama-api-key "   "))
    (should-not (ecoin-llama--api-key))))

(ert-deftest ecoin-llama-test-key-lookup-ignores-default-directory ()
  ;; A remote `default-directory' would make every request stat a remote host.
  (let ((default-directory "/ecoin-llama-test-nowhere/")
        (ecoin-llama-api-key "sk-literal")
        (seen nil))
    (cl-letf (((symbol-function 'file-readable-p)
               (lambda (f) (push f seen) nil)))
      (should (equal "sk-literal" (ecoin-llama--api-key))))
    (should (equal (list (expand-file-name "sk-literal" "~/")) seen))))

(ert-deftest ecoin-llama-test-bad-keys-are-user-errors ()
  (dolist (key '("kéy" "ke\ny" "ke\r\ny" "\U0001F600"))
    (let ((ecoin-llama-api-key key))
      (should-error (ecoin-llama--api-key) :type 'user-error)
      ;; The message must not leak the key.
      (should-not (string-match-p
                   (regexp-quote key)
                   (cadr (should-error (ecoin-llama--api-key)
                                       :type 'user-error)))))))

(ert-deftest ecoin-llama-test-https-is-a-user-error ()
  (let ((ecoin-llama-url "https://127.0.0.1:8012"))
    (should-error (ecoin-llama--target) :type 'user-error))
  (let ((ecoin-llama-url "ftp://nope"))
    (should-error (ecoin-llama--target) :type 'user-error)))

(ert-deftest ecoin-llama-test-url-parsing ()
  (let* ((ecoin-llama-url "http://localhost:9000/base/")
         (target (ecoin-llama--target)))
    (should (equal "localhost" (ecoin-llama--target-host target)))
    (should (= 9000 (ecoin-llama--target-port target)))
    (should (equal "/base" (ecoin-llama--target-base target))))
  (let* ((ecoin-llama-url "http://[::1]")
         (target (ecoin-llama--target)))
    (should (equal "::1" (ecoin-llama--target-host target)))
    (should (= 80 (ecoin-llama--target-port target)))))

(ert-deftest ecoin-llama-test-non-loopback-warns-once ()
  (let ((ecoin-llama-test--messages nil)
        (ecoin-llama--warned-loopback nil)
        (ecoin-llama-url "http://example.com:8012"))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) ecoin-llama-test--messages))))
      (ecoin-llama--target)
      (ecoin-llama--target)
      (should (= 1 (length ecoin-llama-test--messages)))
      (setq ecoin-llama--warned-loopback nil
            ecoin-llama-test--messages nil
            ecoin-llama-warn-non-loopback nil)
      (ecoin-llama--target)
      (should-not ecoin-llama-test--messages)
      (setq ecoin-llama-warn-non-loopback t
            ecoin-llama-url "http://127.0.0.5:1")
      (ecoin-llama--target)
      (should-not ecoin-llama-test--messages))
    (setq ecoin-llama--warned-loopback nil)))

(defun ecoin-llama-test--http-result (target method path object timeout)
  "Run one request to completion and return its result plist."
  (let (result)
    (ecoin-llama--http target method path object timeout
                       (lambda (r) (setq result r)))
    (ecoin-llama-test--wait (lambda () result) (+ timeout 2))
    result))

(ert-deftest ecoin-llama-test-no-buffers-left-after-success-error-timeout ()
  (let ((handler (lambda (request)
                   (pcase (plist-get request :path)
                     ("/ok" '(:body (:a 1)))
                     ("/err" '(:status 500 :body (:error (:message "boom"))))
                     (_ '(:hang t))))))
    (ecoin-llama-test--with-server handler
      (let ((target (ecoin-llama--target)))
        (should (equal '(:status 200 :body (:a 1))
                       (ecoin-llama-test--http-result target "GET" "/ok" nil 2)))
        (should-not (ecoin-llama-test--http-buffers))
        (should (equal '(:status 500 :body (:error (:message "boom")))
                       (ecoin-llama-test--http-result target "POST" "/err"
                                                      '(:x 1) 2)))
        (should-not (ecoin-llama-test--http-buffers))
        (should (equal '(:error timeout)
                       (ecoin-llama-test--http-result target "GET" "/hang"
                                                      nil 0.2)))
        (should-not (ecoin-llama-test--http-buffers))))))

(ert-deftest ecoin-llama-test-refused-and-closed-without-answer ()
  (let ((handler (lambda (_r) '(:close t))))
    (ecoin-llama-test--with-server handler
      (let ((target (ecoin-llama--target)))
        (should (equal '(:error broken)
                       (ecoin-llama-test--http-result target "GET" "/x" nil 2)))
        (should-not (ecoin-llama-test--http-buffers))
        (ecoin-llama-test--stop)
        (should (equal '(:error refused)
                       (ecoin-llama-test--http-result target "GET" "/x" nil 2)))))))

(ert-deftest ecoin-llama-test-cancel-closes-the-socket-without-callback ()
  (ecoin-llama-test--with-server (lambda (_r) '(:hang t))
    (let* ((target (ecoin-llama--target))
           (called nil)
           (conn (ecoin-llama--http target "GET" "/slow" nil 5
                                    (lambda (_r) (setq called t)))))
      (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
      (ecoin-llama--http-cancel conn)
      (should-not (ecoin-llama-test--http-buffers))
      (should (ecoin-llama-test--wait (lambda () (= 1 ecoin-llama-test--closed))))
      (ecoin-llama-test--settle 0.2)
      (should-not called))))

(ert-deftest ecoin-llama-test-chunked-response ()
  (let ((handler (lambda (_r) '(:hang t))))
    (ecoin-llama-test--with-server handler
      (let* ((target (ecoin-llama--target))
             (result nil))
        (ecoin-llama--http target "GET" "/chunks" nil 2
                           (lambda (r) (setq result r)))
        (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
        (let ((client (car ecoin-llama-test--clients)))
          (process-send-string
           client (concat "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"
                          "5\r\n{\"a\":\r\n2\r\n1}\r\n0\r\n\r\n")))
        (should (ecoin-llama-test--wait (lambda () result)))
        (should (equal '(:status 200 :body (:a 1)) result))))))

(ert-deftest ecoin-llama-test-json-el-fallback-is-equivalent ()
  (let* ((object (list :s "Việt \U0001F600 \"q\"\n" :n 3 :f 0.9 :t t
                       :no :false :list ["a" "b"] :empty []
                       :nested (list :k 1)))
         (native (ecoin-llama--encode-body object))
         (fallback (let ((ecoin-llama--native-json nil))
                     (ecoin-llama--encode-body object))))
    (should-not (multibyte-string-p native))
    (should-not (multibyte-string-p fallback))
    (should (equal (ecoin-llama--parse-json (decode-coding-string native 'utf-8))
                   (ecoin-llama--parse-json
                    (decode-coding-string fallback 'utf-8))))
    (let* ((json "{\"a\":null,\"b\":false,\"c\":[1,{\"d\":\"é\"}],\"e\":{}}")
           (expected (ecoin-llama--parse-json json)))
      (should (equal expected
                     (let ((ecoin-llama--native-json nil))
                       (ecoin-llama--parse-json json))))
      (should (equal '(1 (:d "é")) (plist-get expected :c))))
    (should-not (ecoin-llama--parse-json "not json"))))

(ert-deftest ecoin-llama-test-json-el-fallback-end-to-end ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (let ((ecoin-llama--native-json nil))
      (ecoin-llama-test--in-buffer "# Việt \U0001F600\nfoo("
        (ecoin--request 'manual)
        (should (equal "ghost"
                       (progn (ecoin-llama-test--wait #'ecoin-llama-test--ghost)
                              (ecoin-llama-test--ghost))))
        (should (string-match-p
                 "Việt"
                 (plist-get (ecoin-llama-test--request-json
                             (car (last ecoin-llama-test--requests)))
                            :input_prefix)))))))

;;;; Request body

(ert-deftest ecoin-llama-test-request-body-fields ()
  (let* ((ecoin-llama-slot nil)
         (ecoin-llama--props '(:total_slots 1))
         (job (ecoin-llama--make-job
               :ctx (list :prefix "p\n" :middle "m" :suffix "\ns\n"
                          :n-indent 2)))
         (body (ecoin-llama--request-body job))
         (json (ecoin-llama--parse-json (decode-coding-string
                                         (ecoin-llama--encode-body body)
                                         'utf-8))))
    (should (equal "p\n" (plist-get json :input_prefix)))
    (should (equal "\ns\n" (plist-get json :input_suffix)))
    (should (equal "m" (plist-get json :prompt)))
    (should (equal 2 (plist-get json :n_indent)))
    (should (equal 128 (plist-get json :n_predict)))
    (should (equal 250 (plist-get json :t_max_predict_ms)))
    (should (eq t (plist-get json :cache_prompt)))
    (should (string-match-p "\"stream\":false" (ecoin-llama--encode-body body)))
    (should (null (plist-get json :stream)))
    (should (plist-member json :stream))
    (should (equal '("top_k" "top_p" "infill") (plist-get json :samplers)))
    (should (null (plist-get json :input_extra)))
    (should (plist-member json :input_extra))
    (should (member "timings/prompt_n" (plist-get json :response_fields)))
    (dolist (absent '(:id_slot :n_cmpl :t_max_prompt_ms :n_cache_reuse :stop
                      :model))
      (should-not (plist-member json absent)))
    (should (string-match-p "\"input_extra\":\\[\\]"
                            (ecoin-llama--encode-body body)))))

(ert-deftest ecoin-llama-test-request-body-optional-fields ()
  (let* ((ecoin-llama-slot 0)
         (ecoin-llama-manual-alternatives 3)
         (ecoin-llama--props '(:total_slots 4))
         (ecoin-llama-sampling '(:top_k 10 :stop [] :model "x"
                                 :t_max_prompt_ms 5 :n_cache_reuse 4))
         (ctx (list :prefix "" :middle "" :suffix "\n" :n-indent 0))
         (manual (ecoin-llama--request-body
                  (ecoin-llama--make-job :ctx ctx :manual t)))
         (auto (ecoin-llama--request-body (ecoin-llama--make-job :ctx ctx))))
    (should (= 0 (plist-get manual :id_slot)))
    (should (= 3 (plist-get manual :n_cmpl)))
    (should-not (plist-member auto :n_cmpl))
    (should (= 10 (plist-get manual :top_k)))
    (dolist (absent '(:stop :model :t_max_prompt_ms :n_cache_reuse))
      (should-not (plist-member manual absent)))
    ;; Clamped to the server's slots; one slot means no n_cmpl at all.
    (let ((ecoin-llama--props '(:total_slots 2)))
      (should (= 2 (plist-get (ecoin-llama--request-body
                               (ecoin-llama--make-job :ctx ctx :manual t))
                              :n_cmpl))))
    (let ((ecoin-llama--props '(:total_slots 1)))
      (should-not (plist-member (ecoin-llama--request-body
                                 (ecoin-llama--make-job :ctx ctx :manual t))
                                :n_cmpl)))))

;;;; Server states

(ert-deftest ecoin-llama-test-501-unsupported-then-backoff ()
  (ecoin-llama-test--with-server
      (lambda (r)
        (if (equal (plist-get r :path) ecoin-llama--path-props)
            (list :body ecoin-llama-test--props)
          '(:status 501 :body (:error (:code 501 :type "not_supported_error")))))
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait
               (lambda () (eq ecoin-llama--state 'unsupported))))
      (should (= 1 (length (ecoin-llama-test--messages-matching "no FIM tokens"))))
      (should (equal " ecoin[!]" (ecoin--lighter)))
      (let ((seen (length ecoin-llama-test--requests)))
        (insert "x")
        (ecoin--request 'auto)
        (ecoin-llama-test--settle)
        (should (= seen (length ecoin-llama-test--requests))))
      (should (= 1 (length (ecoin-llama-test--messages-matching "no FIM tokens"))))
      (should (ecoin-llama--in-backoff-p))
      (should (string-match-p "state unsupported" (ecoin-backend-status 'llama))))))

(ert-deftest ecoin-llama-test-manual-bypasses-backoff-and-retries ()
  (ecoin-llama-test--with-server
      (lambda (r)
        (if (equal (plist-get r :path) ecoin-llama--path-props)
            (list :body ecoin-llama-test--props)
          '(:status 501 :body (:error (:code 501)))))
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait
               (lambda () (eq ecoin-llama--state 'unsupported))))
      (let ((before (ecoin-llama-test--count ecoin-llama--path-infill))
            (first-backoff ecoin-llama--backoff))
        (ecoin--request 'manual)
        (should (ecoin-llama-test--wait
                 (lambda () (> (ecoin-llama-test--count ecoin-llama--path-infill)
                               before))))
        (should (ecoin-llama-test--wait
                 (lambda () (null ecoin-llama--inflight))))
        ;; The repeated failure lengthens the backoff, without a second message.
        (should (> ecoin-llama--backoff first-backoff))
        ;; One announcement from the backend, one report of the manual request.
        (should (= 2 (length (ecoin-llama-test--messages-matching
                              "no FIM tokens"))))))))

(ert-deftest ecoin-llama-test-401-unauthorized-clears-on-key-change ()
  (ecoin-llama-test--with-server
      (lambda (r)
        (if (string-match-p "Bearer good" (plist-get r :head))
            (ecoin-llama-test--default-handler r)
          '(:status 401 :body (:error (:code 401)))))
    (setq ecoin-llama-api-key "bad")
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait
               (lambda () (eq ecoin-llama--state 'unauthorized))))
      (should (= 1 (length (ecoin-llama-test--messages-matching
                            "rejected the API key"))))
      (let ((seen (length ecoin-llama-test--requests)))
        (insert "x")
        (ecoin--request 'auto)
        (ecoin-llama-test--settle)
        (should (= seen (length ecoin-llama-test--requests))))
      (setq ecoin-llama-api-key "good")
      (insert "y")
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
      (should (eq 'ready ecoin-llama--state)))))

(ert-deftest ecoin-llama-test-503-loading ()
  (ecoin-llama-test--with-server
      (lambda (_r) '(:status 503 :body (:error (:message "Loading model"))))
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait
               (lambda () (eq ecoin-llama--state 'loading))))
      (should (= 1 (length (ecoin-llama-test--messages-matching
                            "loading a model"))))
      (should (ecoin-llama--in-backoff-p)))))

(ert-deftest ecoin-llama-test-500-is-an-error-with-the-server-message ()
  (ecoin-llama-test--with-server
      (lambda (r)
        (if (equal (plist-get r :path) ecoin-llama--path-props)
            (list :body ecoin-llama-test--props)
          '(:status 500 :body (:error (:message "bad json")))))
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait (lambda () (eq ecoin-llama--state 'error))))
      (should (= 1 (length (ecoin-llama-test--messages-matching
                            "answered 500: bad json")))))))

(ert-deftest ecoin-llama-test-500-context-exceeded-reports-once ()
  (ecoin-llama-test--with-server
      (lambda (r)
        (if (equal (plist-get r :path) ecoin-llama--path-props)
            (list :body ecoin-llama-test--props)
          '(:status 500
            :body (:error (:message "Context size has been exceeded.")))))
    (ecoin-llama-test--in-buffer "foo("
      (dotimes (_ 2)
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
        (insert "x"))
      (should (eq 'ready ecoin-llama--state))
      (should (= 1 (length (ecoin-llama-test--messages-matching
                            "ran out of context")))))))

(ert-deftest ecoin-llama-test-refused-is-down-with-backoff ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--stop)
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait (lambda () (eq ecoin-llama--state 'down))))
      (should (= 1 (length (ecoin-llama-test--messages-matching "unreachable"))))
      (should (equal 2 ecoin-llama--backoff))
      (let ((calls (length ecoin-llama-test--calls)))
        (insert "x")
        (ecoin--request 'auto)
        (ecoin-llama-test--settle 0.1)
        (should (= calls (length ecoin-llama-test--calls))))
      ;; After the backoff a trigger probes again; still one message, longer
      ;; backoff.
      (setq ecoin-llama--backoff-until (- (float-time) 1))
      (insert "y")
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait (lambda () (equal 4 ecoin-llama--backoff))))
      (should (= 1 (length (ecoin-llama-test--messages-matching "unreachable")))))))

(ert-deftest ecoin-llama-test-backoff-doubles-up-to-the-cap ()
  (let ((ecoin-llama--state 'unknown) (ecoin-llama--backoff nil)
        (ecoin-llama--announced nil) (seen nil))
    (cl-letf (((symbol-function 'message) #'ignore))
      (dotimes (_ 8)
        (ecoin-llama--set-state 'down "x")
        (push ecoin-llama--backoff seen)))
    (should (equal '(2 4 8 16 32 60 60 60) (nreverse seen)))
    (ecoin-llama--set-state 'ready)
    (should ecoin-llama--backoff)       ; a probe alone does not reset it
    (should-not ecoin-llama--backoff-until)
    (ecoin-llama--note-success)
    (should-not ecoin-llama--backoff)))

(ert-deftest ecoin-llama-test-sleeping-uses-the-wake-timeout ()
  (ecoin-llama-test--with-server
      (lambda (r)
        (if (equal (plist-get r :path) ecoin-llama--path-props)
            (list :body (plist-put (copy-sequence ecoin-llama-test--props)
                                   :is_sleeping t))
          '(:delay 0.3 :body (:content "ghost"))))
    (let ((ecoin-llama-wake-timeout 77))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait
                 (lambda () (eq ecoin-llama--state 'sleeping))))
        (should (equal " ecoin[z]" (ecoin--lighter)))
        (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
        (should (equal '(77) (mapcar #'cadr (seq-filter
                                             (lambda (c)
                                               (equal (car c) ecoin-llama--path-infill))
                                             ecoin-llama-test--calls))))
        (should (= 1 (length (ecoin-llama-test--messages-matching "waking"))))
        (should (eq 'ready ecoin-llama--state))
        (should (equal " ecoin" (ecoin--lighter)))))))

(ert-deftest ecoin-llama-test-timeout-probes-and-is-not-down ()
  (let ((infills 0))
    (ecoin-llama-test--with-server
        (lambda (r)
          (cond ((equal (plist-get r :path) ecoin-llama--path-props)
                 (list :body ecoin-llama-test--props))
                (t (cl-incf infills) '(:hang t))))
      (let ((ecoin-llama-request-timeout 1))
        (ecoin-llama-test--in-buffer "foo("
          (ecoin--request 'manual)
          (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
          (should (= 1 infills))
          ;; Probe before the request and the probe after the timeout.
          (should (= 2 (ecoin-llama-test--count ecoin-llama--path-props)))
          (should (eq 'ready ecoin-llama--state))
          (should-not (ecoin-llama-test--messages-matching "unreachable")))))))

(ert-deftest ecoin-llama-test-idle-return-wakes-without-unreachable ()
  (ecoin-llama-test--with-server
      (lambda (r)
        (if (equal (plist-get r :path) ecoin-llama--path-props)
            (list :body (plist-put (copy-sequence ecoin-llama-test--props)
                                   :is_sleeping t))
          '(:delay 1.5 :body (:content "ghost"))))
    (let ((ecoin-llama-request-timeout 1)
          (ecoin-llama-wake-timeout 5))
      (ecoin-llama-test--in-buffer "foo("
        ;; Healthy long ago: the server has gone to sleep since.
        (setq ecoin-llama--state 'ready
              ecoin-llama--last-ok (- (float-time)
                                      (* 2 ecoin-llama-reprobe-after)))
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
        (should (equal "ghost" (ecoin-llama-test--ghost)))
        (should-not (ecoin-llama-test--messages-matching "unreachable"))
        (should (= 1 (length (ecoin-llama-test--messages-matching "waking"))))
        (should (= 1 (ecoin-llama-test--count ecoin-llama--path-props)))
        (should (equal '(5) (mapcar #'cadr (seq-filter
                                            (lambda (c)
                                              (equal (car c) ecoin-llama--path-infill))
                                            ecoin-llama-test--calls))))))))

(ert-deftest ecoin-llama-test-recent-contact-skips-the-probe ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--in-buffer "foo("
      (ecoin-llama-test--prime-ready)
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
      (should (= 0 (ecoin-llama-test--count ecoin-llama--path-props)))
      (should (= 1 (ecoin-llama-test--count ecoin-llama--path-infill))))))

(ert-deftest ecoin-llama-test-restart-resets-state-and-backoff ()
  (let ((ecoin-llama--warned-loopback t))
    (cl-letf (((symbol-function 'message) #'ignore))
      (ecoin-llama--set-state 'down "x")
      (should ecoin-llama--backoff-until)
      (ecoin-backend-restart 'llama)
      (should (eq 'unknown ecoin-llama--state))
      (should-not ecoin-llama--backoff-until)
      (should-not (ecoin-llama--in-backoff-p))
      (should ecoin-llama--warned-loopback))))

(ert-deftest ecoin-llama-test-config-error-is-reported-once ()
  (let ((ecoin-llama-url "https://127.0.0.1:1")
        (ecoin-llama-test--messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) ecoin-llama-test--messages))))
      (ecoin-llama--reset)
      (ecoin-llama-test--in-buffer "foo("
        (dotimes (_ 3)
          (ecoin--request 'auto))
        (should (= 1 (length ecoin-llama-test--messages)))
        (should (eq 'error ecoin-llama--state))
        (should (equal " ecoin[!]" (ecoin--lighter)))
        (should (string-match-p "ecoin\\[!\\]"
                                (ecoin-llama-test--rendered-lighter)))
        ;; A manual trigger signals, and the core shows the error.
        (ecoin--request 'manual)
        (should (= 2 (length ecoin-llama-test--messages)))
        (setq ecoin-llama-url "http://127.0.0.1:1")
        (ecoin--request 'auto)
        (should-not ecoin-llama--config-failed)
        (ecoin-llama--reset)))))

;; `format-mode-line' returns "" in batch mode, so evaluate the :eval entry the
;; mode registered in `minor-mode-alist' by hand.
(defun ecoin-llama-test--rendered-lighter ()
  "The text of `ecoin-mode's entry in `minor-mode-alist' for this buffer."
  (pcase (cadr (assq 'ecoin-mode minor-mode-alist))
    (`(:eval ,form) (eval form t))))

(ert-deftest ecoin-llama-test-lighter-reaches-the-mode-line ()
  (ecoin-llama-test--in-buffer "foo("
    (setq ecoin-llama--state 'down)
    (should (string-match-p "ecoin\\[!\\]" (ecoin-llama-test--rendered-lighter)))
    (setq ecoin-llama--state 'ready)
    (should-not (string-match-p "ecoin\\[" (ecoin-llama-test--rendered-lighter)))
    (ecoin-llama--reset)))

(ert-deftest ecoin-llama-test-status-and-mode-line ()
  (ecoin-llama--reset)
  (let ((ecoin-llama-url "http://127.0.0.1:1"))
    (setq ecoin-llama--props '(:total_slots 1 :model_alias "m1")
          ecoin-llama--state 'ready)
    (let ((status (ecoin-backend-status 'llama)))
      (should (string-match-p "backend llama" status))
      (should (string-match-p "state ready" status))
      (should (string-match-p "http://127.0.0.1:1" status))
      (should (string-match-p "model m1" status))
      (should (string-match-p "slots 1" status))
      (should (string-match-p "last error none" status))
      (should (string-match-p "backoff none" status))))
  (let ((ecoin-backend 'llama))
    (dolist (case '((ready . " ecoin") (unknown . " ecoin") (loading . " ecoin")
                    (sleeping . " ecoin[z]") (down . " ecoin[!]")
                    (error . " ecoin[!]") (unsupported . " ecoin[!]")
                    (unauthorized . " ecoin[!]")))
      (setq ecoin-llama--state (car case))
      (should (equal (cdr case) (ecoin--lighter)))))
  (ecoin-llama--reset))

(ert-deftest ecoin-llama-test-capabilities ()
  (should (plist-get (ecoin-backend-capabilities 'llama) :trigger-on-move)))

(ert-deftest ecoin-llama-test-the-default-backend-is-llama ()
  (should (eq 'llama (default-value 'ecoin-backend)))
  (should (eq 'ecoin-llama (ecoin--backend-get 'llama :feature))))

;;;; Gating, single flight, cancellation

(ert-deftest ecoin-llama-test-line-suffix-regexp ()
  (dolist (ok '("" ")" ");" "\"]:" "  )  " "}," "'}" " ;"))
    (should (string-match-p ecoin-llama-line-suffix-regexp ok)))
  (dolist (bad '("foo)" "x" ") x" "foo" "a;"))
    (should-not (string-match-p ecoin-llama-line-suffix-regexp bad))))

(ert-deftest ecoin-llama-test-auto-needs-a-matching-line-suffix ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--in-buffer "foo(bar)"
      (ecoin-llama-test--prime-ready)
      (goto-char 5)                     ; before "bar)"
      (ecoin--request 'auto)
      (ecoin-llama-test--settle)
      (should-not ecoin-llama-test--requests)
      ;; Manual ignores the gate.
      (ecoin--request 'manual)
      (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
      (should (= 1 (ecoin-llama-test--count ecoin-llama--path-infill))))))

(ert-deftest ecoin-llama-test-three-triggers-in-flight-give-one-follow-up ()
  (let ((n 0))
    (ecoin-llama-test--with-server
        (lambda (_r) (cl-incf n) (list :delay 0.3 :body `(:content ,(format "r%d" n))))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-llama-test--prime-ready)
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
        (dotimes (_ 3)
          (insert "a")
          (ecoin--request 'auto))
        (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
        ;; The first answer was for an older context and is not shown.
        (should (equal "r2" (ecoin-llama-test--ghost)))
        (ecoin-llama-test--settle)
        (should (= 2 (ecoin-llama-test--count ecoin-llama--path-infill)))
        (should-not ecoin-llama--queued)
        (should-not ecoin-llama--inflight)))))

(ert-deftest ecoin-llama-test-trigger-in-another-buffer-cancels-the-request ()
  (let ((n 0))
    (ecoin-llama-test--with-server
        (lambda (_r) (cl-incf n)
          (if (= n 1) '(:hang t) '(:body (:content "second"))))
      (ecoin-llama-test--prime-ready)
      (let ((ecoin-backend 'llama) (a (generate-new-buffer " a"))
            (b (generate-new-buffer " b")))
        (unwind-protect
            (progn
              (with-current-buffer a (insert "aaa(") (ecoin-mode 1)
                                   (ecoin--request 'auto))
              (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
              (with-current-buffer b
                (insert "bbb(") (ecoin-mode 1)
                (ecoin--request 'auto)
                (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
                (should (equal "second" (ecoin-llama-test--ghost))))
              (should (= 1 ecoin-llama-test--closed)))
          (dolist (buf (list a b))
            (with-current-buffer buf (ecoin-mode -1))
            (kill-buffer buf)))))))

(ert-deftest ecoin-llama-test-far-trigger-cancels-but-near-one-does-not ()
  (let ((n 0) (ecoin-llama-n-suffix 2))
    (ecoin-llama-test--with-server
        (lambda (_r) (cl-incf n)
          (if (<= n 2) '(:hang t) '(:body (:content "third"))))
      (ecoin-llama-test--in-buffer (mapconcat #'identity
                                              (make-list 10 "line(") "\n")
        (ecoin-llama-test--prime-ready)
        (goto-char (point-min)) (end-of-line)
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
        ;; One line away: the request is kept; the new one waits.
        (forward-line 1) (end-of-line)
        (ecoin--request 'auto)
        (ecoin-llama-test--settle 0.1)
        (should (= 0 ecoin-llama-test--closed))
        (should ecoin-llama--queued)
        ;; Far away: the request in flight is closed.
        (goto-char (point-max))
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () (= 1 ecoin-llama-test--closed))))
        (should (ecoin-llama-test--wait (lambda () (>= n 2))))))))

(ert-deftest ecoin-llama-test-disabling-the-mode-cancels-the-request ()
  (ecoin-llama-test--with-server (lambda (_r) '(:hang t))
    (ecoin-llama-test--prime-ready)
    (let ((ecoin-backend 'llama))
      (with-temp-buffer
        (insert "foo(")
        (ecoin-mode 1)
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
        (ecoin-mode -1)
        (should-not ecoin-llama--inflight)
        (should (ecoin-llama-test--wait (lambda () (= 1 ecoin-llama-test--closed))))))))

(ert-deftest ecoin-llama-test-killing-the-buffer-cancels-the-request ()
  (ecoin-llama-test--with-server (lambda (_r) '(:hang t))
    (ecoin-llama-test--prime-ready)
    (let ((ecoin-backend 'llama) (buf (generate-new-buffer " k")))
      (with-current-buffer buf
        (insert "foo(")
        (ecoin-mode 1)
        (ecoin--request 'auto))
      (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
      (kill-buffer buf)
      (should-not ecoin-llama--inflight)
      (should (ecoin-llama-test--wait (lambda () (= 1 ecoin-llama-test--closed)))))))

(ert-deftest ecoin-llama-test-a-reply-for-a-moved-point-is-dropped ()
  (ecoin-llama-test--with-server
      (lambda (_r) '(:delay 0.2 :body (:content "late")))
    (ecoin-llama-test--prime-ready)
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
      (insert "x")
      (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight)))
      (should-not (ecoin-llama-test--ghost)))))

(ert-deftest ecoin-llama-test-whitespace-line-is-not-dedented-twice ()
  (ecoin-llama-test--with-server
      (lambda (r)
        (if (equal (plist-get r :path) ecoin-llama--path-props)
            (list :body ecoin-llama-test--props)
          '(:body (:content "        return 1\n"))))
    (ecoin-llama-test--in-buffer "def f():\n    "
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
      (should (equal "    return 1" (ecoin-llama-test--ghost)))
      (ecoin-accept)
      (should (equal "def f():\n        return 1" (buffer-string))))))

(ert-deftest ecoin-llama-test-manual-alternatives-are-cycled ()
  (ecoin-llama-test--with-server
      (lambda (r)
        (if (equal (plist-get r :path) ecoin-llama--path-props)
            (list :body (plist-put (copy-sequence ecoin-llama-test--props)
                                   :total_slots 4))
          '(:body [(:content "one") (:content "two") (:content "one ")
                   (:content "")])))
    (ecoin-llama-test--in-buffer "x = "
      (ecoin--request 'manual)
      (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
      (should (= 3 (plist-get (ecoin-llama-test--request-json
                               (car (last ecoin-llama-test--requests)))
                              :n_cmpl)))
      (should (equal "one" (ecoin-llama-test--ghost)))
      (ecoin-next)
      (should (equal "two" (ecoin-llama-test--ghost)))
      (ecoin-next)
      (should (equal "one" (ecoin-llama-test--ghost))))))

;;;; Context

(defmacro ecoin-llama-test--context (content &rest body)
  "Run BODY in a buffer holding CONTENT; a \"|\" in it marks point."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,content)
     (goto-char (point-min))
     (search-forward "|")
     (delete-char -1)
     (let ((ctx (ecoin-llama--context)))
       (ignore ctx)
       ,@body)))

(ert-deftest ecoin-llama-test-context-line-windows ()
  (let ((ecoin-llama-n-prefix 2) (ecoin-llama-n-suffix 2))
    (ecoin-llama-test--context "l1\nl2\nl3\nl4\nl|5\nl6\nl7\nl8\n"
      (should (equal "l3\nl4\n" (plist-get ctx :prefix)))
      (should (equal "l" (plist-get ctx :middle)))
      (should (equal "5\nl6\nl7\n" (plist-get ctx :suffix))))))

(ert-deftest ecoin-llama-test-context-indent-and-middle ()
  (ecoin-llama-test--context "x\n    foo(|\ny"
    (should (equal "    foo(" (plist-get ctx :middle)))
    (should (= 4 (plist-get ctx :n-indent)))
    (should (equal "x\n" (plist-get ctx :prefix)))
    (should (equal "\ny\n" (plist-get ctx :suffix))))
  (ecoin-llama-test--context "\t\tfoo|"
    (should (= 2 (plist-get ctx :n-indent)))))

(ert-deftest ecoin-llama-test-context-whitespace-only-line ()
  (ecoin-llama-test--context "x\n    |\ny\n"
    (should (equal "" (plist-get ctx :middle)))
    (should (= 0 (plist-get ctx :n-indent)))
    (should (equal "\ny\n" (plist-get ctx :suffix))))
  (ecoin-llama-test--context "x\n  | \ny\n"
    (should (equal "" (plist-get ctx :middle)))
    (should (equal " \ny\n" (plist-get ctx :suffix)))))

(ert-deftest ecoin-llama-test-context-uses-the-widened-buffer ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\nfive")
    (goto-char (point-min))
    (forward-line 2)
    (end-of-line)
    (narrow-to-region (line-beginning-position) (point))
    (let ((ctx (ecoin-llama--context)))
      (should (equal "one\ntwo\n" (plist-get ctx :prefix)))
      (should (equal "three" (plist-get ctx :middle)))
      (should (equal "\nfour\nfive\n" (plist-get ctx :suffix))))
    (should (buffer-narrowed-p))))

(ert-deftest ecoin-llama-test-context-buffer-edges ()
  (ecoin-llama-test--context "|abc"
    (should (equal "" (plist-get ctx :prefix)))
    (should (equal "" (plist-get ctx :middle)))
    (should (equal "abc\n" (plist-get ctx :suffix))))
  (ecoin-llama-test--context "abc\n|"
    (should (equal "abc\n" (plist-get ctx :prefix)))
    (should (equal "\n" (plist-get ctx :suffix))))
  (ecoin-llama-test--context "abc|"
    (should (stringp (plist-get ctx :suffix)))
    (should (equal "\n" (plist-get ctx :suffix))))
  (with-temp-buffer
    (should (equal "\n" (plist-get (ecoin-llama--context) :suffix)))))

(ert-deftest ecoin-llama-test-context-char-caps-cut-at-line-boundaries ()
  (let ((ecoin-llama-max-prefix-chars 5))
    (ecoin-llama-test--context "aaaa\nbbbb\ncccc\nx|"
      (should (equal "cccc\n" (plist-get ctx :prefix)))))
  (let ((ecoin-llama-max-prefix-chars 7))
    (ecoin-llama-test--context "aaaa\nbbbb\ncccc\nx|"
      (should (equal "cccc\n" (plist-get ctx :prefix)))))
  (let ((ecoin-llama-max-prefix-chars 3))
    (ecoin-llama-test--context "aaaa\nbbbb\ncccc\nx|"
      (should (equal "" (plist-get ctx :prefix)))))
  (let ((ecoin-llama-max-suffix-chars 11))
    (ecoin-llama-test--context "x|\naaaa\nbbbb\ncccc\n"
      (should (equal "\naaaa\nbbbb\n" (plist-get ctx :suffix)))))
  (let ((ecoin-llama-max-suffix-chars 2))
    (ecoin-llama-test--context "x|\naaaa\nbbbb\n"
      (should (equal "\n" (plist-get ctx :suffix))))))

(ert-deftest ecoin-llama-test-context-is-fast-in-a-big-buffer ()
  (with-temp-buffer
    (dotimes (_ 20000) (insert "some line of code here\n"))
    (let ((start (float-time)))
      (dotimes (_ 20) (ecoin-llama--context))
      (should (< (- (float-time) start) 1.0)))))

;;;; Post-processing

(defun ecoin-llama-test--post (buffer content)
  "Post-process CONTENT in a temp BUFFER whose \"|\" marks point; return the text."
  (with-temp-buffer
    (insert buffer)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (car (ecoin-llama--postprocess-replace content))))

(defconst ecoin-llama-test--post-cases
  '(;; Rule 1: control tokens that leaked into the content.
    ("x = |" "1<|endoftext|>" "1")
    ("x = |" "a<|file_sep|>b<|fim_middle|>c<|im_end|>" "abc")
    ("x = |" "foo<|cursor|>bar" "foobar")
    ("x = |" "<|endoftext|>" nil)
    ;; Rule 2: trailing blank lines and whitespace, empty result.
    ("x = |" "1  \n\n  \n" "1")
    ("x = |" "a\n  b   \n\n" "a\n  b")
    ("x = |" "\n\n" nil)
    ("x = |" "" nil)
    ("f(|" "\n    bar\n" "\n    bar")
    ;; Rule 3: indentation already before point on a whitespace-only line.
    ("def f():\n    |" "        return 1" "    return 1")
    ("    |" "  x" "x")
    ("\t|" "\t\ty" "\ty")
    ("def f():\n    |" "return 1" "return 1")
    ;; Rule 4a: a single line that is the text after point.
    ("f(|)" ")" nil)
    ("f(|)" " )" nil)
    ("f(|)" "a)" "a")
    ;; Rule 4b: empty first line and the following lines are in the buffer.
    ("a|\nb\nc" "\nb\nc" nil)
    ("a|\nb\nc" "\nb\nd" "\nb\nd")
    ;; Rule 4c: the suggestion rewrites the next non-blank line.
    ("    |\n\n    foo" "foo" nil)
    ("    |\n    foo\nbarbaz" "foo\nbar" nil)
    ("    |\n    foo\nbar\nbaz" "foo\nbar\nbaz" nil)
    ("    |\n    foo\nbar\nbaz" "foo\nbar\nqux" "foo\nbar\nqux")
    ("    |\n    foo" "fox" "fox")
    ;; Rule 5: repetition.
    ("|" "a\nb\nb\nc" "a\nb")
    ("|" "a\n\n\nb" "a\n\n\nb")
    ("|" "x\nabcabcabcabcabcabcabc" nil)
    ("|" "0123456789012345678901234567890123456789" nil)
    ("|" "abcabcabc" "abcabcabc")
    ;; Rule 6: text after point keeps only the first line, minus the closers.
    ("f(|)" "a, b)\nnext" "a, b")
    ("f(|)" "a, b" "a, b")
    ("f(|) # c" "1\n2" "1")
    ("f(|)" "\nfoo" nil)
    ("f(|);" "x);" "x")
    ;; Rule 7: closers the buffer already has.
    ("if (x) {\n    |\n}\n" "foo();\n}" "foo();")
    ("if (x) {\n    |\n}\n" "foo();\n  }" "foo();\n  }")
    ("x {\n|\n\n}\n" "a\n\n}" "a")
    ("f(|\n)" "a,\n b\n)" "a,\n b")
    ("do\n  |\nend\n" "work\nend" "work")
    ("do\n  |\nend\nend\n" "work\nend" "work")
    ("x\n  |\n  }\n}\n" "a\n  }\n}" "a")
    ("do\n  |\nfoo\n" "work\nend" "work\nend")
    ;; Nothing special: multi-line text passes through.
    ("def f():\n    |" "a = 1\n    b = 2" "a = 1\n    b = 2"))
  "(BUFFER CONTENT EXPECTED) for the post-processing rules.")

(ert-deftest ecoin-llama-test-postprocess-rules ()
  (dolist (case ecoin-llama-test--post-cases)
    (pcase-let ((`(,buffer ,content ,expected) case))
      (should (equal expected (ecoin-llama-test--post buffer content))))))

(defconst ecoin-llama-test--replace-cases
  '(;; Auto-paired closers the suggestion already carries are replaced.
    ("feat(|)" "doom): ecoin" "doom): ecoin" t)
    ("s = \"|\"" "foo\", bar" "foo\", bar" t)
    ;; The existing closer closes the suggestion's opener.
    ("f(|)" "a(b)" "a(b)" nil)
    ("f(|)" "a" "a" nil)
    ("s = \"|\"" "foo" "foo" nil)
    ;; The existing trim handles these.
    ("f(|)" "a, b)" "a, b" nil)
    ("f(|)" "a(b))" "a(b)" nil)
    ("s = \"|\"" "foo\"" "foo" nil)
    ;; Text after point that is not closers is never replaced.
    ("f(|) + g(x)" "doom)" "doom)" nil)
    ("(|) x" "a)" "a)" nil)
    ;; Nor is a closer whose opener is on a line above.
    ("f(a,\n  b=|)" "1" "1" nil)
    ("f(\"a\n x = |\")" "one + two" "one + two" nil)
    ("f(|)" "\nfoo" nil nil))
  "(BUFFER CONTENT TEXT REPLACE) for what accepting inserts and replaces.")

(ert-deftest ecoin-llama-test-postprocess-replaces-autopaired-closers ()
  (dolist (case ecoin-llama-test--replace-cases)
    (pcase-let ((`(,buffer ,content ,text ,replace) case))
      (with-temp-buffer
        (insert buffer)
        (goto-char (point-min))
        (search-forward "|")
        (delete-char -1)
        (let ((res (ecoin-llama--postprocess-replace content)))
          (should (equal text (car res)))
          (should (eq replace (and (cdr res) t))))))))

(ert-deftest ecoin-llama-test-items-end-is-the-line-end-when-replacing ()
  (with-temp-buffer
    (insert "a\nfeat()\nb")
    (goto-char 8)
    (let ((items (ecoin-llama--items '("doom): x" "other"))))
      (should (= 9 (ecoin-item-end (car items))))
      (should (= 9 (line-end-position)))
      (should (null (ecoin-item-end (cadr items)))))))

(ert-deftest ecoin-llama-test-typed-through-hit-gets-the-end ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer (lambda (_) "doom): ecoin"))
    (ecoin-llama-test--in-buffer "feat()"
      (goto-char 6)
      (should (equal "doom): ecoin" (ecoin-llama-test--show)))
      (should (= (point-max) (ecoin-item-end
                              (overlay-get ecoin--overlay 'ecoin-item))))
      (ecoin-dismiss)
      (insert "d")
      (ecoin--request 'auto)
      (should (equal "oom): ecoin" (ecoin-llama-test--ghost)))
      (should (= 1 (ecoin-llama-test--infills)))
      (should (= (point-max) (ecoin-item-end
                              (overlay-get ecoin--overlay 'ecoin-item)))))))

(ert-deftest ecoin-llama-test-items-drop-empties-and-duplicates ()
  (with-temp-buffer
    (insert "x = ")
    (let ((items (ecoin-llama--items '("a" "a " "b" "" "<|endoftext|>" "a"))))
      (should (equal '("a" "b") (mapcar #'ecoin-item-text items)))
      (should (cl-every (lambda (i) (null (ecoin-item-end i))) items))
      (should (cl-every (lambda (i) (eq 'llama (ecoin-item-backend i))) items)))))

(ert-deftest ecoin-llama-test-contents-of-a-response ()
  (should (equal '("a") (ecoin-llama--contents '(:content "a" :stop_type "eos"))))
  (should (equal '("a" "b") (ecoin-llama--contents '((:content "a") (:content "b")))))
  (should-not (ecoin-llama--contents nil))
  (should-not (ecoin-llama--contents '(:content nil))))

;;;; Availability (for the fallback)

(defmacro ecoin-llama-test--no-traffic (&rest body)
  "Run BODY with the state reset, failing the test if anything is sent."
  `(let ((ecoin-llama-url "http://127.0.0.1:1") (ecoin-llama-api-key nil))
     (ecoin-llama--reset)
     (unwind-protect
         (cl-letf (((symbol-function 'ecoin-llama--http)
                    (lambda (&rest _) (ert-fail "available-p sent a request")))
                   ((symbol-function 'make-network-process)
                    (lambda (&rest _) (ert-fail "available-p opened a socket"))))
           ,@body)
       (ecoin-llama--reset))))

(ert-deftest ecoin-llama-test-available-p-fresh-and-ready-are-available ()
  (ecoin-llama-test--no-traffic
   (should (ecoin-backend-available-p 'llama))
   (ecoin-llama-test--prime-ready)
   (should (ecoin-backend-available-p 'llama))
   (should-not (featurep 'ecoin-copilot))))

(ert-deftest ecoin-llama-test-available-p-sleeping-is-available ()
  (ecoin-llama-test--no-traffic
   (setq ecoin-llama--state 'sleeping)
   (should (ecoin-backend-available-p 'llama))))

(ert-deftest ecoin-llama-test-available-p-failure-states-wait-for-the-backoff ()
  (ecoin-llama-test--no-traffic
   (dolist (state ecoin-llama--failure-states)
     (setq ecoin-llama--state state
           ecoin-llama--backoff-until (+ (float-time) 30))
     (should-not (ecoin-backend-available-p 'llama))
     (should (ecoin-backend-unavailable-reason 'llama))
     (setq ecoin-llama--backoff-until (- (float-time) 1))
     (should (ecoin-backend-available-p 'llama)))))

(ert-deftest ecoin-llama-test-available-p-config-error-clears-once-fixed ()
  (ecoin-llama-test--no-traffic
   (let ((ecoin-llama-url "ftp://nowhere"))
     (ecoin-llama--config-error "ecoin: bad url")
     (should-not (ecoin-backend-available-p 'llama))
     (should (equal "configuration error"
                    (ecoin-backend-unavailable-reason 'llama))))
   (let ((ecoin-llama-url "http://127.0.0.1:1"))
     (should (ecoin-backend-available-p 'llama))
     (should-not ecoin-llama--config-failed))))

;;;; Cache, typed-through reuse, prefetch

(defun ecoin-llama-test--answer (fn)
  "Handler: a healthy /props; /infill gets the answer FN gives for its body.
FN returns a content string or a full reply plist."
  (lambda (r)
    (if (equal (plist-get r :path) ecoin-llama--path-props)
        (list :body ecoin-llama-test--props)
      (let ((spec (funcall fn (ecoin-llama-test--request-json r))))
        (if (stringp spec) (list :body (list :content spec)) spec)))))

(defun ecoin-llama-test--infills ()
  "Number of /infill requests the server has seen."
  (ecoin-llama-test--count ecoin-llama--path-infill))

(defun ecoin-llama-test--show (&optional trigger)
  "Request at point and wait for the ghost; return it."
  (ecoin--request (or trigger 'auto))
  (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
  (ecoin-llama-test--ghost))

(ert-deftest ecoin-llama-test-cache-exact-hit-sends-nothing ()
  (ecoin-llama-test--with-server (ecoin-llama-test--answer (lambda (_) "foo()"))
    (ecoin-llama-test--in-buffer "x = "
      (should (equal "foo()" (ecoin-llama-test--show)))
      (ecoin-dismiss)
      (ecoin--request 'auto)
      ;; Synchronous: no waiting for the event loop.
      (should (equal "foo()" (ecoin-llama-test--ghost)))
      (should (= 1 (ecoin-llama-test--infills))))))

(ert-deftest ecoin-llama-test-cache-typed-through-returns-the-remainder ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer (lambda (_) "foo(bar, baz)"))
    (ecoin-llama-test--in-buffer "x = "
      (ecoin-llama-test--show)
      (ecoin-dismiss)
      (insert "foo(b")
      (ecoin--request 'auto)
      (should (equal "ar, baz)" (ecoin-llama-test--ghost)))
      (should (= 1 (ecoin-llama-test--infills)))
      ;; Typing something else is a miss.
      (ecoin-dismiss)
      (insert "q")
      (ecoin--request 'auto)
      (ecoin-llama-test--settle 0.1)
      (should (= 2 (ecoin-llama-test--infills))))))

(ert-deftest ecoin-llama-test-cache-typed-through-longest-remainder-wins ()
  (let ((buffer-text "x = "))
    (ecoin-llama-test--with-server (ecoin-llama-test--answer (lambda (_) ""))
      (ecoin-llama-test--in-buffer buffer-text
        (let ((ctx (ecoin-llama--context)))
          (ecoin-llama--cache-store ctx '("abcdef")))
        (insert "a")
        (let ((ctx (ecoin-llama--context)))
          (ecoin-llama--cache-store ctx '("bcdefghij")))
        (insert "bc")
        (ecoin--request 'auto)
        ;; From "x = a": "bcdefghij" minus "bc"; from "x = ": "abcdef" minus
        ;; "abc".
        (should (equal "defghij" (ecoin-llama-test--ghost)))
        (should-not ecoin-llama-test--requests)))))

(ert-deftest ecoin-llama-test-cache-shifted-prefix-keys-hit-after-a-newline ()
  (let ((ecoin-llama-n-prefix 3))
    (ecoin-llama-test--with-server
        (ecoin-llama-test--answer (lambda (_) "foo\nbar"))
      (ecoin-llama-test--in-buffer "l1\nl2\nl3\nl4\nx = "
        (ecoin-llama-test--show)
        (ecoin-dismiss)
        ;; The newline moves the 3-line prefix window down by a line, so the
        ;; old context only matches through its key without the first line.
        (insert "foo\n")
        (ecoin--request 'auto)
        (should (equal "bar" (ecoin-llama-test--ghost)))
        (should (= 1 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-cache-stores-the-shifted-keys ()
  (let ((ctx '(:prefix "a\nb\nc\nd\ne\n" :middle "m" :suffix "\n")))
    (ecoin-llama--reset)
    (ecoin-llama--cache-store ctx '("x"))
    (should (= 4 (hash-table-count ecoin-llama--cache)))
    (dolist (prefix '("a\nb\nc\nd\ne\n" "b\nc\nd\ne\n" "c\nd\ne\n" "d\ne\n"))
      (should (ecoin-llama--cache-has-p
               (list :prefix prefix :middle "m" :suffix "\n"))))
    (should-not (ecoin-llama--cache-has-p
                 '(:prefix "e\n" :middle "m" :suffix "\n")))
    (ecoin-llama--reset)))

(ert-deftest ecoin-llama-test-cache-keeps-three-deduplicated-contents ()
  (ecoin-llama--reset)
  (let ((ctx '(:prefix "" :middle "m" :suffix "\n")))
    (ecoin-llama--cache-store ctx '("a" "b" "a"))
    (ecoin-llama--cache-store ctx '("c" "d"))
    (let ((entries (gethash (ecoin-llama--cache-key "" "\n") ecoin-llama--cache)))
      (should (equal '("c" "d" "a") (cdr (assoc "m" entries)))))
    ;; An empty answer is an answer: asking again would give the same.
    (ecoin-llama--cache-store '(:prefix "x" :middle "n" :suffix "\n") '(""))
    (should (= 2 (hash-table-count ecoin-llama--cache)))
    (ecoin-llama--cache-store '(:prefix "y" :middle "o" :suffix "\n") nil)
    (should (= 2 (hash-table-count ecoin-llama--cache))))
  (ecoin-llama--reset))

(ert-deftest ecoin-llama-test-cache-lru-evicts-the-oldest ()
  (let ((ecoin-llama-cache-size 2))
    (ecoin-llama--reset)
    ;; Distinct prefixes without newlines: one key each, no shifted keys.
    (cl-flet ((ctx (p) (list :prefix p :middle "m" :suffix "\n")))
      (ecoin-llama--cache-store (ctx "pa") '("1"))
      (ecoin-llama--cache-store (ctx "pb") '("2"))
      ;; A lookup makes "pa" the most recently used.
      (should (ecoin-llama--cache-lookup (ctx "pa")))
      (ecoin-llama--cache-store (ctx "pc") '("3"))
      (should (ecoin-llama--cache-has-p (ctx "pa")))
      (should-not (ecoin-llama--cache-has-p (ctx "pb")))
      (should (ecoin-llama--cache-has-p (ctx "pc")))
      (should (= 2 (hash-table-count ecoin-llama--cache)))
      (should (= 2 (length ecoin-llama--cache-order))))
    (ecoin-llama--reset)))

(ert-deftest ecoin-llama-test-cache-stale-responses-are-cached ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer (lambda (_) '(:delay 0.2 :body (:content "late"))))
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
      ;; The user moves on before the answer comes.
      (insert "x")
      (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
      (should-not (ecoin-llama-test--ghost))
      (delete-char -1)
      (ecoin--request 'auto)
      (should (equal "late" (ecoin-llama-test--ghost)))
      (should (= 1 (ecoin-llama-test--infills))))))

(ert-deftest ecoin-llama-test-cache-detached-responses-are-cached ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer (lambda (_) '(:delay 0.2 :body (:content "late"))))
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
      (ecoin--cancel-pending)
      (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
      (should-not (ecoin-llama-test--ghost))
      (ecoin--request 'auto)
      (should (equal "late" (ecoin-llama-test--ghost)))
      (should (= 1 (ecoin-llama-test--infills))))))

(ert-deftest ecoin-llama-test-cache-manual-bypasses-it ()
  (let ((n 0))
    (ecoin-llama-test--with-server
        (ecoin-llama-test--answer (lambda (_) (format "r%d" (cl-incf n))))
      (ecoin-llama-test--in-buffer "x = "
        (should (equal "r1" (ecoin-llama-test--show)))
        (ecoin-dismiss)
        (should (equal "r2" (ecoin-llama-test--show 'manual)))
        (should (= 2 (ecoin-llama-test--infills)))
        ;; The manual answer is cached for the next automatic request.
        (ecoin-dismiss)
        (ecoin--request 'auto)
        (should (equal "r2" (ecoin-llama-test--ghost)))
        (should (= 2 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-cache-hit-works-while-the-server-is-down ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer (lambda (_) "foo()"))
    (ecoin-llama-test--in-buffer "x = "
      (ecoin-llama-test--show)
      (ecoin-dismiss)
      (ecoin-llama--set-state 'down "down")
      (ecoin--request 'auto)
      (should (equal "foo()" (ecoin-llama-test--ghost))))))

(defconst ecoin-llama-test--prefetch-ms 500
  "The `t_max_predict_ms' a prefetch request must carry.")

(defun ecoin-llama-test--prefetch-answer (user-content prefetch-content
                                                        &optional delay)
  "Handler answering USER-CONTENT to user requests, PREFETCH-CONTENT to prefetches.
The prefetch answer comes DELAY seconds late."
  (ecoin-llama-test--answer
   (lambda (body)
     (if (equal (plist-get body :t_max_predict_ms) ecoin-llama-test--prefetch-ms)
         (list :delay (or delay 0) :body (list :content prefetch-content))
       user-content))))

(ert-deftest ecoin-llama-test-prefetch-sends-the-as-if-accepted-request-once ()
  (let ((ecoin-llama-prefetch t))
    (ecoin-llama-test--with-server
        (ecoin-llama-test--prefetch-answer "foo()\nbar()" "next")
      (let ((ecoin-llama-prefetch t))
        (ecoin-llama-test--in-buffer "x = "
          (should (equal "foo()\nbar()" (ecoin-llama-test--show)))
          (should (ecoin-llama-test--wait
                   (lambda () (= 2 (ecoin-llama-test--infills)))))
          (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight)))
          (ecoin-llama-test--settle 0.1)
          (should (= 2 (ecoin-llama-test--infills)))
          (let ((body (ecoin-llama-test--request-json
                       (car (last ecoin-llama-test--requests)))))
            (should (equal "x = foo()\n" (plist-get body :input_prefix)))
            (should (equal "bar()" (plist-get body :prompt)))
            (should (equal "\n" (plist-get body :input_suffix)))
            (should (= ecoin-llama-test--prefetch-ms
                       (plist-get body :t_max_predict_ms))))
          ;; The prefetch fills the cache and is never displayed itself.
          (should (equal "foo()\nbar()" (ecoin-llama-test--ghost))))))))

(ert-deftest ecoin-llama-test-prefetch-serves-the-next-ghost-after-accept ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--prefetch-answer "foo()\nbar()" "next")
    (let ((ecoin-llama-prefetch t))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-llama-test--show)
        (should (ecoin-llama-test--wait
                 (lambda () (and (= 2 (ecoin-llama-test--infills))
                                 (null ecoin-llama--inflight)))))
        (ecoin-accept)
        (should (equal "x = foo()\nbar()" (buffer-string)))
        ;; No manual request: accepting asks for the next ghost itself.
        (should (equal "next" (ecoin-llama-test--ghost)))
        ;; Nothing was sent for it; the next prefetch comes after.
        (should (= 2 (ecoin-llama-test--infills)))
        (should (ecoin-llama-test--wait
                 (lambda () (= 3 (ecoin-llama-test--infills)))))))))

(ert-deftest ecoin-llama-test-blank-answers-cached-for-user-requests-only ()
  ;; A blank prefetch answer is dropped: reaching that context later asks.
  (let ((n 0))
    (ecoin-llama-test--with-server
        (ecoin-llama-test--answer
         (lambda (body)
           (if (equal (plist-get body :t_max_predict_ms)
                      ecoin-llama-test--prefetch-ms)
               "\n"
             (if (= 1 (cl-incf n)) "foo()" "later"))))
      (let ((ecoin-llama-prefetch t))
        (ecoin-llama-test--in-buffer "x = "
          (ecoin-llama-test--show)
          (should (ecoin-llama-test--wait
                   (lambda () (and (= 2 (ecoin-llama-test--infills))
                                   (null ecoin-llama--inflight)))))
          (should-not (ecoin-llama--cache-has-p
                       (ecoin-llama--context "foo()")))
          (ecoin-accept)
          ;; Not a zero-request empty hit: the accept's request goes out.
          (should (ecoin-llama-test--wait
                   (lambda () (equal "later" (ecoin-llama-test--ghost)))))
          (should (>= (ecoin-llama-test--infills) 3))))))
  ;; A blank answer to a user request is cached.
  (ecoin-llama-test--with-server (ecoin-llama-test--answer (lambda (_) "\n"))
    (ecoin-llama-test--in-buffer "x = "
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
      (should (ecoin-llama--cache-has-p (ecoin-llama--context)))
      (ecoin--request 'auto)
      (should (= 1 (ecoin-llama-test--infills))))))

(ert-deftest ecoin-llama-test-prefetch-is-off-when-the-option-is-nil ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--prefetch-answer "foo()" "next")
    (let ((ecoin-llama-prefetch nil))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-llama-test--show)
        (ecoin-llama-test--settle)
        (should (= 1 (ecoin-llama-test--infills)))))))

(defun ecoin-llama-test--display-and-note (text)
  "Display TEXT as the ghost at point, as the core does, and tell the backend."
  (let ((item (ecoin-make-item :text text :backend 'llama)))
    (ecoin--display item)
    (ecoin-backend-shown 'llama item)))

(ert-deftest ecoin-llama-test-accept-line-entry-serves-the-remaining-lines ()
  ;; No request ever answered this ghost: the remaining lines are seeded by
  ;; showing it, so the server must see nothing.
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--in-buffer "x = "
      (ecoin-llama-test--prime-ready)
      (ecoin-llama-test--display-and-note "a()\nb()\nc()")
      (ecoin-accept-line)
      (should (equal "x = a()" (buffer-string)))
      (ecoin-dismiss)
      (ecoin--request 'auto)
      (should (equal "\nb()\nc()" (ecoin-llama-test--ghost)))
      (should (= 0 (ecoin-llama-test--infills))))))

(defun ecoin-llama-test--type (char)
  "Type CHAR as the self-insert command does, running the core's hook."
  (setq this-command 'self-insert-command)
  (insert char)
  (ecoin--post-command))

(ert-deftest ecoin-llama-test-prefetch-follows-typing-into-the-ghost ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--prefetch-answer "foo()\nbar()" "next")
    (let ((ecoin-llama-prefetch t))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-llama-test--show)
        ;; Before the prefetch is sent: the as-if-accepted context is the same.
        (ecoin-llama-test--type ?f)
        (ecoin-llama-test--type ?o)
        (should (equal "o()\nbar()" (ecoin-llama-test--ghost)))
        (should (ecoin-llama-test--wait
                 (lambda () (= 2 (ecoin-llama-test--infills)))))
        (let ((body (ecoin-llama-test--request-json
                     (car (last ecoin-llama-test--requests)))))
          (should (equal "x = foo()\n" (plist-get body :input_prefix)))
          (should (equal "bar()" (plist-get body :prompt))))))))

(ert-deftest ecoin-llama-test-prefetch-is-dropped-when-the-ghost-goes-away ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--prefetch-answer "foo()" "next")
    (let ((ecoin-llama-prefetch t))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-llama-test--prime-ready)
        (ecoin-llama--note-activity)
        (ecoin-llama-test--display-and-note "foo()")
        (ecoin-dismiss)
        (ecoin-llama-test--settle 0.3)
        (should (= 0 (ecoin-llama-test--infills)))))))

(defun ecoin-llama-test--prefetch-sent-p (setup)
  "Show a ghost after SETUP, a function; return the /infill requests sent.
The server answers every request; nothing but a prefetch can follow SETUP."
  (let ((count nil))
    (ecoin-llama-test--with-server
        (ecoin-llama-test--answer (lambda (_) "next"))
      (let ((ecoin-llama-prefetch t))
        (ecoin-llama-test--in-buffer "x = "
          (ecoin-llama-test--prime-ready)
          (ecoin-llama--note-activity)
          (funcall setup)
          (ecoin-llama-test--display-and-note "foo()")
          (ecoin-llama-test--settle 0.4)
          (setq count (ecoin-llama-test--infills)))))
    count))

(ert-deftest ecoin-llama-test-prefetch-gating ()
  (should (= 1 (ecoin-llama-test--prefetch-sent-p #'ignore)))
  ;; Sleeping and failure states.
  (should (= 0 (ecoin-llama-test--prefetch-sent-p
                (lambda () (ecoin-llama--set-state 'sleeping)))))
  (dolist (state '(down error loading unsupported unauthorized))
    (should (= 0 (ecoin-llama-test--prefetch-sent-p
                  (lambda () (ecoin-llama--set-state state "failed"))))))
  ;; Outside the activity window.
  (should (= 0 (ecoin-llama-test--prefetch-sent-p
                (lambda () (setq ecoin-llama--last-activity
                                 (- (float-time)
                                    ecoin-llama-activity-window 1))))))
  (should (= 0 (ecoin-llama-test--prefetch-sent-p
                (lambda () (setq ecoin-llama--last-activity nil)))))
  ;; Switched off.
  (should (= 0 (ecoin-llama-test--prefetch-sent-p
                (lambda () (setq ecoin-llama-prefetch nil))))))

(ert-deftest ecoin-llama-test-prefetch-not-sent-while-a-request-is-in-flight ()
  (ecoin-llama-test--with-server (lambda (_r) '(:hang t))
    (let ((ecoin-llama-prefetch t))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-llama-test--prime-ready)
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
        (ecoin-llama-test--display-and-note "foo()")
        (ecoin-llama-test--settle 0.3)
        (should (= 1 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-user-trigger-waits-for-a-prefetch-and-hits-the-cache ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--prefetch-answer "foo()" "next" 0.3)
    (let ((ecoin-llama-prefetch t))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-llama-test--show)
        (should (ecoin-llama-test--wait
                 (lambda () (= 2 (ecoin-llama-test--infills)))))
        (should ecoin-llama--inflight)
        (ecoin-accept)
        (ecoin--request 'auto)
        ;; Queued behind the prefetch, which is not cancelled.
        (should ecoin-llama--queued)
        (should-not (ecoin-llama-test--ghost))
        (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
        (should (equal "next" (ecoin-llama-test--ghost)))
        (should (= 0 ecoin-llama-test--closed))
        (should (= 2 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-user-trigger-waits-for-a-prefetch-then-sends-on-a-miss ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--prefetch-answer "foo()" "next" 0.3)
    (let ((ecoin-llama-prefetch t))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-llama-test--show)
        (should (ecoin-llama-test--wait
                 (lambda () (= 2 (ecoin-llama-test--infills)))))
        (ecoin-accept)
        (insert "q")
        (ecoin--request 'auto)
        (should ecoin-llama--queued)
        (ecoin-llama-test--settle 0.1)
        (should (= 2 (ecoin-llama-test--infills)))
        ;; Not "next": the typed "q" is not what the prefetch assumed.
        (should (ecoin-llama-test--wait
                 (lambda () (= 3 (ecoin-llama-test--infills)))))
        (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
        (should (= 0 ecoin-llama-test--closed))))))

(ert-deftest ecoin-llama-test-a-trigger-elsewhere-aborts-a-prefetch-but-typing-does-not ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer
       (lambda (body)
         (if (equal (plist-get body :t_max_predict_ms) ecoin-llama-test--prefetch-ms)
             '(:hang t)
           "foo()\nbar()")))
    (let ((ecoin-llama-prefetch t))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-llama-test--show)
        (should (ecoin-llama-test--wait
                 (lambda () (= 2 (ecoin-llama-test--infills)))))
        (should (ecoin-llama--job-prefetch ecoin-llama--inflight))
        ;; Typing the ghost's next characters keeps the prefetch's answer useful.
        (ecoin-llama-test--type ?f)
        (ecoin-llama-test--settle 0.1)
        (should (= 0 ecoin-llama-test--closed))
        (should (= 2 (ecoin-llama-test--infills)))
        (should (ecoin-llama--job-prefetch ecoin-llama--inflight))
        ;; A request before the prefetch's point makes its answer useless.
        (goto-char (point-min))
        (ecoin--request 'manual)
        ;; Well inside the 2 s request timeout: the abort is what sends it.
        (should (ecoin-llama-test--wait
                 (lambda () (= 3 (ecoin-llama-test--infills)))
                 1))
        (should (= 1 ecoin-llama-test--closed))))))

(ert-deftest ecoin-llama-test-background-needs-recent-activity ()
  (ecoin-llama-test--prime-ready)
  (setq ecoin-llama--last-activity nil)
  (should-not (ecoin-llama--background-ok-p))
  (ecoin-llama--note-activity)
  (should (ecoin-llama--background-ok-p))
  (let ((ecoin-llama-activity-window 0))
    (should-not (ecoin-llama--background-ok-p)))
  (ecoin-llama--reset))

(ert-deftest ecoin-llama-test-requests-note-the-activity ()
  (ecoin-llama-test--with-server (ecoin-llama-test--answer (lambda (_) "foo()"))
    (ecoin-llama-test--in-buffer "x = "
      (should-not ecoin-llama--last-activity)
      (ecoin-llama-test--show)
      (should ecoin-llama--last-activity))))

;;;; Virtual insertion context

(defconst ecoin-llama-test--insertion-cases
  '(("a\nb\nc\nd\n    foo(|" "x,\n    y)\nz")
    ("a\nb\nc\nd\nx = |" "\nfoo\n\nbar")
    ("a\nb\nc\nd\n    |" "return 1\n    pass")
    ("one|" "")
    ("a\nb\nc|)\nd\ne\n" "foo(\n  1,\n  2")
    ("|" "x\ny\nz\n")
    ("a\nb|\nc\n" "\n\n\n\n\n"))
  "(BUFFER INSERTION) pairs; \"|\" in BUFFER marks point.")

(ert-deftest ecoin-llama-test-virtual-context-with-an-empty-insertion ()
  (dolist (case ecoin-llama-test--insertion-cases)
    (dolist (n '(0 1 2 256))
      (let ((ecoin-llama-n-prefix n) (ecoin-llama-n-suffix (max 1 (min n 3))))
        (ecoin-llama-test--context (car case)
          (should (equal ctx (ecoin-llama--context "")))
          (should (equal ctx (ecoin-llama--context nil))))))))

(ert-deftest ecoin-llama-test-virtual-context-equals-the-real-one-after-inserting ()
  (dolist (case ecoin-llama-test--insertion-cases)
    (dolist (n '(0 1 2 3 256))
      (dolist (prefix-chars '(9 12000))
        (let ((ecoin-llama-n-prefix n)
              (ecoin-llama-n-suffix (max 1 (min n 2)))
              (ecoin-llama-max-prefix-chars prefix-chars)
              (ecoin-llama-max-suffix-chars 40))
          (ecoin-llama-test--context (car case)
            (let ((virtual (ecoin-llama--context (cadr case))))
              (insert (cadr case))
              (should (equal (ecoin-llama--context) virtual)))))))))

(ert-deftest ecoin-llama-test-virtual-context-leaves-the-buffer-alone ()
  (ecoin-llama-test--context "a\nb|\nc"
    (let ((tick (buffer-modified-tick)) (pt (point)))
      (ecoin-llama--context "x\ny")
      (should (= tick (buffer-modified-tick)))
      (should (= pt (point)))
      (should (equal "a\nb\nc" (buffer-string))))))

;;;; Extra-context ring

(defun ecoin-llama-test--code (tag n)
  "N lines of code whose tokens are unique to TAG."
  (mapconcat (lambda (i) (format "v_%s_%d = f_%s_%d" tag i tag i))
             (number-sequence 1 n) "\n"))

(defun ecoin-llama-test--chunk (tag &optional lines)
  "A ring chunk of LINES (default 5) lines from the file TAG.py."
  (list :filename (format "%s.py" tag)
        :text (concat (ecoin-llama-test--code tag (or lines 5)) "\n")))

(defun ecoin-llama-test--put (ring &rest chunks)
  "Put CHUNKS straight into RING's chunks, newest last."
  (setf (ecoin-llama--ring-chunks ring)
        (append (ecoin-llama--ring-chunks ring) chunks))
  (cl-incf (ecoin-llama--ring-version ring)))

(defmacro ecoin-llama-test--with-dir (var &rest body)
  "Run BODY with VAR a temp directory, without project detection."
  (declare (indent 1))
  `(let* ((,var (file-name-as-directory (make-temp-file "ecoin-ring" t)))
          (ecoin-backend 'llama)
          (make-backup-files nil)
          (ecoin-llama-ring-chunks 16))
     (unwind-protect
         (cl-letf (((symbol-function 'ecoin-llama--project-root) #'ignore))
           ,@body)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b)
                    (string-prefix-p ,var (expand-file-name (buffer-file-name b))))
           (with-current-buffer b
             (set-buffer-modified-p nil)
             (ecoin-mode -1))
           (kill-buffer b)))
       (delete-directory ,var t))))

(defun ecoin-llama-test--file (dir name content)
  "Visit DIR/NAME holding CONTENT with `ecoin-mode' on; return the buffer."
  (let ((file (expand-file-name name dir)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert content))
    (let ((buffer (find-file-noselect file)))
      (with-current-buffer buffer (ecoin-mode 1))
      buffer)))

(defun ecoin-llama-test--queue (buffer)
  "The queued chunks of the ring of BUFFER's project."
  (with-current-buffer buffer
    (when-let* ((ring (ecoin-llama--current-ring)))
      (ecoin-llama--ring-queue ring))))

(defun ecoin-llama-test--similarity (a b)
  "Set-variant Dice similarity of the texts A and B."
  (ecoin-llama--dice (ecoin-llama--token-set a) (ecoin-llama--token-set b)))

(ert-deftest ecoin-llama-test-dice-values ()
  (let ((near (lambda (a b) (< (abs (- a b)) 1e-9))))
    (should (funcall near 1.0 (ecoin-llama-test--similarity "a b c" "c b a")))
    (should (funcall near 0.0 (ecoin-llama-test--similarity "a b" "c d")))
    (should (funcall near (/ 2.0 3) (ecoin-llama-test--similarity "a b c" "a b d")))
    (should (funcall near 0.8 (ecoin-llama-test--similarity "a b c d e" "a b c d x")))
    (should (funcall near 1.0 (ecoin-llama-test--similarity "" "!! ??")))
    (should (funcall near 0.0 (ecoin-llama-test--similarity "a" "")))
    ;; The set variant: duplicates do not push it above 1 (llama.vim: 1.5).
    (should (funcall near 1.0 (ecoin-llama-test--similarity "a" "a a a")))
    ;; An underscore is part of a token, whatever the syntax table says.
    (should (funcall near 1.0 (ecoin-llama-test--similarity "foo_bar" "foo_bar")))
    (should (funcall near 0.0 (ecoin-llama-test--similarity "foo_bar" "foo bar")))
    (with-temp-buffer
      (emacs-lisp-mode)
      (should (funcall near 0.0 (ecoin-llama-test--similarity "foo_bar" "foo bar"))))))

(ert-deftest ecoin-llama-test-pick-evicts-above-0.9-and-keeps-0.9 ()
  (let ((ring (ecoin-llama--make-ring))
        (tokens (lambda (n &optional skip)
                  (concat (mapconcat (lambda (i) (format "t%d" i))
                                     (number-sequence 1 n) " ")
                          skip "\n"))))
    (let ((a (list :filename "a" :text (funcall tokens 20)))
          (b (list :filename "b" :text (funcall tokens 19))))
      ;; 19 of 20 tokens shared: 2*19/39 > 0.9.
      (should (ecoin-llama--enqueue ring a t))
      (should (ecoin-llama--enqueue ring b t))
      (should (equal (list b) (ecoin-llama--ring-queue ring))))
    ;; A far pick is skipped instead.
    (setf (ecoin-llama--ring-queue ring) nil)
    (let ((a (list :filename "a" :text (funcall tokens 20)))
          (b (list :filename "b" :text (funcall tokens 19))))
      (ecoin-llama--enqueue ring a t)
      (should-not (ecoin-llama--enqueue ring b nil))
      (should (equal (list a) (ecoin-llama--ring-queue ring))))
    ;; Exactly 0.9 (9 of 10 tokens) is not above it.
    (setf (ecoin-llama--ring-queue ring) nil)
    (let ((a (list :filename "a" :text (funcall tokens 10)))
          (b (list :filename "b" :text (funcall tokens 9 " other"))))
      (ecoin-llama--enqueue ring a t)
      (should (ecoin-llama--enqueue ring b t))
      (should (= 2 (length (ecoin-llama--ring-queue ring)))))
    ;; An identical chunk is never queued twice, even by an evicting pick.
    (let ((a (car (ecoin-llama--ring-queue ring))))
      (should-not (ecoin-llama--enqueue ring (copy-sequence a) t))
      (should (= 2 (length (ecoin-llama--ring-queue ring)))))))

(ert-deftest ecoin-llama-test-pick-evicts-from-the-ring-too ()
  (let* ((ring (ecoin-llama--make-ring))
         (text (lambda (n) (concat (mapconcat (lambda (i) (format "t%d" i))
                                              (number-sequence 1 n) " ")
                                   "\n")))
         (old (list :filename "a" :text (funcall text 20))))
    (ecoin-llama-test--put ring old)
    (let ((version (ecoin-llama--ring-version ring)))
      (ecoin-llama--enqueue ring (list :filename "b" :text (funcall text 19)) t)
      (should-not (ecoin-llama--ring-chunks ring))
      (should (> (ecoin-llama--ring-version ring) version)))))

(ert-deftest ecoin-llama-test-request-time-eviction-above-0.5 ()
  (let* ((tokens (lambda (a b) (concat (mapconcat (lambda (i) (format "t%d" i))
                                                  (number-sequence 1 a) " ")
                                       " "
                                       (mapconcat (lambda (i) (format "u%d" i))
                                                  (number-sequence 1 b) " ")
                                       "\n")))
         (half (list :filename "half" :text (funcall tokens 5 5)))   ; 0.5
         (more (list :filename "more" :text (funcall tokens 6 4)))   ; 0.6
         (queued (list :filename "queued" :text (funcall tokens 7 3)))
         (ring (ecoin-llama--make-ring :chunks (list half more)
                                       :queue (list queued))))
    (with-temp-buffer
      (insert "t1 t2 t3 t4 t5 t6 t7 t8 t9 t10\n")
      (ecoin-llama--evict-local ring (current-buffer))
      (should (equal (list half) (ecoin-llama--ring-chunks ring)))
      ;; The queue is left alone at request time.
      (should (equal (list queued) (ecoin-llama--ring-queue ring)))
      (ecoin-llama--evict-local ring (current-buffer) t)
      (should-not (ecoin-llama--ring-queue ring)))))

(ert-deftest ecoin-llama-test-queue-is-capped-and-drops-the-oldest ()
  (let ((ring (ecoin-llama--make-ring)))
    (dotimes (i 20)
      (ecoin-llama--enqueue ring (ecoin-llama-test--chunk (format "c%d" i)) t))
    (let ((names (mapcar (lambda (c) (plist-get c :filename))
                         (ecoin-llama--ring-queue ring))))
      (should (= 16 (length names)))
      (should (equal "c4.py" (car names)))
      (should (equal "c19.py" (car (last names)))))))

(ert-deftest ecoin-llama-test-pick-needs-three-lines-and-a-token ()
  (let ((ring (ecoin-llama--make-ring)))
    (ecoin-llama--pick ring "a.py" "one\ntwo\n" t)
    (ecoin-llama--pick ring "a.py" "\n\n\n\n" t)
    (should-not (ecoin-llama--ring-queue ring))
    (ecoin-llama--pick ring "a.py" "one\ntwo\nthree\n" t)
    (should (= 1 (length (ecoin-llama--ring-queue ring))))))

(ert-deftest ecoin-llama-test-serialization-order-cap-and-keys ()
  (let* ((chunks (mapcar (lambda (i)
                           (list :filename (format "f%d.py" i)
                                 :text (concat (make-string 99 ?a) "\n")))
                         (number-sequence 1 5)))
         (ring (ecoin-llama--make-ring :chunks chunks)))
    ;; 100 chars each: a cap of 250 keeps the two newest, oldest first.
    (let ((ecoin-llama-extra-max-chars 250))
      (let ((extra (car (ecoin-llama--ring-extra ring))))
        (should (equal ["f4.py" "f5.py"]
                       (vconcat (mapcar (lambda (o) (plist-get o :filename))
                                        extra))))
        ;; Only what the server reads: no other keys.
        (should (equal '(:filename :text)
                       (cl-loop for (k _) on (aref extra 0) by #'cddr
                                collect k)))))
    (let ((ecoin-llama-extra-max-chars 100000))
      (should (= 5 (length (car (ecoin-llama--ring-extra ring)))))
      (let ((ecoin-llama-ring-chunks 3))
        (should (equal ["f3.py" "f4.py" "f5.py"]
                       (vconcat (mapcar (lambda (o) (plist-get o :filename))
                                        (car (ecoin-llama--ring-extra ring))))))))
    ;; The newest chunk alone is over the cap: nothing is sent.
    (let ((ecoin-llama-extra-max-chars 99))
      (should (equal [] (car (ecoin-llama--ring-extra ring))))
      (should-not (cdr (ecoin-llama--ring-extra ring))))
    ;; Counted in characters of text: 5 x 100.
    (should (= 500 (ecoin-llama--extra-chars
                    (car (ecoin-llama--ring-extra ring)))))))

(ert-deftest ecoin-llama-test-extra-id-follows-the-text-not-the-ring ()
  (let* ((one (ecoin-llama--make-ring
               :chunks (list (ecoin-llama-test--chunk "a")
                             (ecoin-llama-test--chunk "b"))))
         (same (ecoin-llama--make-ring
                :chunks (list (ecoin-llama-test--chunk "a")
                              (ecoin-llama-test--chunk "b"))))
         (other (ecoin-llama--make-ring
                 :chunks (list (ecoin-llama-test--chunk "b")
                               (ecoin-llama-test--chunk "a")))))
    (should (cdr (ecoin-llama--ring-extra one)))
    (should (equal (cdr (ecoin-llama--ring-extra one))
                   (cdr (ecoin-llama--ring-extra same))))
    ;; Order matters to the server's prompt, so it matters to the id.
    (should-not (equal (cdr (ecoin-llama--ring-extra one))
                       (cdr (ecoin-llama--ring-extra other))))
    ;; The cap is part of what is sent, so it is part of the id.
    (let ((before (cdr (ecoin-llama--ring-extra one))))
      (let ((ecoin-llama-extra-max-chars 100))
        (should-not (equal before (cdr (ecoin-llama--ring-extra one))))))
    (should-not (cdr (ecoin-llama--ring-extra nil)))
    (should (equal [] (car (ecoin-llama--ring-extra nil))))
    (should (equal (ecoin-llama--cache-key "a" "b")
                   (ecoin-llama--cache-key "a" "b" nil)))
    (should-not (equal (ecoin-llama--cache-key "a" "b")
                       (ecoin-llama--cache-key "a" "b" "id")))))

(ert-deftest ecoin-llama-test-json-el-fallback-serializes-the-extra ()
  (let* ((extra (vector (list :filename "src/é.py" :text "x = 1\n")
                        (list :filename "b.py" :text "y\n")))
         (body (list :input_prefix "" :input_extra extra :samplers [])))
    (let ((native (ecoin-llama--encode-body body))
          (fallback (let ((ecoin-llama--native-json nil))
                      (ecoin-llama--encode-body body))))
      (should (equal (ecoin-llama--parse-json (decode-coding-string native 'utf-8))
                     (ecoin-llama--parse-json
                      (decode-coding-string fallback 'utf-8)))))))

(ert-deftest ecoin-llama-test-chunks-come-from-saves ()
  (ecoin-llama-test--with-dir dir
    (let ((buffer (ecoin-llama-test--file dir "a.py"
                                          (ecoin-llama-test--code "a" 40))))
      (with-current-buffer buffer
        (goto-char (point-min))
        (forward-line 20)
        (insert "# edit\n")
        (save-buffer))
      (let ((queue (ecoin-llama-test--queue buffer)))
        (should (= 1 (length queue)))
        (should (equal "a.py" (plist-get (car queue) :filename)))
        ;; Sixteen lines above and below the line at point, and itself.
        (should (= 33 (cl-count ?\n (plist-get (car queue) :text))))
        (should (string-suffix-p "\n" (plist-get (car queue) :text)))))))

(ert-deftest ecoin-llama-test-chunks-come-from-buffer-switches ()
  (ecoin-llama-test--with-dir dir
    (let ((a (ecoin-llama-test--file dir "a.py" (ecoin-llama-test--code "a" 10)))
          (b (ecoin-llama-test--file dir "b.py" (ecoin-llama-test--code "b" 10))))
      (ecoin-llama--note-switch a)
      (ecoin-llama--note-switch b)
      (should (equal '("a.py" "b.py")
                     (mapcar (lambda (c) (plist-get c :filename))
                             (ecoin-llama-test--queue a))))
      ;; A modified buffer is neither entered nor left into the ring.
      (with-current-buffer a (insert "# unsaved\n"))
      (let ((c (ecoin-llama-test--file dir "c.py" (ecoin-llama-test--code "c" 10))))
        (ecoin-llama--note-switch a)
        (ecoin-llama--note-switch c)
        (should (equal '("a.py" "b.py" "c.py")
                       (mapcar (lambda (ch) (plist-get ch :filename))
                               (ecoin-llama-test--queue a))))))))

(ert-deftest ecoin-llama-test-a-window-change-is-handled-outside-redisplay ()
  (ecoin-llama-test--with-dir dir
    (let ((buffer (ecoin-llama-test--file dir "a.py"
                                          (ecoin-llama-test--code "a" 10)))
          (old (window-buffer (selected-window))))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) buffer)
            (ecoin-llama--on-window-change (selected-frame))
            (ecoin-llama--on-window-change (selected-frame))
            (should ecoin-llama--switch-timer)
            (should-not (ecoin-llama-test--queue buffer))
            (should (ecoin-llama-test--wait
                     (lambda () (null ecoin-llama--switch-timer))))
            (should (eq buffer ecoin-llama--prev-buffer))
            (should (= 1 (length (ecoin-llama-test--queue buffer)))))
        (set-window-buffer (selected-window) old)
        (ecoin-llama--reset)))))

(ert-deftest ecoin-llama-test-the-minibuffer-is-not-a-switch ()
  (ecoin-llama-test--with-dir dir
    (let ((a (ecoin-llama-test--file dir "a.py" (ecoin-llama-test--code "a" 10))))
      (ecoin-llama--note-switch a)
      (with-temp-buffer
        (setq-local minibuffer-completion-table nil)
        (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t)))
          (ecoin-llama--note-switch (current-buffer))))
      (should (eq a ecoin-llama--prev-buffer)))))

(ert-deftest ecoin-llama-test-chunks-come-from-copies-and-kills ()
  (ecoin-llama-test--with-dir dir
    (let ((buffer (ecoin-llama-test--file dir "a.py"
                                          (ecoin-llama-test--code "a" 5)))
          (text (concat (ecoin-llama-test--code "y" 5) "\n")))
      (with-current-buffer buffer
        (let ((this-command 'kill-ring-save))
          (kill-new text)
          (ecoin-llama--on-command)))
      (should-not (ecoin-llama-test--queue buffer))
      (ecoin-llama--poll-kill)
      (should (equal '("a.py") (mapcar (lambda (c) (plist-get c :filename))
                                       (ecoin-llama-test--queue buffer))))
      (should (equal text (plist-get (car (ecoin-llama-test--queue buffer)) :text)))
      ;; Seen once: polling again does nothing.
      (ecoin-llama--poll-kill)
      (should (= 1 (length (ecoin-llama-test--queue buffer))))
      ;; Under three lines: not worth a chunk.
      (with-current-buffer buffer
        (let ((this-command 'kill-region))
          (kill-new "one\ntwo\n")
          (ecoin-llama--on-command)))
      (ecoin-llama--poll-kill)
      (should (= 1 (length (ecoin-llama-test--queue buffer)))))))

(ert-deftest ecoin-llama-test-a-long-copy-is-cut-to-one-chunk ()
  (ecoin-llama-test--with-dir dir
    (let ((buffer (ecoin-llama-test--file dir "a.py" "x\n"))
          (text (concat (ecoin-llama-test--code "y" 100) "\n")))
      (cl-letf (((symbol-function 'ecoin-llama--random-offset) (lambda (_) 3)))
        (with-current-buffer buffer
          (let ((this-command 'evil-yank))
            (kill-new text)
            (ecoin-llama--on-command)))
        (ecoin-llama--poll-kill))
      (let ((chunk (car (ecoin-llama-test--queue buffer))))
        (should (= 32 (cl-count ?\n (plist-get chunk :text))))
        (should (string-prefix-p "v_y_4 " (plist-get chunk :text)))))))

(ert-deftest ecoin-llama-test-a-copy-is-not-credited-to-the-wrong-buffer ()
  (ecoin-llama-test--with-dir dir
    (let ((buffer (ecoin-llama-test--file dir "a.py" "x\n")))
      (with-current-buffer buffer
        (let ((this-command 'kill-ring-save))
          (kill-new (concat (ecoin-llama-test--code "y" 5) "\n"))
          (ecoin-llama--on-command)))
      ;; Something else is copied before the ring timer looks.
      (kill-new (concat (ecoin-llama-test--code "z" 5) "\n"))
      (ecoin-llama--poll-kill)
      (should-not (ecoin-llama-test--queue buffer)))))

(ert-deftest ecoin-llama-test-far-picks-use-random-windows-far-from-point ()
  (ecoin-llama-test--with-dir dir
    (let* ((ecoin-llama-n-prefix 10)
           (ecoin-llama-n-suffix 5)
           (buffer (ecoin-llama-test--file
                    dir "a.py"
                    (mapconcat (lambda (i) (format "w%d_a w%d_b" i i))
                               (number-sequence 1 300) "\n")))
           (starts nil))
      (with-current-buffer buffer
        (let ((ring (ecoin-llama--current-ring t)))
          (cl-letf (((symbol-function 'ecoin-llama--random-offset)
                     (lambda (max) (push max starts) 0)))
            (goto-char (point-min))
            (forward-line 149)
            (ecoin-llama--maybe-far-pick ring)
            ;; Lines 1..140 above (140 - 32 = 108), 155..219 below (65 - 32).
            (should (equal '(33 108) starts))
            (let ((queue (ecoin-llama--ring-queue ring)))
              (should (= 2 (length queue)))
              (should (string-prefix-p "w1_a " (plist-get (car queue) :text)))
              (should (string-prefix-p "w155_a " (plist-get (cadr queue) :text)))
              (should (= 32 (cl-count ?\n (plist-get (car queue) :text)))))
            ;; Not far enough: no pick.
            (let ((mark (marker-position (ecoin-llama--ring-far ring))))
              (forward-line 10)
              (ecoin-llama--maybe-far-pick ring)
              (should (= mark (marker-position (ecoin-llama--ring-far ring)))))
            ;; Exactly 32 lines is not more than 32; 33 is.
            (goto-char (ecoin-llama--ring-far ring))
            (forward-line 32)
            (let ((mark (marker-position (ecoin-llama--ring-far ring))))
              (ecoin-llama--maybe-far-pick ring)
              (should (= mark (marker-position (ecoin-llama--ring-far ring)))))
            (forward-line 1)
            (ecoin-llama--maybe-far-pick ring)
            (should (= (point) (marker-position (ecoin-llama--ring-far ring))))))))))

(ert-deftest ecoin-llama-test-a-far-pick-is-skipped-when-similar ()
  (ecoin-llama-test--with-dir dir
    (let* ((ecoin-llama-n-prefix 10)
           (ecoin-llama-n-suffix 5)
           (lines (mapcar (lambda (i) (format "w%d_a w%d_b" i i))
                          (number-sequence 1 300)))
           (buffer (ecoin-llama-test--file dir "a.py"
                                           (mapconcat #'identity lines "\n"))))
      (with-current-buffer buffer
        (let* ((ring (ecoin-llama--current-ring t))
               ;; Lines 1..32 with one line replaced: far above the cursor.
               (known (list :filename "a.py"
                            :text (concat (mapconcat
                                           #'identity
                                           (append (seq-take lines 4) '("zz")
                                                   (seq-subseq lines 5 32))
                                           "\n")
                                          "\n"))))
          (ecoin-llama--enqueue ring known t)
          (cl-letf (((symbol-function 'ecoin-llama--random-offset)
                     (lambda (_) 0)))
            (goto-char (point-min))
            (forward-line 149)
            (ecoin-llama--maybe-far-pick ring))
          (let ((queue (ecoin-llama--ring-queue ring)))
            (should (= 2 (length queue)))
            (should (eq known (car queue)))
            (should (string-prefix-p "w155_a "
                                     (plist-get (cadr queue) :text)))))))))

(ert-deftest ecoin-llama-test-far-picks-of-a-short-file-need-room ()
  (ecoin-llama-test--with-dir dir
    (let ((buffer (ecoin-llama-test--file dir "a.py"
                                          (ecoin-llama-test--code "a" 20))))
      (with-current-buffer buffer
        (let ((ring (ecoin-llama--current-ring t)))
          (goto-char (point-max))
          (ecoin-llama--maybe-far-pick ring)
          (should-not (ecoin-llama--ring-queue ring)))))))

(ert-deftest ecoin-llama-test-chunk-filenames-are-project-relative ()
  (ecoin-llama-test--with-dir dir
    (cl-letf (((symbol-function 'ecoin-llama--project-root) (lambda () dir)))
      (let ((a (ecoin-llama-test--file dir "a.py" (ecoin-llama-test--code "a" 10)))
            (b (ecoin-llama-test--file dir "sub/dir/b.py"
                                       (ecoin-llama-test--code "b" 10))))
        (ecoin-llama--note-switch a)
        (ecoin-llama--note-switch b)
        (should (equal '("a.py" "sub/dir/b.py")
                       (mapcar (lambda (c) (plist-get c :filename))
                               (ecoin-llama-test--queue b))))))))

(ert-deftest ecoin-llama-test-a-file-outside-the-root-never-contributes ()
  (ecoin-llama-test--with-dir dir
    (let ((other (file-name-as-directory (make-temp-file "ecoin-other" t))))
      (unwind-protect
          (let ((b (ecoin-llama-test--file other "b.py"
                                           (ecoin-llama-test--code "b" 10))))
            (cl-letf (((symbol-function 'ecoin-llama--project-root)
                       (lambda () dir)))
              (ecoin-llama--note-switch b)
              (should-not (ecoin-llama-test--queue b))))
        (dolist (buf (buffer-list))
          (when (and (buffer-file-name buf)
                     (string-prefix-p other (buffer-file-name buf)))
            (with-current-buffer buf (ecoin-mode -1))
            (kill-buffer buf)))
        (delete-directory other t)))))

(ert-deftest ecoin-llama-test-different-projects-have-different-rings ()
  (ecoin-llama-test--with-dir dir
    (let* ((one (file-name-as-directory (expand-file-name "one" dir)))
           (two (file-name-as-directory (expand-file-name "two" dir)))
           (a (ecoin-llama-test--file one "a.py" (ecoin-llama-test--code "a" 10)))
           (b (ecoin-llama-test--file two "b.py" (ecoin-llama-test--code "b" 10))))
      (ecoin-llama--note-switch a)
      (ecoin-llama--note-switch b)
      (let ((ring-a (with-current-buffer a (ecoin-llama--current-ring)))
            (ring-b (with-current-buffer b (ecoin-llama--current-ring))))
        (should ring-a)
        (should ring-b)
        (should-not (eq ring-a ring-b))
        (should (equal '("a.py") (mapcar (lambda (c) (plist-get c :filename))
                                         (ecoin-llama--ring-queue ring-a))))
        (should (equal '("b.py") (mapcar (lambda (c) (plist-get c :filename))
                                         (ecoin-llama--ring-queue ring-b)))))
      ;; Each project's requests carry only its own chunks.
      (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
        (dolist (case (list (cons a "x_a.py") (cons b "x_b.py")))
          (with-current-buffer (car case)
            (ecoin-llama-test--put (ecoin-llama--current-ring t)
                                   (list :filename (cdr case) :text "q\n"))))
        (dolist (buffer (list a b))
          (with-current-buffer buffer
            (goto-char (point-max))
            (ecoin--request 'manual)
            (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))))
        (let ((names (mapcar (lambda (r)
                               (mapcar (lambda (o) (plist-get o :filename))
                                       (plist-get (ecoin-llama-test--request-json r)
                                                  :input_extra)))
                             (seq-filter (lambda (r) (equal (plist-get r :path)
                                                            ecoin-llama--path-infill))
                                         ecoin-llama-test--requests))))
          (should (equal '(("x_a.py") ("x_b.py")) names)))))))

(ert-deftest ecoin-llama-test-excluded-files-never-contribute ()
  (ecoin-llama-test--with-dir dir
    (let* ((ecoin-exclude-file-regexps '("secret"))
           (ecoin-llama-n-prefix 10)
           (ecoin-llama-n-suffix 5)
           (secret (ecoin-llama-test--file dir "secret.py"
                                           (ecoin-llama-test--code "s" 300)))
           (plain (ecoin-llama-test--file dir "plain.py"
                                          (ecoin-llama-test--code "p" 10))))
      ;; Buffer switches: leaving and entering.
      (ecoin-llama--note-switch secret)
      (ecoin-llama--note-switch plain)
      (ecoin-llama--note-switch secret)
      (should (equal '("plain.py")
                     (mapcar (lambda (c) (plist-get c :filename))
                             (ecoin-llama-test--queue plain))))
      ;; Saves.
      (with-current-buffer secret
        (insert "# edit\n")
        (save-buffer))
      ;; Copies and kills.
      (with-current-buffer secret
        (let ((this-command 'kill-ring-save))
          (kill-new (concat (ecoin-llama-test--code "k" 5) "\n"))
          (ecoin-llama--on-command)))
      (ecoin-llama--poll-kill)
      ;; Far picks after a request.
      (with-current-buffer secret
        (goto-char (point-min))
        (forward-line 150)
        (ecoin-llama--maybe-far-pick (ecoin-llama--current-ring t)))
      (should (equal '("plain.py")
                     (mapcar (lambda (c) (plist-get c :filename))
                             (ecoin-llama-test--queue plain)))))))

(ert-deftest ecoin-llama-test-buffers-with-the-mode-off-never-contribute ()
  (ecoin-llama-test--with-dir dir
    (let ((a (ecoin-llama-test--file dir "a.py" (ecoin-llama-test--code "a" 10))))
      (with-current-buffer a (ecoin-mode -1))
      (ecoin-llama--note-switch a)
      (with-current-buffer a (insert "x\n") (save-buffer))
      (should-not (ecoin-llama-test--queue a)))))

(ert-deftest ecoin-llama-test-ring-off-and-other-backends-do-nothing ()
  (ecoin-llama-test--with-dir dir
    (let ((a (ecoin-llama-test--file dir "a.py" (ecoin-llama-test--code "a" 10))))
      (let ((ecoin-llama-ring-chunks 0))
        (ecoin-llama--note-switch a)
        (should-not (with-current-buffer a (ecoin-llama--current-ring t)))
        (should (equal "ring off" (ecoin-llama--ring-status))))
      (let ((ecoin-backend 'copilot))
        (ecoin-llama--note-switch a)
        (should-not (ecoin-llama-test--queue a)))
      (setq ecoin-llama--prev-buffer nil)
      (ecoin-llama--note-switch a)
      (should (ecoin-llama-test--queue a)))))

(defmacro ecoin-llama-test--with-ring (ring &rest body)
  "Run BODY in an ecoin buffer, RING being its (empty) ring and the server ready."
  (declare (indent 1))
  `(ecoin-llama-test--in-buffer "x = 1\ny = 2\nz = 3\n"
     (let ((,ring (ecoin-llama--current-ring t)))
       (setq ecoin-llama--last-ring (cons ,ring (current-buffer)))
       (ecoin-llama-test--prime-ready)
       (ecoin-llama--note-activity)
       ,@body)))

(defun ecoin-llama-test--infill-bodies ()
  "Parsed JSON bodies of the /infill requests seen, oldest first."
  (mapcar #'ecoin-llama-test--request-json
          (seq-filter (lambda (r) (equal (plist-get r :path) ecoin-llama--path-infill))
                      ecoin-llama-test--requests)))

(ert-deftest ecoin-llama-test-warmup-body-is-exactly-the-spec ()
  (ecoin-llama-test--with-server (ecoin-llama-test--answer
                                  (lambda (b) (if (eql 0 (plist-get b :n_predict))
                                                  '(:body "{}")
                                                "ghost")))
    (ecoin-llama-test--with-ring ring
      (let ((chunk (ecoin-llama-test--chunk "a")))
        (ecoin-llama--enqueue ring chunk t)
        (ecoin-llama--ring-tick)
        (should (ecoin-llama-test--wait (lambda () (= 1 (ecoin-llama-test--infills)))))
        (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
        (let ((body (car (ecoin-llama-test--infill-bodies))))
          (should (equal "" (plist-get body :input_prefix)))
          (should (equal "" (plist-get body :input_suffix)))
          (should (equal "" (plist-get body :prompt)))
          (should (equal (list (list :filename "a.py"
                                     :text (plist-get chunk :text)))
                         (plist-get body :input_extra)))
          (should (eql 0 (plist-get body :n_predict)))
          (should (plist-member body :samplers))
          (should (null (plist-get body :samplers)))
          (should (eq t (plist-get body :cache_prompt)))
          (should (eql 1 (plist-get body :t_max_predict_ms)))
          (should (equal '("") (plist-get body :response_fields)))
          ;; Exactly these nine keys, no sampling options.
          (should (= 9 (/ (length body) 2))))
        (should (string-match-p "\"samplers\":\\[\\]"
                                (plist-get (car ecoin-llama-test--requests) :body)))
        ;; The chunk moved from the queue into the ring.
        (should-not (ecoin-llama--ring-queue ring))
        (should (equal (list chunk) (ecoin-llama--ring-chunks ring)))
        ;; A warm-up is not a completion: no timings, no ghost, and nothing
        ;; more is sent for an unchanged ring.
        (should-not ecoin-llama--last-timings)
        (should (= 1 (plist-get ecoin-llama--last-warmup :chunks)))
        (ecoin-llama--ring-tick)
        (ecoin-llama-test--settle 0.1)
        (should (= 1 (ecoin-llama-test--infills)))
        ;; The next chunk makes a second warm-up carrying both, oldest first.
        (ecoin-llama--enqueue ring (ecoin-llama-test--chunk "b") t)
        (ecoin-llama--ring-tick)
        (should (ecoin-llama-test--wait (lambda () (= 2 (ecoin-llama-test--infills)))))
        (should (equal '("a.py" "b.py")
                       (mapcar (lambda (o) (plist-get o :filename))
                               (plist-get (cadr (ecoin-llama-test--infill-bodies))
                                          :input_extra))))))))

(ert-deftest ecoin-llama-test-warmup-only-when-allowed ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--with-ring ring
      (let ((ready (lambda ()
                     (ecoin-llama-test--prime-ready)
                     (ecoin-llama--note-activity)
                     (setq ecoin-llama--inflight nil
                           ecoin-llama--backoff-until nil)))
            (cases
             (list
              (cons "outside the activity window"
                    (lambda () (setq ecoin-llama--last-activity
                                     (- (float-time) 1000))))
              (cons "no recent trigger at all"
                    (lambda () (setq ecoin-llama--last-activity nil)))
              (cons "sleeping" (lambda () (setq ecoin-llama--state 'sleeping)))
              (cons "unknown" (lambda () (setq ecoin-llama--state 'unknown)))
              (cons "down, in backoff"
                    (lambda () (ecoin-llama--set-state 'down)))
              (cons "unsupported"
                    (lambda () (ecoin-llama--set-state 'unsupported)))
              (cons "a request in flight"
                    (lambda () (setq ecoin-llama--inflight
                                     (ecoin-llama--make-job))))
              (cons "a request queued"
                    (lambda () (setq ecoin-llama--queued
                                     (ecoin-llama--make-job))))
              (cons "a stale last contact (would need a probe)"
                    (lambda () (setq ecoin-llama--last-ok
                                     (- (float-time) 1000)))))))
        (ecoin-llama--enqueue ring (ecoin-llama-test--chunk "a") t)
        (dolist (case cases)
          (funcall ready)
          (setq ecoin-llama--queued nil)
          (funcall (cdr case))
          (ecoin-llama--ring-tick)
          (ecoin-llama-test--settle 0.05)
          (ert-info ((car case))
            (should (= 0 (ecoin-llama-test--infills)))
            (should (= 0 (ecoin-llama-test--count ecoin-llama--path-props)))
            (should (= 1 (length (ecoin-llama--ring-queue ring))))
            (should-not (ecoin-llama--ring-chunks ring))))
        ;; Allowed again: it goes out.
        (funcall ready)
        (setq ecoin-llama--queued nil)
        (ecoin-llama--ring-tick)
        (should (ecoin-llama-test--wait (lambda () (= 1 (ecoin-llama-test--infills)))))))))

(ert-deftest ecoin-llama-test-ring-timer-runs-warms-up-and-stops-itself ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (let ((ecoin-llama-ring-interval 0.05))
      (ecoin-llama-test--with-ring ring
        (should-not ecoin-llama--ring-timer)
        (ecoin-llama--enqueue ring (ecoin-llama-test--chunk "a") t)
        (ecoin-llama--ring-ensure-timer)
        (should ecoin-llama--ring-timer)
        (should (ecoin-llama-test--wait (lambda () (= 1 (ecoin-llama-test--infills)))))
        ;; Still inside the window: it keeps running.
        (ecoin-llama-test--settle 0.2)
        (should ecoin-llama--ring-timer)
        (setq ecoin-llama--last-activity (- (float-time) 1000))
        (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--ring-timer))))
        ;; Nothing restarts it without a trigger.
        (ecoin-llama--ring-ensure-timer)
        (should-not ecoin-llama--ring-timer)))))

(ert-deftest ecoin-llama-test-ring-timer-needs-an-ecoin-buffer ()
  (ecoin-llama--reset)
  (ecoin-llama--note-activity)
  (should-not (seq-some (lambda (b) (buffer-local-value 'ecoin-mode b))
                        (buffer-list)))
  (ecoin-llama--ring-ensure-timer)
  (should-not ecoin-llama--ring-timer)
  (ecoin-llama--reset))

(ert-deftest ecoin-llama-test-requests-start-the-timer-and-a-zero-ring-does-not ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--in-buffer "x = "
      (let ((ecoin-llama-ring-chunks 0))
        (ecoin-llama-test--show 'manual)
        (should-not ecoin-llama--ring-timer))
      (ecoin-dismiss)
      (ecoin-llama-test--show 'manual)
      (should ecoin-llama--ring-timer))))

(ert-deftest ecoin-llama-test-ring-cap-evicts-the-oldest ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (let ((ecoin-llama-ring-chunks 3))
      (ecoin-llama-test--with-ring ring
        (dotimes (i 5)
          (ecoin-llama--enqueue ring (ecoin-llama-test--chunk (format "c%d" i)) t))
        (dotimes (i 5)
          (ecoin-llama--ring-tick)
          (should (ecoin-llama-test--wait
                   (lambda () (and (= (1+ i) (ecoin-llama-test--infills))
                                   (null ecoin-llama--inflight))))))
        (should (equal '("c2.py" "c3.py" "c4.py")
                       (mapcar (lambda (c) (plist-get c :filename))
                               (ecoin-llama--ring-chunks ring))))
        (should-not (ecoin-llama--ring-queue ring))))))

(ert-deftest ecoin-llama-test-warmup-drops-queued-chunks-like-the-text-at-point ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--with-ring ring
      (erase-buffer)
      (insert (ecoin-llama-test--code "a" 5))
      (ecoin-llama--enqueue ring (ecoin-llama-test--chunk "a") t)
      (ecoin-llama--ring-tick)
      (ecoin-llama-test--settle 0.1)
      (should (= 0 (ecoin-llama-test--infills)))
      (should-not (ecoin-llama--ring-queue ring))
      (should-not (ecoin-llama--ring-chunks ring)))))

(ert-deftest ecoin-llama-test-a-user-trigger-waits-for-a-warmup ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer
       (lambda (b) (if (eql 0 (plist-get b :n_predict))
                       (list :delay 0.3 :body "{}")
                     "ghost")))
    (ecoin-llama-test--with-ring ring
      (ecoin-llama--enqueue ring (ecoin-llama-test--chunk "a") t)
      (ecoin-llama--ring-tick)
      (should (ecoin-llama-test--wait (lambda () (= 1 (ecoin-llama-test--infills)))))
      (should (ecoin-llama--job-warmup ecoin-llama--inflight))
      (goto-char (point-max))
      (ecoin--request 'manual)
      (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
      (should (= 2 (ecoin-llama-test--infills)))
      (should (= 0 ecoin-llama-test--closed))
      ;; The completion that followed carried the ring the warm-up warmed.
      (should (equal '("a.py")
                     (mapcar (lambda (o) (plist-get o :filename))
                             (plist-get (cadr (ecoin-llama-test--infill-bodies))
                                        :input_extra)))))))

(ert-deftest ecoin-llama-test-completions-and-prefetches-send-the-ring ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--prefetch-answer "foo()\nbar()" "next")
    (let ((ecoin-llama-prefetch t))
      (ecoin-llama-test--in-buffer "x = "
        (let ((ring (ecoin-llama--current-ring t))
              (a (ecoin-llama-test--chunk "a"))
              (b (ecoin-llama-test--chunk "b")))
          (ecoin-llama-test--put ring a b)
          (ecoin-llama-test--show)
          (should (ecoin-llama-test--wait (lambda () (= 2 (ecoin-llama-test--infills)))))
          (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight)))
          (dolist (body (ecoin-llama-test--infill-bodies))
            (should (equal '("a.py" "b.py")
                           (mapcar (lambda (o) (plist-get o :filename))
                                   (plist-get body :input_extra))))
            (should (equal (plist-get a :text)
                           (plist-get (car (plist-get body :input_extra)) :text)))))))))

(ert-deftest ecoin-llama-test-request-time-eviction-reaches-the-request ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--in-buffer (ecoin-llama-test--code "a" 5)
      (let ((ring (ecoin-llama--current-ring t)))
        ;; "a" repeats what is at point; "b" is unrelated.
        (ecoin-llama-test--put ring (ecoin-llama-test--chunk "a")
                               (ecoin-llama-test--chunk "b"))
        (ecoin-llama-test--show 'manual)
        (should (equal '("b.py")
                       (mapcar (lambda (o) (plist-get o :filename))
                               (plist-get (car (ecoin-llama-test--infill-bodies))
                                          :input_extra))))
        (should (= 1 (length (ecoin-llama--ring-chunks ring))))))))

(ert-deftest ecoin-llama-test-context-exceeded-halves-the-extra-cap ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer
       (lambda (b) (if (plist-get b :input_extra)
                       '(:status 500
                         :body (:error (:message "Context size has been exceeded.")))
                     "ghost")))
    (ecoin-llama-test--in-buffer "foo("
      (let ((ring (ecoin-llama--current-ring t)))
        (should (= 24000 (ecoin-llama--extra-cap)))
        ;; Nothing extra was sent: shrinking the cap would not help.
        (ecoin-llama-test--show 'manual)
        (should (= 0 ecoin-llama--halvings))
        (ecoin-dismiss)
        (ecoin-llama-test--put ring (ecoin-llama-test--chunk "a"))
        (insert "x")
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
        (should (= 1 ecoin-llama--halvings))
        (should (= 12000 (ecoin-llama--extra-cap)))
        (should (eq 'ready ecoin-llama--state))
        (should (= 1 (length (ecoin-llama-test--messages-matching
                              "ran out of context; halving"))))
        ;; The cap follows the option, and another failure halves again, but
        ;; the message stays single.
        (let ((ecoin-llama-extra-max-chars 8000))
          (should (= 4000 (ecoin-llama--extra-cap))))
        (insert "y")
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
        (should (= 6000 (ecoin-llama--extra-cap)))
        (should (= 1 (length (ecoin-llama-test--messages-matching
                              "ran out of context"))))
        ;; A restart forgets it.
        (ecoin-llama--reset t)
        (should (= 24000 (ecoin-llama--extra-cap)))))))

(ert-deftest ecoin-llama-test-halving-is-announced-after-a-plain-500 ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer
       (lambda (_) '(:status 500
                     :body (:error (:message "Context size has been exceeded.")))))
    (ecoin-llama-test--in-buffer "foo("
      (let ((ring (ecoin-llama--current-ring t)))
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
        (should (= 0 ecoin-llama--halvings))
        (ecoin-llama-test--put ring (ecoin-llama-test--chunk "a"))
        (dotimes (_ 2)
          (insert "x")
          (ecoin--request 'auto)
          (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight)))))
        (should (= 2 ecoin-llama--halvings))
        (should (= 1 (length (ecoin-llama-test--messages-matching "no completion"))))
        (should (= 1 (length (ecoin-llama-test--messages-matching "halving"))))))))

(ert-deftest ecoin-llama-test-a-halved-cap-changes-what-is-sent ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--in-buffer "foo("
      (let ((ring (ecoin-llama--current-ring t))
            (ecoin-llama-extra-max-chars 400))
        (ecoin-llama-test--put ring (ecoin-llama-test--chunk "a" 10)
                               (ecoin-llama-test--chunk "b" 10))
        (let ((full (cdr (ecoin-llama--ring-extra ring))))
          (setq ecoin-llama--halvings 1)
          (should-not (equal full (cdr (ecoin-llama--ring-extra ring))))
          (should (equal ["b.py"]
                         (vconcat (mapcar (lambda (o) (plist-get o :filename))
                                          (car (ecoin-llama--ring-extra ring)))))))))))

(ert-deftest ecoin-llama-test-the-cache-key-changes-with-the-ring ()
  (ecoin-llama-test--with-server (ecoin-llama-test--answer (lambda (_) "foo()"))
    (ecoin-llama-test--in-buffer "x = "
      (let ((ring (ecoin-llama--current-ring t))
            (a (ecoin-llama-test--chunk "a"))
            (b (ecoin-llama-test--chunk "b")))
        (ecoin-llama-test--put ring a)
        (ecoin-llama-test--show)
        (ecoin-dismiss)
        (ecoin--request 'auto)
        (should (equal "foo()" (ecoin-llama-test--ghost)))
        (should (= 1 (ecoin-llama-test--infills)))
        (ecoin-dismiss)
        ;; A new chunk: the answer was computed with other extra context.
        (ecoin-llama-test--put ring b)
        (ecoin--request 'auto)
        (ecoin-llama-test--wait #'ecoin-llama-test--ghost)
        (should (= 2 (ecoin-llama-test--infills)))
        (should (= 2 (length (plist-get (cadr (ecoin-llama-test--infill-bodies))
                                        :input_extra))))
        (ecoin-dismiss)
        ;; The same extra text again finds the first answer.
        (setf (ecoin-llama--ring-chunks ring) (list a))
        (cl-incf (ecoin-llama--ring-version ring))
        (ecoin--request 'auto)
        (should (equal "foo()" (ecoin-llama-test--ghost)))
        (should (= 2 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-typed-through-still-hits-with-an-unchanged-ring ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer (lambda (_) "foo(bar, baz)"))
    (ecoin-llama-test--in-buffer "x = "
      (ecoin-llama-test--put (ecoin-llama--current-ring t)
                             (ecoin-llama-test--chunk "a"))
      (ecoin-llama-test--show)
      (ecoin-dismiss)
      (insert "foo(b")
      (ecoin--request 'auto)
      (should (equal "ar, baz)" (ecoin-llama-test--ghost)))
      (should (= 1 (ecoin-llama-test--infills)))
      ;; With another ring the same typing is a miss.
      (ecoin-dismiss)
      (ecoin-llama-test--put (ecoin-llama--current-ring) (ecoin-llama-test--chunk "b"))
      (insert "a")
      (ecoin--request 'auto)
      (ecoin-llama-test--wait (lambda () (= 2 (ecoin-llama-test--infills))))
      (should (= 2 (ecoin-llama-test--infills))))))

(ert-deftest ecoin-llama-test-shifted-keys-keep-the-extra-id ()
  (let ((ctx (list :prefix "a\nb\nc\n" :middle "m" :suffix "\n" :extra-id "id1")))
    (ecoin-llama--cache-store ctx '("x"))
    (should (ecoin-llama--cache-has-p ctx))
    (should (ecoin-llama--cache-lookup
             (list :prefix "b\nc\n" :middle "m" :suffix "\n" :extra-id "id1")))
    (should-not (ecoin-llama--cache-lookup
                 (list :prefix "b\nc\n" :middle "m" :suffix "\n" :extra-id "id2")))
    (should-not (ecoin-llama--cache-lookup
                 (list :prefix "b\nc\n" :middle "m" :suffix "\n")))))

(ert-deftest ecoin-llama-test-status-shows-the-ring ()
  (ecoin-llama-test--in-buffer "x = "
    (should (string-match-p "ring 0 chunks / 0 queued / 0 extra chars"
                            (ecoin-backend-status 'llama)))
    (let ((ring (ecoin-llama--current-ring t)))
      (ecoin-llama-test--put ring (ecoin-llama-test--chunk "a" 3))
      (ecoin-llama--enqueue ring (ecoin-llama-test--chunk "b") t)
      (should (string-match-p
               (format "ring 1 chunks / 1 queued / %d extra chars"
                       (length (plist-get (ecoin-llama-test--chunk "a" 3) :text)))
               (ecoin-backend-status 'llama))))
    (ecoin-llama--reset)))

(ert-deftest ecoin-llama-test-reset-forgets-the-rings ()
  (ecoin-llama-test--in-buffer "x = "
    (let ((ring (ecoin-llama--current-ring t)))
      (ecoin-llama--enqueue ring (ecoin-llama-test--chunk "a") t)
      (setq ecoin-llama--last-ring (cons ring (current-buffer)))
      (ecoin-llama--reset)
      (should-not ecoin-llama--last-ring)
      (should (= 0 (hash-table-count ecoin-llama--rings))))))

;;;; Statistics

(defun ecoin-llama-test--timed-answer (content)
  "Handler: /infill answers CONTENT with fixed server timings."
  (ecoin-llama-test--answer
   (lambda (_) (list :body (list :content content
                                 :timings/prompt_n 120 :timings/prompt_ms 40.4
                                 :timings/predicted_n 8 :timings/predicted_ms 90.6
                                 :timings/cache_n 500)))))

(defun ecoin-llama-test--stat-rows ()
  "The rows `ecoin-stats' gets from the llama backend."
  (ecoin-backend-stats 'llama))

(ert-deftest ecoin-llama-test-stats-count-hits-typed-through-and-misses ()
  (ecoin-llama-test--with-server (ecoin-llama-test--timed-answer "foo(bar, baz)")
    (ecoin-llama-test--in-buffer "x = "
      (ecoin-stats-reset)
      (ecoin-llama-test--show)                  ; miss
      (ecoin-dismiss)
      (ecoin--request 'auto)                    ; exact hit
      (ecoin-dismiss)
      (insert "foo(b")
      (ecoin--request 'auto)                    ; typed-through hit
      (should (equal "ar, baz)" (ecoin-llama-test--ghost)))
      (should (equal '((exact . 1) (miss . 1) (typed . 1))
                     (sort (copy-sequence ecoin-llama--stat-counts)
                           (lambda (a b) (string< (symbol-name (car a))
                                                  (symbol-name (car b)))))))
      (should (equal "1 exact, 1 typed-through, 1 misses = 67% hit, since reset"
                     (cdr (assoc "cache" (ecoin-llama-test--stat-rows)))))
      (ecoin-stats-reset)
      (should-not ecoin-llama--stat-counts))))

(ert-deftest ecoin-llama-test-stats-timings-give-median-and-p95 ()
  (ecoin-llama-test--with-server (ecoin-llama-test--timed-answer "foo")
    (ecoin-llama-test--in-buffer "x = "
      (ecoin-stats-reset)
      (ecoin-llama-test--show 'manual)
      (let ((rows (ecoin-llama-test--stat-rows)))
        (should (equal "median 120, p95 120" (cdr (assoc "prompt_n" rows))))
        (should (equal "median 500, p95 500" (cdr (assoc "cache_n" rows))))
        (should (equal "median 91, p95 91" (cdr (assoc "predicted_ms" rows)))))
      ;; A manual request is not a cache miss: it never looks in the cache.
      (should-not (assoc "cache" (ecoin-llama-test--stat-rows)))
      (ecoin-stats-reset))))

(ert-deftest ecoin-llama-test-stats-count-prefetches ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--prefetch-answer "foo()\nbar()" "next")
    (let ((ecoin-llama-prefetch t))
      (ecoin-llama-test--in-buffer "x = "
        (ecoin-stats-reset)
        (ecoin-llama-test--show)
        (should (ecoin-llama-test--wait
                 (lambda () (and (= 2 (ecoin-llama-test--infills))
                                 (null ecoin-llama--inflight)))))
        (should (equal "1 prefetches, 0 warm-ups, since reset"
                       (cdr (assoc "background" (ecoin-llama-test--stat-rows)))))
        ;; The prefetch's timings are not the user's latency to a ghost.
        (should (= 1 (ecoin--ring-count ecoin-llama--stat-timings)))
        (ecoin-stats-reset)))))

(ert-deftest ecoin-llama-test-stats-appear-in-the-report ()
  (ecoin-llama-test--with-server (ecoin-llama-test--timed-answer "foo")
    (ecoin-llama-test--in-buffer "x = "
      (ecoin-stats-reset)
      (ecoin-llama-test--show)
      (ecoin-accept)
      (let ((report (ecoin--stats-report)))
        (should (string-match-p "^llama$" report))
        (should (string-match-p "accepted +1 = 100% (full 1, partial 0" report))
        (should (string-match-p "cache +0 exact, 0 typed-through, 1 misses = 0% hit"
                                report))
        (should (string-match-p "prompt_n +median 120" report)))
      (ecoin-stats-reset))))

(ert-deftest ecoin-llama-test-stats-recording-errors-do-not-escape ()
  (let ((ecoin-llama--stat-counts 'not-an-alist)
        (ecoin-llama--stat-timings nil))
    (should-not (ecoin-llama--stat-count 'exact))
    (should-not (ecoin-llama--stat-delivered
                 (ecoin-llama--make-job :prefetch nil)))))

;;;; Model selection (llama.cpp router)

(defconst ecoin-llama-test--not-loaded
  '(:error (:code 400 :message "model is not loaded"
            :type "invalid_request_error")))
(defconst ecoin-llama-test--not-found
  '(:error (:code 400 :message "model 'nope.gguf' not found"
            :type "invalid_request_error")))
(defconst ecoin-llama-test--router-stub
  '(:role "router" :model_path "none"))

(defun ecoin-llama-test--router-handler (props-reply)
  "A handler answering /props with PROPS-REPLY and /infill with \"ghost\"."
  (lambda (r)
    (if (equal (plist-get r :path) ecoin-llama--path-props)
        props-reply
      '(:body (:content "ghost")))))

(defun ecoin-llama-test--job-body (job)
  "The request body of JOB, as the server would parse it."
  (ecoin-llama--parse-json (decode-coding-string
                            (ecoin-llama--encode-body
                             (ecoin-llama--request-body job))
                            'utf-8)))

(ert-deftest ecoin-llama-test-model-in-completion-and-warmup-bodies ()
  (let ((ctx (list :prefix "" :middle "" :suffix "\n" :n-indent 0))
        (ecoin-llama-sampling '(:top_k 10 :model "from-sampling")))
    (dolist (job (list (ecoin-llama--make-job :ctx ctx)
                       (ecoin-llama--make-job :warmup t)))
      (let ((ecoin-llama-model nil))
        (should-not (plist-member (ecoin-llama-test--job-body job) :model)))
      (let ((ecoin-llama-model "qwen.gguf"))
        (should (equal "qwen.gguf"
                       (plist-get (ecoin-llama-test--job-body job) :model)))))))

(ert-deftest ecoin-llama-test-model-default-body-is-unchanged ()
  (let ((ctx (list :prefix "p" :middle "m" :suffix "s" :n-indent 0))
        (ecoin-llama-model nil))
    (should-not (plist-member (ecoin-llama--request-body
                               (ecoin-llama--make-job :ctx ctx))
                              :model))))

(ert-deftest ecoin-llama-test-props-path ()
  (let ((ecoin-llama-model nil))
    (should (equal "/props" (ecoin-llama--props-path))))
  (let ((ecoin-llama-model "m.gguf"))
    (should (equal "/props?model=m.gguf&autoload=false"
                   (ecoin-llama--props-path))))
  (let ((ecoin-llama-model "org/m b:Q4 \u00e9"))
    (should (equal "/props?model=org%2Fm%20b%3AQ4%20%C3%A9&autoload=false"
                   (ecoin-llama--props-path)))))

(ert-deftest ecoin-llama-test-probe-sends-the-model-query ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler (list :body ecoin-llama-test--props))
    (let ((ecoin-llama-model "a/b.gguf"))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin-llama-test--show)
        (let ((props (car ecoin-llama-test--requests)))
          (should (equal "/props" (plist-get props :path)))
          (should (equal "model=a%2Fb.gguf&autoload=false"
                         (plist-get props :query)))
          (should-not (string-match-p "[^ -~\r\n]" (plist-get props :head))))
        (should (equal "a/b.gguf"
                       (plist-get (car (ecoin-llama-test--infill-bodies))
                                  :model)))))))

(ert-deftest ecoin-llama-test-no-model-probes-plain-props ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler (list :body ecoin-llama-test--props))
    (ecoin-llama-test--in-buffer "foo("
      (ecoin-llama-test--show)
      (should (null (plist-get (car ecoin-llama-test--requests) :query)))
      (should-not (plist-member (car (ecoin-llama-test--infill-bodies)) :model)))))

(ert-deftest ecoin-llama-test-invalid-model-is-a-config-error ()
  (dolist (bad '("" "  " 5 :x))
    (let ((ecoin-llama-model bad))
      (should-error (ecoin-llama--target) :type 'user-error))))

(ert-deftest ecoin-llama-test-router-model-not-loaded-still-sends-the-request ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler
       (list :status 400 :body ecoin-llama-test--not-loaded))
    (let ((ecoin-llama-model "m.gguf")
          (ecoin-llama-wake-timeout 77))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin-llama-test--show 'manual)
        (should (= 1 (ecoin-llama-test--infills)))
        (should (ecoin-llama-test--messages-matching "loading m\\.gguf"))
        (should (equal '(77) (mapcar #'cadr (seq-filter
                                             (lambda (c)
                                               (equal (car c) ecoin-llama--path-infill))
                                             ecoin-llama-test--calls))))
        (should (eq 'ready ecoin-llama--state))))))

(ert-deftest ecoin-llama-test-router-model-not-loaded-spares-background-jobs ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler
       (list :status 400 :body ecoin-llama-test--not-loaded))
    (let ((ecoin-llama-model "m.gguf"))
      (ecoin-llama--target)
      (ecoin-llama-test--with-ring ring
        (let ((target (ecoin-llama--target))
              (ctx (list :prefix "" :middle "" :suffix "\n" :n-indent 0)))
          (dolist (job (list (ecoin-llama--make-job :warmup t :ring ring
                                                    :target target)
                             (ecoin-llama--make-job :prefetch t :ctx ctx
                                                    :ring ring :target target)))
            ;; Healthy long ago, so the job must probe.
            (setq ecoin-llama--state 'ready
                  ecoin-llama--last-ok (- (float-time)
                                          (* 2 ecoin-llama-reprobe-after)))
            (ecoin-llama--start job)
            (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
            (should (eq 'sleeping ecoin-llama--state))))
        (ecoin-llama-test--settle)
        (should (= 2 (ecoin-llama-test--count ecoin-llama--path-props)))
        (should (= 0 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-router-unknown-model-fails-with-backoff ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler
       (list :status 400 :body ecoin-llama-test--not-found))
    (let ((ecoin-llama-model "nope.gguf"))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () (eq 'error ecoin-llama--state))))
        (should (ecoin-llama-test--messages-matching
                 "no model nope\\.gguf; check `ecoin-llama-model'"))
        (should (ecoin-llama--in-backoff-p))
        (should-not ecoin-llama--config-failed)
        (should-not (ecoin-backend-available-p 'llama))
        (let ((seen (length ecoin-llama-test--requests)))
          (insert "x")
          (ecoin--request 'auto)
          (ecoin-llama-test--settle)
          (should (= seen (length ecoin-llama-test--requests))))
        (should (= 0 (ecoin-llama-test--infills)))
        (should-not (ecoin-backend-available-p 'llama))))))

(ert-deftest ecoin-llama-test-router-loading-model-is-loading ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler
       '(:status 503 :body (:error (:message "Loading model"
                                    :type "unavailable_error" :code 503))))
    (let ((ecoin-llama-model "m.gguf"))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () (eq 'loading ecoin-llama--state))))
        (should (= 0 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-router-unexpected-400-is-a-generic-error ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler
       '(:status 400 :body (:error (:message "something else"))))
    (let ((ecoin-llama-model "m.gguf"))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () (eq 'error ecoin-llama--state))))
        (should (ecoin-llama-test--messages-matching "answered 400: something else"))
        (should (= 0 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-router-without-model-fails-with-backoff ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler (list :body ecoin-llama-test--router-stub))
    (ecoin-llama-test--in-buffer "foo("
      (ecoin--request 'auto)
      (should (ecoin-llama-test--wait (lambda () (eq 'error ecoin-llama--state))))
      (should (ecoin-llama-test--messages-matching
               "is a llama\\.cpp router; set `ecoin-llama-model'"))
      (should (ecoin-llama--in-backoff-p))
      (should-not ecoin-llama--config-failed)
      (should-not (ecoin-backend-available-p 'llama))
      (should (= 0 (ecoin-llama-test--infills))))))

(ert-deftest ecoin-llama-test-model-change-clears-cache-and-reprobes ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler (list :body ecoin-llama-test--props))
    (ecoin-llama-test--in-buffer "foo("
      (let ((ecoin-llama-model "a.gguf"))
        (ecoin-llama-test--show)
        (ecoin-llama-test--show)        ; cache hit
        (should (= 1 (ecoin-llama-test--infills)))
        (should (= 1 (ecoin-llama-test--count ecoin-llama--path-props))))
      (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight)))
      (let ((ecoin-llama-model "b.gguf"))
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () (= 2 (ecoin-llama-test--infills)))))
        (should (= 2 (ecoin-llama-test--count ecoin-llama--path-props)))
        (should (equal "b.gguf"
                       (plist-get (cadr (ecoin-llama-test--infill-bodies))
                                  :model)))))))

(ert-deftest ecoin-llama-test-unchanged-model-does-not-reset ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (let ((ecoin-llama-model "a.gguf"))
      (ecoin-llama--target)
      (ecoin-llama-test--prime-ready)
      (ecoin-llama--target)
      (should (eq 'ready ecoin-llama--state)))
    (let ((ecoin-llama-model nil))
      (ecoin-llama--target)
      (should (eq 'unknown ecoin-llama--state)))))

(ert-deftest ecoin-llama-test-status-names-the-configured-model ()
  (let ((ecoin-llama-url "http://127.0.0.1:1")
        (ecoin-llama--props '(:total_slots 1 :model_path "/m/q.gguf"))
        (ecoin-llama-model "q.gguf"))
    (should (string-match-p "model q\\.gguf (server: /m/q\\.gguf);"
                            (ecoin-backend-status 'llama)))
    (let ((ecoin-llama-model nil))
      (should (string-match-p "model /m/q\\.gguf;"
                              (ecoin-backend-status 'llama))))))

;;;; Robustness: sockets, stuck jobs, reasons, timeouts, keys

(ert-deftest ecoin-llama-test-cancel-while-connecting-waits-for-the-sentinel ()
  (ecoin-llama-test--with-server (lambda (_r) '(:hang t))
    (let* ((conn (ecoin-llama--http (ecoin-llama--target) "GET" "/slow" nil 5
                                    #'ignore))
           (proc (ecoin-llama--conn-process conn))
           (orig-status (symbol-function 'process-status))
           (orig-delete (symbol-function 'delete-process))
           (deleted nil))
      (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
      (cl-letf (((symbol-function 'process-status)
                 (lambda (p) (if (eq p proc) 'connect (funcall orig-status p))))
                ((symbol-function 'delete-process)
                 (lambda (p) (if (eq p proc) (push p deleted) (funcall orig-delete p)))))
        (ecoin-llama--http-cancel conn)
        (should-not deleted)
        (should-not (ecoin-llama-test--http-buffers))
        (funcall (process-sentinel proc) proc "deleted\n")
        (should (equal (list proc) deleted))
        (should (eq #'ignore (process-sentinel proc))))
      (when (process-live-p proc) (funcall orig-delete proc)))))

(ert-deftest ecoin-llama-test-cancel-of-an-open-socket-deletes-it-at-once ()
  (ecoin-llama-test--with-server (lambda (_r) '(:hang t))
    (let* ((conn (ecoin-llama--http (ecoin-llama--target) "GET" "/slow" nil 5
                                    #'ignore))
           (proc (ecoin-llama--conn-process conn)))
      (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
      (ecoin-llama--http-cancel conn)
      (should-not (process-live-p proc)))))

(ert-deftest ecoin-llama-test-a-raw-byte-in-the-buffer-still-gets-a-ghost ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--in-buffer (string (unibyte-char-to-multibyte 233))
      (ecoin--request 'manual)
      (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
      (should (equal "ghost" (ecoin-llama-test--ghost)))
      (should-not ecoin-llama--inflight))))

(ert-deftest ecoin-llama-test-a-failed-encoding-ends-the-job-with-a-reason ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (let ((orig (symbol-function 'ecoin-llama--encode-body)))
      (cl-letf (((symbol-function 'ecoin-llama--encode-body)
                 (lambda (object)
                   (if (plist-get object :prompt)
                       (error "encoding boom")
                     (funcall orig object)))))
        (ecoin-llama-test--in-buffer "foo("
          (ecoin-complete)
          (should (ecoin-llama-test--wait
                   (lambda () (and ecoin-llama-test--messages
                                   (null ecoin-llama--inflight)))))
          (should (null ecoin-llama--inflight))
          (should (= 1 (length (ecoin-llama-test--messages-matching
                                "encoding boom"))))))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin-complete)
        (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
        (should (equal "ghost" (ecoin-llama-test--ghost)))))))

(defun ecoin-llama-test--prefix-count (message)
  "How many \"ecoin: \" prefixes MESSAGE has."
  (1- (length (split-string message "ecoin: "))))

(defun ecoin-llama-test--manual-messages (handler &optional before timeout)
  "Messages shown for a manual request to a server scripted by HANDLER.
BEFORE runs first; TIMEOUT overrides `ecoin-llama-request-timeout'."
  (let (shown)
    (ecoin-llama-test--with-server handler
      (let ((ecoin-llama-request-timeout (or timeout 2)))
        (ecoin-llama-test--in-buffer "foo("
          (when before (funcall before))
          (ecoin-complete)
          (should (ecoin-llama-test--wait
                   (lambda () (and ecoin-llama-test--messages
                                   (null ecoin-llama--inflight)))))
          (should (cl-every (lambda (m) (= 1 (ecoin-llama-test--prefix-count m)))
                            ecoin-llama-test--messages))
          (setq shown ecoin-llama-test--messages))))
    shown))

(defun ecoin-llama-test--props-only (props-reply &optional infill-reply)
  "Handler: /props answers PROPS-REPLY; /infill answers INFILL-REPLY or hangs."
  (lambda (r)
    (if (equal (plist-get r :path) ecoin-llama--path-props)
        props-reply
      (or infill-reply '(:hang t)))))

(ert-deftest ecoin-llama-test-manual-reason-refused-is-unreachable ()
  (let ((messages (ecoin-llama-test--manual-messages
                   #'ecoin-llama-test--default-handler #'ecoin-llama-test--stop)))
    (should (string-match-p "unreachable" (car messages)))))

(ert-deftest ecoin-llama-test-manual-reason-props-503-is-loading ()
  (let ((messages (ecoin-llama-test--manual-messages
                   (lambda (_r) '(:status 503 :body (:error (:message "Loading")))))))
    (should (string-match-p "loading" (car messages)))))

(ert-deftest ecoin-llama-test-manual-reason-props-401-names-the-api-key ()
  (let ((messages (ecoin-llama-test--manual-messages
                   (lambda (_r) '(:status 401 :body (:error (:code 401)))))))
    (should (string-match-p "API key" (car messages)))))

(ert-deftest ecoin-llama-test-manual-reason-hang-says-no-completion-within ()
  (let ((messages (ecoin-llama-test--manual-messages
                   (ecoin-llama-test--props-only
                    (list :body ecoin-llama-test--props))
                   nil 0.5)))
    (should (string-match-p "no completion within" (car messages)))))

(ert-deftest ecoin-llama-test-manual-reason-empty-completion-is-no-suggestion ()
  (let ((messages (ecoin-llama-test--manual-messages
                   (ecoin-llama-test--props-only
                    (list :body ecoin-llama-test--props)
                    '(:body (:content ""))))))
    (should (equal "ecoin: no suggestion" (car messages)))))

(ert-deftest ecoin-llama-test-timeouts-of-automatic-requests-are-reported-once ()
  (let ((n 0))
    (ecoin-llama-test--with-server
        (lambda (r)
          (if (equal (plist-get r :path) ecoin-llama--path-props)
              (list :body ecoin-llama-test--props)
            (if (<= (cl-incf n) 2) '(:hang t) '(:body (:content "ghost")))))
      (let ((ecoin-llama-request-timeout 0.5))
        (ecoin-llama-test--in-buffer "foo("
          (ecoin--request 'auto)
          (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
          (should (string-match-p "no completion within" (ecoin-backend-status 'llama)))
          (insert "x")
          (ecoin--request 'auto)
          (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
          (should (= 1 (length (ecoin-llama-test--messages-matching
                                "ecoin-llama-request-timeout"))))
          ;; A successful request clears the last error.
          (insert "y")
          (ecoin--request 'auto)
          (should (ecoin-llama-test--wait #'ecoin-llama-test--ghost))
          (should (string-match-p "last error none" (ecoin-backend-status 'llama))))))))

(ert-deftest ecoin-llama-test-a-cancelled-request-that-times-out-is-reported-not-resent ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--props-only (list :body ecoin-llama-test--props))
    (let ((ecoin-llama-request-timeout 0.5))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin-llama-test--prime-ready)
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
        (ecoin-backend-cancel 'llama ecoin-llama--inflight)
        (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
        (should (equal "no completion within 0.5 s" ecoin-llama--last-error))
        (should (= 1 (length (ecoin-llama-test--messages-matching
                              "did not answer within 0.5 s"))))
        (ecoin-llama-test--settle 0.3)
        (should (= 1 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-a-cancelled-request-while-sleeping-is-not-resent ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--props-only
       (list :body (plist-put (copy-sequence ecoin-llama-test--props)
                              :is_sleeping t)))
    (let ((ecoin-llama-request-timeout 0.5))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin-llama-test--prime-ready)
        (ecoin--request 'auto)
        (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
        (ecoin-backend-cancel 'llama ecoin-llama--inflight)
        (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
        (should-not ecoin-llama--last-error)
        (ecoin-llama-test--settle 0.3)
        (should (= 1 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-a-failing-key-function-is-reported-once ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (let ((ecoin-llama-api-key (lambda () (error "key function boom"))))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin--request 'auto)
        (ecoin--request 'auto)
        (should (= 1 (length (ecoin-llama-test--messages-matching
                              "key function boom"))))
        (should (= 0 (ecoin-llama-test--infills)))))))

(ert-deftest ecoin-llama-test-a-missing-key-file-is-not-read-or-shown ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (let ((ecoin-llama-api-key "~/ecoin-no-such-key-file-xyz"))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin--request 'auto)
        (should (= 1 (length (ecoin-llama-test--messages-matching "is not readable"))))
        (ecoin-llama-test--settle 0.1)
        (should (= 0 (ecoin-llama-test--infills)))
        (should-not (ecoin-llama-test--messages-matching
                     "ecoin-no-such-key-file-xyz"))))))

(ert-deftest ecoin-llama-test-a-router-model-not-loaded-announces-loading-once ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--router-handler
       (list :status 400 :body ecoin-llama-test--not-loaded))
    (let ((ecoin-llama-model "m.gguf"))
      (ecoin-llama-test--in-buffer "foo("
        (ecoin--request 'manual)
        (should (ecoin-llama-test--wait (lambda () (= 1 (ecoin-llama-test--infills)))))
        (should (= 1 (length (ecoin-llama-test--messages-matching "loading"))))
        (should-not (ecoin-llama-test--messages-matching "waking"))))))

;;;; Settings changes, exclusion, projects, key files, hooks

(ert-deftest ecoin-llama-test-url-change-forgets-the-server ()
  (ecoin-llama-test--no-traffic
   (cl-letf (((symbol-function 'message) #'ignore))
     (ecoin-llama--cache-store '(:prefix "p" :middle "m" :suffix "s") '("x"))
     ;; The first URL ever seen resets nothing.
     (should (ecoin-backend-available-p 'llama))
     (should (= 1 (hash-table-count ecoin-llama--cache)))
     (ecoin-llama--set-state 'down "down")
     (should-not (ecoin-backend-available-p 'llama))
     (let ((ecoin-llama-url "http://127.0.0.1:2"))
       (should (ecoin-backend-available-p 'llama))
       (should-not ecoin-llama--backoff-until)
       (should (= 0 (hash-table-count ecoin-llama--cache)))))))

(ert-deftest ecoin-llama-test-model-change-forgets-the-server ()
  (ecoin-llama-test--no-traffic
   (cl-letf (((symbol-function 'message) #'ignore))
     (let ((ecoin-llama-model "a.gguf"))
       (ecoin-backend-available-p 'llama)
       (ecoin-llama--set-state 'down "down")
       (should-not (ecoin-backend-available-p 'llama))
       (let ((ecoin-llama-model "b.gguf"))
         (should (ecoin-backend-available-p 'llama))
         (should-not ecoin-llama--backoff-until))))))

(ert-deftest ecoin-llama-test-a-changed-key-clears-unauthorized ()
  (ecoin-llama-test--no-traffic
   (cl-letf (((symbol-function 'message) #'ignore))
     (let ((ecoin-llama-api-key "bad"))
       (ecoin-llama--target)
       (ecoin-llama--set-state 'unauthorized "rejected")
       (should-not (ecoin-backend-available-p 'llama))
       (let ((ecoin-llama-api-key "good"))
         (should (ecoin-backend-available-p 'llama))
         (should (eq 'unknown ecoin-llama--state))))
     ;; The same key keeps the failure.
     (ecoin-llama--set-state 'unauthorized "rejected")
     (let ((ecoin-llama-api-key "good"))
       (should-not (ecoin-backend-available-p 'llama))))))

(ert-deftest ecoin-llama-test-rings-survive-a-settings-change-until-restart ()
  (ecoin-llama-test--with-dir dir
    (cl-letf (((symbol-function 'message) #'ignore))
      (let ((buffer (ecoin-llama-test--file dir "a.py" (ecoin-llama-test--code "a" 10))))
        (ecoin-llama--note-switch buffer)
        (should (= 1 (hash-table-count ecoin-llama--rings)))
        (let ((ecoin-llama-url "http://127.0.0.1:1"))
          (ecoin-backend-available-p 'llama))
        (let ((ecoin-llama-url "http://127.0.0.1:2"))
          (ecoin-backend-available-p 'llama)
          (should (= 1 (hash-table-count ecoin-llama--rings))))
        (ecoin-restart)
        (should (= 0 (hash-table-count ecoin-llama--rings)))))))

(ert-deftest ecoin-llama-test-excluded-files-leave-the-extra-context-at-once ()
  (ecoin-llama-test--with-dir dir
    (let* ((file (expand-file-name "a.txt" dir))
           (ring (ecoin-llama--make-ring))
           (names (lambda ()
                    (mapcar (lambda (o) (plist-get o :filename))
                            (car (ecoin-llama--ring-extra ring))))))
      (ecoin-llama-test--put ring (list :filename "a.txt" :file file
                                        :text "x = 1\ny = 2\nz = 3\n"))
      (should (equal '("a.txt") (funcall names)))
      (let ((ecoin-exclude-file-regexps '("a\\.txt\\'")))
        (should-not (funcall names)))
      (should (equal '("a.txt") (funcall names))))))

(ert-deftest ecoin-llama-test-projects-never-share-chunks ()
  (skip-unless (executable-find "git"))
  (let ((real-root (symbol-function 'ecoin-llama--project-root)))
    (ecoin-llama-test--with-dir dir
      (cl-letf (((symbol-function 'ecoin-llama--project-root) real-root))
        (let ((one (file-name-as-directory (expand-file-name "one" dir)))
              (two (file-name-as-directory (expand-file-name "two" dir))))
          (dolist (d (list one two))
            (make-directory d t)
            (call-process "git" nil nil nil "init" "-q" d))
          (let ((a (ecoin-llama-test--file one "a.py" (ecoin-llama-test--code "a" 10)))
                (b (ecoin-llama-test--file two "b.py" (ecoin-llama-test--code "b" 10))))
            (ecoin-llama--note-switch a)
            (ecoin-llama--note-switch b)
            (should (equal '("a.py") (mapcar (lambda (c) (plist-get c :filename))
                                             (ecoin-llama-test--queue a))))
            (should (equal '("b.py") (mapcar (lambda (c) (plist-get c :filename))
                                             (ecoin-llama-test--queue b))))
            (should-not (eq (with-current-buffer a (ecoin-llama--current-ring))
                            (with-current-buffer b (ecoin-llama--current-ring))))))))))

(ert-deftest ecoin-llama-test-key-file-is-reread-when-it-changes ()
  (let* ((dir (file-name-as-directory (make-temp-file "ecoin-key" t)))
         (one (expand-file-name "one.key" dir))
         (two (expand-file-name "two.key" dir)))
    (unwind-protect
        (progn
          (with-temp-file one (insert "key-one\n"))
          (with-temp-file two (insert "key-two-file\n"))
          (let ((ecoin-llama-api-key one))
            (should (equal "key-one" (ecoin-llama--api-key)))
            (with-temp-file one (insert "key-one-changed\n"))
            (set-file-times one (seconds-to-time (+ (float-time) 120)))
            (should (equal "key-one-changed" (ecoin-llama--api-key)))
            (setq ecoin-llama-api-key two)
            (should (equal "key-two-file" (ecoin-llama--api-key)))))
      (delete-directory dir t))))

(ert-deftest ecoin-llama-test-hooks-are-installed-and-removed-on-unload ()
  (let ((window-hooks (list 'window-buffer-change-functions)))
    (when (boundp 'window-selection-change-functions)
      (push 'window-selection-change-functions window-hooks))
    (should (memq #'ecoin-llama--on-command post-command-hook))
    (should (memq #'ecoin-llama--before-command pre-command-hook))
    (should (memq #'ecoin-llama--on-save after-save-hook))
    (dolist (hook window-hooks)
      (should (memq #'ecoin-llama--on-window-change (symbol-value hook))))
    (unwind-protect
        (progn
          (ecoin-llama-unload-function)
          (should-not (memq #'ecoin-llama--on-command post-command-hook))
          (should-not (memq #'ecoin-llama--before-command pre-command-hook))
          (should-not (memq #'ecoin-llama--on-save after-save-hook))
          (dolist (hook window-hooks)
            (should-not (memq #'ecoin-llama--on-window-change (symbol-value hook)))))
      (add-hook 'post-command-hook #'ecoin-llama--on-command)
      (add-hook 'pre-command-hook #'ecoin-llama--before-command)
      (add-hook 'after-save-hook #'ecoin-llama--on-save)
      (dolist (hook window-hooks)
        (add-hook hook #'ecoin-llama--on-window-change)))))

(defun ecoin-llama-test--run-in (buffer command thunk)
  "Call THUNK in BUFFER between the command hooks, as if it were COMMAND."
  (with-current-buffer buffer
    (let ((this-command command))
      (run-hooks 'pre-command-hook)
      (funcall thunk)
      (run-hooks 'post-command-hook))))

(ert-deftest ecoin-llama-test-text-from-an-excluded-file-is-not-credited-to-another ()
  (ecoin-llama-test--with-dir dir
    (let ((env (ecoin-llama-test--file dir ".env" "A=1\nB=2\nC=3\nD=4\n"))
          (notes (ecoin-llama-test--file dir "notes.txt" "one\ntwo\nthree\nfour\n")))
      (ecoin-llama-test--run-in env 'kill-ring-save
                                (lambda () (kill-ring-save (point-min) (point-max))))
      ;; As M-w without a region does: the head is still the text from .env.
      (ecoin-llama-test--run-in notes 'kill-ring-save #'ignore)
      (ecoin-llama--poll-kill)
      (should-not (ecoin-llama-test--queue notes))
      (ecoin-llama-test--run-in notes 'kill-region
                                (lambda ()
                                  (let ((last-command 'kill-region))
                                    (kill-region (point-min) (+ (point-min) 4)))))
      (should (string-prefix-p "A=1" (car kill-ring)))
      (ecoin-llama--poll-kill)
      (should-not (ecoin-llama-test--queue notes))
      (ecoin-llama-test--run-in
       notes 'kill-ring-save
       (lambda () (kill-new (concat (ecoin-llama-test--code "n" 5) "\n"))))
      (ecoin-llama--poll-kill)
      (should (equal '("notes.txt")
                     (mapcar (lambda (c) (plist-get c :filename))
                             (ecoin-llama-test--queue notes)))))))

;;;; Split replies and wake timeouts

(ert-deftest ecoin-llama-test-a-split-completion-is-delivered-whole ()
  (ecoin-llama-test--with-server
      (ecoin-llama-test--answer (lambda (_) (list :split t :body '(:content "whole"))))
    (ecoin-llama-test--in-buffer "foo("
      (should (equal "whole" (ecoin-llama-test--show))))))

(ert-deftest ecoin-llama-test-a-split-chunked-completion-is-delivered-whole ()
  (let ((raw (concat "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"
                     "b\r\n{\"content\":\r\n8\r\n\"whole\"}\r\n0\r\n\r\n")))
    (ecoin-llama-test--with-server
        (ecoin-llama-test--answer (lambda (_) (list :split t :raw raw)))
      (ecoin-llama-test--in-buffer "foo("
        (should (equal "whole" (ecoin-llama-test--show)))))))

(ert-deftest ecoin-llama-test-a-timeout-then-sleep-wakes-once-then-gives-up ()
  (let ((props 0) (infills 0))
    (ecoin-llama-test--with-server
        (lambda (r)
          (if (equal (plist-get r :path) ecoin-llama--path-props)
              (list :body (if (= 1 (cl-incf props))
                              ecoin-llama-test--props
                            (plist-put (copy-sequence ecoin-llama-test--props)
                                       :is_sleeping t)))
            (cl-incf infills)
            '(:hang t)))
      (let ((ecoin-llama-request-timeout 0.3)
            (ecoin-llama-wake-timeout 0.5))
        (ecoin-llama-test--in-buffer "foo("
          (ecoin--request 'manual)
          (should (ecoin-llama-test--wait (lambda () (null ecoin-llama--inflight))))
          (should (eq 'error ecoin-llama--state))
          ;; The backend announces the error once, the manual request reports it.
          (should (= 2 (length (ecoin-llama-test--messages-matching "did not wake up"))))
          ;; One completion sent at the normal timeout, one at the wake timeout.
          (should (equal '(0.5 0.3)
                         (mapcar #'cadr (seq-filter
                                         (lambda (c)
                                           (equal (car c) ecoin-llama--path-infill))
                                         ecoin-llama-test--calls))))
          (ecoin-llama-test--settle 0.3)
          (should (= 2 infills))
          (should (= 3 (ecoin-llama-test--count ecoin-llama--path-props))))))))

;;;; Cache, repetition and limits

(defun ecoin-llama-test--letters (n)
  "A string of N letters, cycling through the alphabet."
  (apply #'string (cl-loop for i below n collect (+ ?a (% i 26)))))

(ert-deftest ecoin-llama-test-a-cache-miss-hashes-a-few-times-in-a-long-buffer ()
  (with-temp-buffer
    (dotimes (i 300) (insert (format "%-60s\n" (format "line %d" i))))
    (goto-char (point-max))
    (ecoin-llama--cache-store (ecoin-llama--context) '("warm"))
    (insert "z")
    (let ((ctx (ecoin-llama--context))
          (hashes 0)
          (orig (symbol-function 'secure-hash)))
      (cl-letf (((symbol-function 'secure-hash)
                 (lambda (&rest args) (cl-incf hashes) (apply orig args))))
        (should-not (ecoin-llama--cache-lookup ctx)))
      (should (<= hashes 6)))))

(ert-deftest ecoin-llama-test-typed-through-crosses-a-newline ()
  (ecoin-llama-test--with-server (ecoin-llama-test--answer (lambda (_) "foo\nbar"))
    (ecoin-llama-test--in-buffer "x = "
      (ecoin-llama-test--show)
      (ecoin-dismiss)
      (insert "foo\nb")
      (ecoin--request 'auto)
      (should (equal "ar" (ecoin-llama-test--ghost)))
      (should (= 1 (ecoin-llama-test--infills))))))

(ert-deftest ecoin-llama-test-the-cache-keeps-the-newest-sixteen-middles ()
  (ecoin-llama--reset)
  (dotimes (i 17)
    (ecoin-llama--cache-store (list :prefix "p" :middle (format "m%d" i) :suffix "s")
                              (list (format "c%d" i))))
  (should (= 1 (hash-table-count ecoin-llama--cache)))
  (should (= 16 (length (gethash (ecoin-llama--cache-key "p" "s") ecoin-llama--cache))))
  (should-not (ecoin-llama--cache-has-p (list :prefix "p" :middle "m0" :suffix "s")))
  (should (ecoin-llama--cache-has-p (list :prefix "p" :middle "m16" :suffix "s")))
  (ecoin-llama--reset))

(ert-deftest ecoin-llama-test-repetition-needs-six-short-or-four-long-units-at-the-end ()
  (dolist (line '("abcabcabcabcabcabc"
                  "0123456789012345678901234567890123456789"
                  "foo abcabcabcabcabcabc"
                  "xx0123456789012345678901234567890123456789"))
    (should (ecoin-llama--repetitive-p line)))
  (dolist (line (list "abcabcabcabcabc"
                      (apply #'concat (make-list 3 "abcdefghij"))
                      "abcabcabcabcabcabcx"))
    (should-not (ecoin-llama--repetitive-p line))))

(ert-deftest ecoin-llama-test-repetition-check-is-fast-on-long-lines ()
  (let ((line (concat (make-string 4000 ?A) "\""))
        (start (float-time)))
    (should-not (ecoin-llama--repetitive-p line))
    (should (< (- (float-time) start) 0.5))))

(ert-deftest ecoin-llama-test-a-long-line-before-point-is-cut-to-the-cap ()
  (let* ((ecoin-llama-max-prefix-chars 100)
         (line (ecoin-llama-test--letters 1000)))
    (ecoin-llama-test--context (concat line "|")
      (should (equal (substring line -100) (plist-get ctx :middle)))
      (should (equal "" (plist-get ctx :prefix))))))

(ert-deftest ecoin-llama-test-a-long-line-after-point-is-cut-to-the-cap ()
  (let* ((ecoin-llama-max-suffix-chars 100)
         (line (ecoin-llama-test--letters 1000)))
    (ecoin-llama-test--context (concat "|" line "\nnext line\n")
      (should (equal (substring line 0 100) (plist-get ctx :suffix)))
      (should-not (string-match-p "next" (plist-get ctx :suffix))))))

(ert-deftest ecoin-llama-test-no-picks-from-a-buffer-over-the-size-limit ()
  (let ((ecoin-max-chars 100))
    (ecoin-llama-test--with-dir dir
      (let ((buffer (ecoin-llama-test--file dir "a.py" (ecoin-llama-test--code "a" 20))))
        (ecoin-llama--note-switch buffer)
        (should-not (ecoin-llama-test--queue buffer))))))

(ert-deftest ecoin-llama-test-no-copies-of-more-than-the-size-limit ()
  (let ((ecoin-max-chars 100))
    (ecoin-llama-test--with-dir dir
      (let ((buffer (ecoin-llama-test--file dir "a.py" "x\n")))
        (with-current-buffer buffer
          (let ((this-command 'kill-ring-save))
            (run-hooks 'pre-command-hook)
            (kill-new (concat (ecoin-llama-test--code "k" 10) "\n"))
            (run-hooks 'post-command-hook)))
        (ecoin-llama--poll-kill)
        (should-not (ecoin-llama-test--queue buffer))))))

(ert-deftest ecoin-llama-test-a-chunk-is-at-most-4000-chars-and-ends-in-a-newline ()
  (ecoin-llama-test--with-dir dir
    (let ((buffer (ecoin-llama-test--file dir "a.py" "x\n"))
          (text (concat (mapconcat (lambda (_) (make-string 199 ?x))
                                   (number-sequence 1 40) "\n")
                        "\n")))
      (with-current-buffer buffer
        (let ((this-command 'kill-ring-save))
          (run-hooks 'pre-command-hook)
          (kill-new text)
          (run-hooks 'post-command-hook)))
      (ecoin-llama--poll-kill)
      (let ((chunk (car (ecoin-llama-test--queue buffer))))
        (should chunk)
        (should (<= (length (plist-get chunk :text)) 4000))
        (should (string-suffix-p "\n" (plist-get chunk :text)))))))

(ert-deftest ecoin-llama-test-an-oversize-newest-chunk-does-not-drop-older-ones ()
  (let* ((ecoin-llama-extra-max-chars 150)
         (ring (ecoin-llama--make-ring
                :chunks (list (list :filename "old.py"
                                    :text (concat (make-string 99 ?a) "\n"))
                              (list :filename "new.py"
                                    :text (concat (make-string 199 ?b) "\n"))))))
    (should (equal '("old.py")
                   (mapcar (lambda (o) (plist-get o :filename))
                           (car (ecoin-llama--ring-extra ring)))))))

(ert-deftest ecoin-llama-test-a-queued-request-starts-when-the-one-in-flight-ends ()
  (let ((n 0))
    (ecoin-llama-test--with-server
        (lambda (r)
          (if (equal (plist-get r :path) ecoin-llama--path-props)
              (list :body ecoin-llama-test--props)
            (cl-incf n)
            (if (= n 1)
                '(:delay 0.2 :body (:content "first"))
              '(:body (:content "second")))))
      ;; Far longer than the answer takes: only the end of the request may start it.
      (let ((ecoin-llama-retry-delay 5))
        (ecoin-llama-test--in-buffer "x = "
          (ecoin-llama-test--prime-ready)
          (ecoin--request 'auto)
          (should (ecoin-llama-test--wait (lambda () ecoin-llama-test--requests)))
          (insert "y")
          (ecoin--request 'auto)
          (should ecoin-llama--queued)
          (should (ecoin-llama-test--wait
                   (lambda () (equal "second" (ecoin-llama-test--ghost)))
                   2)))))))

(ert-deftest ecoin-llama-test-the-queue-waits-while-a-ghost-shows ()
  (ecoin-llama-test--with-server #'ecoin-llama-test--default-handler
    (ecoin-llama-test--with-ring ring
      (let ((chunk (ecoin-llama-test--chunk "a")))
        (ecoin-llama--enqueue ring chunk t)
        (ecoin-llama-test--display-and-note "foo")
        (ecoin-llama--ring-promote)
        (should (equal (list chunk) (ecoin-llama--ring-queue ring)))
        (should-not (ecoin-llama--ring-chunks ring))
        (ecoin-dismiss)
        (ecoin-llama--ring-promote)
        (should-not (ecoin-llama--ring-queue ring))
        (should (equal (list chunk) (ecoin-llama--ring-chunks ring)))))))

(provide 'ecoin-llama-test)
;;; ecoin-llama-test.el ends here
