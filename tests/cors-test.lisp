;;;; middleware-protocol/clack: CORS-HANDLER (cors.lisp), and parity with
;;;; Flask-CORS (tests/gold/cors.sexp, from tests/parity/cors_gold.py).

(in-package #:middleware-protocol/tests)

(defparameter +origin-a+ "https://a.example")
(defparameter +origin-b+ "https://b.example")

(defun %cors-env (method &rest headers)
  "A Clack env for METHOD /hello; HEADERS alternate names and values."
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name value) on headers by #'cddr
          do (setf (gethash (string-downcase name) table) value))
    (list :request-method method
          :script-name ""
          :path-info "/hello"
          :query-string nil
          :server-name "localhost"
          :server-port 8080
          :remote-addr "127.0.0.1"
          :headers table)))

(defun %cors-request (method &rest headers)
  (make-instance 'clack-request :env (apply #'%cors-env method headers)))

(defvar *app-calls* 0
  "How many times the terminal app of %CORS-HANDLER ran.")

(defun %app-response ()
  (list 200 (list :content-type "text/plain") (list "hi")))

(defun %cors-handler (&rest initargs &key (response nil response-p) &allow-other-keys)
  "A CORS-HANDLER in front of a counting Clack app answering RESPONSE (default
%APP-RESPONSE, a fresh list per call)."
  (let ((initargs (loop for (k v) on initargs by #'cddr
                        unless (eq k :response) collect k and collect v)))
    (apply #'make-handler '(cors-handler clack-handler)
           :app (lambda (env)
                  (declare (ignore env))
                  (incf *app-calls*)
                  (if response-p response (%app-response)))
           initargs)))

(defun %header (response name)
  "The value of header NAME (STRING-EQUAL) in an immediate RESPONSE, or NIL."
  (loop for (key value) on (second response) by #'cddr
        when (string-equal (string key) (string name))
          return value))

(defun %cors-header-names (response)
  "The names of RESPONSE's Access-Control-* and Vary headers, lowercased."
  (loop for (key) on (second response) by #'cddr
        for name = (string-downcase (string key))
        when (or (string= name "vary")
                 (and (> (length name) 15) (string= "access-control-" name :end2 15)))
          collect name))

;;; Simple requests

(deftest cors-simple-request
  (let* ((*app-calls* 0)
         (handler (%cors-handler :cors-origins (list +origin-a+ +origin-b+)))
         (response (handle handler (%cors-request :get "origin" +origin-b+))))
    (ok (= 1 *app-calls*) "the app answers")
    (ok (= 200 (first response)))
    (ok (equal '("hi") (third response)) "the body is the app's")
    (ok (equal "text/plain" (%header response :content-type)) "the app's headers stay")
    (ok (equal +origin-b+ (%header response :access-control-allow-origin)))
    (ok (equal "Origin" (%header response :vary)))
    (ok (null (%header response :access-control-allow-credentials)))
    (ok (null (%header response :access-control-allow-methods)) "methods only on a preflight")
    (ok (null (%header response :access-control-max-age)))))

(deftest cors-simple-request-origin-compared-case-insensitively
  (let ((response (handle (%cors-handler :cors-origins +origin-a+)
                          (%cors-request :get "origin" "HTTPS://A.EXAMPLE"))))
    (ok (equal "HTTPS://A.EXAMPLE" (%header response :access-control-allow-origin))
        "the origin as sent")))

(deftest cors-expose-headers
  (let ((response (handle (%cors-handler :cors-expose-headers '("X-Total" "X-Page"))
                          (%cors-request :get "origin" +origin-a+))))
    (ok (equal "X-Total, X-Page" (%header response :access-control-expose-headers)))))

(deftest cors-no-origin-is-untouched
  (let* ((*app-calls* 0)
         (app-response (%app-response))
         (called nil)
         (handler (%cors-handler :response app-response
                                 :cors-origins (lambda (request)
                                                 (declare (ignore request))
                                                 (setf called t)
                                                 :all))))
    (ok (eq app-response (handle handler (%cors-request :get))) "the response, EQ")
    (ok (= 1 *app-calls*))
    (ok (not called) "no option function runs without an Origin")))

(deftest cors-options-without-request-method-is-not-a-preflight
  (let* ((*app-calls* 0)
         (response (handle (%cors-handler) (%cors-request :options "origin" +origin-a+))))
    (ok (= 1 *app-calls*) "plain OPTIONS reaches the app")
    (ok (equal +origin-a+ (%header response :access-control-allow-origin)))
    (ok (null (%header response :access-control-allow-methods)))))

;;; Preflight

(deftest cors-preflight-answered-at-once
  (let* ((*app-calls* 0)
         (handler (%cors-handler :cors-origins (list +origin-a+)
                                 :cors-methods '(:get :post "PUT")
                                 :cors-allow-headers '("Content-Type" :x-token)
                                 :cors-max-age 600))
         (response (handle handler (%cors-request :options
                                                  "origin" +origin-a+
                                                  "access-control-request-method" "PUT"
                                                  "access-control-request-headers"
                                                  "content-type, X-Token, x-other"))))
    (ok (= 0 *app-calls*) "the app does not run")
    (ok (= 200 (first response)))
    (ok (null (third response)) "no body")
    (ok (equal +origin-a+ (%header response :access-control-allow-origin)))
    (ok (equal "Origin" (%header response :vary)))
    (ok (equal "GET, POST, PUT" (%header response :access-control-allow-methods)))
    (ok (equal "content-type, X-Token" (%header response :access-control-allow-headers))
        "the requested headers that are allowed, as written")
    (ok (equal "600" (%header response :access-control-max-age)))))

(deftest cors-preflight-all-headers-echoed
  (let ((response (handle (%cors-handler)
                          (%cors-request :options
                                         "origin" +origin-a+
                                         "access-control-request-method" "DELETE"
                                         "access-control-request-headers" "X-Custom,x-two"))))
    (ok (equal "X-Custom, x-two" (%header response :access-control-allow-headers)))
    (ok (equal "GET, HEAD, POST, OPTIONS, PUT, PATCH, DELETE"
               (%header response :access-control-allow-methods)))
    (ok (null (%header response :access-control-max-age)))))

(deftest cors-preflight-method-not-allowed
  (let ((response (handle (%cors-handler :cors-methods '("GET") :cors-max-age 60)
                          (%cors-request :options
                                         "origin" +origin-a+
                                         "access-control-request-method" "DELETE"))))
    (ok (equal +origin-a+ (%header response :access-control-allow-origin)))
    (ok (null (%header response :access-control-allow-methods)))
    (ok (null (%header response :access-control-allow-headers)))
    (ok (null (%header response :access-control-max-age)))))

(deftest cors-preflight-through-a-streaming-terminal-still-answers-at-once
  (let* ((*app-calls* 0)
         (handler (%cors-handler :response (streaming-app-response '(200 ()) "x"))))
    (let ((response (handle handler (%cors-request :options
                                                   "origin" +origin-a+
                                                   "access-control-request-method" "GET"))))
      (ok (listp response) "an immediate response")
      (ok (= 0 *app-calls*)))))

;;; Refused origins

(deftest cors-refused-origin
  (let* ((*app-calls* 0)
         (handler (%cors-handler :cors-origins (list +origin-a+)))
         (simple (handle handler (%cors-request :get "origin" "https://evil.example"))))
    (ok (= 1 *app-calls*) "a simple request still reaches the app")
    (ok (equal (%app-response) simple) "no headers added")
    (ok (null (cors-headers handler (%cors-request :get "origin" "https://evil.example")
                            "https://evil.example" nil)))
    (let ((preflight (handle handler (%cors-request :options
                                                    "origin" "https://evil.example"
                                                    "access-control-request-method" "GET"))))
      (ok (= 1 *app-calls*) "a preflight never reaches the app")
      (ok (= 200 (first preflight)))
      (ok (null (%cors-header-names preflight)) "no CORS headers"))))

;;; Credentials and the wildcard

(deftest cors-wildcard-without-credentials
  (let ((response (handle (%cors-handler :cors-send-wildcard t)
                          (%cors-request :get "origin" +origin-a+))))
    (ok (equal "*" (%header response :access-control-allow-origin)))
    (ok (null (%header response :vary)) "no Vary for *")))

(deftest cors-credentials-never-with-a-wildcard
  (dolist (preflight '(nil t))
    (let ((response (handle (%cors-handler :cors-send-wildcard t :cors-credentials t)
                            (if preflight
                                (%cors-request :options
                                               "origin" +origin-a+
                                               "access-control-request-method" "GET")
                                (%cors-request :get "origin" +origin-a+)))))
      (ok (equal +origin-a+ (%header response :access-control-allow-origin))
          (format nil "the origin, not *, with credentials (preflight ~S)" preflight))
      (ok (equal "true" (%header response :access-control-allow-credentials)))
      (ok (equal "Origin" (%header response :vary))))))

(deftest cors-credentials-with-listed-origins
  (let ((response (handle (%cors-handler :cors-origins (list +origin-a+) :cors-credentials t)
                          (%cors-request :get "origin" +origin-a+))))
    (ok (equal +origin-a+ (%header response :access-control-allow-origin)))
    (ok (equal "true" (%header response :access-control-allow-credentials)))))

;;; Values as functions of the request

(deftest cors-options-as-functions-of-the-request
  (let* ((seen '())
         (handler (%cors-handler
                   :cors-origins (lambda (request)
                                   (push request seen)
                                   (request-property request :tenant-origins))
                   :cors-methods (lambda (request)
                                   (declare (ignore request))
                                   '("GET" "PATCH"))
                   :cors-credentials (lambda (request)
                                       (request-property request :credentials))
                   :cors-max-age (lambda (request)
                                   (declare (ignore request))
                                   30)))
         (request (%cors-request :options
                                 "origin" +origin-b+
                                 "access-control-request-method" "PATCH")))
    (setf (request-property request :tenant-origins) (list +origin-b+)
          (request-property request :credentials) t)
    (let ((response (handle handler request)))
      (ok (member request seen) "the function gets the request")
      (ok (equal +origin-b+ (%header response :access-control-allow-origin)))
      (ok (equal "GET, PATCH" (%header response :access-control-allow-methods)))
      (ok (equal "true" (%header response :access-control-allow-credentials)))
      (ok (equal "30" (%header response :access-control-max-age))))
    (let ((other (%cors-request :get "origin" +origin-b+)))
      (setf (request-property other :tenant-origins) (list +origin-a+))
      (ok (null (%header (handle handler other) :access-control-allow-origin))
          "another request, another answer"))))

(deftest cors-bad-values-signal-type-error
  (ok (signals (make-handler '(cors-handler clack-handler) :app #'identity :cors-max-age "600")
               'type-error))
  (ok (signals (make-handler '(cors-handler clack-handler) :app #'identity :cors-origins 42)
               'type-error))
  (ok (signals (handle (%cors-handler :cors-max-age (constantly "600"))
                       (%cors-request :options
                                      "origin" +origin-a+
                                      "access-control-request-method" "GET"))
               'type-error)
      "a function's bad value, when the request is handled"))

;;; Existing headers, streaming, dispatch

(deftest cors-keeps-existing-allow-origin-and-merges-vary
  (let* ((own (list 200 (list :access-control-allow-origin "https://own.example") nil))
         (response (handle (%cors-handler :response own) (%cors-request :get "origin" +origin-a+))))
    (ok (equal own response) "left as it is"))
  (let* ((app-response (list 200 (list "Vary" "Accept-Encoding") nil))
         (copy (copy-tree app-response))
         (response (handle (%cors-handler :response app-response)
                           (%cors-request :get "origin" +origin-a+))))
    (ok (equal "Accept-Encoding, Origin" (%header response :vary)))
    (ok (= 1 (count "vary" (%cors-header-names response) :test #'string=)) "one Vary header")
    (ok (equal copy app-response) "the app's lists are not modified")))

(deftest cors-streaming-response-head
  (let ((response (handle (%cors-handler :response (streaming-app-response
                                                    (list 200 (list :content-type "text/plain"))
                                                    "a" "b"))
                          (%cors-request :get "origin" +origin-a+))))
    (ok (functionp response))
    (multiple-value-bind (head chunks closed) (run-streaming response)
      (ok (equal +origin-a+ (%header head :access-control-allow-origin)))
      (ok (equal '("a" "b") chunks))
      (ok closed))))

(deftest cors-passes-through-other-requests
  (let ((handler (make-handler '(cors-handler function-handler) :function (constantly :plain))))
    (ok (eq :plain (handle handler :not-a-clack-request)))))

;;; Parity with Flask-CORS

(defparameter +cors-parity-differences+
  ;; id → the headers we send instead of Flask-CORS's (file header of cors.lisp).
  '(("simple-no-origin" . ())           ; Flask-CORS always_send
    ("simple-one-origin"                ; Flask-CORS omits Vary for one origin
     . (("access-control-allow-origin" . "https://a.example") ("vary" . "Origin")))))

(defparameter +cors-list-headers+
  '("vary" "access-control-allow-methods" "access-control-allow-headers"
    "access-control-expose-headers"))

(defun %normalize-cors-headers (alist)
  "ALIST ((name . value) …) with names lowercased, sorted by name; list-valued
headers become sorted lists of lowercased items."
  (sort (loop for (name . value) in alist
              for key = (string-downcase (string name))
              collect (cons key
                            (if (member key +cors-list-headers+ :test #'string=)
                                (sort (mapcar (lambda (item)
                                                (string-downcase (string-trim " " item)))
                                              (uiop:split-string value :separator ","))
                                      #'string<)
                                value)))
        #'string< :key #'car))

(defun %cors-gold-cases ()
  (with-open-file (in (asdf:system-relative-pathname "middleware-protocol" "tests/gold/cors.sexp"))
    (with-standard-io-syntax
      (let ((*read-eval* nil)
            (*package* (find-package '#:middleware-protocol/tests)))
        (loop for case = (read in nil in)
              until (eq case in)
              collect case)))))

(defun %flask-options->initargs (options)
  (loop for (key value) on options by #'cddr
        append (list (ecase key
                       (:origins :cors-origins)
                       (:methods :cors-methods)
                       (:allow-headers :cors-allow-headers)
                       (:expose-headers :cors-expose-headers)
                       (:supports-credentials :cors-credentials)
                       (:max-age :cors-max-age))
                     value)))

(deftest cors-parity-with-flask-cors
  (let ((cases (%cors-gold-cases)))
    (ok (<= 15 (length cases)) "the gold file is there")
    (dolist (case cases)
      (destructuring-bind (&key id options method headers status response) case
        (let* ((env-headers (loop for (name . value) in headers
                                  collect name collect value))
               (actual (handle (apply #'%cors-handler (%flask-options->initargs options))
                               (apply #'%cors-request method env-headers)))
               (expected (let ((difference (assoc id +cors-parity-differences+ :test #'string=)))
                           (if difference (cdr difference) response))))
          (ok (eql status (first actual)) (format nil "~A: status" id))
          (ok (equal (%normalize-cors-headers expected)
                     (%normalize-cors-headers
                      (loop for name in (%cors-header-names actual)
                            collect (cons name (%header actual name)))))
              (format nil "~A: CORS headers" id)))))))
