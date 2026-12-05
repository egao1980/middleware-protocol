;;;; middleware-protocol/clack: CORS-HANDLER, the CORS mixin (middleware-protocol#4).
;;;;
;;;; CORS-HANDLER (a mixin, subclass of HANDLER)
;;;;
;;;;   Initargs, accessors and defaults (D4: keywords named after the mixin):
;;;;     :CORS-ORIGINS        CORS-HANDLER-ORIGINS        :ALL
;;;;     :CORS-METHODS        CORS-HANDLER-METHODS        ("GET" "HEAD" "POST" "OPTIONS"
;;;;                                                       "PUT" "PATCH" "DELETE")
;;;;     :CORS-ALLOW-HEADERS  CORS-HANDLER-ALLOW-HEADERS  :ALL
;;;;     :CORS-EXPOSE-HEADERS CORS-HANDLER-EXPOSE-HEADERS NIL
;;;;     :CORS-CREDENTIALS    CORS-HANDLER-CREDENTIALS    NIL
;;;;     :CORS-MAX-AGE        CORS-HANDLER-MAX-AGE        NIL
;;;;     :CORS-SEND-WILDCARD  CORS-HANDLER-SEND-WILDCARD  NIL
;;;;   * ORIGINS: :ALL, a string, or a list of strings. An origin is allowed
;;;;     when it is STRING-EQUAL to one of them (any origin for :ALL).
;;;;   * METHODS: a list of method names, strings or keywords. The requested
;;;;     method is compared with STRING-EQUAL.
;;;;   * ALLOW-HEADERS: :ALL or a list of header names (strings or keywords),
;;;;     compared with STRING-EQUAL.
;;;;   * EXPOSE-HEADERS: a list of header names.
;;;;   * CREDENTIALS, SEND-WILDCARD: generalized booleans.
;;;;   * MAX-AGE: NIL or a non-negative integer, seconds.
;;;;   Any of these values may instead be a FUNCTION of one argument, the
;;;;   request, called for each request that carries an Origin header; its
;;;;   value is then read as above. A value of the wrong type given at
;;;;   MAKE-INSTANCE signals TYPE-ERROR there; a function's value of the wrong
;;;;   type signals TYPE-ERROR when the request is handled.
;;;;   No rules engine: an origin test is a membership test. A policy (allow
;;;;   lists from configuration, policy-protocol) goes in a function value.
;;;;
;;;; HANDLE :AROUND on (CORS-HANDLER CLACK-REQUEST)
;;;;
;;;;   ORIGIN is the request's "origin" header (the env's :HEADERS hash table,
;;;;   lowercase keys). A PREFLIGHT is an :OPTIONS request with an
;;;;   "access-control-request-method" header.
;;;;   * No ORIGIN: (call-next-method), the response unchanged (EQ). No option
;;;;     function is called.
;;;;   * Preflight: answered at once; inner layers and the primary do not run.
;;;;     The response is (200 headers ()), HEADERS being (cors-headers handler
;;;;     request origin t): empty for a refused origin.
;;;;   * Otherwise: (map-response (call-next-method) f), F adding
;;;;     (cors-headers handler request origin nil) to the immediate response or
;;;;     the streamed head, in a NEW list (the response's own lists are not
;;;;     modified). A refused origin adds nothing (the response comes back EQUAL).
;;;;     A response that already has Access-Control-Allow-Origin is left as it
;;;;     is. A Vary header already there gets ", Origin" appended (unless it
;;;;     already names Origin) instead of a second Vary header.
;;;;   For requests that are not CLACK-REQUESTs the method does not apply
;;;;   (pass-through).
;;;;
;;;; CORS-HEADERS handler request origin preflight-p → plist
;;;;
;;;;   The CORS headers for ORIGIN (a string), as a property list of keyword
;;;;   names and string values, in this order, each only when it applies:
;;;;     :ACCESS-CONTROL-ALLOW-ORIGIN      ORIGIN as sent, or "*" when ORIGINS
;;;;                                       is :ALL, SEND-WILDCARD is true and
;;;;                                       CREDENTIALS is false. Never "*" with
;;;;                                       credentials.
;;;;     :VARY                             "Origin", unless the origin sent is "*".
;;;;     :ACCESS-CONTROL-ALLOW-CREDENTIALS "true" when CREDENTIALS is true.
;;;;     :ACCESS-CONTROL-EXPOSE-HEADERS    EXPOSE-HEADERS joined with ", ", when
;;;;                                       not empty.
;;;;   and for a preflight whose requested method is in METHODS, also:
;;;;     :ACCESS-CONTROL-ALLOW-METHODS     METHODS (upcased) joined with ", ".
;;;;     :ACCESS-CONTROL-ALLOW-HEADERS     the names in the request's
;;;;                                       "access-control-request-headers"
;;;;                                       (split on commas, trimmed, as written)
;;;;                                       that ALLOW-HEADERS allows, joined with
;;;;                                       ", "; absent when none.
;;;;     :ACCESS-CONTROL-MAX-AGE           MAX-AGE in decimal, when not NIL.
;;;;   NIL for a refused origin. Mixins may specialize it and reach the default
;;;;   with CALL-NEXT-METHOD.
;;;;
;;;; Parity: Flask-CORS 6 (tests/parity/cors_gold.py → tests/gold/cors.sexp),
;;;; with two deliberate differences, pinned in tests/cors-test.lisp: no
;;;; Origin header means no CORS headers (Flask-CORS's always_send sends the
;;;; configured origins), and Vary: Origin goes with every echoed origin
;;;; (Flask-CORS omits it for a single configured origin). Header lists are
;;;; compared as sets: Flask-CORS sorts them.

(in-package #:middleware-protocol/clack)

(defclass cors-handler (handler)
  ((%cors-origins :initarg :cors-origins :initform :all :accessor cors-handler-origins)
   (%cors-methods :initarg :cors-methods
                  :initform (list "GET" "HEAD" "POST" "OPTIONS" "PUT" "PATCH" "DELETE")
                  :accessor cors-handler-methods)
   (%cors-allow-headers :initarg :cors-allow-headers :initform :all
                        :accessor cors-handler-allow-headers)
   (%cors-expose-headers :initarg :cors-expose-headers :initform nil
                         :accessor cors-handler-expose-headers)
   (%cors-credentials :initarg :cors-credentials :initform nil
                      :accessor cors-handler-credentials)
   (%cors-max-age :initarg :cors-max-age :initform nil :accessor cors-handler-max-age)
   (%cors-send-wildcard :initarg :cors-send-wildcard :initform nil
                        :accessor cors-handler-send-wildcard))
  (:documentation "Mixin answering CORS preflights and adding CORS headers (file header)."))

(defgeneric cors-headers (handler request origin preflight-p)
  (:documentation "The CORS headers for ORIGIN as a plist, NIL for a refused origin (file header)."))

;;; Option types: one table, used at MAKE-INSTANCE and per request.

(defun %proper-list-of-p (x predicate)
  "True when X is a proper list whose elements all satisfy PREDICATE."
  (and (listp x)
       (loop for tail on x
             always (and (listp (cdr tail)) (funcall predicate (car tail))))))

(defun %cors-string-list-p (x) (%proper-list-of-p x #'stringp))

(defun %cors-name-list-p (x)
  (%proper-list-of-p x (lambda (e) (typep e '(or string symbol)))))

(deftype %cors-origins-value ()
  '(or (eql :all) string (and list (satisfies %cors-string-list-p))))

(deftype %cors-names-value () '(and list (satisfies %cors-name-list-p)))

(deftype %cors-allow-headers-value () '(or (eql :all) %cors-names-value))

(deftype %cors-max-age-value () '(or null (integer 0)))

(defparameter +cors-option-types+
  '((%cors-origins . %cors-origins-value)
    (%cors-methods . %cors-names-value)
    (%cors-allow-headers . %cors-allow-headers-value)
    (%cors-expose-headers . %cors-names-value)
    (%cors-credentials . t)
    (%cors-max-age . %cors-max-age-value)
    (%cors-send-wildcard . t))
  "Slot name → type of a plain value (file header).")

(defun %cors-check (value type)
  "VALUE, or a TYPE-ERROR when it is not of TYPE."
  (if (typep value type)
      value
      (error 'type-error :datum value :expected-type type)))

(defmethod initialize-instance :after ((handler cors-handler) &key)
  "Check the plain option values; function values are checked per request."
  (loop for (slot . type) in +cors-option-types+
        for value = (slot-value handler slot)
        unless (functionp value)
          do (%cors-check value type)))

(defun %cors-value (handler request slot)
  "The value of option SLOT for REQUEST: a function's value or the plain value,
checked against the option's type (file header)."
  (let ((value (slot-value handler slot)))
    (%cors-check (if (functionp value) (funcall value request) value)
                 (cdr (assoc slot +cors-option-types+)))))

;;; Request readers and strings

(defun %cors-request-header (request name)
  "The value of header NAME (lowercase) in REQUEST's env, or NIL."
  (let ((table (getf (clack-request-env request) :headers)))
    (and (hash-table-p table) (values (gethash name table)))))

(defun %cors-preflight-p (request)
  "True for an OPTIONS request with an Access-Control-Request-Method header."
  (let ((method (getf (clack-request-env request) :request-method)))
    (and (typep method '(or string symbol))
         (string-equal (string method) "OPTIONS")
         (%cors-request-header request "access-control-request-method")
         t)))

(defun %cors-split (string)
  "The comma-separated items of STRING, trimmed of blanks, empty ones dropped."
  (when string
    (loop for start = 0 then (1+ end)
          for end = (position #\, string :start start)
          for item = (string-trim '(#\Space #\Tab) (subseq string start end))
          unless (string= item "") collect item
          while end)))

(defun %cors-join (names)
  "NAMES (strings or symbols) joined with \", \"."
  (format nil "~{~A~^, ~}" (mapcar #'string names)))

(defun %cors-name-member (name names)
  "True when NAME is STRING-EQUAL to one of NAMES (strings or symbols)."
  (member name names :test (lambda (a b) (string-equal (string a) (string b)))))

;;; The headers

(defmethod cors-headers ((handler cors-handler) request origin preflight-p)
  "The default headers (file header)."
  (let ((origins (%cors-value handler request '%cors-origins)))
    (when (or (eq origins :all)
              (%cors-name-member origin (if (stringp origins) (list origins) origins)))
      (let* ((credentials (%cors-value handler request '%cors-credentials))
             (wildcard (and (eq origins :all)
                            (not credentials)
                            (%cors-value handler request '%cors-send-wildcard)))
             (expose (%cors-value handler request '%cors-expose-headers))
             (headers '()))
        (flet ((add (name value) (push name headers) (push value headers)))
          ;; "*" only without credentials: WILDCARD requires (NOT CREDENTIALS).
          (add :access-control-allow-origin (if wildcard "*" origin))
          (unless wildcard (add :vary "Origin"))
          (when credentials (add :access-control-allow-credentials "true"))
          (when expose (add :access-control-expose-headers (%cors-join expose)))
          (when preflight-p
            (let ((methods (%cors-value handler request '%cors-methods))
                  (requested (%cors-request-header request "access-control-request-method")))
              (when (and requested (%cors-name-member requested methods))
                (add :access-control-allow-methods
                     (%cors-join (mapcar (lambda (m) (string-upcase (string m))) methods)))
                (let* ((allow (%cors-value handler request '%cors-allow-headers))
                       (names (remove-if-not
                               (lambda (name) (or (eq allow :all) (%cors-name-member name allow)))
                               (%cors-split (%cors-request-header
                                             request "access-control-request-headers")))))
                  (when names (add :access-control-allow-headers (%cors-join names))))
                (let ((max-age (%cors-value handler request '%cors-max-age)))
                  (when max-age (add :access-control-max-age (format nil "~D" max-age))))))))
        (nreverse headers)))))

;;; The response

(defun %cors-has-header-p (headers name)
  "True when the header plist HEADERS has NAME (STRING-EQUAL on (string name))."
  (loop for (present) on headers by #'cddr
        thereis (string-equal (string name) (string present))))

(defun %cors-vary-with-origin (value)
  "VALUE, a Vary header value, naming Origin."
  (if (%cors-name-member "Origin" (%cors-split value))
      value
      (format nil "~A, Origin" value)))

(defun %merge-cors-headers (response additions)
  "A new immediate response with the CORS headers ADDITIONS (file header): RESPONSE
itself when it has Access-Control-Allow-Origin or ADDITIONS is NIL; else a copy whose
Vary names Origin and that ends with the additions it lacks."
  (destructuring-bind (status headers &rest rest) response
    (if (or (null additions)
            (%cors-has-header-p headers :access-control-allow-origin))
        response
        (list* status
               (append (loop for (name value) on headers by #'cddr
                             collect name
                             collect (if (and (getf additions :vary)
                                              (string-equal (string name) "vary")
                                              (stringp value))
                                         (%cors-vary-with-origin value)
                                         value))
                       (loop for (name value) on additions by #'cddr
                             unless (%cors-has-header-p headers name)
                               collect name
                               and collect value))
               rest))))

(defmethod handle :around ((handler cors-handler) (request clack-request))
  "Answer preflights at once; add CORS headers to other responses (file header)."
  (let ((origin (%cors-request-header request "origin")))
    (cond ((null origin) (call-next-method))
          ((%cors-preflight-p request)
           (list 200 (cors-headers handler request origin t) nil))
          (t
           ;; Computed here, in HANDLE's extent: option functions (and their
           ;; type errors) never run on a streaming thread.
           (let ((additions (cors-headers handler request origin nil)))
             (if additions
                 (map-response (call-next-method)
                               (lambda (response)
                                 (%merge-cors-headers response additions)))
                 (call-next-method)))))))
