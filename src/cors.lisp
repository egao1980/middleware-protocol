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

(defun %cors-pending ()
  (error "CORS-HANDLER is not implemented yet (middleware-protocol#4)."))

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

(defmethod cors-headers ((handler cors-handler) request origin preflight-p)
  "The default headers (file header)."
  (declare (ignore request origin preflight-p))
  (%cors-pending))

(defmethod handle :around ((handler cors-handler) (request clack-request))
  "Answer preflights at once; add CORS headers to other responses (file header)."
  (%cors-pending))
