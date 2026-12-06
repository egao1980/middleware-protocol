;;;; Responses: MAP-RESPONSE (D7), MAP-RESPONSE-ERRORS (D9, M2).
;;;;
;;;; MAP-RESPONSE response function → response
;;;;
;;;;   How a layer transforms a response on the way out so that the same code
;;;;   works for immediate and for deferred (streamed, asynchronous) responses.
;;;;   FUNCTION takes one IMMEDIATE response and returns the response to use
;;;;   instead (its primary value).
;;;;
;;;;   * Immediate responses: the method on T calls FUNCTION once, now, and
;;;;     returns its value.
;;;;   * Deferred responses: a method for the deferred shape returns a NEW
;;;;     deferred response of the same shape. When that one produces its
;;;;     immediate response, it passes it through FUNCTION first (once) and
;;;;     produces FUNCTION's value instead. FUNCTION is never called before the
;;;;     response is produced, and MAP-RESPONSE itself returns without calling it.
;;;;     The core defines no deferred shape. The adapters define:
;;;;       - middleware-backend-clack: a FUNCTION response is a Clack streaming
;;;;         response, (lambda (responder) ...);
;;;;       - middleware-backend-blackbird: a BLACKBIRD:PROMISE.
;;;;     A new deferred shape is one method on MAP-RESPONSE for its class.
;;;;
;;;;   Rules for layers:
;;;;   * An :AROUND method that transforms the response on the way out returns
;;;;     (map-response (call-next-method) fn), never a transformation of the raw
;;;;     value. FINISH-RESPONSE (handler.lisp) is always reached this way.
;;;;   * A transformation of a deferred response runs outside the dynamic extent
;;;;     of HANDLE (later, maybe on another thread): special bindings made by a
;;;;     layer are gone. Close over what FUNCTION needs, or keep it on the
;;;;     request (request.lisp). Conditions FUNCTION signals then reach
;;;;     ERROR-HANDLER only through MAP-RESPONSE-ERRORS (below); for a promise
;;;;     they reject the new promise.
;;;;
;;;; MAP-RESPONSE-ERRORS response function → response (0.4.0, M2)
;;;;
;;;;   The error path of a deferred response: how ERROR-HANDLER (errors.lisp)
;;;;   maps conditions signalled while a deferred response is produced, after
;;;;   HANDLE returned.
;;;;   FUNCTION takes one condition and returns two values: a response and
;;;;   whether it handled the condition. It is called inside the adapter's
;;;;   handler (before unwinding, when the shape allows it), for each condition
;;;;   signalled while RESPONSE is produced, until one is handled.
;;;;
;;;;   * Immediate responses: the method on T returns RESPONSE unchanged and
;;;;     never calls FUNCTION. Their conditions were signalled inside HANDLE.
;;;;   * Deferred responses: a method for the deferred shape returns a NEW
;;;;     deferred response of the same shape. While it is produced (until its
;;;;     immediate response, or its head, goes out), a condition is passed to
;;;;     FUNCTION. Handled (second value true): the replacement (the primary
;;;;     value, immediate or deferred) is produced instead. Not handled: the
;;;;     condition goes on as it would without this mapping. Once the head is
;;;;     out, FUNCTION is not called and conditions go on unchanged. A condition
;;;;     the replacement signals is not passed to FUNCTION.
;;;;     The adapters define:
;;;;       - middleware-backend-clack: a Clack streaming response, until it
;;;;         calls the responder;
;;;;       - middleware-backend-blackbird: a BLACKBIRD:PROMISE, whose rejection
;;;;         goes to FUNCTION; a value that is itself deferred is mapped in turn.
;;;;     A shape with no method has no error path: its conditions go on.

(in-package #:middleware-protocol)

(defgeneric map-response (response function)
  (:documentation "RESPONSE transformed by FUNCTION: now for an immediate response, when it is
produced for a deferred one (file header)."))

(defmethod map-response (response function)
  "An immediate response: FUNCTION's primary value, computed now (file header)."
  (values (funcall function response)))

(defgeneric map-response-errors (response function)
  (:documentation "RESPONSE with conditions signalled while it is produced passed to FUNCTION,
which may replace it (file header)."))

(defmethod map-response-errors (response function)
  "An immediate response (or a shape with no error path): RESPONSE as it is (file
header)."
  (declare (ignore function))
  response)
