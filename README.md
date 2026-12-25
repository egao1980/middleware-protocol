# middleware-protocol

Middleware for cl-stack handlers of any request and response type, written the CL way: with method combination. This repo is the abstract layer only; adapters and middlewares live in their own repos.

- **One generic function**, `(handle handler request) → response`. A function is a handler; so is any object whose class has a primary method on `handle`.
- **A middleware is a mixin class** with `:around` methods on `handle` (short-circuit, rewrite the request, map errors, transform the response) or `:before` / `:after` methods (observe). The **class precedence list orders the layers**: the leftmost mixin is the outermost.
- **Run-time stacks** come from `make-handler`, which builds an anonymous class from a list of mixins (cached per list). No chain object, no `next` argument, no runtime `add-method`.
- **Hooks** for the common cases: `prepare-request` before the primary, `finish-response` after it.
- **Requests** that carry context subclass `request` (a property bag). **Responses** may be immediate or deferred; `map-response` transforms either, so "commit on the way out" code is written once.
- **Errors:** `error-handler` maps conditions to responses through `handle-error`, with `handler-bind`, so restarts survive; `decline` passes a condition on. Since 0.4.0 this also covers a deferred response that fails while it is produced (a streamed body before its head, a rejected promise): adapters give their shape an error path with one method on `map-response-errors`.

## Related repos

| Repo | What |
|------|------|
| [middleware-backend-clack](https://github.com/egao1980/middleware-backend-clack) | Clack adapter: `clack-request`, `clack-handler`, `clack-app`, Clack streaming responses |
| [middleware-backend-blackbird](https://github.com/egao1980/middleware-backend-blackbird) | `map-response` on blackbird promises |
| [middleware-timing](https://github.com/egao1980/middleware-timing) | `timing-handler` |
| [middleware-headers](https://github.com/egao1980/middleware-headers) | `response-headers-handler` |
| [middleware-cors](https://github.com/egao1980/middleware-cors) | `cors-handler`, `cors-headers` |
| [middleware-metrics](https://github.com/egao1980/middleware-metrics) | `metrics-handler` (`/metrics`), `health-handler` (`/healthz`, `/readyz`) |
| [middleware-rate-limit](https://github.com/egao1980/middleware-rate-limit) | `rate-limit-handler` |
| [middleware-token-gate](https://github.com/egao1980/middleware-token-gate) | `token-gate-handler` |
| [middleware-static](https://github.com/egao1980/middleware-static) | `static-files-handler`, `static-files-app`: static files from a cl-stack-pathlib directory |

```lisp
(asdf:load-system "middleware-timing")
(asdf:load-system "middleware-backend-clack")

(defclass app (stack-middleware-timing:timing-handler
               stack-middleware:error-handler
               stack-middleware-clack:clack-handler)
  ())

(stack-middleware-clack:clack-app
 (make-instance 'app
                :app #'my-clack-app
                :timing-report (lambda (request response seconds) …)
                :error-function (lambda (request condition)
                                  '(500 (:content-type "text/plain") ("Internal error")))))
;; → a Clack app for any http-server-protocol backend
```

**Status:** 0.4.0 adds `map-response-errors`, the error path of deferred responses, used by `error-handler` (M2, [#2](https://github.com/egao1980/middleware-protocol/issues/2)); the adapters implement it from middleware-backend-clack 0.2.0 and middleware-backend-blackbird 0.2.0. A shape without a method keeps the 0.3.0 behaviour (its conditions propagate). 0.3.0 keeps only the abstract layer. The Clack and blackbird adapters, timing, response headers and CORS moved to the repos above with no behaviour change (0.2.0 had them as `middleware-protocol/clack`, `middleware-protocol/blackbird` and core mixins). The rules are in the file headers of `src/`, and the Rove suite in `tests/` is the specification. Design and locked decisions: [cl-stack/docs/capabilities/middleware.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/middleware.md).

```sh
cl-repo test --system middleware-protocol
cl-repo test middleware-protocol/bench    # dispatch cost per layer vs a closure chain
```

Dispatch cost (SBCL 2.6.11, Apple silicon, 0.4.0): `handle` with no mixin 20 ns; each pass-through `:around` mixin adds 1.0 ns, each mixin that maps the response adds 7.0 ns; a hand-written closure chain costs 0.2 ns per layer (tail call) or 1.7 ns (mapping its value).

## License

MIT, see [LICENSE](LICENSE).
