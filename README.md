# middleware-backend-clack

Clack adapter for [middleware-protocol](https://github.com/egao1980/middleware-protocol): Clack apps as handlers, handlers as Clack apps.

- `clack-request`: a `request` holding the Clack env (`clack-request-env`).
- `clack-handler`: a terminal that calls a Clack app (`:app`) with the env and `:middleware.request`.
- `env-request`: the request stored in an env, for apps inside a `clack-handler`.
- `clack-app`: a Clack app that runs a handler on a fresh `clack-request` per call.
- `map-response` on `function`: Clack streaming responses.
- `map-response-errors` on `function` (0.2.0, middleware-protocol 0.4.0): an `error-handler` maps a streaming body that fails before its head is sent. After the head, the error goes on to the server.

Package `middleware-backend-clack`, nickname `stack-middleware-clack`. The file header of `src/clack.lisp` is the specification.

```lisp
(asdf:load-system "middleware-backend-clack")

(stack-middleware-clack:clack-app
 (stack-middleware:make-handler '(stack-middleware:error-handler
                                  stack-middleware-clack:clack-handler)
                                :app #'my-clack-app
                                :error-function (lambda (request condition) …)))
```

From [middleware-protocol 0.2.0](https://github.com/egao1980/middleware-protocol/tree/3b89e54373479b28f43eba09bcf05bcc4db93d9e) (`middleware-protocol/clack`, `src/clack.lisp`), moved with no behaviour change. `response-headers-handler` went to [middleware-headers](https://github.com/egao1980/middleware-headers), `cors-handler` to [middleware-cors](https://github.com/egao1980/middleware-cors).

```sh
cl-repo test --system middleware-backend-clack
```

## License

MIT, see [LICENSE](LICENSE).
