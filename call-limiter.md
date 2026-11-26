# Rate-limited calls

```scheme
(import :clan/call-limiter)
```

Limit concurrent API use with tickets that consume tokens. Returned tickets
schedule token replenishment.

## make-limiter

```scheme
(make-limiter name: name max-tokens: capacity tokens-per-period: refill
              period: period now: (now (current-tai-timestamp)) timeout: (timeout (* 5 one-second)))
  => (values :procedure :procedure :procedure)
```

Returns procedures to advance the timestamp, obtain a ticket and return one. All
timestamps and intervals are in nanoseconds. Call them sequentially. A successful
request yields `['ticket number cost expiry]`; a delayed request can yield
`['sleep delay]`. Advancing time processes expiration and scheduled replenishment.

## Defining a limiter

```scheme
(define-call-limiter name option ...)
(unlimited-limiter param fun . args)
(call-limiter-loop name . options)
```

The macro registers a named limiter and defines a procedure that runs the callback
while holding its ticket. Each limiter actor is started lazily.

## Registry and service

```scheme
registered-limiters
(sorted-limiters) => :list
(spawn-limiters (limiters (sorted-limiters))) => :list
(serve-limiters)
use-limiter-server
+limiter-server-address+
(run-limiter-server (address #f))
```

Registry entries pair the limiter name with a thunk for its actor. Serving starts
the selected actors and joins their threads. The remote server entry point raises
an unsupported-operation error in this port.
