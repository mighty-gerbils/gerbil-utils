# Threads, serialization and retries

```scheme
(import :clan/concurrency)
```

Utilities for coordinating Gerbil threads and actor messages.

## Sequential calls

```scheme
(sequentialize/mutex name (fun : :procedure)) => :procedure
(sequentialize/actor name (fun : :procedure)) => :procedure
(sequentialize name (fun : :procedure)) => :procedure
```

The mutex wrapper invokes the function in the calling thread and returns its
values. The actor wrapper queues a message to a dedicated actor. The default is
the mutex wrapper.

## Retrying work

```scheme
(retry (thunk : :procedure) retry-window: initial max-window: limit max-retries: n
       description: (description #f) logging: (logging #f)) => :t
(retry/function function failure retry-window: initial max-window: limit max-retries: n
                description: (description #f) logging: (logging #f)) => :t
```

Retry on an exception or, for `retry/function`, when the operation calls its
failure continuation. The initial attempt is additional to the N retries. Delays
are random within an exponentially increasing window measured in seconds.
Exhaustion forwards the last failure arguments.

## Racing and mapping

```scheme
(race/list (tasks : :list)) => :t
(with-race (shutdown?) (name form) ...)
(parallel-map f . lists) => :list
(parallel-hash-value-map h f)
```

A race task pairs a name with a procedure that accepts a shutdown predicate. The
first completion determines the result. The map operations distribute work across
threads.
