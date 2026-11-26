# Coroutines and cothreads

```scheme
(import :clan/coroutine)
```

Suspend a computation with `yield` and resume it with `continue`. Cothreads use a
separate Gerbil thread.

## Construction

```scheme
(coroutine (proc : :procedure) . args)
(coroutine? x) => :boolean
(cothread (proc : :procedure) . args) => :thread
(cothread? x) => :boolean
```

Create a resumable computation that invokes the supplied procedure and arguments.

## Transfer of control

```scheme
(continue c . args) => :t
(yield . args) => :t
(cothread-stop! thread (val (void)))
```

A continuation call returns the values yielded by the computation or its final
return. Arguments passed when resuming a yield become the results of that yield.
The stop procedure terminates a cothread.

```scheme
(def c (coroutine (lambda () (yield 1) 2)))
(continue c) ;; => 1
(continue c) ;; => 2
```
