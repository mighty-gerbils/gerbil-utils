# Tracing procedure calls

```scheme
(import :clan/debug)
```

Trace changes to procedure bindings and print calls with their nesting depth. This
module also re-exports the standard DBG facilities and `pr`, `prn`, and `repr`.

## Tracing bindings

```scheme
(trace! name ...)
(untrace! name ...)
(trace1 name)
(untrace1 name)
```

Install or remove a trace wrapper at the specified binding. The multi-name forms
ignore errors from individual operations.

## traced-function

```scheme
(traced-function name (f : :procedure) (port (current-error-port))) => :procedure
(apply-tracing name f port args) => :t
trace-counter
```

Prints incoming arguments and outgoing values to the port, preserving multiple
values and tracking depth with a dynamic parameter.

## Thread message tracing

```scheme
(thread-send-trace . threads)
(thread-send-untrace . threads)
```

These functions manage a thread selection for the historical Gambit send hook. The
v0.19 runtime has no active hook for this facility.
