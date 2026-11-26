# Reporting exceptions

```scheme
(import :clan/exception)
```

Convert raised objects to strings, or capture the continuation at which an
exception arose.

## string<-exception

```scheme
(string<-exception e) => :string
```

Returns a string unchanged, displays an exception, or uses `repr` for other
objects. If printing fails it returns a fallback string.

```scheme
(string<-exception "incomplete record") ;; => "incomplete record"
```

## with-catch/cont

```scheme
(with-catch/cont (handler : :procedure) (thunk : :procedure)) => :t
```

Runs the thunk. On a raised object it invokes `(handler exception continuation)`
under the previous exception handler and returns the result.

## Logging

```scheme
(call-with-logged-exceptions (thunk : :procedure) port: (port (current-error-port))) => :t
(thunk-with-logged-exceptions (thunk : :procedure) port: (port (current-error-port))) => :procedure
(with-logged-exceptions (option ...) body ...)
```

Prints the thread name, exception context and a continuation backtrace before
raising the same object again. The thunk form delays execution and the macro wraps
a body.
