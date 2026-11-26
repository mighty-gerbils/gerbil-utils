# POSIX process identifiers and signals

```scheme
(import :clan/ffi)
```

Small C bindings expose process IDs and signal delivery.

## getpid

```scheme
(getpid) => :fixnum
```

Returns the process ID of the calling process.

## kill

```scheme
(kill (pid : :fixnum) (sig : :fixnum := SIGTERM)) => :fixnum
(_kill (pid : :fixnum) (sig : :fixnum)) => :fixnum
```

Call the system’s `kill` function. Success returns zero and failure returns the
negated errno value. Signal zero checks whether the target can be signaled.

```scheme
(kill (getpid) 0) ;; => 0
```

## Signal constants

```scheme
SIGHUP  SIGINT  SIGQUIT  SIGTRAP  SIGABRT  SIGKILL  SIGALRM  SIGTERM
```

Numeric signal identifiers exported by this module.

The native integration test probes the current process with signal zero.
After compiling the package, run it with
`./unit-tests.ss test t/ffi-integrationtest.ss`.
