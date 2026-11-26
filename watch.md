# Watching daemon processes

```scheme
(import :clan/watch)
```

The watcher launches and monitors a subprocess using callbacks supplied by the
application.

## daemon-watcher

```scheme
(daemon-watcher name: name launch-daemon: launch daemon-status-register: register
                grace-period: grace watch-period: interval daemon-pid?: matches? daemon-healthy?: healthy?)
```

Reads previous/current PIDs from the status register, then launches the daemon. It
records the PID, waits for the grace period, and checks the process and health
predicate at each interval. The outer loop relaunches the daemon after cleanup.
Times are in nanoseconds.

## Status and termination

```scheme
daemon-status-register
trivial-daemon-status-register
(process-running? process) => :boolean
(kill-daemon name pid (daemon-pid? true))
(daemon-watch-logger)
```

The file-backed register reads and writes JSON. The process check polls without
waiting. Before sending TERM and again before sending KILL after five seconds, the
termination helper calls the supplied PID predicate.

## Linux process information

```scheme
(all-pids) => :list
(command-line<-pid pid) => (Maybe :list)
(pid-statm pid) => (Maybe :list)
(pid-fds pid) => (Maybe :list)
(meminfo) => :list
```

Read process IDs, argument vectors, memory counters, descriptor numbers and system
memory statistics from procfs. The three per-PID queries return false on read
errors.

## Field readers

```scheme
(read-null-delimited-string-list port) => (Maybe :list)
(read-integer-list port) => (Maybe :list)
(string-all-digits? (s : :string))
```

Read NUL-delimited arguments or whitespace-separated unsigned integers. Both
readers accept false for an unavailable port.

```scheme
(call-with-input-string "42 7 0\n" read-integer-list) ;; => (42 7 0)
```
