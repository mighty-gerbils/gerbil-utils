# TCP listeners and connections

```scheme
(import :clan/net/tcp)
```

Use Gambit port address settings to open TCP connections.

## Listening

```scheme
(tcp-listen port-addr-settings) => tcp-listener
(tcp-listener? x) => :boolean
(tcp-accept listener) => :port
(tcp-close listener)
```

Create a listener, accept a connected client port, and close the listening port.
Close an accepted client port separately with `close-port`.

## Connecting

```scheme
(tcp-client-port? x) => :boolean
(tcp-connect port-addr-settings) => :port
(try-tcp-connect port-addr-settings (failure : :procedure)) => :t
(tcp-connect/retry port-addr-settings failure retry-window: initial max-window: limit max-retries: n) => :t
```

Connect and wait for readiness. The try form calls a zero-argument fallback on a
recognized connection failure. The retry form invokes that fallback after the
retry budget is exhausted. Retry windows are in seconds.
