# Text and timestamped JSON logs

```scheme
(import :clan/logger)
```

The JSON logger appends one timestamped JSON value per line in date-named files. A
file transition writes a metadata record before the first event.

## Writing

```scheme
(text-logger name: (name #f) on-new-file: (hook #f)) => :procedure
(json-logger path top: (top (log-directory)) name: (name #f)) => :procedure
(json-data-logger . components) => :procedure
(json-run-logger . components) => :procedure
(log-line<-json timestamp obj) => :string
```

Call a text logger with a filename and text. Call a JSON logger with the value and
an optional TAI timestamp. Data and run loggers choose the application data and
log directories respectively.

## Reading entries

```scheme
(for-each-port-log-entry! port f)
(read-all-log-entries port) => :list
(read-file-log-entries path) => :list
(read-xz-log-entries path) => :list
(for-each-xz-log-entry! path f)
```

Entries are pairs containing the numeric timestamp and the remaining text on that
line. The xz variants consume compressed log files.

```scheme
(call-with-input-string "7 false\n8 42\n" read-all-log-entries) ;; => ((7 . "false") (8 . "42"))
```

## Metadata

```scheme
(metadata . keys)
(table<-metadata metadata)
(metadata-line? line)
current-json-logger
```

Build or recognize log metadata. The current logger parameter supplies the
destination for JSON logging.
