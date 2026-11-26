# Temporary files

```scheme
(import :clan/temporary-files)
```

Create a file for the duration of a computation and arrange for cleanup on exit.

## call-with-temporary-file

```scheme
(call-with-temporary-file direction: (direction 'io) directory: (directory (current-temporary-directory))
                          prefix: (prefix "tmp") suffix: (suffix ".tmp") settings: (settings [])
                          while-open: (while-open #f) after-close: (after-close #f) keep: (keep? #f)) => :t
```

The first callback receives the open port and path. After closing, the second
callback receives the path. Returns the last callback result, or void if neither
ran. Cleanup closes the port and removes the path unless requested to keep it.

```scheme
(call-with-temporary-file
 while-open: (lambda (port path) (display "hello" port))
 after-close: (lambda (path) (call-with-input-file path read-line))) ;; => "hello"
```

## Manual lifetime

```scheme
current-temporary-directory
(make-temporary-file direction: (direction 'io) directory: (directory (current-temporary-directory))
                     prefix: (prefix "tmp") suffix: (suffix "") settings: (settings []))
  => (values :port :string)
(delete-file-if-exists path)
```

The directory parameter initially uses `TMPDIR` or `/tmp`. The manual constructor
transfers the open port and path to the caller. Deletion ignores a missing file.
