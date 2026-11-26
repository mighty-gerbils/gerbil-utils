# Replacing files

```scheme
(import :clan/files)
```

Write replacements through a temporary file in the target directory.

## clobber-file

```scheme
(clobber-file (file : :string) contents settings: (settings []) salt?: (salt? #f))
```

Writes `contents` with `output-contents` and renames the completed temporary file
over the target. A writer procedure receives the open temporary port. When salting
is enabled and the old file can be opened, the procedure overwrites its bytes
after replacement.

```scheme
(clobber-file path (lambda (out) (display "new contents" out)))
```

## maybe-replace-file

```scheme
(maybe-replace-file (file : :string) (transformer : :procedure)
                    reader: (reader read-all-as-string) writer: (writer #f)
                    comparator: (comparator equal?) settings: (settings [])) => :void
```

Reads the existing file and transforms the result. Equal contents skip the write.
Otherwise the writer receives the new value and output port, defaulting to
`display`.
