# Project build scripts

```scheme
(import :clan/building)
```

This module supplies multicall commands and build specification helpers for
projects using `:std/make`.

## Build environment

```scheme
(init-build-environment! option ...)
(create-version-file)
```

Initialize the build script from its source location. Options include `name:`,
`deps:`, `repo:`, `version-path:` and `spec:`. The compile command can generate
the software version file before building.

## Module discovery

```scheme
(all-gerbil-modules exclude: (exclude default-exclude)
                   exclude-dirs: (exclude-dirs default-exclude-dirs)) => :list
```

Walks the working tree for Scheme module sources, excluding scripts, named files
and directories selected by the caller.

## Editing build specs

```scheme
(source-file-matcher file (ext ".ss")) => :procedure
(remove-build-file files file) => :list
(add-build-options files file . options) => :list
```

The matcher accepts a filename with or without its default extension. Removal
drops matching plain entries and `gxc:` entries. Adding options replaces those
entries with a new `gxc:` entry.

```scheme
(remove-build-file '("a.ss" "b.ss") "b") ;; => ("a.ss")
```
