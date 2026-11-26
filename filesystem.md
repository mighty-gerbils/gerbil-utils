# Filesystem traversal

```scheme
(import :clan/filesystem)
```

Inspect existing paths and traverse directory trees with application-supplied
predicates.

## File types

```scheme
(path-is-symlink? path) => :boolean
(path-is-not-symlink? path) => :boolean
(path-is-file? path (follow-symlinks? #f)) => :boolean
(path-is-directory? path (follow-symlinks? #f)) => :boolean
(path-is-executable-file? path) => :boolean
(path-is-script? path) => :boolean
```

The file and directory tests inspect the directory entry by default and may raise
if it is missing. The executable test checks regular files for an execute bit. A
script additionally begins with `#!`.

## Visiting and collecting

```scheme
(walk-filesystem-tree! path visit recurse?: (recurse? true) follow-symlinks?: (follow? #f))
(find-files path (pred? true) recurse?: (recurse? true) follow-symlinks?: (follow? #f)) => :list
(find-regexp-files regexp paths) => :list
```

Visits the starting path before its children. The descent predicate and result
predicate are independent. Regexp search collects matching regular files under the
given roots.

## Paths, sizes and times

```scheme
(shorten-path path (origin (current-directory))) => :string
(total-file-size paths) => :integer
(modification-time path) => (Maybe :real)
```

Normalize relative to an origin, sum sizes of specified files, or retrieve the
last modification time in seconds. A failed time query returns false.
