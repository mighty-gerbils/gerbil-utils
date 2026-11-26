# RPM package names and version comparison

```scheme
(import :clan/rpm-versioning)
```

Split package filenames and compare versions of the form
`[epoch:]version[-release]`. This parser handles the subset described below.

## Version fields

```scheme
(parse-rpm-version (s : :string)) => (values :integer :string :string)
(parse-rpm-version-component (s : :string)) => :list
```

A missing epoch defaults to zero and a missing release to the empty string.
Version and release exclude slash, tilde and hyphen. The component parser extracts
runs of ASCII digits as integers and runs of ASCII letters as strings. It skips
separators.

```scheme
(parse-rpm-version-component "0.99p7") ;; => (0 99 "p" 7)
```

## Comparison

```scheme
(compare-rpm-version-chunks a b) => :symbol
(compare-rpm-version-components (a : :string) (b : :string)) => :symbol
(compare-rpm-versions (a : :string) (b : :string)) => :symbol
(rpm-version< (a : :string) (b : :string)) => :boolean
(rpm-version<= (a : :string) (b : :string)) => :boolean
(rpm-version= (a : :string) (b : :string)) => :boolean
(rpm-version>= (a : :string) (b : :string)) => :boolean
(rpm-version> (a : :string) (b : :string)) => :boolean
```

The three-way comparisons return the symbol `<`, `=` or `>`. An integer chunk
sorts after a letter chunk. Components compare lexicographically by chunks.
Complete versions compare epoch, then version, then release.

```scheme
(compare-rpm-versions "1:1.0" "2.0-4") ;; => >
```

## Package basename

```scheme
(parse-rpm-versioned-name (s : :string) start: (start 0) end: (end (string-length s)))
  => (values :string :string)
(rpm-versioned-name-basename (s : :string)) => :string
(rpm-versioned-name-version (s : :string)) => :string
```

Split a name such as `my-package-1.2-3` into `"my-package"` and `"1.2-3"`. The
last hyphen-delimited segment must qualify as a version component. If the
penultimate segment also qualifies, both form the version.

## Component predicates

```scheme
(valid-rpm-version-component? (s : :string) start: (start 0) end: (end (string-length s)))
(valid-rpm-architecture-component? (s : :string) start: (start 0) end: (end (string-length s)))
```

Examine the half-open slice. Version components require an ASCII digit and exclude
`-`, `~`, `/` and `..`. Architecture components permit ASCII letters, digits and
underscores and require at least one letter.

## Package paths

```scheme
(parse-rpm-path (path : :string)) => (values :string :string :string :string)
(rpm-path-packagename (path : :string)) => :string
(rpm-pathname-version (path : :string)) => :string
```

Split a path ending in `.arch.rpm` into directory, name, version (including any
release), and architecture. The convenience accessors return just the name or
version.
