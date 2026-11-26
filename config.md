# Application base directories

```scheme
(import :clan/config)
```

Resolve XDG base directories and locate application files. Environment overrides
are interpreted as paths on the current platform.

## Environment paths

```scheme
(user-home) => :string
(getenv-absolute-path (envvar : :string)) => (Maybe :string)
(getenv-absolute-paths (envvar : :string)) => (Maybe :list)
(split-dirs (dirs : :string)) => :list
dirs-separator
```

The single-path form returns false for an absent or relative value. The list form
filters out relative paths and returns false for an unset variable. Path lists are
separated by semicolons on Windows and colons elsewhere.

## Base directories

```scheme
(xdg-config-home . components) => (Maybe :string)
(xdg-data-home . components) => (Maybe :string)
(xdg-state-home . components) => (Maybe :string)
(xdg-cache-home . components) => (Maybe :string)
(xdg-runtime-dir . components) => (Maybe :string)
```

Append optional components to the configured base directory. With no usable
override, each uses its platform fallback. The runtime directory returns false if
unavailable.

## Search directories

```scheme
(xdg-config-dirs) => :list
(xdg-data-dirs) => :list
(search-xdg-dirs base (dirs : :list) . components) => (Maybe :string)
```

Search the supplied base first, followed by each directory in order. Skip false
entries, returning the first existing path or false.

## Directory macros

```scheme
(defxdgdir name envvar cond-expand-clause ...)
(defxdgdirs name envvar cond-expand-clause ...)
```

Define a single-directory or directory-list resolver with platform-specific defaults.
