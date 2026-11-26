# Application directories

```scheme
(import :clan/path-config)
```

Separate build output, configuration, data, logs, cache, session files and
persistent state by their lifetime.

## Application roots

```scheme
(application-name) => :string
(application-name/) => :string
(application-source-envvar) => :string
(application-home-envvar) => :string
(application-source-directory) => (Maybe :string)
(application-home-directory) => (Maybe :string)
```

The default name is `gerbil`. Source and home can be set with the
application-specific environment variables or their respective
`default-application-…-directory` bindings.

## Directory and path procedures

```scheme
(build-output-directory) => :string
(build-output-path . components) => :string
(cache-directory) => :string
(cache-path . components) => :string
(config-directory) => :string
(config-path . components) => :string
(data-directory) => :string
(data-path . components) => :string
(log-directory) => :string
(log-path . components) => :string
(transient-directory) => :string
(transient-path . components) => :string
(persistent-directory) => :string
(persistent-path . components) => :string
(source-path . components) => :string
(application-path . components) => :string
```

Each path procedure appends components to its configured directory. The source and
application forms use the source root and home root respectively.

## set-path-config-root!

```scheme
(set-path-config-root! (dir (subpath (application-home-directory) "run/")))
```

Redirects the seven lifecycle directories to `build_outputs/`, `cache/`,
`config/`, `data/`, `log/`, `session/` and `db/` beneath a single root.
