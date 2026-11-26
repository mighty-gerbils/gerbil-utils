# Running clan test suites

```scheme
(import :clan/testing)
```

A test module in a `t/` directory exports a suite named after its basename. The
runner converts these suites into Gerbil TestModule objects.

## Project test commands

```scheme
(init-test-environment!)
(run-tests pkgdir regex: (regex "-test.ss$") test-files: (files (find-test-files pkgdir regex)))
```

Initialize a project test script and register `test`, `unit-tests` and
`integration`. A normal run discovers unit tests. The `test` command takes
explicit test files.

## Discovery

```scheme
(find-test-directories pkgdir) => :list
(find-test-files pkgdir (regex "-test.ss$")) => :list
(test-dir? path) => :boolean
(dep-dir? path) => :boolean
(test-symbol module-name) => :symbol
(read-package-prefix pkgdir)
```

Discover nested test directories, skipping dependency trees. Sorted file paths
determine the module names, which combine the package prefix and relative path.

## Reproducible random tests

```scheme
(0x<-random-source (rs default-random-source)) => :string
(random-source<-0x! hex (rs default-random-source))
(init-test-random-source!)
```

Save and restore the random source state as a hex string. Initialization restores
`GERBIL_TEST_RANDOM_SOURCE` when set, or randomizes the default source, then
prints the reproduction seed.

## Diagnostics

```scheme
(make-test-name obj) => :string
(test-verbosity) => :fixnum
(error-with-message? message) => :procedure
```

Generate readable case names, consult `GERBIL_TEST_VERBOSITY`, or construct a
predicate recognizing Gerbil errors with the given message.
