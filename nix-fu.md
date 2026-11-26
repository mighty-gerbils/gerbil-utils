# Nix package paths

```scheme
(import :clan/nix-fu)
```

These helpers locate build inputs from Gerbil scripts.

## nix-path

```scheme
(nix-path (package : :string)) => :string
```

Runs `nix path-info -f <nixpkgs> package` and trims the trailing end-of-line.
Requires the Nix executable and a resolvable nixpkgs expression.

## gerbil-is-nix?

```scheme
(gerbil-is-nix?) => :boolean
```

Tests whether the Gerbil home path begins with `/nix/store/`.
