# WHOIS queries

```scheme
(import :clan/net/whois)
```

Query a domain through the external `whois` program.

## valid-domain?

```scheme
(valid-domain? (name : :string)) => :boolean
```

Tests whether the name matches the module’s lowercase domain-name pattern.

```scheme
(valid-domain? "example.org") ;; => #t
```

## whois-domain

```scheme
(whois-domain (name : :string)) => (Maybe :list)
```

Validates the name, invokes the client, and collects recognized fields as
key/value pairs. A recognized no-match response yields false. Unexpected response
lines raise an error.
