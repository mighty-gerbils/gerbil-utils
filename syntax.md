# Keyword arguments for macros

```scheme
(import :clan/syntax)
```

These helpers pass keyword-bearing syntax to Gerbil procedures while preserving
the syntax objects of argument expressions.

## Splitting and applying

```scheme
(stx-separate-keyword-arguments args (positionals-only? #f)) => (values :list :list)
(stx-apply fun args) => :t
(stx-call fun . args) => :t
```

Splits a syntax list into positional forms and a flat keyword/value list. Keyword
names become keyword data and values retain syntax context. The apply and call
helpers invoke a procedure with those arguments.

## Defining transformers

```scheme
(stx-lambda formals body ...)
(def-stx (name . formals) body ...)
(defsyntax-stx (name . formals) body ...)
(defsyntax-stx/form (name . formals) body ...)
```

Define a procedure or transformer that accepts keyword syntax. The `/form` variant
also supplies the entire source form as the first argument.

## Formals at expansion time

```scheme
(parse-formals formals) => :list
(parse-formal formal) => :list
(call<-parsed-formals prefix parsed)
(call<-formals prefix formals)
(formals<-nat n) => :list
```

Record each argument’s identifier, keyword, optional flag, default and rest flag.
The call helpers reconstruct applications, including an `apply` for a rest
argument.
