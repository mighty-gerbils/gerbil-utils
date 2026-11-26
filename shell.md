# Formatting Unix shell arguments

```scheme
(import :clan/shell)
```

Format strings as argument words in a Unix shell command.

## Shell quoting

```scheme
(easy-shell-character? (c : :char))
(needs-shell-escape? (token : :string)) => :boolean
(escape-shell-token (token : :string)) => :string
(escape-shell-tokens (tokens : :list)) => :string
```

Leave simple nonempty words alone. Double-quote empty words, leading tildes and
words containing characters outside the simple set. Within quotes, escape dollar,
backtick, backslash and double quote. The list form joins the resulting words with
spaces.

```scheme
(escape-shell-tokens ["echo" "two words" ""]) ;; => "echo \"two words\" \"\""
```

## envvar<-

```scheme
(envvar<- . parts) => :string
```

Build an uppercase environment-variable name from the supplied parts, separating
runs of ASCII alphanumerics with underscores.

```scheme
(envvar<- "my-app") ;; => "MY_APP"
```
