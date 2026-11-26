(export shell-test)

(import :std/test ../shell)

(def shell-test
  (test-suite "clan/shell"
    (test-case "literal arguments, including empty strings"
      (check (escape-shell-token "") => "\"\"")
      (check (escape-shell-token "two words") => "\"two words\"")
      (check (escape-shell-token "~") => "\"~\"")
      (check (escape-shell-tokens ["abc" "" "x y"]) => "abc \"\" \"x y\"")
      (check (envvar<- "hello-world") => "HELLO_WORLD"))))
