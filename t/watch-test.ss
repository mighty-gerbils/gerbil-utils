(export watch-test)

(import :std/test ../watch)

(def watch-test
  (test-suite "clan/watch"
    (test-case "NUL-delimited argv preserves empty arguments"
      (def input (string-append "app" (string #\nul #\nul) "two words" (string #\nul)))
      (check (call-with-input-string input read-null-delimited-string-list) => ["app" "" "two words"])
      (check (read-null-delimited-string-list #f) => #f))
    (test-case "proc integer fields accept trailing whitespace"
      (check (call-with-input-string "3  45 6\n" read-integer-list) => [3 45 6])
      (check (read-integer-list #f) => #f)
      (check (string-all-digits? "984") => #t)
      (check (string-all-digits? "98a") => #f))))
