(export syntax-test)

(import :std/test ../syntax :gerbil/expander)

(def syntax-test
  (test-suite "clan/syntax"
    (test-case "keyword syntax is separated from positional forms"
      (defvalues (pos kw) (stx-separate-keyword-arguments #'(first k: second third)))
      (check (map syntax->datum pos) => '(first third))
      (check (syntax->datum (cadr kw)) => 'second)
      (check (car kw) => k:)
      (check (stx-call (lambda (x k: y) (list (syntax->datum x) (syntax->datum y)))
                       #'first #'k: #'second)
             => '(first second)))))
