(export #t)

(import
  ../ports
  :std/misc/ports
  :std/test)

(def ports-test
  (test-suite "test :std/misc/ports"
    (test-case "copy-port"
      (check-equal? (with-input (i "foo") (with-output (o #f) (copy-port i o))) "foo"))))
