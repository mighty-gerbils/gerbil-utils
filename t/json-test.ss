(export json-test)

(import
  :std/error :std/encoding/hex :std/encoding/json :std/test :std/list/walist
  :std/encoding/json/util
  ../base ../json)

(def json-test
  (test-suite "test suite for clan/json"
    (test-case "decoding a line is delayed and memoized"
      (def calls 0)
      (def result
        (call-with-input-string "[false]\n"
          (lambda (p)
            (read-lazy-json-line p (lambda (x) (set! calls (1+ calls)) x)))))
      (check calls => 0)
      (check (force result) => [#f])
      (check (force result) => [#f])
      (check calls => 1))
    (test-case "json-object-ref, json-object-get"
      (check-equal? (json-object-ref (hash ("a" "apple") ("b" "banana")) "a") "apple")
      (check-equal? (json-object-ref (hash ("a" "apple") ("b" "banana")) 'a) "apple")
      (check-equal? (json-object-ref (hash ("a" "apple") ("b" "banana")) "b") "banana")
      (check-equal? (json-object-ref (hash ("a" "apple") ("b" "banana")) 'b) "banana")
      (check-equal? (json-object-ref (hash (a "apple") (b "banana")) "a") "apple")
      (check-equal? (json-object-ref (hash (a "apple") (b "banana")) 'a) "apple")
      (check-equal? (json-object-ref (hash (a "apple") (b "banana")) "b") "banana")
      (check-equal? (json-object-ref (hash (a "apple") (b "banana")) 'b) "banana")
      (check-equal? (json-object-ref (walist '(("a" . "apple") ("b" . "banana"))) "a") "apple")
      (check-equal? (json-object-ref (walist '(("a" . "apple") ("b" . "banana"))) 'a) "apple")
      (check-equal? (json-object-ref (walist '(("a" . "apple") ("b" . "banana"))) "b") "banana")
      (check-equal? (json-object-ref (walist '(("a" . "apple") ("b" . "banana"))) 'b) "banana")
      (check-equal? (json-object-get (walist '(("a" . "apple") ("b" . "banana"))) 'b) "banana")
      (check-equal? (json-object-get (walist '(("a" . "apple") ("b" . "banana"))) "c") #f))))
