(export json-test)

(import
  :std/error :std/encoding/hex :std/encoding/json :std/test :std/list/walist
  :std/encoding/json/util
  ../base ../json)

(def json-test
  (test-suite "test suite for clan/json"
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
