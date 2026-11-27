(export orvoid-test)

(import
  :std/test
  :std/error
  ./test-support
  (only-in :std/struct/option Some) ../orvoid)

(def orvoid-test
  (test-suite "test suite for clan/orvoid"
    (test-case "test Option<-OrVoid, OrVoid<-Option"
      (def t (match <> ([option orvoid]
                        (check-equal? option (Option<-OrVoid orvoid))
                        (check-equal? orvoid (OrVoid<-Option option)))))
      (for-each t [[(Some 1) 1]
                   [(Some (Some "foo")) (Some "foo")]
                   [#f (void)]
                   [(Some #f) #f]]))
    (test-case "test Maybe<-OrVoid"
      (check-function Maybe<-OrVoid 1 => 1 (void) => #f #f => #f))
    (test-case "test orvoid-ref"
      (check-equal? (orvoid-ref 1) 1)
      (check-equal? (with-catch Error-message (cut orvoid-ref (void))) "no value")
      (check-equal? (orvoid-ref (Some 5)) (Some 5)))
    (test-case "test orvoid-get"
      (check-equal? (orvoid-get 1) 1)
      (check-equal? (orvoid-get 1 42) 1)
      (check-equal? (orvoid-get (void)) #f)
      (check-equal? (orvoid-get (void) 42) 42)
      (check-equal? (orvoid-get (Some 5)) (Some 5)))
    (test-case "test orvoid-get/default"
      (check-equal? (orvoid-get/default 1) 1)
      (check-equal? (orvoid-get/default 1 true) 1)
      (check-equal? (orvoid-get/default (void)) #f)
      (check-equal? (orvoid-get/default (void) true) #t)
      (check-equal? (orvoid-get/default (Some 5)) (Some 5)))
    (test-case "test map/orvoid"
      (check-equal? (map/orvoid list 1) [1])
      (check-equal? (map/orvoid list (void)) (void))
      (check-equal? (map/orvoid list #f) [#f]))
    (test-case "test list<-orvoid"
      (check-equal? (list<-orvoid 1) [1])
      (check-equal? (list<-orvoid (void)) []))
    (test-case "test list-map/orvoid"
      (check-equal? (list-map/orvoid (cut map/orvoid 1+ <>) [2 5 11 23]) [3 6 12 24])
      (check-equal? (list-map/orvoid (cut map/orvoid 1+ <>) [2 5 (void) 11 23]) (void)))
    (test-case "test bind/orvoid"
      (check-equal? (bind/orvoid (void) 1+) (void))
      (check-equal? (bind/orvoid 3 1+) 4))
    (test-case "test for-each/orvoid"
      (check-equal? (with-output-to-string (cut for-each/orvoid display (void))) "")
      (check-equal? (with-output-to-string (cut for-each/orvoid display (* 6 7))) "42"))
    ))
