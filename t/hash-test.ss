(export hash-test)

(import :std/test ../hash)

(def hash-test
  (test-suite "clan/hash"
    (test-case "literal equality specifications select the table's key comparison"
      (def a (list 'x))
      (def b (list 'x))
      (for-each
       (lambda (h)
         (hash-put! h a 1)
         (check (hash-get h b) => #f))
       [(specify-hash-table eq?) (specify-hash-table eqv?)])
      (for-each
       (lambda (h)
         (hash-put! h a 1)
         (check (hash-get h b) => 1)
         (check (eq? h (specify-hash-table h)) => #t))
       [(specify-hash-table ()) (specify-hash-table equal?)]))
    (test-case "count a slice into an existing table"
      (def h (make-hash-table))
      (hash-put! h 'a 5)
      (check (eq? (count-hash<-vector '#(z a b a z) start: 1 end: 4 to: h) h) => #t)
      (check (hash-ref h 'a) => 7)
      (check (hash-ref h 'b) => 1)
      (check (sum<-hash-values h) => 8)
      (check (hash-key? h 'z) => #f))
    (test-case "set membership, filtering and lazy removal"
      (def h (hashset<-list [1 2 2 3]))
      (check (hash-keys/sort h <) => [1 2 3])
      (hash-restrict-keys! h [2 3 9])
      (hash-put! h 3 #f)
      (check (hash-removed h 3 (lambda () (error "unexpected fallback"))) => #f)
      (check (hash-key? h 3) => #f)
      (check (hash-removed h 3 (lambda () 'missing)) => 'missing)
      (check (hash-keys/sort h <) => [2])
      (check-exception (hash-table<-test string=?) true))))
