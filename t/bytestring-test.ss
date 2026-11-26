(export bytestring-test)

(import :std/test ../bytestring)

(def (lines bs limit)
  (def seen [])
  (call-with-input-u8vector bs
    (lambda (p)
      (for-byte-lines p
        (lambda (line)
          (when (zero? limit) (error "line reader repeated a delimiter"))
          (set! limit (1- limit))
          (set! seen (cons line seen))))))
  (reverse seen))

(def bytestring-test
  (test-suite "clan/bytestring"
    (test-case "Latin-1 bytes and characters"
      (check (map byte? [-1 0 255 256 #f]) => '(#f #t #t #f #f))
      (check (b "é") => #u8(233))
      (check (c #u8(233)) => "é")
      (check (c (b #\A)) => #\A)
      (check-exception (b 'unknown) true)
      (check-exception (c 'unknown) true))
    (test-case "half-open searches and newline counts"
      (def bs #u8(10 3 10 10))
      (check (u8vector-value-index 10 bs 1 3) => 2)
      (check (u8vector-value-index 10 bs 1 2) => #f)
      (check (u8vector-value-index 10 bs 2 2) => #f)
      (check (count-lines/u8vector bs 1 4) => 2)
      (check (call-with-input-u8vector bs count-lines/port) => 3)
      (check (vector-member '(a) '#(x (a) (a))) => 1)
      (check (vector-member 'x '#()) => #f))
    (test-case "empty, consecutive and unterminated lines"
      (check (lines #u8() 0) => [])
      (check (lines #u8(10 65 13 10 10 66) 4) => [#u8() #u8(65 13) #u8() #u8(66)])
      (check (lines #u8(65 10) 1) => [#u8(65)]))
    (test-case "lines crossing buffer boundaries"
      (for-each
       (lambda (n)
         (def line (make-u8vector n 65))
         (def input (u8vector-append line #u8(10) line))
         (check (lines input 2) => [line line]))
       [(1- buffer-length) buffer-length (1+ buffer-length) (* 2 buffer-length)]))))
