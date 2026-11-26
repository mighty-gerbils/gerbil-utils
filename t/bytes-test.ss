(export bytes-test)

(import :std/test ../bytes)

(def bytes-test
  (test-suite "clan/bytes"
    (test-case "reverse returns independent storage"
      (def original (u8vector 0 128 255))
      (def reversed (u8vector-reverse original))
      (check reversed => #u8(255 128 0))
      (u8vector-set! reversed 0 7)
      (check original => #u8(0 128 255))
      (check (u8vector-reverse #u8()) => #u8()))
    (test-case "prefix boundaries"
      (check (u8vector-prefix? #u8() #u8()) => #t)
      (check (u8vector-prefix? #u8() #u8(7)) => #t)
      (check (u8vector-prefix? #u8(7) #u8(7)) => #t)
      (check (u8vector-prefix? #u8(7) #u8(7 8)) => #t)
      (check (u8vector-prefix? #u8(8) #u8(7 8)) => #f)
      (check (u8vector-prefix? #u8(7 8) #u8(7)) => #f))))
