(export io-test)

(import
  :std/error :std/encoding/hex :std/test
  ../io)

(def io-test
  (test-suite "test suite for clan/io"
    (test-case "signed variable-length wire representations"
      (def encode (u8vector<-<-marshal write-varint))
      (def decode (<-u8vector<-unmarshal read-varint))
      (for-each
       (match <> ([n bytes]
                  (check (encode n) => bytes)
                  (check (decode bytes) => n)))
       [[-1 #u8(255)] [-64 #u8(192)] [-65 #u8(191 191)]
        [-256 #u8(191 0)] [-257 #u8(190 254 255)]
        [63 #u8(63)] [64 #u8(64 64)]])
      ;; Cross the 63-byte limit on each side of zero.
      (for-each (lambda (n) (check (decode (encode n)) => n))
                [(expt 256 63) (- -1 (expt 256 63))])
      (check-exception (decode #u8(191 255)) true))
    (test-case "unsigned variable-length boundaries"
      (def encode (u8vector<-<-marshal write-varuint))
      (def decode (<-u8vector<-unmarshal read-varuint))
      (check (encode 127) => #u8(127))
      (check (encode 128) => #u8(128 128))
      (check (decode (encode (expt 256 127))) => (expt 256 127))
      (check-exception (decode #u8(128 1)) true))
    (test-case "unmarshal-uint16, marshal-uint16"
      (for-each (match <>
                  ([int hex]
                   (check-equal? int ((<-u8vector<-unmarshal unmarshal-uint16) (hex-decode hex)))
                   (check-equal? hex (hex-encode ((u8vector<-<-marshal marshal-uint16) int)))))
                [[0 "0000"]
                 [10 "000a"]
                 [65535 "ffff"]
                 [256 "0100"]
                 [258 "0102"]]))))
