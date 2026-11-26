(export source-test)

(import :std/test ../source)

(def source-test
  (test-suite "clan/source"
    (test-case "decoded line and column or file position"
      (check (explain-position 65538) => [line: 3 column: 1])
      (check (explain-position -9) => [file-position: 9])
      (check (explain-position 0) => [file-position: 0])
      (check (explain-location #("input" 65538)) => [line: 3 column: 1 in: "input"])
      (check (explain-location 'unknown) => 'unknown))))
