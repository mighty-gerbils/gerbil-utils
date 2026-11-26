(export scribble-test)

(import :std/test ../scribble)

(def scribble-test
  (test-suite "clan/scribble"
    (test-case "printable nonalphanumeric ASCII"
      (check (char-ascii-punctuation? #\!) => #t)
      (check (codepoint-ascii-punctuation? 126) => #t)
      (check (char-ascii-punctuation? #\space) => #f)
      (check (char-ascii-punctuation? #\0) => #f)
      (check (char-ascii-punctuation? #\é) => #f))))
