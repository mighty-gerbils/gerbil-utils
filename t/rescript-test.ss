(export rescript-test)

(import :std/test ../rescript)

(def rescript-test
  (test-suite "clan/rescript"
    (test-case "Unicode translation and unmapped characters"
      (check (superscriptize "x2!") => "ˣ²!")
      (check (subscriptize "H2O") => "H₂O")
      (check (bold "A") => (bold-serif "A"))
      (check (italic "x") => (italic-serif "x"))
      (check (mathbb "A1") => "𝔸𝟙")
      (check-exception (superscriptize "!" error?: #t) true)
      (check (upsidedown (upsidedown "abc")) => "abc"))))
