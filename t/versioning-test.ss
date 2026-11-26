(export versioning-test)

(import :std/test ../versioning)

(def versioning-test
  (test-suite "clan/versioning"
    (test-case "lookup and format an existing software layer"
      (def version (layer-version "Gerbil"))
      (check version => (gerbil-version-string))
      (check (layer-version "clan/test/nonexistent") => #f)
      (check (software-identifier layer: "Gerbil") => (string-append "Gerbil " version))
      (def layers (software-identifier complete: #t layer: "Gerbil"))
      (check layers => (string-append "Gerbil " version " on Gambit " (system-version-string)))
      (check (call-with-output-string
              (lambda (p) (show-version complete: #t layer: "Gerbil" port: p)))
             => (string-append layers "\n")))))
