(export building-test)

(import :std/test ../building)

(def building-test
  (test-suite "clan/building"
    (test-case "build options replace only matching module specifications"
      (def files ["a.ss" [gxc: "b.ss" debug: #t] "c.ss"])
      (check ((source-file-matcher "a") "a.ss") => #t)
      (check ((source-file-matcher "a.ss") "a") => #t)
      (check (remove-build-file files "b") => ["a.ss" "c.ss"])
      (check (add-build-options files "b" optimize: #f)
             => [[gxc: "b" optimize: #f] "a.ss" "c.ss"]))))
