(export rpm-versioning-test)

(import :std/test ../rpm-versioning)

(def rpm-versioning-test
  (test-suite "clan/rpm-versioning"
    (test-case "epoch is optional and release may be absent"
      (check (call-with-values (lambda () (parse-rpm-version "1.4")) list) => [0 "1.4" ""])
      (check (call-with-values (lambda () (parse-rpm-version "12:1.4-3")) list) => [12 "1.4" "3"])
      (check-exception (parse-rpm-version "1-2-3") true)
      (check (parse-rpm-version-component "0.99p7") => [0 99 "p" 7]))
    (test-case "precedence by epoch, segments and release"
      (check (rpm-version> "1:1" "99.0") => #t)
      (check (rpm-version< "1.4p8" "1.4.1") => #t)
      (check (rpm-version< "1.4" "1.4-1") => #t)
      (check (rpm-version= "01.04" "1.4") => #t)
      (check (rpm-version<= "1.10" "1.9") => #f)
      (check (rpm-version>= "0:1" "1") => #t))
    (test-case "hyphenated package names and architecture suffixes"
      (def path "out/my-package-1.2-3.x86_64.rpm")
      (check (rpm-path-packagename path) => "my-package")
      (check (rpm-pathname-version path) => "1.2-3")
      (check (call-with-values (lambda () (parse-rpm-path path)) list)
             => ["out/" "my-package" "1.2-3" "x86_64"])
      (check-exception (parse-rpm-path "pkg-1.0.src.tar") true))))
