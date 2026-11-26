(export whois-test)

(import :std/test ../whois)

(def whois-test
  (test-suite "clan/net/whois"
    (test-case "validate names before invoking the client"
      (check (valid-domain? "example.org") => #t)
      (check (valid-domain? "sub.example.org") => #t)
      (check (valid-domain? "bad name.org") => #f)
      (check (valid-domain? "example.org/") => #f)
      (check-exception (whois-domain "bad name") true))))
