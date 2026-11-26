(export path-config-test)

(import :std/test ../path-config (only-in :std/string/path subpath))

(def path-config-test
  (test-suite "clan/path-config"
    (test-case "path constructors use their configured directory"
      (check (application-name/) => (string-append (application-name) "/"))
      (check (cache-path "alpha" "beta") => (subpath (cache-directory) "alpha" "beta"))
      (check (log-path "events") => (subpath (log-directory) "events"))
      (check (data-path "index") => (subpath (data-directory) "index")))))
