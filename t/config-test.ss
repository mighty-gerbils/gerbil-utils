(export config-test)

(import :std/test ../config ../temporary-files)

(def config-test
  (test-suite "clan/config"
    (test-case "search dirs in order and skip false bases"
      (call-with-temporary-file
       after-close:
       (lambda (path)
         (def dir (path-directory path))
         (def name (path-strip-directory path))
         (check (search-xdg-dirs dir [] name) => path)
         (check (search-xdg-dirs #f [dir] name) => path)
         (check (search-xdg-dirs #f [] name) => #f))))
    (test-case "split using the platform separator"
      (check (split-dirs (string-append "first" (string dirs-separator) "second"))
             => ["first" "second"]))))
