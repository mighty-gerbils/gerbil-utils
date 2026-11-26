(export files-test)

(import :std/test ../files ../temporary-files)

(def files-test
  (test-suite "clan/files"
    (test-case "replace and transform a temporary file"
      (call-with-temporary-file
       while-open: (lambda (p _) (display "old" p))
       after-close:
       (lambda (path)
         (def (contents) (call-with-input-file path read-line))
         (clobber-file path "new")
         (check (contents) => "new")
         (maybe-replace-file path string-upcase)
         (check (contents) => "NEW")
         (maybe-replace-file path identity writer: (lambda _ (error "unexpected rewrite")))
         (check (contents) => "NEW")
         (check-exception (clobber-file path (lambda (_) (error "interrupted"))) true)
         (check (contents) => "NEW"))))))
