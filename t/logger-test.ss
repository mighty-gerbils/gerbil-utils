(export logger-test)

(import
  :std/test
  ../json ../logger)

(def logger-test
  (test-suite "test suite for clan/logger"
    (test-case "consecutive entries retain their timestamps and JSON text"
      (def lines (string-append (log-line<-json 1 #f) (log-line<-json 23 "hello")))
      (check (call-with-input-string lines read-all-log-entries)
             => '((1 . "false") (23 . "\"hello\""))))
    (test-case "test metadata recognition"
      (check-eqv? (metadata-line? (string<-json (metadata))) #t)
      (check-eqv? (metadata-line? (string<-json (hash ("hello" "world")))) #f))))
