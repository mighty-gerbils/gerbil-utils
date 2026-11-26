(export cli-test)

(import :std/test ../cli ../temporary-files)

(def cli-test
  (test-suite "clan/cli"
    (test-case "inline JSON and standard input"
      (check (json<-cli-input "[0,false]") => [0 #f])
      (check (json<-cli-input "-7") => -7)
      (check (call-with-input-string "false"
               (lambda (p) (parameterize ((current-input-port p)) (json<-cli-input "-")))) => #f)
      (check-exception (json<-cli-input 123) true))
    (test-case "path to a JSON file"
      (call-with-temporary-file
       while-open: (lambda (p _) (display "[42]" p))
       after-close: (lambda (path) (check (json<-cli-input path) => [42]))))))
