(export diceware-test)

(import :std/test ../diceware ../temporary-files)

(def diceware-test
  (test-suite "clan/diceware"
    (test-case "base-six digits run from one to six"
      (check (string<-diceware-index 0 2) => "11")
      (check (string<-diceware-index 6 2) => "21")
      (check (string<-diceware-index 35 2) => "66")
      (let loop ((i 0))
        (when (< i 36)
          (check (diceware-index<-string (string<-diceware-index i 2)) => i)
          (loop (1+ i))))
      (check-exception (string<-diceware-index 36 2) true))
    (test-case "read and write a complete one-die word list"
      (def words #("a" "b" "c" "d" "e" "f"))
      (call-with-temporary-file
       after-close: (lambda (path)
                      (dump-diceware-file [path: path truncate: #t] words)
                      (check (parse-diceware-file path) => words))))))
