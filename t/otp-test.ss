(export otp-test)

(import :std/test ../otp (only-in :std/cli/multicall dispatch-entry-point))

(def otp-test
  (test-suite "clan/otp"
    (test-case "registered QR commands report an unmatched pattern without a viewer"
      (parameterize ((current-otp-keyring (new-memory-otp-keyring)))
        (for-each
         (lambda (name)
           (def err (open-output-string))
           (def out (open-output-string))
           (def result
             (parameterize ((current-error-port err) (current-output-port out))
               (call-with-values (lambda () (dispatch-entry-point name "missing" "account")) list)))
           (check result => [])
           (check (get-output-string out) => "")
           (check (get-output-string err) => "No matching OTP key\n"))
         ["qr" "feh"])))))
