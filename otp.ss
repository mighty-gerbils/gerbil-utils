;;; -*- Gerbil -*-
;;; Desktop and terminal QR display for the v0.19 OTP library.
#|
Example personal script (both keys below are public test data):

#!/usr/bin/env gxi
(import :clan/otp)
(export main)

(define-otp-main)
(register-otp-keys
  "example.org" "alice" "JBSW Y3DP EHPK 3PXP"
  "example.net" "bob"   "GEZD GNBV GY3T QOJQ")

Run ./otp keys alice, ./otp qr alice, or ./otp feh alice.
|#

(import :std/crypto/otp
        (only-in :std/cli/getopt rest-arguments)
        (only-in :std/cli/multicall define-entry-point)
        (only-in :std/cli/print-exit silent-exit)
        (only-in :std/misc/ports read-all-as-string read-all-as-u8vector)
        (only-in :std/misc/process run-process))

(export (import: :std/crypto/otp))

;; The URI goes to qrencode on stdin. Its output is either terminal text or
;; PNG bytes for feh, so no secret-bearing filename or argument is needed.
(def (encode-qr key type reader)
  (run-process ["qrencode" "-t" type "-s" "5" "-o" "-"]
    coprocess: (lambda (port)
                 (write-string (otp-key->otpauth key) port)
                 (close-output-port port)
                 (reader port))))

(def (view-qr key)
  (let (png (encode-qr key "PNG" read-all-as-u8vector))
    (run-process ["feh" "--auto-zoom" "--fullscreen" "-"]
      stdout-redirection: #f
      coprocess: (lambda (port)
                   (write-subu8vector png 0 (u8vector-length png) port)
                   (close-output-port port)))))

(def (display-matches show words)
  (let (keys (OtpKeyring-find-keys (current-otp-keyring) (string-join words " ")))
    (if (null? keys)
      (begin
        (display "No matching OTP key\n" (current-error-port))
        (silent-exit #f))
      (for-each (lambda (key)
                  (when (OtpKey-issuer key) (display (OtpKey-issuer key)) (display " "))
                  (displayln (OtpKey-account key))
                  (show key))
                keys))))

(def key-pattern-args
  [(rest-arguments 'words help: "key pattern, joined with spaces")])

(define-entry-point (qr . words)
  (help: "Print matching keys as terminal QR codes" getopt: key-pattern-args)
  (display-matches (lambda (key) (display (encode-qr key "UTF8" read-all-as-string)))
                   words))

(define-entry-point (feh . words)
  (help: "View matching QR codes fullscreen with feh" getopt: key-pattern-args)
  (display-matches view-qr words))
