# Displaying OTP keys as QR codes

```scheme
(import :clan/otp)
```

Importing this module re-exports the Gerbil OTP API and registers two additional
multicall commands. The examples below use a public sample key.

## Defining a personal command

```scheme
(define-otp-main)
(register-otp-keys issuer account secret ...)
```

A script can expose the standard OTP commands and the two local QR commands.

```scheme
(export main)
(define-otp-main)
(register-otp-keys "example.org" "alice" "JBSW Y3DP EHPK 3PXP")
```

## qr and feh

```text
qr [pattern-word ...]
feh [pattern-word ...]
```

The command joins its arguments with spaces and searches the current keyring. For
each match it prints the issuer (when present) and account. `qr` invokes
`qrencode` and prints its terminal rendering. `feh` pipes the PNG from `qrencode`
to a fullscreen `feh` window. Both pass the key URI to the encoder on standard
input. A search with no matches reports the failure on standard error.
