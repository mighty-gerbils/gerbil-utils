;; -*- Gerbil -*-
(export #t)

(import
  (only-in :std/text/parser/char-set char-strict-whitespace?)
  ./list)

;;; SRFI-13 helpers that are gone from v0.19 std.
;; TODO: candidate to replace with a v0.19-native API if std ever grows one again.

;; Given a string and a predicate on characters, return the string
;; without any beginning or ending characters that satisfy the predicate.
;; NB: unlike SRFI-13, the second argument must be a predicate, not a char or char-set.
;; String <- String (Bool <- Char)
(def (string-trim-both s (pred char-whitespace?))
  (def len (string-length s))
  (let loop ((start 0))
    (if (and (< start len) (pred (string-ref s start)))
      (loop (1+ start))
      (let loop ((end len))
        (if (and (> end start) (pred (string-ref s (1- end))))
          (loop (1- end))
          (if (and (= start 0) (= end len)) s (substring s start end)))))))

;; Given a string and a length, return a string of that length,
;; truncated on the right or right-padded with the given character (default: space),
;; as per SRFI-13 string-pad-right (without the start/end arguments).
;; String <- String Nat ?Char
(def (string-pad-right s n (char #\space))
  (def len (string-length s))
  (if (<= n len)
    (substring s 0 n)
    (string-append s (make-string (- n len) char))))

;; Given a string, return it with any beginning or ending whitespace trimmed off
;; String <- String
(def (string-trim-spaces string)
  (string-trim-both string char-strict-whitespace?))

;; Given a list of strings, return a list of the same strings where those
;; shorter than the longest one have been right-padded with spaces.
;; (List String) <- (List String)
(def (co-pad-strings strings)
  (def maxlen (extremum<-list > (map string-length strings) 0))
  (map (cut string-pad-right <> maxlen) strings))

;; Given a string and a function that interpolates strings inside ${xxx} into strings,
;; replace the ${strings} with the function results, and any $$ with single $.
;; Note that in this simple interpolation function, parsing is not recursive:
;; once we find "${" we look for the first matching "}" and do not try to parse the contents.
;; This function is therefore not adequate for use as part of e.g. a full-fledged shell
;; command-line parser, or more generally when function f itself parses expressions
;; that may contain #\} characters. But it is good enough when the parameter f is a simple
;; variable lookup, or has very simple expressions in which character #\} isn't allowed.
;; String <- String (Fun String <- String)
(def (string-interpolate s f)
  (def l (string-length s))
  (def (c i) (and (> l i) (string-ref s i)))
  (call-with-output-string
    (lambda (o)
      (let loop ((i 0))
        (def j (string-index s #\$ i))
        (if j
          (begin
            (when (> j i) (write-substring s i j o))
            (let (ch (c (1+ j)))
              (case ch
                ((#\{)
                 (let (k (string-index s #\} (+ j 2)))
                   (unless k
                     (error "Invalid interpolation" s j))
                   (write-string (f (substring s (+ j 2) k)) o)
                   (loop (1+ k))))
                ((#\$) (write-char ch o) (loop (+ j 2)))
                (else (write-char #\$ o) (loop (+ j 1))))))
          (write-substring s i l o))))))
