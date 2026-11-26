;; Ported from gerbil v0.18 std/misc/repr-test.ss (v0.19-TODIE-std/repr-test.ss)
(export repr-test)

(import
  :gerbil/expander
  :std/format
  :std/iter
  :std/test
  :std/text/pregexp
  ../repr)

(defclass foo (a b) transparent: #t)
(defclass bar (a b))
(defclass baz (a b))
(defmethod {:pr baz}
  (lambda (object (port (current-output-port)) (options (current-representation-options)))
    ;; v0.19 :std/format is printf-style (%d, %a) and has no ~r directive (upstream used
    ;; "#~d #;(baz a: ~r b: ~r)"); ~r called print-representation, so display the repr strings.
    (fprintf port "#%d #;(baz a: %a b: %a)"
             (object->serial-number object) (repr (@ object a)) (repr (@ object b)))))

(def repr-test
  (test-suite "test suite for clan/repr"
    ;; NB: upstream did (import-module ':std/sugar #t #t) here; :std/sugar is gone in v0.19
    ;; and nothing below depends on it, so it is dropped.
    (defsyntax (stx-read stx)
      (syntax-case stx ()
        ((s r) (datum->syntax #'s (call-with-input-string (syntax->datum #'r) read)))))
    (defrule (representable-checks r ...)
      (begin
        (test-case r
          (check-equal? (repr (stx-read r)) r)) ...))
    (representable-checks
     "0"
     "(vector -42 3.14 +inf.0 #f #t \"simple\" #\\$ #!void keyword: #!eof)"
     "identity" ;; function with a global name
     "['symbol []]" ;; symbol, empty list
     "[1 2 [3 . 4] [5 #u8(114 101 112 114) ...]]"
     "(vector #f #!void #!eof)"
     ;;"(hash (a 1) (b 2) (,(vector 'x 'y) 'xyzzy))"
     ;;"(hash-eq (a 1) (b 2))"
     ;;"(hash-eqv (1 'a) (2 'b))"
     "(foo a: 1 b: 2)"
     "(values 1 2 3)"
     "(values)")
    (defrule (unrepresentable-checks (oo rr) ...)
      (begin
        (test-case oo
          (check-equal?
           (let (o (stx-read oo))
             (match (pregexp-match (string-append "^#([0-9]+) #;" rr) (repr o))
               ([_ sn . _] (equal? (serial-number->object (string->number sn)) o))
               (else (repr o)))) #t)) ...))
    (unrepresentable-checks
     ("(lambda (lambda) lambda)" "\"#<procedure #[0-9]+>\"")
     ;; v0.19 Gambit's write shows the fields of non-transparent objects too: #<bar #14 a: 1 b: 2>
     ;; (upstream v0.18 expected "\"#<bar #[0-9]+>\"").
     ("(bar a: 1 b: 2)" "\"#<bar #[0-9]+ a: 1 b: 2>\"")
     ("(baz a: 1 b: 2)" "[(]baz a: 1 b: 2[)]"))))
