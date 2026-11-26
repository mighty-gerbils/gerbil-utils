;;; -*- Gerbil -*-
;;; Vendored into clan from gerbil v0.18 :std/sugar
;;; (copied from /workspace/gerbil/src/v0.19-WIP/v0.19-TODIE-std/sugar.ss), adapted to compile on v0.19.
;;; Only the bits that v0.19 lacks and clan uses: is, if-let, when-let.
;;; The rest of :std/sugar is in the v0.19 prelude (with-id, try, while, ...) or :std/error (ignore-errors).
;;; TODO: candidate to replace with v0.19-native API (e.g. alet/alet* from the prelude for if-let/when-let,
;;;  plain lambdas or :std/func combinators for is)
;;; Original header:
;;; (C) vyzo
;;; some standard sugar

(export is if-let when-let)

;; is converts a given value into a predicate testing for the presence of the
;; given value. Optionally a transforming procedure can prefix the value, which
;; can in this case also be a procedure. This allows to 'get' a value out of a
;; compound data structure before comparison (first map, then test).
;; For numbers, char and string specialized procedures are used automatically
;; if passed to the macro as value and not as variable. Alternatively, the
;; test: keyword can be used to supply a test, the default is equal?.
;;
;; Example:
;;  (find (is cdr 5) '((a . 2) (b . 5) (c . 6)))
;; => (b . 5)
;;
;;  (filter (is file-type 'regular) (directory-files))
;; => ("Documents" "Pictures" "Videos" "Music")
(defrules is ()
  ((_ proc n)
   (stx-number? #'n)
   (~is-helper proc number? = n))
  ((_ proc c)
   (stx-char? #'c)
   (lambda (v) (eqv? c (proc v))))
  ((_ proc s)
   (stx-string? #'s)
   (~is-helper proc string? string=? s))
  ((_ proc other)
   (if (procedure? other)
     (lambda (v) (other (proc v)))
     (lambda (v) (equal? other (proc v)))))
  ((_ proc other test: test)
   (if (procedure? other)
     (lambda (v) (other (proc v)))
     (lambda (v) (test other (proc v)))))
  ((_ n)
   (stx-number? #'n)
   (~is-helper number? = n))
  ((_ c)
   (stx-char? #'c)
   (lambda (v) (eqv? c v)))
  ((_ s)
   (stx-string? #'s)
   (~is-helper string? string=? s))
  ((_ v1)
   (lambda (v2) (equal? v1 v2)))
  ((_ v1 test: test)
   (lambda (v2) (test v1 v2))))

;; NB: upstream used the chain macro from :std/sugar, which v0.19 lacks; this is the same
;; function, written out directly.
(defrules ~is-helper ()
  ((_ proc type-test value-test arg)
   (lambda (v) (let (v (proc v)) (and (type-test v) (value-test arg v)))))
  ((_ type-test value-test arg)
   (lambda (v) (and (type-test v) (value-test arg v)))))

(defrules if-let ()
  ((_ () then else) then)
  ((_ ((id expr)) then else) (if-let (id expr) then else))
  ((_ ((id expr) ...) then else)
   (let/cc return
     (def (fail) (return else))
     (let* ((id (or expr (fail))) ...)
       then)))
  ((_ (id expr) then else)
   (let (test expr) (if test (let (id test) then) else))))

(defrule (when-let bindings body ...)
  (if-let bindings (begin body ...) (void)))

