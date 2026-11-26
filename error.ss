;; -*- Gerbil -*-
;;;; General-purpose logging facility.
;; TODO: modify the interface to allow for actions on log rotation.

(export #t)

(import
  :std/format ;; NB: (only-in :std/format eprintf) fails in v0.19, see README
  (only-in ./exception string<-exception))

;; NB: format strings passed to warn-and-err, abort!, eprintlnf are v0.19 :std/format
;; printf-style strings (%a %s ...), not the old ~a ~s.

(def (warn-and-err format type . args)
  (apply eprintlnf format type args)
  (apply error type args))

;; NB: shadows the v0.19 prelude's abort! macro (core/contract: (abort! expr), marks an
;; expression as non-continuable for the type system); clan's abort! has different semantics:
;; print a message then exit with the given code.
;; TODO: consider renaming to avoid confusion with the prelude's abort!.
(def (abort! code fmt . args)
  (apply eprintlnf fmt args)
  (exit code))

(def current-error-context (make-parameter '()))

(def (eprintlnf fmt . args)
  ;; NB: in v0.19, eprintf is a macro with no identifier form; fprintf as identifier is a procedure.
  (apply fprintf (current-error-port) (string-append fmt "\n") args))

(def (log-error what exn)
  (eprintlnf "%a: %a" what (string<-exception exn)))
