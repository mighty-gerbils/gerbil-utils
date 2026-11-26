;;; -*- Gerbil -*-
;;; (C) vyzo at hackzen.org
;;; Ported from gerbil v0.18 std/generic/generic-test.ss (v0.19-TODIE-std/generic/generic-test.ss)

(import :std/test
        ../generic)
(export generic-test)

(def generic-test
  (test-suite "test suite for clan/generic"
    ;; NB: v0.19 :std/test runs the test-cases only after the whole suite body has been evaluated,
    ;; so each method-adding side effect is moved to the start of the first test-case that observes it,
    ;; which preserves the upstream ordering of binds vs. checks.
    (def my-generic (make-generic 'my-generic (lambda args #f)))
    (test-case "test default dispatch"
      (check (generic-dispatch my-generic 1 2) => #f))

    (test-case "test multimethod dispatch"
      (generic-bind! my-generic
                     [number::t number::t]
                     (lambda (a b) ['number+ a b]))
      (generic-bind! my-generic
                     [string::t string::t]
                     (lambda (a b) ['string+ a b]))
      (check (generic-dispatch my-generic 1 2) => '(number+ 1 2))
      (check (generic-dispatch my-generic "a" "b") => '(string+ "a" "b")))

    (test-case "test specialization"
      (generic-bind! my-generic
                     [fixnum::t fixnum::t]
                     (lambda (a b) ['fixnum+ a b]))
      (check (generic-dispatch my-generic 1 2) => '(fixnum+ 1 2))
      (check (generic-dispatch my-generic 1.0 2.0) => '(number+ 1.0 2.0)))

    (defstruct A (x))
    (test-case "test user type dispatch"
      (generic-bind! my-generic
                     [A::t A::t]
                     (lambda (a b) ['A+ (A-x a) (A-x b)]))
      (check (generic-dispatch my-generic (make-A 1) (make-A 2)) => '(A+ 1 2)))

    ;; Test cases for macro support
    (defgeneric my-add
      (lambda args #f))

    (test-case "test default dispatch"
      (check (my-add 1 2) => #f))

    (test-case "test multimethod dispatch"
      (defmethod (my-add (a :number) (b :number))
        ['number+ a b])
      (defmethod (my-add (a :string) (b :string))
        ['string+ a b])
      (check (my-add 1 2) => '(number+ 1 2))
      (check (my-add "a" "b") => '(string+ "a" "b")))

    (test-case "test specialization"
      (defmethod (my-add (a :fixnum) (b :fixnum))
        ['fixnum+ a b])
      (check (my-add 1 2) => '(fixnum+ 1 2))
      (check (my-add 1.0 2.0) => '(number+ 1.0 2.0)))

    (test-case "test user type dispatch"
      (defmethod (my-add (a A) (b A))
        ['A+ (A-x a) (A-x b)])
      (check (my-add (make-A 1) (make-A 2)) => '(A+ 1 2)))))
