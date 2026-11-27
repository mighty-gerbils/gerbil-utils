(export #t)

(import :std/struct/option)

;; (Maybe A) is a disjoint union (Union A (Exactly #f)),
;; where A is a type that does *not* contain the false element #f.
;; This is the same convention as the (Maybe A) type annotation of the Gerbil v0.19 prelude,
;; and as the (maybe pred) contract predicate combinator.
;;
;; Please use (Some x) from :std/struct/option in case the type A is generic enough that it cannot be guaranteed
;; not to contain the false element.
;;
;; The false element #f is notably different from the Scheme empty list '() often called "null"
;; and recognized by the predicate null?, as well as from the void element (void) aka #!void
;; notably used in the Gerbil standard library to represent JSON null.
;;
;; (Maybe A) is notably isomorphic to, but different from, the type (OrVoid A) from ./orvoid,
;; that uses (void) as the exceptional value, but neither is canonically isomorphic
;; to (Option A) from :std/struct/option because of the treatment of the exceptional value,
;; that is uniformly quoted by the Option but excluded by Maybe or OrVoid.

(def (Option<-Maybe x)
  (and x (Some x)))

(def (Maybe<-Option x)
  (option-ref x #f))

;; Only an isomorphism when A contains neither #f nor (void).
(def (OrVoid<-Maybe x)
  (or x (void)))

(def (maybe-ref x) (or x (error "no value")))
(def (maybe-get x (default #f)) (or x default))
(def (maybe-get/default x (default false)) (or x (default)))
(def (map/maybe f x) (and x (f x)))
(def (list<-maybe x) (if x [x] []))
(def (list-map/maybe f l) ;; : (Maybe (List B)) <- (Fun (Maybe B) <- A) (List A)
  (let loop ((a []) (l l))
    (match l
      ([] (reverse a))
      ([h . t] (let (fh (f h)) (and fh (loop (cons fh a) t)))))))
(def (bind/maybe x f) (and x (f x)))
(def (for-each/maybe f x) (when x (f x)))
