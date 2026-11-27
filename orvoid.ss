(export #t)

(import :std/struct/option)

;; (OrVoid A) is a disjoint union (Union A Unit),
;; where the "Unit" is a type containing a single element, the Scheme object #!void or (void),
;; recognized by the predicate void?, which incidentally represents JSON null in :std/encoding/json,
;; and where A is a type that does *not* contain the unit element.
;;
;; Please use (Some x) from :std/struct/option in case the type A is generic enough that it cannot be guaranteed
;; not to contain the unit element.
;;
;; The unit element is notably different from the Scheme empty list '() often called "null"
;; and recognized by the predicate null?, as well as from the boolean false value #f.
;;
;; (OrVoid A) is notably isomorphic to, but different from the type (Maybe A) from ./maybe,
;; that uses #f as the exceptional value, like the (Maybe A) type of the Gerbil v0.19 prelude;
;; but neither is canonically isomorphic to (Option A) from :std/struct/option because of the treatment
;; of the exceptional value, that is uniformly quoted by the Option but excluded by OrVoid or Maybe.

(def (Option<-OrVoid x)
  (and (not (void? x)) (Some x)))

(def (OrVoid<-Option x)
  (option-ref x (void)))

;; Only an isomorphism when A contains neither #f nor (void).
(def (Maybe<-OrVoid x)
  (if (void? x) #f x))

(def (orvoid-ref x) (if (void? x) (error "no value") x))
(def (orvoid-get x (default #f)) (if (void? x) default x))
(def (orvoid-get/default x (default false)) (if (void? x) (default) x))
(def (map/orvoid f x) (if (void? x) x (f x)))
(def (list<-orvoid x) (if (void? x) [] [x]))
(def (list-map/orvoid f l) ;; : (OrVoid (List B)) <- (Fun (OrVoid B) <- A) (List A)
  (let loop ((a []) (l l))
    (match l
      ([] (reverse a))
      ([h . t] (let (fh (f h)) (unless (void? fh) (loop (cons fh a) t)))))))
(def (bind/orvoid x f) (unless (void? x) (f x)))
(def (for-each/orvoid f x) (unless (void? x) (f x)))
