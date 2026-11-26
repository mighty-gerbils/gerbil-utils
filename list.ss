;; -*- Gerbil -*-
;;;; List utilities
;; TODO: upstream utilities that can be upstreamed to std/list/list. Keep the rest here.

(export #t)

(import
  (only-in :std/list/alist plist->alist)
  (only-in :std/list/plist alist->plist)
  (only-in :std/list/list push!)
  :std/list/list-builder
  ./base ./hash)

;;; SRFI-1 helpers that are gone from v0.19 std.
;; TODO: candidate to replace with a v0.19-native API if std ever grows one again.

;; Return the first pair of the list whose car satisfies pred, or #f.
;; : (Or (List X) False) <- (Bool <- X) (List X)
(def (find-tail pred lst)
  (let loop ((l lst))
    (cond ((pair? l) (if (pred (car l)) l (loop (cdr l))))
          (else #f))))

;; Return the index of the first element (or tuple of elements across the lists)
;; satisfying pred, or #f. Stops at the end of the shortest list, as per SRFI-1.
;; : (Or Nat False) <- (Bool <- X Y ...) (List X) (List Y) ...
(def list-index
  (case-lambda
    ((pred lst)
     (let loop ((l lst) (i 0))
       (cond ((not (pair? l)) #f)
             ((pred (car l)) i)
             (else (loop (cdr l) (1+ i))))))
    ((pred lst . lsts)
     (let loop ((ls (cons lst lsts)) (i 0))
       (cond ((not (every pair? ls)) #f)
             ((apply pred (map car ls)) i)
             (else (loop (map cdr ls) (1+ i))))))))

(def alist<-plist plist->alist)
(def plist<-alist alist->plist)

;; Variant of map with arguments reversed, which nest-s nicer.
;; : (List Y) <- (List X) (Y <- X)
(def (list-map list fun)
  (map fun list))

;; Given a predicate, a list and a value to return in the special case that the list is empty,
;; return the special case if the list is empty, otherwise, the smallest element in the list,
;; where the predicate returns true when its first argument is smaller than its second argument.
;; : X <- (Bool <- X X) (List X) X
(def (extremum<-list pred lst (empty-case #f))
  (match lst
    ([] empty-case)
    ([hd . tl]
     (foldl (λ (x y) (if (pred x y) x y)) hd tl))))

;; Given an element of a monoid and a fold function for the monoid,
;; extract a list of the elements in the monoid.
;; : (List A) <- (Monoid A) (B <- (Monoid A) B (B <- A B))
(def (list<-monoid m fold) (fold m '() cons))

;; : (List X) <- (Cons X X)
(def list<-cons (λ-match ([x . y] [x y])))

;; : [Listof Any] Any -> (Or Nat #f)
(def (index-of lst e)
  (list-index (cut equal? e <>) lst))

;; : Bool <- (List X)
(def (not-null? l) (not (null? l)))

;; : (List (NonEmptyList X)) <- (List (List X))
(def (remove-nulls l) (filter not-null? l))

;;; Below is the C3 Linearization algorithm to topologically sort an inheritance DAG
;;; into a precedence list such that direct supers are all included before indirect supers.
;;; It has since been adopted for multiple inheritance by many modern object systems:
;;; Dylan, Python, Raku, Parrot, Solidity, PGF/TikZ.
;;;       https://en.wikipedia.org/wiki/C3_linearization
;;;       https://citeseerx.ist.psu.edu/viewdoc/summary?doi=10.1.1.19.3910

;; : ((NonEmptyList X) <- X) <- ((List X) <- X)
(def (get-precedence-list<-get-supers get-supers)
  (def (gpl poo)
    (c3-compute-precedence-list
     poo get-supers: get-supers get-precedence-list: gpl))
  gpl)

;; : (List (NonEmptyList X)) <- X (List (NonEmptyList X))
(def (remove-next next tails)
  (remove-nulls (map (lambda (l) (if (equal? (car l) next) (cdr l) l)) tails)))

(def (c3-select-next tails err) ;; : X <- (NonEmptyList (NonEmptyList X)) (Bottom <- )
  (def (candidate? c) (every (lambda (tail) (not (member c (cdr tail)))) tails)) ;; : Bool <- X
  (let loop ((ts tails))
    (when (null? ts) (err))
    (def c (caar ts))
    (if (candidate? c) c (loop (cdr ts)))))

;; get-name is purely for debugging in case of inconsistent graph
;; : (NonEmptyList A) <- A get-supers:((List A) <- A) \
;;     get-name:?(?<-A) get-precedence-list:?((NonEmptyList A)<-A)
(def (c3-compute-precedence-list
      x get-supers: get-supers get-name: (get-name identity)
      get-precedence-list: (get-precedence-list (get-precedence-list<-get-supers get-supers)))
  (def supers (get-supers x)) ;; : (List A)
  (def super-precedence-lists (map get-precedence-list supers)) ;; : (List (NonEmptyList A))
  (def (ipge) (error "Inconsistent precedence graph" (get-name x)))
  (let loop ((rhead [x]) ;; : (NonEmptyList X)
             (tails (remove-nulls (append super-precedence-lists [supers])))) ;; : (List (NonEmptyList X))
    (cond ((null? tails) (reverse rhead))
          ((null? (cdr tails)) (append-reverse rhead (car tails)))
          (else (let (next (c3-select-next tails ipge))
                  (loop (cons next rhead) (remove-next next tails)))))))

;; remove-duplicates with a O(n) algorithm
;; TODO: support start and end keyword arguments? support vectors as well as lists? Meh.
(def (remove-duplicates l test: (test equal?) key: (key identity) from-end?: (from-end? #f))
  (def h (hash-table<-test test))
  (def (run c l)
    (for-each (lambda (x) (def k (key x)) (unless (hash-key? h k) (hash-put! h k #t) (c x))) l))
  (if from-end?
    (with-list-builder (c) (run c l))
    (let (r '()) (run (cut push! <> r) (reverse l)) r)))

(def (pair-tree-for-each! x f)
  (let loop ((x x))
    (match x
      ([a . b] (loop a) (loop b))
      ([] (void))
      (_ (f x)))))

(def (flatten-pair-tree x)
  (with-list-builder (c) (pair-tree-for-each! x c)))

(defrules pushnew! ()
  ((pushnew! element list) (pushnew! element list equal?))
  ((pushnew! element list test) (let (x element) (unless (member x list test) (push! x list)))))

(def (alist<-fun-list f l)
  (map (lambda (x) (cons x (f x))) l))

(def (alist<-hash-list h l)
  (alist<-fun-list (cut hash-get h <>) l))

;; Similar to with-list-builder, but proactively removes duplicates,
;; as per the specified equality predicate or hash-table (that specifies the predicate),
;; wherein the equality predicate is one of equal? eqv? eq?, where () signifies equal?
(defrules with-deduplicated-list-builder (equal? eqv? eq?)
  ((recur equal (poke) body1 body+ ...)
   (recur equal (poke _unused) body1 body+ ...))
  ((_ equal (poke peek) body1 body+ ...)
   (let (h (specify-hash-table equal?))
     (with-list-builder (primpoke peek)
       (defrules poke ()
         ((_ val) (unless (hash-key? h val) (hash-put! h val #t) (primpoke val)))
         (id (identifier? #'id) (lambda (val) (poke val))))
       body1 body+ ...))))

(defrule (call-with-deduplicated-list-builder fun (table (make-hash-table)))
  (with-deduplicated-list-builder table (poke peek) (fun poke peek)))

;;; Create a list that contains the elements from the given lists,
;;; one per list until each list is exhausted.
;; : (List X) <- (List X) ...
(def (merge-lists . ls)
  (with-list-builder (c)
    (let loop ((ls ls))
      (def nls (remove-nulls ls))
      (match nls
        ([] (void))
        ([l] (for-each c l))
        (else (for-each (compose c car) nls)
              (loop (map cdr nls)))))))
