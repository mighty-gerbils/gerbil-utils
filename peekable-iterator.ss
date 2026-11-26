;; -*- Gerbil -*-
;; Variant of std/iter where you can peek at the current value in the iterator.
;;
;; A peekable-iterator wraps a v0.19 :std/iter Iterator and caches one element ahead.
;; It itself implements the Iterator interface, so it can be used directly in `for` loops
;; (iteration resumes from the peeked element, if any).
;; As per v0.19 :std/iter, the end of iteration is marked by #!eof.
;;
;; TODO: v0.19 :std/iter has no finalization protocol (the old iter-fini! is gone):
;; fini! only marks the peekable-iterator as ended and drops its reference to the
;; underlying iterator; resources held by that iterator are not released early.
;; TODO: :peekable-iter used to be an extensible generic (via :std/generic);
;; it is now a plain function that accepts whatever :std/iter's `iter` accepts
;; (Iterator, Iterable, lists, vectors, hash tables, procedures as coroutines),
;; plus strings and input ports, which v0.19 `iter` no longer handles.
;; To make a new type peekable, implement Iterable or Iterator for it.

(export
  keep-raising
  peekable-iterator peekable-iterator? make-peekable-iterator :peekable-iter
  peekable-iterator-end? peekable-iterator-peek peekable-iterator-next! peekable-iterator-fini!
  end? peek next! fini!)

(import
  :std/error
  :std/interface
  :std/iter
  ./base)

;; Keep raising
(def (keep-raising e) (λ _ (while #t (raise e))))

;; status can be #f (no current value cached), 'value (value cached),
;; 'exception (exception cached), 'end (reached the end already)
(defstruct peekable-iterator ((iterator :- Iterator) current (status :- :symbol))
  constructor: :init! final: #t)

(def empty-iterator (in-list []))

(defmethod {:init! peekable-iterator}
  (lambda (self iterator (current #f) (status #f))
    (set! self.iterator (iter iterator))
    (set! self.current current)
    (set! self.status status)))

;; Iterator over the characters of a string
(defstruct string-iterator ((string :- :string) (cursor :- :fixnum))
  final: #t)

(implement Iterator string-iterator
  (next!
   (lambda (self)
     (let (cursor self.cursor)
       (if (fx< cursor (string-length self.string))
         (begin (set! self.cursor (fx+ cursor 1))
                (string-ref self.string cursor))
         #!eof)))))

;; Iterator over the objects `read` from an input port
(defstruct input-port-iterator ((port :- :port))
  final: #t)

(implement Iterator input-port-iterator
  (next!
   (lambda (self) (read self.port)))) ;; read returns #!eof at the end

(def (:peekable-iter obj) => peekable-iterator
  (cond
   ((peekable-iterator? obj) obj)
   ((string? obj) (make-peekable-iterator (Iterator (string-iterator obj 0))))
   ((input-port? obj) (make-peekable-iterator (Iterator (input-port-iterator obj))))
   (else (make-peekable-iterator (iter obj)))))

(def (peekable-iterator-fill-cache (pi : peekable-iterator)) => :void
  (try
   (let (next (Iterator-next! pi.iterator))
     (set! pi.current next)
     (if (eof-object? next)
       (begin
         (set! pi.status 'end)
         (set! pi.iterator empty-iterator))
       (set! pi.status 'value)))
   (catch (e)
     (set! pi.current e)
     (set! pi.status 'exception)
     (set! pi.iterator empty-iterator)))
  (void))

(def (peekable-iterator-ensure-cache-filled (pi : peekable-iterator)) => :void
  (unless pi.status
    (peekable-iterator-fill-cache pi)))

(def (read-cache status current default)
  (case status
    ((end) default)
    ((value) current)
    ((exception) (raise current))))

(def (peekable-iterator-end? (pi : peekable-iterator)) => :boolean
  (peekable-iterator-ensure-cache-filled pi)
  (eq? pi.status 'end))

(def (peekable-iterator-peek (pi : peekable-iterator) (default #!eof))
  (peekable-iterator-ensure-cache-filled pi)
  (read-cache pi.status pi.current default))

(def (peekable-iterator-next! (pi : peekable-iterator) (default #!eof))
  (peekable-iterator-ensure-cache-filled pi)
  (let ((status pi.status)
        (current pi.current))
    (when (eq? status 'value) ;; 'end and 'exception stick, 'value doesn't
      (set! pi.status #f))
    (read-cache status current default)))

(def (peekable-iterator-fini! (pi : peekable-iterator)) => :void
  (case pi.status
    ((#f value)
     (set! pi.status 'end)
     (set! pi.current #!eof)
     (set! pi.iterator empty-iterator))
    ((exception end) (void)))
  (void))

;; A peekable-iterator is itself an Iterator, resuming from the peeked element if any.
(implement Iterator peekable-iterator
  (next! (lambda (self) (peekable-iterator-next! self))))

;; Generic accessors: work on peekable-iterators; next! and fini! also on plain Iterators.
;; peek and end? need a peekable-iterator, since peeking into a plain Iterator
;; would lose the element (wrap it with :peekable-iter first).
(def (peek it (default #!eof))
  (if (peekable-iterator? it)
    (peekable-iterator-peek it default)
    (raise-bad-argument peek "peekable-iterator" it)))

(def (end? it) => :boolean
  (if (peekable-iterator? it)
    (peekable-iterator-end? it)
    (raise-bad-argument end? "peekable-iterator" it)))

(def (next! it (default #!eof))
  (cond
   ((peekable-iterator? it) (peekable-iterator-next! it default))
   ((Iterator? it) (let (v (Iterator-next! it)) (if (eof-object? v) default v)))
   ((try-Iterator it) => (lambda (i) (let (v (Iterator-next! i)) (if (eof-object? v) default v))))
   (else (raise-bad-argument next! "Iterator" it))))

(def (fini! it) => :void
  (cond
   ((peekable-iterator? it) (peekable-iterator-fini! it))
   ;; v0.19 Iterators have no finalizer: nothing to do.
   ((or (Iterator? it) (try-Iterator it)) (void))
   (else (raise-bad-argument fini! "Iterator" it))))
