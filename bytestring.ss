;; Bytes as strings
(export #t)

(import
  (only-in :std/error check-argument)
  :std/iter)

(def (byte? x)
  (and (fixnum? x) (<= 0 x 255)))
(def (b x)
  (cond
   ((byte? x) x)
   ((char? x) (char->integer x))
   ((string? x) (string->bytes x 'ISO-8859-1))
   ((u8vector? x) x)
   (else (error "Not byteable" x))))
(def (c x)
  (cond
   ((byte? x) (integer->char x))
   ((char? x) x)
   ((u8vector? x) (bytes->string x 'ISO-8859-1))
   ((string? x) x)
   (else (error "Not charable" x))))

;;; constants
(def +bcr+ #u8(13))
(def +bcrlf+ #u8(13 10))
(def +blf+ #u8(10))
(def +bline-endings+ (vector +blf+ +bcr+ +bcrlf+))
(def +bstrict-line-endings+ (vector +bcrlf+ +blf+))

(def (u8vector-value-index val bs (start 0) (end (u8vector-length bs)))
  (declare (fixnum) (not safe))
  (check-argument (u8vector? bs) "u8vector" bs)
  (let/cc return
    (for (i (in-range start end))
      (when (= val (u8vector-ref bs i)) (return i)))
    #f))

(def buffer-length 65536)

(def (for-byte-lines port f)
  (def buf (make-u8vector buffer-length))
  ;; Copy slices before refilling buf. Accumulate long lines in reverse order
  ;; and concatenate just once, when their delimiter or EOF arrives.
  (let read-chunk ((pieces []))
    (let (end (read-u8vector buf port))
      (if (zero? end)
        (begin
          (unless (null? pieces)
            (f (apply u8vector-append (reverse pieces))))
          (values))
        (let scan ((start 0) (pieces pieces))
          (cond
           ((= start end) (read-chunk pieces))
           ((u8vector-value-index 10 buf start end)
            => (lambda (ix)
                 (let (tail (subu8vector buf start ix))
                   (f (if (null? pieces) tail
                          (apply u8vector-append (reverse (cons tail pieces))))))
                 (scan (1+ ix) [])))
           (else (read-chunk (cons (subu8vector buf start end) pieces)))))))))

(def (count-lines/u8vector u8vector start end)
  (declare (fixnum) (not safe))
  (for/fold (l 0) (i (in-range start end)) (if (= (u8vector-ref u8vector i) 10) (1+ l) l)))

(def (count-lines/port port)
  (declare (fixnum) (not safe))
  (def buf (make-u8vector buffer-length 0))
  (let loop ((i 0))
    (def c (read-u8vector buf port))
    (if (zero? c) i
        (loop (+ i (count-lines/u8vector buf 0 c))))))

;; Index of the first element of vec equal? to x, or #f
;; (srfi-43 vector-index is gone in v0.19)
(def (vector-member x vec)
  (def l (vector-length vec))
  (let loop ((i 0))
    (cond ((= i l) #f)
          ((equal? x (vector-ref vec i)) i)
          (else (loop (1+ i))))))
