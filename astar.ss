(export #t)
(import
  (only-in :std/assert assert!)
  :std/iter
  (only-in :std/hash/misc hash-ensure-ref)
  (only-in :std/struct/pqueue make-PQueue pqueue-empty? pqueue-peek pqueue-pop! pqueue-push!))

;; A* from start, exhaustively collect all the best paths to all other points.
;; Assume cost is real-valued.
(def (A* starts: starts arcs: arcs bests: (bests (let (h (hash)) (cut hash-ensure-ref h <> <>))))
  (def q (make-PQueue car)) ;; queue of forward nodes
  (for-each (cut pqueue-push! q <>) starts)
  (until (pqueue-empty? q)
     (let (csp (pqueue-pop! q))
       (with ([cost state . path] csp)
         (bests state (lambda ()
                        (for (([co . st] (arcs state)))
                          (pqueue-push! q [(+ cost co) st state . path]))
                        csp)))))
  bests)

;; A* from both start and end, find out the best path
(def (A*2 starts: starts ends: ends +arcs: +arcs -arcs: -arcs) ;; assume cost is real-valued
  (def +q (make-PQueue car)) ;; queue of forward nodes
  (def -q (make-PQueue car)) ;; queue of backward nodes
  (for-each (cut pqueue-push! +q <>) starts)
  (for-each (cut pqueue-push! -q <>) ends)
  (def +t (hash)) ;; table of forward states with best cost
  (def -t (hash)) ;; table of backward nodes with best cost
  (def best [+inf.0 . #f]) ;; cost to beat (once complete paths have been made)
  (def mostcost 0) ;; most cost for an arc
  ;; We could be more precise by instead remembering the least cost
  ;; to a state *preceding* an active path, but that would require more bookkeeping.
  (def (consider! cost path other forward?)
    (let (total (+ cost (car other)))
      (when (< total (car best))
        (let (joined (append-reverse path (cdr other)))
          (set! best [total :: (if forward? joined (reverse joined))])))))
  ;; An exhausted frontier can reach a seed that the other queue has yet to pop.
  (def (finish seeds table forward?)
    (for (([cost state . path] seeds))
      (let (other (hash-get table state))
        (when other (consider! cost path other forward?))))
    best)
  (def (search queue table -table arcs forward?)
    (with ([cost state . path] (pqueue-pop! queue))
      (cond
       ((hash-get table state) ;; previous path to that state
        => (lambda (prev) (assert! (<= (car prev) cost)))) ;; best-path first, so previous must be optimal
       ((hash-get -table state) ;; found a connection!
        => (lambda (other) (consider! cost path other forward?)))
       (else
        (hash-put! table state [cost state . path])
        (for (([co . st] (arcs state)))
          (when (> co mostcost) (set! mostcost co))
          (pqueue-push! queue [(+ cost co) st state . path]))))))
  (let loop ()
    (cond
     ((pqueue-empty? +q) (finish ends +t #f))
     ((pqueue-empty? -q) (finish starts -t #t))
     (else
      (let ((+best (car (pqueue-peek +q)))
            (-best (car (pqueue-peek -q))))
        (if (<= (car best) (- (+ +best -best) mostcost))
          best
          (begin
            (if (<= +best -best)
              (search +q +t -t +arcs #t)
              (search -q -t +t -arcs #f))
            (loop))))))))
