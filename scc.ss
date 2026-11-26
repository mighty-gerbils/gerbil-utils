(export strongly-connected-components)

;; Partition the vertices reachable from starts. arcs returns a list of successors.
;; Components are returned sinks first: for an edge between components, the
;; target precedes the source. Order within a component is unspecified.
(def (strongly-connected-components starts arcs)
  (def state (make-hash-table)) ; absent, active preorder number, or 'done
  (def next 0)
  (def active '()) ; discovered vertices awaiting assignment
  (def roots '())  ; preorder numbers of candidate component roots, newest first
  (def components '())

  ;; Dijkstra's path-based algorithm. An edge to an active vertex merges
  ;; all candidate components opened since that vertex was discovered.
  (def (visit v)
    (let ((index next) (base active))
      (set! next (+ next 1))
      (hash-put! state v index)
      (set! active (cons v active))
      (set! roots (cons index roots))
      (for-each
       (lambda (w)
         (let (seen (hash-ref state w #f))
           (cond
            ((not seen) (visit w))
            ((number? seen)
             (let merge ()
               (when (> (car roots) seen)
                 (set! roots (cdr roots))
                 (merge)))))))
       (arcs v))
      (when (= index (car roots))
        (set! roots (cdr roots))
        (let pop ((members '()))
          (if (eq? active base)
            (set! components (cons members components))
            (let (w (car active))
              (set! active (cdr active))
              (hash-put! state w 'done)
              (pop (cons w members))))))))

  (for-each (lambda (v) (unless (hash-key? state v) (visit v))) starts)
  (reverse components))
