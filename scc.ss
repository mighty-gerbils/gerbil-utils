;; Strongly-Connected Components
;; Using Dijkstra's path-based strong component algorithm

(export #t)
(import
  :std/misc/list
  :std/misc/number)

;; https://en.wikipedia.org/wiki/Path-based_strong_component_algorithm
;; (List A) <- 
(def (strongly-connected-components starts arcs)
  #|
  (let* ((preorder (hash))
         (visited (hash))
         (queue starts)
         (S '())
         (P '())
         (C 0))
    (def (consider-vertex vertex)
      (unless (hash-key? visited vertex)
        xxx))
    (for-each consider-vertex starts)
    S))

    (let loop ()
      (match queue
        ([v . qr]
         (unless (hash-get preorder v)
           (hash-put! preorder v (post-increment! C))
           (push! v S) (push! v P)
           ((cut for-each <> (arcs v))
            (lambda (w)
              (cond ((hash-get preorder w) =>
                     (lambda (p) xxx))
                    (else (push! c queue))
|#
  (void))
