;; -*- Gerbil -*-
;;;; Call limiter functionality
;; Respect limits of external APIs so we do not get banned.

(export
  define-call-limiter
  registered-limiters
  run-limiter-server
  serve-limiters
  sorted-limiters
  spawn-limiters
  unlimited-limiter
  use-limiter-server
  +limiter-server-address+
  )

;;#; ;; for debugging...
(export
  make-limiter
  call-limiter-loop)

(import
  ;; NB: v0.19 :std/actor is message-envelope based, see concurrency.ss.
  :std/actor
  (only-in :std/cli/getopt optional-argument)
  :std/cli/multicall
  :std/format
  (only-in :std/list/list push!) ;; was :std/misc/list
  (only-in :std/number/misc integer-part increment! decrement! make-counter) ;; was :std/misc/number
  (only-in :std/struct/pqueue make-PQueue pqueue-empty? pqueue-peek pqueue-pop! pqueue-push!) ;; was :std/misc/pqueue
  (only-in ./sort sort) ;; was :std/sort, vendored into clan for v0.19
  ./base
  (only-in ./concurrency log-unexpected-message)
  ./error
  (only-in ./exception string<-exception)
  ./timestamp)
;; NB: :std/srfi/1, :std/srfi/19, :std/sugar imports were unneeded (or are in the v0.19 prelude).
;; NB: dropped the unused (deflogger clan) and its :std/logger import (gone in v0.19).

;;; Some infrastructure for call limiters:

(def proto:clan/call-limiter "/clan/call-limiter/v0")
(defstruct !GetTicket (param)) ;; ticket <- param
(defstruct !ReturnTicket (ticket)) ;; <- ticket

;; v0.19 actors are addressed by Peer; accept a plain thread too.
(def (limiter-peer server)
  (if (thread? server) (LocalActor server) server))

;; Given an call-limiter actor, a limiter-dependent parameter and a thunk,
;; execute the thunk while holding a ticket reserved from the call-limiter with given parameter.
(def (call-limiter server param fun . args)
  (let ((ticket (with-result (->> (limiter-peer server) (!GetTicket param) proto:clan/call-limiter)
                             (lambda (what) (error "call-limiter error" what server param)))))
    (match ticket
      (['sleep nanoseconds]
       ;; Sleep and retry after some time
       (sleep nanoseconds)
       (apply call-limiter server param fun args))
      (['ticket _ _ _]
       (try
        (apply fun args)
        (finally (-> (limiter-peer server) (!ReturnTicket ticket) proto:clan/call-limiter))))
      (_ (error "call-limiter mismatch" ticket server param fun args)))))

;; Given a limiter function, a name and some arguments,
;; run an actor message-processing loop for the call-limiter
;; with given name and rest of arguments,
;; that registers itself to the current rpc server.
(def (call-limiter-loop name . options)
  (defvalues (update-timestamp get-ticket return-ticket)
    (apply make-limiter name: name now: (current-tai-timestamp) options))
  ;; v0.19-TODO: (register-actor! name) registered the actor with the v0.18 actor server so that
  ;; remote processes could reach it. v0.19 has an ActorHost interface (host.register! name) but no
  ;; concrete host implementation yet.
  (let/cc exit
    (while #t
      (<- protocol: proto:clan/call-limiter
          ((!GetTicket param)
           (try
            (let ((now (current-tai-timestamp)))
              (update-timestamp now)
              (--> (!OK (get-ticket now param))))
            (catch (e)
              (log-error "request error" e)
              ;; NB: v0.19's !Error requires a string message.
              (--> (!Error (let (m (error-message e)) (if (string? m) m (string<-exception e))))))))
          ((!ReturnTicket ticket)
           (let ((now (current-tai-timestamp)))
             (update-timestamp now)
             (return-ticket now ticket)))
          protocol: proto:/actor/control
          ,(@ping)
          ,(@shutdown (exit (void)))
          ,(@unexpected log-unexpected-message)))))

;; v0.19-TODO: connect-to-server! from the v0.18 actor server is gone; v0.19 has no concrete
;; ActorHost yet to look up a remote actor by name (host.lookup).
(def (connect-to-limiter-server name)
  (error "call-limiter: limiter server not supported yet in v0.19" name))

(def +limiter-server-address+ (values "/tmp/limiter-server.sock"))

;; Abstracting over whether we use a limiter server or not (yes we do in production)
(def use-limiter-server (make-parameter #f))
(def registered-limiters (values '()))

;; Given a name, a limiter function and some arguments to that function,
;; lazily spawn an actor for that function with given name,
;; define a function of given name that consults either a local actor or a remote server.
(defrules define-call-limiter ()
  ((_ name options ...)
   (begin
     ;;(let ((n name) (opts [options ...]))
     ;;  (DBG "dcl" n opts))
     (defonce (limiter-actor)
       (spawn/name 'name call-limiter-loop 'name options ...))
     (push! ['name limiter-actor] registered-limiters)
     (def (limiter-end-point)
       (if (use-limiter-server)
         (connect-to-limiter-server 'name)
         (limiter-actor)))
     (def (name param fun . args) (apply call-limiter (limiter-end-point) param fun args)))))

(define-call-limiter unlimited-limiter
  max-tokens: 100
  period: one-nanosecond
  timeout: (* 1000 one-second)
  tokens-per-period: 100)

;; Return the list of limiters in sorted order.
;; (List (Tuple Symbol (Thread <-))) <-
(def (sorted-limiters)
  (sort registered-limiters (λ (x y) (apply string<? (map (compose symbol->string car) [x y])))))

;; Spawn the limiters in as many threads, return them in a list.
;; (List Thread) <- (List (Tuple Symbol (Thread <-)))
(def (spawn-limiters (limiters (sorted-limiters)))
  (map (λ-match ([name actor] (actor))) limiters))

(def (serve-limiters)
  (let ((sorted-limiters (sorted-limiters))
        (now (current-tai-timestamp)))
    (printf "%a (%a) Serving the following limiters: %a\n"
            now (string<-tai-timestamp now)
            (string-join (map (compose symbol->string car) sorted-limiters) " "))
    (for-each thread-join! (spawn-limiters sorted-limiters))))

;; Limiter server that ensures processes at current IP address don't overuse call limits
(define-entry-point (run-limiter-server (address #f))
  (help: "Run the limiter server that enforces exchange access limits"
   getopt: [(optional-argument 'address help: "socket address on which to listen")])
  ;; v0.19-TODO: the v0.18 actor server (start-actor-server!, current-actor-server) is gone;
  ;; v0.19 has no concrete ActorHost yet to serve the limiters to other processes.
  ;; (current-actor-server (start-actor-server!
  ;;                        addresses:
  ;;                        [(or address [unix: "localhost" +limiter-server-address+])]))
  ;; (serve-limiters)
  (error "run-limiter-server: limiter server not supported yet in v0.19" address))

;; Given a number of tokens that regenerate only every given period,
;; make sure that every call waits enough before it is issued,
;; given how many tokens it costs.
;; See Kraken documentation
;; NB: This function supposes sequential execution.
;; You may use sequentialize to ensure that that's the case.
(def (make-limiter
      name: name
      now: (now (current-tai-timestamp))
      max-tokens: max-tokens
      tokens-per-period: tokens-per-period
      period: period-in-nanoseconds
      timeout: (timeout-in-nanoseconds (* 5 one-second))) ;; a ticket will expire after this timeout
  (def available-tokens max-tokens) ;; known to be available for use
  (def ticket-counter (make-counter 0)) ;; incremented every time a new ticket is issued
  (def outstanding-tickets (make-hash-table)) ;; : (Map [tokens: Integer timestamp: Integer] <- number: Integer)
  (def ticket-timeouts (make-PQueue car < max-tokens)) ;; : (PQueue [timestamp: Integer number: Integer tokens: Integer])
  (def token-respawns (make-PQueue car < max-tokens)) ;; : (PQueue [timestamp: Integer tokens: Integer])

  (def (update-timestamp now)
    (let loop () ;; First, handle tickets that timeout
      (unless (pqueue-empty? ticket-timeouts)
        (match (pqueue-peek ticket-timeouts)
          ([timestamp number tokens]
           (when (<= timestamp now)
             (pqueue-pop! ticket-timeouts)
             (let ((ticket [tokens timestamp])
                   (found (hash-get outstanding-tickets number)))
               (when found
                 (unless (equal? ticket found)
                   (error "ticket mismatch" name number ticket found))
                 (eprintlnf "%a ticket expired: %s" name ticket)
                 (return-ticket timestamp ['ticket number tokens timestamp])))
             (loop)))
          (bogus (error "ticket-timeouts mismatch" name bogus)))))
    (let loop () ;; Next, handle tokens that respawn
      (unless (pqueue-empty? token-respawns)
        (match (pqueue-peek token-respawns)
          ([timestamp tokens]
           (when (<= timestamp now)
             (pqueue-pop! token-respawns)
             (let* ((periods-lapsed
                     (+ 1 (integer-part (/ (- now timestamp) period-in-nanoseconds))))
                    (tokens-returned (min tokens (* periods-lapsed tokens-per-period))))
               (increment! available-tokens tokens-returned)
               (decrement! tokens tokens-returned)
               (unless (zero? tokens)
                 (pqueue-push! token-respawns
                               [(+ timestamp (* periods-lapsed period-in-nanoseconds)) tokens])))
             (loop)))
          (bogus (error "token-respawns mismatch" name bogus))))))

  (def (get-ticket now cost)
    (cond
     ((<= cost available-tokens)
      (decrement! available-tokens cost)
      (let ((number (ticket-counter))
            (timeout (+ now timeout-in-nanoseconds)))
        (pqueue-push! ticket-timeouts [timeout number cost])
        (hash-put! outstanding-tickets number [cost timeout])
        ['ticket number cost timeout]))
     ((>= cost max-tokens)
      (error "request too costly"))
     (else
      (let ((next-respawn (car (pqueue-peek token-respawns))))
        ['sleep (- next-respawn now)]))))

  (def (return-ticket now ticket)
    (match ticket
      (['ticket number tokens timestamp]
       (let ((found (hash-get outstanding-tickets number)))
         (cond
          ((not found)
           (if (<= timestamp now)
             (eprintlnf "%a ticket returned after it expired: %s" name ticket)
             (error "~a ticket returned but not found (double return?): ~s" name ticket)))
          ((not (equal? [tokens timestamp] found))
           (error "~a ticket returned but doesn't match!: ~s vs ~s" name ticket found))
          (else
           (hash-remove! outstanding-tickets number)
           (pqueue-push! token-respawns [(+ now period-in-nanoseconds) tokens])))))
      (_ (error "return-ticket" name ticket))))

  (values update-timestamp get-ticket return-ticket))
