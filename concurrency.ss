;; -*- Gerbil -*-
;;;; Utilities for concurrency

(export #t)

(import
  ;; NB: random-real, thread-group->thread-list, thread-group->thread-group-list, while, try,
  ;; catch, finally, defrule, dump-stack-trace!, with-exception-stack-trace are in the v0.19 prelude.
  ;; NB: v0.19 :std/actor is message-envelope based: -> takes a Peer (e.g. (LocalActor thread))
  ;; and a protocol string; messages are structs (!OK, !Error, !Shutdown, !Ping); <- clauses
  ;; must be under a protocol: spec. Using whole-module import since its macros expand to
  ;; bindings that only-in would hide (see README).
  :std/actor
  (only-in :std/error deferror-class check-argument)
  (only-in :std/sync/completion make-completion completion-post! completion-wait!) ;; was :std/misc/completion
  (only-in :std/list/list-builder with-list-builder) ;; was :std/misc/list
  (only-in ./repr repr) ;; was :std/misc/repr, vendored into clan for v0.19
  (only-in ./base nest)
  (only-in ./error abort! eprintlnf log-error)
  (only-in ./exception thunk-with-logged-exceptions))

;; Protocol for the messages specific to this module.
(def proto:clan/concurrency "/clan/concurrency/v0")

;; Shut down an actor thread using the v0.19 std actor control protocol, without waiting for a reply.
(def (send-shutdown! thread)
  (-> (LocalActor thread) (!Shutdown) proto:/actor/control))

;; Result of a computation that raised: unlike std's (!Error message), which only holds a string,
;; this holds the exception object itself, so it can be re-raised locally.
(defstruct (!Raised !Result) (exception))

;; Extract the value of a result, re-raising the exception (or erroring on the message) on failure.
(def (result-value result)
  (match result
    ((!OK value) value)
    ((!Raised exception) (raise exception))
    ((!Error message) (error message))))

;; Log unexpected actor messages, as called by v0.19's @unexpected.
(def (log-unexpected-message what source: (source #f) message: (message #f) protocol: (protocol #f))
  (eprintlnf "%a from %s: %s (protocol %s)" what source message protocol))

;;; Protocol for process shutdown: periodically check for the (shutdown?) flag,
;; so you can shutdown gracefully after having received a signal,
;; after you lost a race to find an answer, etc.
(def current-shutdown-predicate (make-parameter false))
(def (shutdown?) ((current-shutdown-predicate)))
(def (add-shutdown-predicate pred)
  (let ((previous (current-shutdown-predicate)))
    (current-shutdown-predicate
     (lambda () (and (pred) (previous))))))

;;; Basic protocol for managing process trees.
;;; XXX vyzo: this is best accomplished with thread-groups
;;            see TAGS spawn/group and thread-group-kill!

;; hash-table used to represent a set. TODO: use actual set data structure
(def current-subprocesses
  (make-parameter (make-hash-table)))

(def (spawn/name/logged name function port: (port (current-error-port)))
  (spawn/name name (thunk-with-logged-exceptions function port: port)))

(def (spawn-subprocess name function . args)
  (let ((subprocess
         (spawn/name
          name
          (lambda () (parameterize ((current-subprocesses (make-hash-table)))
                  (try
                   (apply function args)
                   (finally
                    (shutdown-all-subprocesses))))))))
    ;; NB: in the event of asynchronous interrupts, this updating of the current-subprocesses
    ;; should be atomically done after the process is spawned!
    (hash-put! (current-subprocesses) subprocess #t)
    subprocess))

(def (unregister-subprocess subprocess)
  (let ((subprocesses (current-subprocesses)))
    (check-argument (hash-key? subprocesses subprocess)
                    "registered subprocess" [subprocess subprocesses])
    (hash-remove! subprocesses subprocess)
    (void)))

(def (shutdown-subprocess subprocess)
  (unregister-subprocess subprocess)
  (send-shutdown! subprocess))

(def (shutdown-all-subprocesses)
  (for-each shutdown-subprocess (hash-keys (current-subprocesses))))

;;; Function to indefinitely repeat a function call.
(def (indefinitely fun . args)
  (lambda more-args
    (while #t
      (try
       (apply fun (append args more-args))
       (catch (e)
         (log-error "unhandled exception" e))))))


;;;; Sequentialize access to a (stateful) function
;; Same principle as Java's "synchronized", C#'s "lock".
;; We use an actor because it's simple in Gerbil.
;; We could have gone lower level and used a lock. Maybe to do later?
(defstruct !Apply (arguments))

;; Evaluate body into a result: (!OK value) or (!Raised exception)
(defrule (begin/result body ...)
  (with-catch (cut !Raised <>) (lambda () (!OK (begin body ...)))))

(def (applicable-actor fun)
  (let/cc exit
    (let loop ()
      (<- protocol: proto:clan/concurrency
          ((!Apply arguments)
           ;; NB: -->? only evaluates its argument if a reply is expected, so compute first.
           (let (result (begin/result (apply fun arguments)))
             (-->? result)))
          protocol: proto:/actor/control
          ,(@ping)
          ,(@shutdown (exit (void)))
          ,(@unexpected log-unexpected-message))
      (loop))))

;; NB: like in v0.18, this sends the request without waiting for a reply, so the wrapper
;; returns (void) rather than the result of fun, unlike sequentialize/mutex.
;; (In v0.18, fun was actually never called, since -->? didn't evaluate its argument.)
;; TODO: use ->> and result-value to return the result? but ->> has a reply timeout
;; (default 5s) that would make long calls fail.
;; TODO: does this leak resources when this wrapper is garbage collected but maybe not the actor?
(def (sequentialize/actor name fun)
  (let ((actor (LocalActor (spawn/name/logged name (lambda () (applicable-actor fun))))))
    (lambda arguments (-> actor (!Apply arguments) proto:clan/concurrency))))

;; vyzo: this is a version of sequentialize that uses a plain mutex
;; + much more efficient
;; + easier to debug deadlocks
;; - downside is that the application context (thread and dynamic environment)
;;   is the caller's context.
(def (sequentialize/mutex name fun)
  (let (mx (make-mutex name))
    (lambda args
      (with-lock mx (cut apply fun args)))))

;; Choose which you use by default in your code
(def sequentialize (values sequentialize/mutex))

;;;; Race

;; Error raised when a shutdown message was received and no handler was found.
(deferror-class ShutdownError ())

;;;; Race between multiple forms, whereby the first to finish wins.
;; Forms may call a function to tell whether to shutdown yet (because someone else
;; finished faster); they may describe an actor that may also receive shutdown messages.

(defrules with-race ()
  ((_ (shutdown?) (name form) ...) (race/list [[name (lambda (shutdown?) form)] ...])))

;; Return an A given a list of tasks that produce A, where each task is a tuple
;; of a name (any printable object) and a function that returns an A given a predicate
;; that returns true if some other task finished first and the current task should abort.
;; A <- (List (Tuple Any (A <- (Bool <-))))
(def (race/list task-list)
  (apply values
    (result-value
     (thread-join!
      (spawn
       (lambda ()
         (def referee (LocalActor (current-thread)))
         (def done? #f)
         (def (shutdown?) done?)
         (def process<-fun
           (nest (match <>) ([name fun])
                 (spawn/name name) (lambda ())
                 ((cut -> referee <> proto:clan/concurrency)) (begin/result) (values->list)
                 (fun shutdown?)))
         (def subprocesses (map process<-fun task-list))
         (def (shutdown!)
           (set! done? #t)
           (for-each send-shutdown! subprocesses))
         ;; NB: the first task to finish sends its result (!OK [values ...]) or (!Raised exn)
         ;; to the referee. (The v0.18 code waited for a !apply message that was never sent.)
         (if (null? subprocesses)
           (!OK [(void)])
           (<- protocol: proto:clan/concurrency
               ((? !Result? result)
                (shutdown!)
                result)
               protocol: proto:/actor/control
               ((!Shutdown)
                (shutdown!)
                (!Raised (ShutdownError "shutdown" irritants: [])))))))))))

;; Parallel version of map
(def (parallel-map f . ls)
  (map thread-join! (apply map (lambda es (apply spawn f es)) ls)))

;; Parallel version of hash-value-map
(def (parallel-hash-value-map h f)
  (list->hash-table
   (parallel-map
    (match <> ([k . v] (cons k (f v))))
    (hash->list h))))

;; Find a thread by name.
(def (primordial-thread-group)
  (thread-thread-group ##primordial-thread))

(def (all-threads (group (primordial-thread-group)))
  (with-list-builder (c)
    (let loop ((g group))
      (for-each c (thread-group->thread-list g))
      (for-each loop (thread-group->thread-group-list g)))))

(def (thread-named name)
  (find (lambda (t) (equal? (thread-name t) name)) (all-threads)))

(def (all-threads-named name)
  (filter (lambda (t) (equal? (thread-name t) name)) (all-threads)))

;; Dump stack traces when things go wrong
(def (call-with-stack-trace-dumping thunk)
  (with-exception-stack-trace thunk))

(defrules with-stack-trace-dumping ()
  ((_ body ...) (call-with-stack-trace-dumping (lambda () body ...))))

;; Run without interaction
(def (call-without-interaction thunk)
  (unhandled-actor-exception-hook-set! dump-stack-trace!)
  (try
   (call-with-stack-trace-dumping thunk)
   (catch (exn) (abort! 42 "Caught exception %a" (repr exn)))))

(defrules without-interaction ()
  ((_ body ...) (call-without-interaction (lambda () body ...))))

;; Join a list of threads. TODO: do it without blocking sequentially on each thread?
(def (join-threads! threads)
  (for-each thread-join! threads))

;; Retry a thunk until it either succeeds or fails,
;; with an exponential back off that is capped to constant back off.
;; max-retries: real number, number of retries, (+inf.0 for unlimited),
;;   ceiling is the maximum number of times to retry the action.
;; max-window: real number, in seconds, (+inf.0 for unlimited),
;;  maximum window within which to retry the action
;; retry-window: real number, in seconds,
;;  initial retry window, to be doubled at each retry, up to the max-window.
;; description: an object to print with repr, or #f
;;  a description to include in a log message. Nothing will be logged if it's #f.
(def (retry retry-window: retry-window
            max-window: max-window
            max-retries: max-retries
            description: (description #f)
            logging: (logging #f)
            thunk)
  (retry/function retry-window: retry-window
                  max-window: max-window
                  max-retries: max-retries
                  description: description
                  logging: logging
                  (lambda (failure) (with-catch failure thunk))
                  raise))

;; Retry a function until it either succeeds or calls its failure argument,
;; with an exponential back off that is capped to constant back off.
;; max-retries: real number, number of retries, (+inf.0 for unlimited),
;;   ceiling is the maximum number of times to retry the action.
;; max-window: real number, in seconds, (+inf.0 for unlimited),
;;  maximum window within which to retry the action
;; retry-window: real number, in seconds,
;;  initial retry window, to be doubled at each retry, up to the max-window.
;; description: an object to print with repr, or #f
;;  a description to include in a log message. Nothing will be logged if it's #f.
(def (retry/function retry-window: retry-window
                     max-window: max-window
                     max-retries: max-retries
                     description: (description #f)
                     logging: (logging #f)
                     function
                     failure)
  (function
   (if (< 0 max-retries)
     (lambda args
       (let* ((retry-window (min retry-window max-window))
              (sleep-duration (* (random-real) retry-window)))
         (when logging
           (logging "Sleeping %f seconds before to retry %s" sleep-duration description))
         (thread-sleep! sleep-duration)
         (retry/function retry-window: (* 2 retry-window)
                         max-window: max-window
                         max-retries: (1- max-retries)
                         description: description
                         logging: logging
                         function
                         failure)))
     failure)))

(def (simple-client send! make-message)
  (lambda (request)
    (def c (make-completion))
    (send! (make-message request (cut completion-post! c <>)))
    (cut completion-wait! c)))

(def (simple-server receive! process!)
  (while #t
    (match (receive!)
      ([input . continuation]
       (continuation (process! input))))))

(def (make-simple-client-server make-processor (name (##procedure-name make-processor)))
  (def (server-loop)
    (simple-server thread-receive (make-processor)))
  (def server (spawn/name/logged name server-loop))
  (simple-client (cut thread-send server <>) cons))

(def (completion-done val)
  (def c (make-completion))
  (completion-post! c val)
  c)

;; internal all-thread-parameters : [Parameterof [Listof Parameter]]
(def all-thread-parameters (make-parameter []))
;; call-with-re-parameterize : [Listof Parameter] [-> Any] -> Any
(def (call-with-re-parameterize ps f)
  (match ps
    ([] (f))
    ([p . rst] (parameterize ((p (p))) (call-with-re-parameterize rst f)))))

;; make-thread-parameter : A -> [Parameterof A]
;; Creates a parameter that is local to threads created by spawn/name/params
(def (make-thread-parameter v)
  (def p (make-parameter v))
  (all-thread-parameters (cons p (all-thread-parameters)))
  p)
;; spawn/name/params : Symbol [-> Any] port: OutputPort -> Thread
;; includes logged
;; Spawns a thread that makes sure thread-parameters are local to it
(def (spawn/name/params name function port: (port (current-error-port)))
  (spawn/name/logged
   name
   (lambda ()
     (call-with-re-parameterize (all-thread-parameters) function))
   port: port))
