;; -*- Gerbil -*-
;;;; Watching and restarting OS-spawned subprocesses
;;
;; TODO:
;; V1:
;; Store the PID in a watch file
;; Don't worry too much about atomicity, there will be a human operator watching
;;
;; V2:
;; Have a poor man's ORB store the communication end-points and PIDs in a SQLite DB.
;; Use two-phase commit so the new process only actually starts after its PID is registered.
;; When gracefully killing an old process, minimize the time during which neither is active.
;;
;; V3:
;; Go get Erlang documentation, do the same things that they do.
;; Make sure that spawning and registering actors in the "process tree" is atomic.
;; Have an ORB for services to find each other? Use the actual Erlang protocol? dbus or similar?
;;
;; V4:
;; Have a migration protocol so the old process can migrate state (snapshot + increments)
;; to the new one before the new one becomes master and it dies, ensuring no connection is lost.
;;

(export #t)

(import
  :std/format ;; whole module: format is used, and printf-family macros need it
  (only-in :std/error ignore-errors)
  (only-in :std/list/list-builder with-list-builder)
  (only-in :std/misc/ports read-file-lines)
  (only-in :std/os/signal kill SIGTERM SIGKILL)
  (only-in :std/string/misc string-every)
  (only-in :std/text/parser/ll1 ll1 ll1-begin ll1-skip-space* ll1-uint ll1-separated ll1-eof)
  (only-in :std/text/pregexp pregexp-match)
  (only-in ./base λ nest undefined defonce)
  (only-in ./timestamp one-second sleep)
  (only-in ./json read-file-json write-file-json)
  (only-in ./logger json-run-logger))

;; Class Daemon-Status-Register
(defclass daemon-status-register ())

;; : <- Daemon-Status-Register Daemon-Status
(defmethod {write daemon-status-register} undefined)

;; : Daemon-Status <- Daemon-Status-Register
(defmethod {read daemon-status-register} undefined)


;; Store the status in a file.
;; Class Trivial-Daemon-Status-Register
(defclass (trivial-daemon-status-register daemon-status-register)
  (path))
(defmethod {write trivial-daemon-status-register}
  (λ (self status) (write-file-json (@ self path) status)))
(defmethod {read trivial-daemon-status-register}
  (λ (self) (read-file-json (@ self path))))


;; Schema for status:
;; "previous" => previous process PID
;; "current" => current process PID

(defonce (daemon-watch-logger) (json-run-logger "daemon-watch"))

;; Kill a daemon of given pid.
;; But first check that the PID is still assigned to a relevant daemon process,
;; by calling the daemon-pid? predicate, so we don't kill a random process with same PID.
;; First kill with -1 (SIGHUP). Then Give the process a 5 second grace delay before killing with kill -9.
(def (kill-daemon name pid (daemon-pid? true))
  (def (kill-it signal message)
    ((daemon-watch-logger) [message pid (command-line<-pid pid)])
    ;; The process may have died since daemon-pid? was checked (ESRCH), so don't let
    ;; a failed kill crash the watcher; log it instead.
    (try (kill pid signal)
      (catch (e) ((daemon-watch-logger) ["kill failed" pid signal (error-message e)]))))

  (cond
   ((not pid)
    (void))
   ((not (daemon-pid? pid))
    ((daemon-watch-logger)
     ["Not killing" name pid (command-line<-pid pid)]))
   (else
    (kill-it SIGTERM "Daemon please die (SIGTERM)")
    (spawn/name
     ['coup-de-grace pid]
     (λ ()
       (sleep (* 5 one-second))
       (when (daemon-pid? pid)
         (kill-it SIGKILL "Die vile daemon scum (SIGKILL)"))))))
  (void))

(def (process-running? process)
  ;; With a 0 timeout, process-status returns #f (the timeout value) while the process
  ;; is still running, instead of blocking until it exits (as it does without a timeout).
  ;; As before, an error is treated as "still running".
  ;; TODO: is treating an error as "still running" the right choice?
  (not (ignore-errors => #f (process-status process 0 #f))))

(def (daemon-watcher
      name: name
      launch-daemon: launch-daemon
      daemon-status-register: daemon-status-register
      grace-period: grace-period ;; time after startup that the process isn't watched
      watch-period: watch-period ;; time after which to test again
      daemon-pid?: daemon-pid? ;; does the PID still refer to the daemon?
      daemon-healthy?: healthy?) ;; is the daemon process healthy?

  ;; TODO: have some locking mechanism
  (def current-status (or (ignore-errors => #f {read daemon-status-register}) (hash)))
  (kill-daemon name (hash-get current-status "previous") daemon-pid?)
  (kill-daemon name (hash-get current-status "current") daemon-pid?)
  ;; TODO: have a handshake so we only kill the present when the new one is ready
  ;; TODO: make the current one the previous one after you launch the new one
  ;; but before you complete the handshake.
  ;; TODO: make it an asynchronous actor that can immediately sense process death, etc.
  (while #t
    (let* ((process (launch-daemon))
           (pid (process-pid process)))
      (try
       {write daemon-status-register (hash ("current" pid))}
       ((daemon-watch-logger) ["I summon thee daemon" name pid (command-line<-pid pid)])
       (sleep grace-period)
       (while (and (process-running? process) (healthy? process))
         (sleep watch-period))
       (kill-daemon name pid daemon-pid?)
       (finally
        (close-port process))))))

(def (read-null-delimited-string-list port)
  (nest
   (and port)
   (with-list-builder (c))
   (let loop ())
   (let ((arg (read-line port (integer->char 0)))))
   (unless (eof-object? arg)
     (c arg)
     (loop))))

(def (read-integer-list port)
  ;; The terminator skips trailing whitespace (e.g. the final newline in /proc/*/statm),
  ;; which would otherwise be taken as a separator before a missing integer.
  ;; If it fails at a non-EOF char, ll1-or retries the next alternative from there,
  ;; where the empty separator match then lets the next integer parse.
  (and port (ll1 (ll1-separated ll1-uint ll1-skip-space* (ll1-begin ll1-skip-space* ll1-eof)) port)))

;; TODO: make it portable beyond Linux. At least make it error out outside Linux.
;; TODO: is ignore-errors working? Should we use it?
(def (command-line<-pid pid)
  (ignore-errors => #f
   (call-with-input-file [path: (format "/proc/%d/cmdline" pid)]
     (λ (port)
       (and port (read-null-delimited-string-list port))))))

;; TODO: find a home for this function
(def (string-all-digits? s)
  (string-every char-numeric? s))

;; Linux specific!
(def (all-pids)
  (map string->number (filter string-all-digits? (directory-files "/proc"))))

;; Linux specific!
(def (pid-statm pid)
  (ignore-errors => #f
   (call-with-input-file [path: (format "/proc/%d/statm" pid)] read-integer-list)))

;; Linux specific!
(def (pid-fds pid)
  (ignore-errors => #f
   (map string->number (filter string-all-digits? (directory-files (format "/proc/%d/fd" pid))))))

;; Linux specific!
(def (meminfo)
  (map (λ (line) (match (pregexp-match "^([A-Za-z0-9_()]+): +([0-9]+)(:? kB)?$" line)
                   ([_ name num unit] [name (string->number num)])))
       (read-file-lines "/proc/meminfo")))
