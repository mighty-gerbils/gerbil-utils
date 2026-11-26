;; -*- Gerbil -*-
;;;; Module to import in a simple actor client that isn't also a server.
;; Importing this module into the main module of an executable will
;; setup basic environment variables to enables RPC as a client.
;; If you want to export actor as a server, you'll need more setup.

;; v0.19-TODO: v0.19 :std/actor removed the old RPC server (start-actor-server!, current-actor-server);
;; an ensemble client now needs an ActorHost implementation (:std/actor/host's current-actor-host),
;; and std provides none yet. Local actors need no setup at all in v0.19.
;; Port ensure-actor-client! to install a client-only ActorHost once std (or clan) provides one.
;; Until then this module is excluded from the build (see build.ss) and has no users.

(export #t)

;; v0.19-TODO: old v0.18 implementation, kept for reference:
;; (import :std/actor :std/logger :std/text/json)
;;
;; (def (ensure-actor-client!)
;;   (cond
;;    ((current-actor-server) => values)
;;    (else
;;     ;; Start a daemon without a listening address,
;;     ;; and configure the c-r-s dynamic parameter.
;;     ;; NB: start-rpc-server! already calls start-logger! so we don't have to.
;;     ;; NB: if/when we have asynchronous interrupts, shouldn't this be atomic?
;;     (current-actor-server (start-actor-server!)))))
