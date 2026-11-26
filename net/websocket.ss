;; -*- Gerbil -*-
;;;; Utilities for using websocket
;; TODO: this module has no export form, so it exports nothing; add one if it is to be used as a library.
(import
  :std/actor
  (only-in :std/encoding/json json->string)
  (only-in :std/error raise-io-error)
  :std/format :std/log
  :std/net/websocket
  (only-in :clan/base funcall)
  (only-in :clan/concurrency log-unexpected-message)
  (only-in :clan/json json<-string))

(deflogger wslog name: "clan/net/websocket")

;; Actor protocol of the websocket client controller
(def proto:clan/websocket "/clan/net/websocket/v0")

(defstruct !receive (msg))
(defstruct !send (msg))
(defstruct !close-connection (e))

;; Decode a complete (non-control) websocket Message as JSON.
;; Text messages are parsed with clan's JSON conventions (string keys, hash-table objects).
(def (websocket-decode-message-json msg)
  (cond
   ((TextMessage? msg) (json<-string (TextMessage-data msg)))
   (else
    (let (bytes (BinaryMessage-data msg))
      (wslog.warnf "websocket: server sent binary data (%s bytes)" (u8vector-length bytes))
      (raise-io-error websocket-decode-message-json "server sent binary data" bytes)))))

;; Encode a JSON value as a websocket text Message.
(def (websocket-encode-message-json json)
  (TextMessage (json->string json)))

(def (websocket-client-controller
      url
      handle-message: handle-message
      shutdown: (shutdown void)
      connect-limiter: (connect-limiter funcall)
      send-limiter: (send-limiter funcall)
      max-message-size: (max-message-size (expt 2 24)) ;; TODO: is 16MiB a good default?
      decode-message: (decode-message websocket-decode-message-json)
      encode-message: (encode-message websocket-encode-message-json))

  ;; Receive the next complete data message, answering pings and skipping pongs.
  ;; v0.19 websockets hand control frames to the user instead of handling them.
  ;; TODO: WebSocket-recv-all fails with "message type mismatch" if a control frame
  ;; is interleaved between the fragments of a data message (allowed by RFC 6455).
  (def (receive-message)
    (let loop ()
      (let (msg (WebSocket-recv-all client max-message-size))
        (cond
         ((PingMessage? msg)
          (WebSocket-send client (PongMessage (BinaryMessage-data msg)))
          (loop))
         ((PongMessage? msg) (loop))
         ((CloseMessage? msg)
          (raise-io-error receive-message "websocket closed by peer" (TextMessage-data msg)))
         (else (decode-message msg))))))

  (def (send-message message)
    (WebSocket-send-all client (encode-message message)))

  (def (receiver-loop)
    (try
     (while #t
       (-> controller (!receive (receive-message)) proto:clan/websocket))
     (catch (e)
       (-> controller (!close-connection e) proto:clan/websocket))))

  ;; Start websocket client
  (def client (connect-limiter websocket-connect url))
  (def controller (LocalActor (current-thread)))
  (def receiver (spawn receiver-loop))

  (try
   (let/cc exit
     (while #t
       (<- protocol: proto:clan/websocket
           ((!receive message)
            (handle-message message))
           ((!send message)
            (send-limiter send-message message))
           ((!close-connection e)
            (raise e))
           protocol: proto:/actor/control
           ,(@shutdown (exit (void)))
           ,(@ping)
           ,(@unexpected log-unexpected-message))))
   (shutdown) ;; reached after a requested shutdown
   (finally
    (WebSocket-close client))))
