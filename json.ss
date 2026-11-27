;; -*- Gerbil -*-
;;;; Basic helpers for JSON

(export #t)

(import
  :std/encoding/json
  :std/list/walist
  ./files)

;; JSON read options used by clan: string keys, list arrays, hash-table objects.
;; TODO: consider exposing a parameter so callers can pick walist objects
;; (the v0.19 std default) without re-parameterizing.
(def clan-json-read-options
  (JSONReadOptions key-as-symbol: #f array-as-vector: #f object-as-hash: #t))

;; JSON write options used by clan: deterministic output with sorted keys.
(def clan-json-write-options
  (JSONWriteOptions sort-keys: #t))

(def (string<-json object)
  (json->string object clan-json-write-options))

(def (json<-string str)
  (string->json str clan-json-read-options))

;; TODO: rename to safe-read-json or read-json/string-keys or something
(def (json<-port port)
  (read-json port clan-json-read-options))

;; For better performance when skipping, parse json lazily.
(def (lazy-json<-string string (decode identity))
  (delay
    (decode
     (begin0 (json<-string string)
       (set! string #f))))) ;; reclaim storage (or will gambit do it based on lifespan analysis?)

(def (read-lazy-json-line port (decode identity))
  (lazy-json<-string (read-line port) decode))

(def (read-file-json file . settings)
  (call-with-input-file (cons* path: file settings) json<-port))

(def (write-file-json file json . settings)
  (clobber-file file (cut write-json <> json clan-json-write-options) settings: settings))

(def (json-normalize x)
  (json<-string (string<-json x)))

(def (write-json-ln x (port (current-output-port)))
  (write-json port x clan-json-write-options)
  (newline port))

(def (parse-json-file <-json file)
  (<-json (call-with-input-file file json<-port)))

;; json-key=? : StringOrSymbol StringOrSymbol -> Bool
(def (json-key=? a b)
  (cond ((and (string? a) (string? b)) (equal? a b))
        ((and (symbol? a) (symbol? b)) (eq? a b))
        ((and (string? a) (symbol? b)) (equal? a (symbol->string b)))
        ((and (symbol? a) (string? b)) (equal? (symbol->string a) b))
        (else (error "json-key=?: expected strings or symbols, given" a b))))

;; json-object-ref : JsonObject StringOrSymbol [-> Json] -> Json
;; JsonObject is a hash-table or an AList (WAList, the v0.19 read-json default, etc.)
(def (json-object-ref j k (d (cut error "json-object-ref: No value associated with key" j k)))
  ;; toggle : StringOrSymbol -> StringOrSymbol
  (def (toggle s)
    (cond ((symbol? s) (symbol->string s))
          (else        (string->symbol s))))
  (cond
    ((hash-table? j)
     ;; TODO: use hash-ref/else from :std/hash/misc once the installed Gerbil has it.
     (cond ((hash-key? j k) (hash-ref j k))
           ((hash-key? j (toggle k)) (hash-ref j (toggle k)))
           (else (d))))
    ((AList? j)
     (let ((e (assoc k (walist->list j) json-key=?)))
       (if e (cdr e) (d))))
    (else (error "json-object-ref: expected a hash-table or AList, given" j))))

;; json-object-get : JsonObject StringOrSymbol Json -> Json
(def (json-object-get j k (d #f))
  (json-object-ref j k (lambda () d)))
