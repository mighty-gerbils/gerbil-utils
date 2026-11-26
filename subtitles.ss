;; -*- Gerbil -*-
;;;; Parsing, printing and manipulating .srt subtitle files

(export #t)

(import
  :std/assert :std/format :std/io
  (only-in :std/list/list for-each!)
  :std/list/list-builder
  (only-in :std/number/misc increment!)
  (only-in :std/string/misc +crlf+ string-null?)
  (only-in :std/text/parser/base raise-parse-error)
  :std/text/parser/ll1
  ./base ./files)

(def (ll1-srt-time-offset reader)
  (def hours ((ll1-n-digits 2) reader))
  ((ll1-char #\:) reader)
  (def minutes ((ll1-n-digits 2) reader))
  (unless (< minutes 60)
    (raise-parse-error 'll1-srt-time-offset "bad minutes" #f))
  ((ll1-char #\:) reader)
  (def seconds ((ll1-n-digits 2) reader))
  (unless (< seconds 60)
    (raise-parse-error 'll1-srt-time-offset "bad seconds" #f))
  ((ll1-char #\,) reader)
  (def milliseconds ((ll1-n-digits 3) reader))
  (+ milliseconds (* 1000 (+ seconds (* 60 (+ minutes (* 60 hours)))))))

(def (display-srt-time-offset offset (port (current-output-port)))
  (assert! (exact-integer? offset))
  (defvalues (seconds+ milliseconds) (floor/ offset 1000))
  (defvalues (minutes+ seconds) (floor/ seconds+ 60))
  (defvalues (hours minutes) (floor/ minutes+ 60))
  (assert! (< hours 99))
  ;; All fields are non-negative and fit their width, so zero-padding is exact.
  (fprintf port "%02d:%02d:%02d,%03d" hours minutes seconds milliseconds))

(def (srt-time-offset<-string s)
  (ll1 ll1-srt-time-offset s s 'srt-time-offset<-string))

(def (string<-srt-time-offset o)
  (call-with-output-string [] (curry display-srt-time-offset o)))

;;; Tests:
;;(assert-equal (srt-time-offset<-string "42:02:41,406") 151361406)
;;(assert-equal (string<-srt-time-offset 151361406) "42:02:41,406")

(def (ll1-srt-entry reader)
  (ll1-skip-space* reader)
  (def id (ll1-uint reader))
  (ll1-eol reader)
  (def start-offset (ll1-srt-time-offset reader))
  ((ll1-string " --> ") reader)
  (def end-offset (ll1-srt-time-offset reader))
  (ll1-eol reader)
  (def text
    (with-list-builder (c)
      (let loop ()
        (let ((l (ll1-line reader)))
          (ll1-eolf reader) ;; ll1-line does not consume the end of line
          (unless (string-null? l)
            (c l) (loop))))))
  [id start-offset end-offset . text])

(def (parse-srt-port port)
  (with-buffered-reader (reader port)
    ((ll1-char? (integer->char #xfeff)) reader) ;; Skip any leading UTF-8 BOM.
    (with-list-builder (c)
      (until (begin (ll1-skip-space* reader) (peekable-eof? reader)) ;; tolerate trailing blank lines
        (c (ll1-srt-entry reader))))))

(def (renumber-srt srt)
  (def id 0)
  (with-list-builder (c)
    (for-each!
     srt
     (λ-match
      ([_ start end . text]
       (increment! id)
       (c [id start end . text]))))))

(def (display-crlf port)
  (display +crlf+ port))

(def (display-srt srt (port (current-output-port)))
  (for-each!
   srt
   (λ-match
    ([id start end . text]
     (display id port)
     (display-crlf port)
     (display-srt-time-offset start port)
     (display " --> " port)
     (display-srt-time-offset end port)
     (display-crlf port)
     (for-each! text (λ (x) (display x port) (display-crlf port)))
     (display-crlf port)))))

(def (parse-srt-file x . options)
  (call-with-input-file [path: x . options]
    parse-srt-port))

(def (map-srt-file fun file . options)
  (maybe-replace-file
   file (λ (srt) (map fun (renumber-srt srt)))
   reader: parse-srt-port
   writer: display-srt
   settings: options))

(def (srt-time-shift-entry offset e)
  (match e
    ([id start end . text] [id (+ start offset) (+ end offset) . text])))

(def (srt-time-shifter offset (id-start #f) (id-end #f))
  (λ (e)
    (let ((id (car e)))
      (if (and (or (not id-start) (<= id-start id))
               (or (not id-end) (< id id-end)))
        (srt-time-shift-entry offset e)
        e))))

