;;; -*- Gerbil -*-
;;; Vendored into clan from gerbil v0.18 :std/srfi/19
;;; (copied from /workspace/gerbil/src/v0.19-WIP/v0.19-TODIE-std/srfi/19.ss and srfi-19.scm), adapted to compile on v0.19.
;;; TODO: candidate to replace with v0.19-native API (:std/time, the TC39 Temporal port)
;;; (c) vyzo at hackzen.org
;;; SRFI-19: time data types and procedures

(import :std/error)
(export
  time-duration time-monotonic time-process time-tai time-thread time-utc
  current-date current-julian-day current-modified-julian-day
  current-time
  time-resolution
  (except-out (struct-out time) make-time)
  (rename: make-time% make-time)
  time<=? time<? time=? time>=? time>?
  time-difference time-difference!
  add-duration add-duration!
  subtract-duration subtract-duration!
  date make-date date?
  date-nanosecond date-second date-minute date-hour
  date-day date-month date-year date-zone-offset
  date-year-day date-week-day date-week-number
  date->julian-day date->modified-julian-day
  date->time-monotonic date->time-tai date->time-utc
  julian-day->date julian-day->time-monotonic
  julian-day->time-tai julian-day->time-utc
  modified-julian-day->date modified-julian-day->time-monotonic
  modified-julian-day->time-tai modified-julian-day->time-utc
  time-monotonic->date
  time-monotonic->julian-day time-monotonic->modified-julian-day
  time-monotonic->time-tai time-monotonic->time-tai!
  time-monotonic->time-utc time-monotonic->time-utc!
  time-tai->date
  time-tai->julian-day time-tai->modified-julian-day
  time-tai->time-monotonic time-tai->time-monotonic!
  time-tai->time-utc time-tai->time-utc!
  time-utc->date time-utc->julian-day time-utc->modified-julian-day
  time-utc->time-monotonic time-utc->time-tai time-utc->time-tai!
  date->string string->date)

;; The only bits of :std/srfi/srfi-support and :std/srfi/8 that srfi-19.scm uses, inlined.
;; Copied from v0.19-TODIE-std/srfi/srfi-support.ss
(defrules :optional ()
  ((_ rest default-exp)
   (let ((maybe-arg rest))
     (cond
      ((null? maybe-arg) default-exp)
      ((null? (cdr maybe-arg)) (car maybe-arg))
      (else (error "too many optional arguments" maybe-arg)))))
  ((_ rest default-exp check-proc)
   (let ((maybe-arg rest))
     (cond
      ((null? maybe-arg) default-exp)
      ((null? (cdr maybe-arg))
       (let ((val (car maybe-arg)))
         (if (check-proc val) val
             (error "argument out of domain" val))))
      (else (error "too many optional arguments" maybe-arg))))))
;; Copied from v0.19-TODIE-std/srfi/8.ss
(defrules receive ()
  ((_ formals expr body ...)
   (let-values ((formals expr))
     body ...)))

(include "srfi-19.scm")
(defalias set-time-type! time-type-set!)
(defalias set-time-second! time-second-set!)
(defalias set-time-nanosecond! time-nanosecond-set!)
