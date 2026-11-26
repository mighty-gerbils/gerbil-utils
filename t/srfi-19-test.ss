;; Tests for clan/srfi/19, vendored from gerbil v0.18 std/srfi/19 (v0.19-TODIE-std/srfi/19.ss).
;; Upstream had no test for it; this covers what clan (timestamp.ss, call-limiter.ss, logger.ss) uses.
(export srfi-19-test)

(import :std/test
        ../srfi/19)

(def srfi-19-test
  (test-suite "test suite for clan/srfi/19"
    (test-case "time objects"
      (def t (make-time time-utc 500 10))
      (check (time-type t) => time-utc)
      (check (time-nanosecond t) => 500)
      (check (time-second t) => 10)
      (check (time? t) => #t)
      (set! (time-type t) time-duration)
      (check (time-type t) => time-duration)
      (check-exception (make-time 'not-a-time-type 0 0) true)
      (check (time-difference (make-time time-utc 500 10) (make-time time-utc 0 3))
             => (make-time time-duration 500 7))
      (check (time<? (make-time time-tai 0 1) (make-time time-tai 1 1)) => #t)
      (check (time=? (make-time time-tai 1 1) (make-time time-tai 1 1)) => #t))

    (test-case "time type conversions"
      ;; As of 2017-01-01, TAI = UTC + 37s; before 1972, they are equal.
      (def utc (make-time time-utc 123 1600000000))
      (def tai (make-time time-tai 123 1600000037))
      (check (time-utc->time-tai utc) => tai)
      (check (time-tai->time-utc tai) => utc)
      (check (time-utc->time-tai (make-time time-utc 0 0)) => (make-time time-tai 0 0))
      (check (time-type (time-utc->time-monotonic utc)) => time-monotonic)
      (check (time-monotonic->time-utc (time-utc->time-monotonic utc)) => utc)
      (check (time-tai->time-monotonic tai) => (time-utc->time-monotonic utc))
      (check (time-monotonic->time-tai (time-tai->time-monotonic tai)) => tai))

    (test-case "current-time"
      (def now-tai (current-time time-tai))
      (def now-utc (current-time time-utc))
      (check (time-type now-tai) => time-tai)
      (check (time-type now-utc) => time-utc)
      (check (< 1600000000 (time-second now-utc) (time-second now-tai)) => #t)
      (check (<= 0 (time-nanosecond now-utc) 999999999) => #t))

    (test-case "dates"
      (def d (make-date 0 0 0 0 1 1 2020 0))
      (check (date-day d) => 1)
      (check (date-month d) => 1)
      (check (date-year d) => 2020)
      (check (date-zone-offset d) => 0)
      (check (date-week-day d) => 3) ;; Wednesday
      (check (date-year-day d) => 1)
      (check (date->time-utc d) => (make-time time-utc 0 1577836800))
      (check (date->time-tai d) => (make-time time-tai 0 1577836837))
      (check (date->time-utc (make-date 0 0 0 0 1 1 1970 0)) => (make-time time-utc 0 0))
      (def d2 (time-utc->date (make-time time-utc 5 1577882096) 0)) ;; 2020-01-01T12:34:56Z
      (check [(date-year d2) (date-month d2) (date-day d2)
              (date-hour d2) (date-minute d2) (date-second d2) (date-nanosecond d2)
              (date-zone-offset d2)]
             => [2020 1 1 12 34 56 5 0])
      (def d3 (time-tai->date (make-time time-tai 5 1577882133) 0))
      (check [(date-year d3) (date-month d3) (date-day d3)
              (date-hour d3) (date-minute d3) (date-second d3)]
             => [2020 1 1 12 34 56])
      (check (date->time-utc (time-utc->date (make-time time-utc 5 1577882096) 3600))
             => (make-time time-utc 5 1577882096)))

    (test-case "date->string string->date"
      (def d (make-date 0 56 34 12 1 1 2020 0))
      (check (date->string d "~Y-~m-~d") => "2020-01-01")
      (check (date->string d "~Y-~m-~dT~H:~M:~S~z") => "2020-01-01T12:34:56Z")
      (def d2 (string->date "20200101" "~Y~m~d"))
      (check [(date-year d2) (date-month d2) (date-day d2) (date-zone-offset d2)] => [2020 1 1 0])
      (check (time-second (date->time-utc (string->date "19700101" "~Y~m~d"))) => 0)
      (check (date->time-utc (string->date "2020-01-01T12:34:56Z" "~Y-~m-~dT~H:~M:~S~z"))
             => (make-time time-utc 0 1577882096)))))
