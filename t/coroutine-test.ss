;;; -*- Gerbil -*-
;;; © vyzo
;;; Ported from gerbil v0.18 std/coroutine-test.ss (v0.19-TODIE-std/coroutine-test.ss)

(export coroutine-test)

(import :std/test
        ../coroutine)

(def (1-to-n n)
  (let lp ((i 1))
    (when (<= i n)
      (yield i)
      (lp (1+ i))))
  'end)

(def (collect co)
  (let lp ((r []))
    (let (next (continue co))
      (if (eq? next 'end)
        (reverse r)
        (lp (cons next r))))))

(def coroutine-test
  (test-suite "test suite for clan/coroutine"
    (test-case "test coroutine"
      (check (collect (coroutine 1-to-n 10)) => '(1 2 3 4 5 6 7 8 9 10)))
    (test-case "test cothread"
      (check (collect (cothread 1-to-n 10)) => '(1 2 3 4 5 6 7 8 9 10)))))
