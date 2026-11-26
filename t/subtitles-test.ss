(export subtitles-test)

(import :std/test ../subtitles)

(def subtitles-test
  (test-suite "clan/subtitles"
    (test-case "time fields and invalid minute or second"
      (check (srt-time-offset<-string "42:02:41,406") => 151361406)
      (check (string<-srt-time-offset 151361406) => "42:02:41,406")
      (check (string<-srt-time-offset 7) => "00:00:00,007")
      (check-exception (srt-time-offset<-string "00:60:00,000") true)
      (check-exception (srt-time-offset<-string "00:00:60,000") true))
    (test-case "multiline entries, renumbering and half-open shift range"
      (def entries '((8 0 125 "first" "second") (10 125 600 "third")))
      (def text (call-with-output-string (lambda (p) (display-srt entries p))))
      (check (call-with-input-string text parse-srt-port) => entries)
      (check (renumber-srt entries) => '((1 0 125 "first" "second") (2 125 600 "third")))
      (check (map (srt-time-shifter 50 8 10) entries)
             => '((8 50 175 "first" "second") (10 125 600 "third"))))))
