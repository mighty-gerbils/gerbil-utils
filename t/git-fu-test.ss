(export git-fu-test)

(import :std/test ../git-fu)

(def git-fu-test
  (test-suite "clan/git-fu"
    (test-case "parse exact tags and git describe output"
      (check (parse-git-description "release-2") => ["release-2" 0 #f])
      (check (parse-git-description "release-2-14-gabc1234") => ["release-2" 14 "abc1234"])
      (check (tag-versions-from-git-remote-line "abc\trefs/tags/v1.8.2") => ["1.8.2"])
      (check (tag-versions-from-git-remote-line "abc\trefs/heads/main") => []))
    (test-case "normalize repository transports"
      (for-each (lambda (url) (check (normalize-git-url url) => "https://example.org/org/pkg"))
                ["https://example.org/org/pkg.git" "ssh://git@example.org/org/pkg.git"
                 "git@example.org:org/pkg.git"])
      (check-exception (normalize-git-url "relative/path") true))))
