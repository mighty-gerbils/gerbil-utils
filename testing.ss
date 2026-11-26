;;;; Support for the gerbil-utils testing convention
;; - Tests are in subdirectories t/ of those containing regular definitions
;; - Test files to load are called foo-test.ss, other files being support files
;; - Each file foo-test.ss contains one main definition foo-test, that is
;;   a test-suite as defined using std/test#test-suite and that is to be run
;;   with std/test#run-test-suite!

(export #t)

(import
  (only-in :gerbil/expander import-module)
  (only-in :std/cli/getopt rest-arguments)
  (only-in :std/cli/multicall define-entry-point set-default-entry-point!
           current-program define-multicall-main)
  (only-in :std/cli/print-exit silent-exit)
  (only-in :std/error Error? Error-message)
  :std/format ;; NB: (only-in :std/format printf) fails in v0.19
  :std/iter ;; NB: (only-in :std/iter for/collect in-range) fails in v0.19
  (only-in :std/string/path subpath path-maybe-normalize path-enough path-simplify)
  (only-in :std/source this-source-file)
  (only-in :std/test/base TestHarness TestModule TestConfig test-run!
           test-result-ok? notice-error VERBOSITY-MODULE)
  (only-in :std/encoding/hex hex-decode hex-encode)
  (only-in ./repr repr) ;; was :std/misc/repr, vendored into clan for v0.19
  ./base ./filesystem ./git-fu ./io
  ./path-config ./ports ./versioning)

;; Given a directory name (with no trailing /), is it a test directory named "t"?
(def (test-dir? x)
  (equal? "t" (path-strip-directory x)))

;; Given a directory name (with no trailing /), is it a dependency directory named "dep"?
(def (dep-dir? x)
  (equal? "dep" (path-strip-directory x)))

;; Given a package directory, find all test directories (named "t") under it.
(def (find-test-directories pkgdir)
  (find-files pkgdir test-dir?
              recurse?: (lambda (x) (not (or (test-dir? x) (dep-dir? x))))))

;; Given a package directory, find all test files (with name ending in "-test.ss")
;; in all test directories (named "t") under it.
(def (find-test-files pkgdir (regex "-test.ss$"))
  (list-sort string<? (find-regexp-files regex (find-test-directories pkgdir))))

;; Given a test file, return the name
(def (test-symbol module-name)
  (make-symbol module-name "#" (path-strip-directory module-name)))

(def (find-file-test test-file pkgdir package-prefix)
  (def module-name
    (as-string package-prefix "/"
               (path-enough (path-strip-extension (path-simplify test-file)) pkgdir)))
  (import-module (make-symbol ":" module-name) #t #t)
  (eval (test-symbol module-name)))

;; Given a test file, return a v0.19 :std/test TestModule running its test suite.
;; An import failure becomes a module whose setup raises it, as in gxtest.
;; TODO: also honor test-setup! and test-cleanup! exports, like gxtest does?
(def (test-module<-file test-file pkgdir package-prefix)
  (try
   (TestModule test-file [(find-file-test test-file pkgdir package-prefix)] [] void void)
   (catch (e)
     (TestModule test-file [] [] (lambda () (raise e)) void))))

;; Verbosity of the tests run by run-tests, as per std/test (see gxtest.md):
;; from 0 (quiet) to 7 (chatty); defaults to 3 like gxtest, or $GERBIL_TEST_VERBOSITY.
(def (test-verbosity)
  (or (alet (v (getenv "GERBIL_TEST_VERBOSITY" #f)) (string->number v))
      VERBOSITY-MODULE))

;; TODO: this was in std/make. Define and export it somewhere in std.
(def (read-package-prefix pkgdir)
  (with-catch false
              (cut !> pkgdir
                   (cut path-expand "gerbil.pkg" <>)
                   (cut call-with-input-file <> read)
                   (cut pgetq package: <>)
                   symbol->string)))

;; Create a test name (a string, as mandated by test-case) from a name object.
;; If name is already a string, itself, otherwise, the repr of the object.
(def (make-test-name name)
  (if (string? name) name (repr name)))

;; Given a list of test files under package directory, run each of their tests.
(def (run-tests pkgdir
                regex: (regex "-test.ss$")
                test-files: (test-files (find-test-files pkgdir regex)))
  (def package-prefix (read-package-prefix pkgdir))
  (cond
   ((null? test-files) (displayln "No tests found"))
   (else
    (def modules (map (cut test-module<-file <> pkgdir package-prefix) test-files))
    (def config (TestConfig verbosity: (test-verbosity) capture-output?: #f))
    (def result (test-run! (TestHarness (object->string test-files) config modules)))
    (def ok? (test-result-ok? result))
    (if ok?
      (displayln 'OK)
      (notice-error `(HARNESS ,test-files) result))
    (force-output)
    ok?)))

(def (%set-test-environment! script-path)
  (set-current-ports-encoding-standard-unix!)
  (def src (path-directory (path-maybe-normalize script-path)))
  (current-directory src)
  (set-load-path! [(load-path)... src])
  (set-path-config-root! (subpath src "run"))
  (set! application-source-directory (lambda () src))
  (set! application-home-directory (lambda () src))
  (set-default-entry-point! 'unit-tests)
  (current-program (path-strip-directory script-path)))

(defrules init-test-environment! ()
  ((ctx)
   (begin
     (def here (this-source-file ctx))
     (define-multicall-main ctx)
     (%set-test-environment! here))))

(define-entry-point (test . files)
  (help: "Run specific tests"
   getopt: [(rest-arguments 'files help: "Test files to run")])
  (silent-exit (run-tests "." test-files: files)))

(define-entry-point (unit-tests)
  (help: "Run all unit tests"
   getopt: [])
  (display "Running unit-tests for ") (show-version complete: #t)
  (apply test (find-test-files ".")))

(define-entry-point (integration)
  (help: "Run all integration tests"
   getopt: [])
  (display "Running integration tests for ") (show-version complete: #t)
  (apply test (find-test-files "." "-integrationtest.ss$")))

(def (0x<-random-source (rs default-random-source))
  (def (bytes<-6u32 l)
    (call-with-output-u8vector (lambda (port) (for-each (lambda (x) (write-uint-u8vector x 4 port)) l))))
  (!> rs random-source-state-ref vector->list bytes<-6u32 hex-encode))

(def (random-source<-0x! 0x (rs default-random-source))
  (def (6u32<-bytes b) (call-with-input-u8vector
                        b (lambda (port) (for/collect (_ (in-range 6)) (read-uint-u8vector 4 port)))))
  (!> 0x hex-decode 6u32<-bytes list->vector (cut random-source-state-set! rs <>)))

;; Call this function at the beginning of any test involving randomness.
;; TODO: handle choice between pseudo-random and crypto random sources.
(def (init-test-random-source!)
  (cond ((getenv "GERBIL_TEST_RANDOM_SOURCE" #f) => random-source<-0x!)
        (else (random-source-randomize! default-random-source)))
  (displayln "To reproduce the random pattern in the following tests, "
             "set the random seed as follows:\n"
             "export GERBIL_TEST_RANDOM_SOURCE="
             (0x<-random-source)))

(define-entry-point (check-git-up-to-date)
  (help: "Check that this git checkout is up-to-date with its target branch"
   getopt: [])
  (def up-to-date? (git-up-to-date-with-branch?))
  (printf "Checkout%a up-to-date with branch %a\n" (if up-to-date? "" " not") (git-origin-branch))
  (silent-exit up-to-date?))

(def (error-with-message? message)
  (lambda (e)
    (and (Error? e) (equal? (Error-message e) message))))
