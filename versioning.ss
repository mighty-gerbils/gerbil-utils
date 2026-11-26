;; -*- Gerbil -*-
;;;; Support for introspectabe software version.
;; The software's build system is responsible for initializing variables
;; software-name (based on the software name) and
;; software-version (based on e.g. git describe --tags).

(export #t)

;; NB: For bootstrapping reasons, version.ss depends on this and many things may depend on version.ss,
;; so we make sure we don't depend on anything in clan.
(import
  :std/format
  :std/iter
  (only-in :std/list/list-builder with-list-builder))
(extern namespace: #f gerbil-greeting)

;; Name and version of the topmost software layer, typically your application.
;; NB: the (values ...) wrapper below prevent Gerbil constant inlining optimization. Yuck.
(def software-layers [["Gerbil" (gerbil-version-string)...]
                      ["Gambit" (system-version-string)...]])
(def (software-name) (caar software-layers)) ;; : String
(def (software-version) (cdar software-layers)) ;; : String

;; Register the (so far) topmost software layer.
;; If you build your software in layers, a further specialized application may later override it.
;; : <- String String
(def (register-software name version)
  ;; Update the name and version to just the topmost software layer (application)
  (set! software-layers [[name . version] . software-layers]) ;; (aset software-layers name version)
  ;; Update the Gerbil-Greeting to the latest layer
  (gerbil-greeting-set! (format "%a %a" name version)))

;; : String <-
(def (software-identifier complete: (complete #f) layer: (layer #f))
  (apply string-append
    (with-list-builder (p)
      (def layers0 (if layer
                     ;; find-tail is gone from v0.19 std, and we can't depend on clan/list here.
                     (let lp ((ls software-layers))
                       (cond ((null? ls) #f)
                             ((equal? (caar ls) layer) ls)
                             (else (lp (cdr ls)))))
                     software-layers))
      (def layers (if complete layers0 [(car layers0)]))
      (def l (length layers))
      (for ((i (in-range l)) (layer layers))
        (cond
         ((zero? i) (void))
         ((= i 1) (p " on "))
         (else (p ", ")))
        (match layer ([name . version] (p name) (p " ") (p version)))))))

;; Given a layer name, find the associated version
(def (layer-version layer-name)
  (def layer (find (lambda (l) (equal? (car l) layer-name)) software-layers))
  (and layer (cdr layer)))

;; <- (Optional Port)
(def (show-version complete: (complete #f) layer: (layer #f) port: (port (current-output-port)))
  (fprintf port "%a\n" (software-identifier layer: layer complete: complete)))

;; TODO: use FFI for that -- except it differs on Linux, BSD (mac?), Windows.
(def machine-name (let (d (delay (##os-host-name))) (cut force d)))

;; TODO: add a flag for short?
#;
(define-entry-point (version% complete: (complete #f) layer: (layer #f))
  (help: "Print software version"
   getopt: [(flag 'complete "-C" "--complete" help: "also show versions of previous layers")
            (option 'layer "-L" "--layer" help: "show versions for said layer")])
  (show-version complete: complete layer: layer))
