(export #t)

(import
  (only-in :std/string/misc string-trim-eol)
  (only-in :std/misc/ports read-all-as-string)
  (only-in :std/misc/process run-process))

(def (nix-path package)
  (string-trim-eol
   (run-process
    coprocess: read-all-as-string
    ["nix" "path-info" "-f" "<nixpkgs>" package])))

(def (gerbil-is-nix?)
  (string-prefix? "/nix/store/" (gerbil-home)))
