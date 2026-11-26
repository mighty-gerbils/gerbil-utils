(export nix-fu-test)

(import :std/test ../nix-fu)

(def nix-fu-test
  (test-suite "clan/nix-fu"
    (test-case "installation check follows the active Gerbil home"
      (check (gerbil-is-nix?) => (string-prefix? "/nix/store/" (gerbil-home))))))
