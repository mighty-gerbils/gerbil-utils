;; Querying the WHOIS database
(export #t)

(import
  :std/assert (only-in :std/list/list for-each!) :std/list/list-builder :std/misc/ports :std/misc/process :std/text/pregexp
  ../base)

(def (valid-domain? name)
  (and (pregexp-match "^(((?!-))(xn--)?[a-z0-9-_]{0,61}[a-z0-9]{1,1}[.])*(xn--)?([-a-z0-9]{1,61}|[-a-z0-9]{1,30}[.][a-z]{2,})$" name) #t))

(def (whois-domain name)
  (assert! (valid-domain? name))
  (def whois (run-process ["whois" name] coprocess: read-all-as-lines check-status: void))
  (nest
   (let/cc return)
   (if (pregexp-match "^(No match for (domain )?\".*\"\\.|NOT FOUND|not found)" (first whois)) #f)
   (with-list-builder (c! results))
   (for-each! whois) (λ (line))
   (cond
    ((pregexp-match "^ *([-/ A-Za-z0-9]+):(?: (.*))?$" line)
     => (λ-match ([all key val] (c! (cons key val)))))
    ((equal? line ""))
    ((pregexp-match ">>> Last update of [Ww][Hh][Oo][Ii][Ss] database: (.*) <<<" line)
     => (λ-match ([all val] (c! (cons "Last update of whois database" val)) (return (results)))))
    (else (error "bad whois response" line whois)))))
