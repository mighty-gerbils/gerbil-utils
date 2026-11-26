;; TODO: this module has no export form, so it exports nothing; add one if it is to be used as a library.
(import
  (only-in :std/encoding/json json->u8vector u8vector->json)
  (only-in :std/net/http/client http-post Request-content)
  (only-in :clan/json clan-json-read-options))

(def OPENAI-URL "https://api.openai.com/v1/responses")

(def (bytes->json b) ;; Don't intern JSON keys, using strings; objects as hash-tables
  (u8vector->json b clan-json-read-options))

;; TODO: check the Request status; on an HTTP error the body may hold a useful error message!
(def (call-gpt prompt)
  (let* ((payload
          (json->u8vector
           (hash
            ("model" "gpt-5.2")
            ("input" prompt))))
         (headers
          `(("Authorization" . ,(string-append "Bearer " (getenv "OPENAI_API_KEY")))
            ("Content-Type" . "application/json")))
         (req
          (http-post OPENAI-URL
                     headers: headers
                     body: payload)))
    (bytes->json (Request-content req))))

(def (gpt-text response)
  ;; Pull out the generated text safely
  (let* ((outputs (hash-ref response "output"))
         (content (hash-ref (car outputs) "content"))
         (text-item (find (lambda (x) (string=? (hash-ref x "type") "output_text"))
                          content)))
    (hash-ref text-item "text")))

;; Example usage
(def (test-gpt)
  (let ((response (call-gpt "Write a Gerbil Scheme function to compute factorial.")))
    (displayln (gpt-text response))))
