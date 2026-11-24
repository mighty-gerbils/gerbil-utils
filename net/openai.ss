(import
  :std/net/request
  :std/sugar
  :std/misc/ports
  :std/text/json
  :clan/json
  (only-in :std/net/httpd http-request-body))

(def OPENAI-URL "https://api.openai.com/v1/responses")

(def (bytes->json b) ;; Don't intern JSON keys, using strings
  (parameterize ((read-json-key-as-symbol? #f)) (bytes->json-object b)))

;; TODO: if there's no request-body, there may be a useful error message!
(def (call-gpt prompt)
  (let* ((payload
          (json-object->bytes
           (hash
            ("model" "gpt-5.2")
            ("input" prompt))))
         (headers
          `(("Authorization" . ,(string-append "Bearer " (getenv "OPENAI_API_KEY")))
            ("Content-Type" . "application/json")))
         (req
          (http-post OPENAI-URL
                     headers: headers
                     data: payload)))
    (bytes->json (http-request-body req))))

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
