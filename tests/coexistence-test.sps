(import (chezscheme) (system-libcurl) (test) (libcurl) (origin))

(define base 18810)
(define server (start-origin base))

(test "another libcurl loaded first answers none of this library's calls"
  (check (string? (system-curl-version)))
  (let ([client (make-http-client)])
    (check-equal? 200
      (http-response-status (http-request client "GET" (origin-url base 'http "/hello"))))
    (check-equal? "zstd"
      (http-response-header (http-request client "GET" (origin-url base 'http "/zstd"))
        "content-encoding"))
    (http-client-close! client)))

(origin-stop! server)
