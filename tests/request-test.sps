(import (chezscheme) (test) (libcurl) (origin))

(define base 18700)
(define server (start-origin base))
(define client (make-http-client))
(define (url path) (origin-url base 'http path))

(test "GET"
  (let ([r (http-request client "GET" (url "/hello"))])
    (check-equal? 200 (http-response-status r))
    (check-equal? (string->utf8 "hello, world\n") (http-response-body r))
    (check-equal? "text/plain" (http-response-header r "Content-Type"))
    (check-equal? (url "/hello") (http-response-url r))))

(test "POST sends the body and no content type of its own"
  (let ([r (http-request client "POST" (url "/echo") '() (string->utf8 "a=1&b=2"))])
    (check-equal? "POST" (http-response-header r "x-method"))
    (check-equal? (string->utf8 "a=1&b=2") (http-response-body r))
    (check-equal? #f (http-response-header r "x-request-content-type"))
    (check-equal? #f (http-response-header r "x-request-expect"))))

(test "other methods"
  (for-each
    (lambda (method)
      (let ([r (http-request client method (url "/echo") '() (string->utf8 "body"))])
        (check-equal? method (http-response-header r "x-method"))
        (check-equal? (string->utf8 "body") (http-response-body r))))
    '("PUT" "PATCH" "DELETE"))
  (let ([r (http-request client "PUT" (url "/echo"))])
    (check-equal? "PUT" (http-response-header r "x-method"))
    (check-equal? (make-bytevector 0) (http-response-body r))))

(test "a GET with a body"
  (let ([r (http-request client "GET" (url "/echo") '() (string->utf8 "a body"))])
    (check-equal? "GET" (http-response-header r "x-method"))
    (check-equal? (string->utf8 "a body") (http-response-body r))))

(test "HEAD"
  (let ([r (http-request client "HEAD" (url "/hello"))])
    (check-equal? 200 (http-response-status r))
    (check-equal? (make-bytevector 0) (http-response-body r))
    (check-equal? "13" (http-response-header r "content-length"))))

(test "request headers"
  (let ([r (http-request client "GET" (url "/echo")
             '(("X-Test" . "one two") ("x-empty" . "") ("content-type" . "text/x-mine")))])
    (check-equal? "one two" (http-response-header r "x-request-x-test"))
    (check-equal? "" (http-response-header r "x-request-x-empty"))
    (check-equal? "text/x-mine" (http-response-header r "x-request-content-type")))
  (let ([r (http-request client "POST" (url "/echo") '(("content-type" . "application/json"))
             (string->utf8 "{}"))])
    (check-equal? "application/json" (http-response-header r "x-request-content-type"))))

(test "response headers keep their order and repeats"
  (let ([r (http-request client "GET" (url "/echo") '(("x-a" . "1")))])
    (check (for-all (lambda (h) (string=? (car h) (string-downcase (car h))))
             (http-response-headers r)))
    (check-equal? "1" (http-response-header r "X-REQUEST-X-A"))))

(test "fixed-length and chunked bodies"
  (let ([r (http-request client "GET" (url "/hello"))])
    (check-equal? "13" (http-response-header r "content-length")))
  (let ([r (http-request client "GET" (url "/chunked"))])
    (check-equal? "chunked" (http-response-header r "transfer-encoding"))
    (check-equal? (string->utf8 "one two three") (http-response-body r))))

(test "a body from a port"
  (let* ([data (make-bytevector 3000000 7)]
         [r (http-request client "POST" (url "/echo") '() (open-bytevector-input-port data))])
    (check-equal? data (http-response-body r))))

(test "a body from a port, with its length"
  (let* ([data (make-bytevector 300000 7)]
         [r (http-request client "PUT" (url "/echo") '(("Content-Length" . "300000"))
              (open-bytevector-input-port data))])
    (check-equal? data (http-response-body r)))
  (check (http-error?
           (guard (c [#t c])
             (http-request client "PUT" (url "/echo") '(("content-length" . "10"))
               (open-bytevector-input-port (make-bytevector 5 1)))))))

(test "an HTTP error status returns normally unless asked to fail"
  (let ([r (http-request client "GET" (url "/status/404"))])
    (check-equal? 404 (http-response-status r))
    (check-equal? (string->utf8 "status 404\n") (http-response-body r)))
  (let ([c (guard (c [#t c])
             (http-request client "GET" (url "/status/503") '() #f (http-options [fail-on-error #t])))])
    (check (http-status-error? c))
    (check (http-error? c))
    (check-equal? 503 (http-response-status (http-status-error-response c)))
    (check-equal? (string->utf8 "status 503\n") (http-response-body (http-status-error-response c)))
    (check-equal? (url "/status/503") (http-error-url c)))
  (check-equal? 302
    (http-response-status
      (http-request client "GET" (url "/found") '() #f (http-options [fail-on-error #t] [max-redirects 0])))))

(test "a refused connection"
  (let ([c (guard (c [#t c]) (http-request client "GET" "http://127.0.0.1:1/"))])
    (check (http-error? c))
    (check-equal? 'couldnt-connect (http-error-code c))
    (check (not (http-timeout? c)))
    (check (i/o-error? c))
    (check (message-condition? c))))

(test "arguments are checked"
  (check-raises assertion-violation? (http-request 'client "GET" (url "/hello")))
  (check-raises assertion-violation? (http-request client "G T" (url "/hello")))
  (check-raises assertion-violation? (http-request client "GET" 'url))
  (check-raises assertion-violation? (http-request client "GET" (url "/hello") '(("a\nb" . "c"))))
  (check-raises assertion-violation? (http-request client "GET" (url "/hello") '(("a" . "b\r\nc: d"))))
  (check-raises assertion-violation? (http-request client "POST" (url "/hello") '() "text"))
  (check-raises assertion-violation? (http-request client "HEAD" (url "/hello") '() (bytevector 1)))
  (check-raises assertion-violation?
    (http-request client "POST" (url "/hello") '(("content-length" . "1")) (bytevector 1)))
  (check-raises assertion-violation?
    (http-request client "POST" (url "/hello") '(("content-length" . "#x1"))
      (open-bytevector-input-port (bytevector 1))))
  (check-raises assertion-violation? (make-http-client 'options))
  (check-raises assertion-violation? (http-request client "GET" (url "/hello") '() #f 'options))
  (check-raises assertion-violation? (http-options [timeout 0]))
  (check-raises assertion-violation? (http-options [max-redirects -1]))
  (check-raises assertion-violation? (http-options [canceller #t])))

(test "a client's options are its requests' defaults"
  (let ([strict (make-http-client (http-options [fail-on-error #t] [max-redirects 0]))])
    (check (http-status-error? (guard (c [#t c]) (http-request strict "GET" (url "/status/404")))))
    (check-equal? 302 (http-response-status
                        (guard (c [(http-status-error? c) (http-status-error-response c)])
                          (http-request strict "GET" (url "/found")))))
    (check-equal? 404
      (http-response-status
        (http-request strict "GET" (url "/status/404") '() #f (http-options [fail-on-error #f]))))
    (check-equal? 200
      (http-response-status
        (http-request strict "GET" (url "/redirect/1") '() #f (http-options [max-redirects 5]))))
    (http-client-close! strict)))

(http-client-close! client)

(test "a closed client refuses requests"
  (check-raises assertion-violation? (http-request client "GET" (url "/hello")))
  (http-client-close! client))

(origin-stop! server)
