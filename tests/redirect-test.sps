(import (chezscheme) (test) (libcurl) (origin))

(define base 18710)
(define server (start-origin base))
(define client (make-http-client))
(define (url path) (origin-url base 'http path))

(test "redirects are followed"
  (let ([r (http-request client "GET" (url "/redirect/3"))])
    (check-equal? 200 (http-response-status r))
    (check-equal? (string->utf8 "redirected\n") (http-response-body r))
    (check-equal? (url "/redirect/0") (http-response-url r))))

(test "the redirect limit"
  (check-equal? 200
    (http-response-status
      (http-request client "GET" (url "/redirect/10"))))
  (let ([c (guard (c [#t c]) (http-request client "GET" (url "/redirect/11")))])
    (check (http-error? c))
    (check-equal? (url "/redirect/11") (http-error-url c)))
  (check-equal? 200
    (http-response-status
      (http-request client "GET" (url "/redirect/2") '() #f (http-options [max-redirects 2]))))
  (check (http-error?
           (guard (c [#t c])
             (http-request client "GET" (url "/redirect/3") '() #f (http-options [max-redirects 2]))))))

(test "max-redirects 0 returns the redirect"
  (let ([r (http-request client "GET" (url "/redirect/1") '() #f (http-options [max-redirects 0]))])
    (check-equal? 302 (http-response-status r))
    (check-equal? "/redirect/0" (http-response-header r "location"))))

(test "301, 302 and 303 turn a POST into a GET without a body"
  (for-each
    (lambda (path)
      (let ([r (http-request client "POST" (url path) '() (string->utf8 "data"))])
        (check-equal? "GET" (http-response-header r "x-method"))
        (check-equal? (make-bytevector 0) (http-response-body r))))
    '("/moved" "/found" "/see-other")))

(test "307 and 308 keep the method and the body"
  (for-each
    (lambda (method path)
      (let ([r (http-request client method (url path) '() (string->utf8 "data"))])
        (check-equal? method (http-response-header r "x-method"))
        (check-equal? (string->utf8 "data") (http-response-body r))))
    '("POST" "PUT" "POST" "PATCH")
    '("/temporary" "/temporary" "/permanent" "/permanent")))

(test "301, 302 and 307 keep a PUT or PATCH without a body"
  (for-each
    (lambda (path)
      (for-each
        (lambda (method)
          (check-equal? method (http-response-header (http-request client method (url path)) "x-method")))
        '("PUT" "PATCH")))
    '("/moved" "/found" "/temporary")))

(test "303 turns a PUT into a GET"
  (check-equal? "GET"
    (http-response-header (http-request client "PUT" (url "/see-other") '() (string->utf8 "x"))
      "x-method"))
  (check-equal? "GET" (http-response-header (http-request client "PUT" (url "/see-other")) "x-method")))

(test "a port body is not sent twice"
  (check (http-error?
           (guard (c [#t c])
             (http-request client "POST" (url "/temporary") '()
               (open-bytevector-input-port (string->utf8 "data")))))))

(test "a cookie set by a redirect reaches the next request, and no later one"
  (let ([r (http-request client "GET" (url "/cookie"))])
    (check-equal? "session=abc" (http-response-header r "x-request-cookie")))
  (check-equal? #f
    (http-response-header (http-request client "GET" (url "/echo")) "x-request-cookie")))

(http-client-close! client)
(origin-stop! server)
