(import (chezscheme) (test) (libcurl) (origin))

(define base 18750)
(define server (start-origin base))
(define client (make-http-client))
(define trust-test-ca (http-options [ca-file "tests/tls/ca.pem"]))

(define (failure kind)
  (guard (c [#t c])
    (http-request client "GET" (origin-url base kind "/hello") '() #f trust-test-ca)))

(test "HTTPS with the test certificate authority"
  (let ([r (http-request client "GET" (origin-url base 'https "/hello") '() #f trust-test-ca)])
    (check-equal? 200 (http-response-status r))
    (check-equal? (string->utf8 "hello, world\n") (http-response-body r))))

(test "a certificate from an authority not trusted is refused"
  (let ([c (guard (c [#t c]) (http-request client "GET" (origin-url base 'https "/hello")))])
    (check (http-error? c))
    (check-equal? 'peer-failed-verification (http-error-code c))
    (check-equal? "SSL certificate OpenSSL verify result: unable to get local issuer certificate (20)"
      (condition-message c))))

(test "a certificate for another name is refused"
  (let ([c (failure 'wrong-host)])
    (check (http-error? c))
    (check-equal? "SSL: no alternative certificate subject name matches target hostname 'localhost'"
      (condition-message c))))

(test "an expired certificate is refused"
  (let ([c (failure 'expired)])
    (check (http-error? c))
    (check-equal? "SSL certificate OpenSSL verify result: certificate has expired (10)"
      (condition-message c))))

(test "a certificate for an IP address"
  (check-equal? 200
    (http-response-status
      (http-request client "GET" (origin-url base 'address "/hello") '() #f trust-test-ca))))

(test "streaming over HTTPS"
  (check-equal? '("data: event 0" "" "data: event 1" "" "data: event 2" "")
    (call-with-http-response client "GET" (origin-url base 'https "/events?n=3&gap=10") '() #f
      trust-test-ca
      (lambda (r port)
        (let ([text (transcoded-port port (make-transcoder (utf-8-codec) (eol-style lf)))])
          (let loop ([lines '()])
            (let ([line (get-line text)])
              (if (eof-object? line) (reverse lines) (loop (cons line lines))))))))))

(test "a missing certificate authority file fails the request"
  (check (http-error?
           (guard (c [#t c])
             (http-request client "GET" (origin-url base 'https "/hello") '() #f
               (http-options [ca-file "tests/tls/missing.pem"]))))))

(http-client-close! client)
(origin-stop! server)
