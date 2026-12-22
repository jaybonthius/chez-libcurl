(import (chezscheme) (test) (libcurl) (origin) (raw-origin))

(define base 18820)
(define server (start-origin base))
(define heads '())
(define mutex (make-mutex))

(define proxy
  (start-raw-origin (+ base 5)
    (lambda (fd)
      (let ([head (read-request-head fd)])
        (with-mutex mutex (set! heads (cons head heads)))
        (write-all! fd (string->utf8 "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nproxy"))))))

(for-each (lambda (name) (putenv name (format "http://127.0.0.1:~a" (+ base 5))))
  '("http_proxy" "all_proxy"))
(for-each (lambda (name) (putenv name "")) '("no_proxy" "NO_PROXY"))

(define client (make-http-client))

(define (answer url . options)
  (set! heads '())
  (utf8->string
    (http-response-body
      (apply http-request client "GET" url '(("Authorization" . "Bearer the-key")) #f options))))

(define loopback-url (origin-url base 'http "/hello"))

(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? (substring text i (+ i n)) part) (loop (+ i 1)))))))

(test "a proxy in the environment is used, for a loopback address too"
  (check-equal? "proxy" (answer loopback-url))
  (check (contains? (car heads) "Bearer the-key")))

(test "no-proxy keeps a loopback request and its key from the proxy"
  (for-each
    (lambda (hosts)
      (check-equal? "hello, world\n" (answer loopback-url (http-options [no-proxy hosts])))
      (check-equal? '() heads))
    '("*" "127.0.0.1" "example.test,127.0.0.1" "127.0.0.0/8")))

(test "a host that no-proxy does not name goes through the proxy"
  (check-equal? "proxy"
    (answer "http://vendor.test/hello" (http-options [no-proxy "127.0.0.1"])))
  (check-equal? "proxy" (answer loopback-url (http-options [no-proxy "vendor.test"]))))

(test "no-proxy is a client's option too, and #f a request's way back to the environment"
  (let ([direct (make-http-client (http-options [no-proxy "*"]))])
    (define (body options)
      (utf8->string (http-response-body (http-request direct "GET" loopback-url '() #f options))))
    (check-equal? "hello, world\n" (body (http-options)))
    (check-equal? "proxy" (body (http-options [no-proxy #f])))
    (http-client-close! direct)))

(test "no-proxy is #f or a string"
  (check (assertion-violation? (guard (c [#t c]) (http-options [no-proxy '("127.0.0.1")])))))

(http-client-close! client)
(raw-origin-stop! proxy)
(origin-stop! server)
