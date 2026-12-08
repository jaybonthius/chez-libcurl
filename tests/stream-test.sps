(import (chezscheme) (test) (libcurl) (origin))

(define base 18720)
(define server (start-origin base))
(define client (make-http-client))
(define (url path) (origin-url base 'http path))

(define (read-all port)
  (let ([bytes (get-bytevector-all port)])
    (if (eof-object? bytes) (make-bytevector 0) bytes)))

(test "the receiver runs when the head arrives, before the body"
  (let ([start (now-ms)])
    (check-equal? "data: late\n\n"
      (call-with-http-response client "GET" (url "/late?ms=1000")
        (lambda (response port)
          (check-equal? 200 (http-response-status response))
          (check-equal? "text/event-stream" (http-response-header response "content-type"))
          (check (< (- (now-ms) start) 500))
          (utf8->string (get-bytevector-all port)))))))

(test "the receiver gets the head after redirects"
  (call-with-http-response client "GET" (url "/redirect-late")
    (lambda (response port)
      (check-equal? 200 (http-response-status response))
      (check-equal? (url "/late?ms=500") (http-response-url response))
      (check-equal? "data: late\n\n" (utf8->string (get-bytevector-all port))))))

(test "the receiver gets the head and a port over the body"
  (check-equal? '(200 "text/plain" "hello, world\n" #f)
    (call-with-http-response client "GET" (url "/hello")
      (lambda (response port)
        (list (http-response-status response)
              (http-response-header response "content-type")
              (utf8->string (read-all port))
              (http-response-body response))))))

(test "the receiver's values are returned"
  (call-with-values
    (lambda () (call-with-http-response client "GET" (url "/hello") (lambda (r p) (values 1 2))))
    (lambda (a b) (check-equal? '(1 2) (list a b)))))

(test "server-sent events arrive one by one"
  (call-with-http-response client "GET" (url "/events?n=5&gap=100") '()
    (lambda (response port)
      (let ([text (transcoded-port port (make-transcoder (utf-8-codec) (eol-style lf)))])
        (let loop ([i 0] [last (now-ms)])
          (if (= i 5)
              (check (eof-object? (get-line text)))
              (let ([line (get-line text)])
                (check-equal? (format "data: event ~a" i) line)
                (check-equal? "" (get-line text))
                (let ([now (now-ms)])
                  (when (> i 0) (check (>= (- now last) 50)))
                  (loop (+ i 1) now)))))))))

(test "a body from a port, streamed back"
  (let ([data (make-bytevector 2000000 3)])
    (check-equal? data
      (call-with-http-response client "POST" (url "/echo") '() (open-bytevector-input-port data)
        (lambda (r p) (read-all p))))))

(test "a large body read slowly arrives whole"
  (let ([data (make-bytevector (* 20 1024 1024) 9)])
    (call-with-port (open-file-output-port (string-append scratch-directory "/files/large.bin")
                      (file-options no-fail))
      (lambda (p) (put-bytevector p data)))
    (check-equal? (bytevector-length data)
      (call-with-http-response client "GET" (url "/files/large.bin")
        (lambda (r port)
          (let ([buffer (make-bytevector 65536)])
            (let loop ([total 0])
              (when (= 0 (mod total (* 4 1024 1024))) (sleep-ms 5))
              (let ([n (get-bytevector-some! port buffer 0 65536)])
                (if (eof-object? n) total (loop (+ total n)))))))))))

(test "leaving the receiver early ends the transfer"
  (check-equal? (string->utf8 "data: first\n\n")
    (call-with-http-response client "GET" (url "/hang")
      (lambda (r port) (get-bytevector-n port 13))))
  (check-equal? 'escaped
    (call/cc
      (lambda (k)
        (call-with-http-response client "GET" (url "/hang")
          (lambda (r port) (get-bytevector-n port 1) (k 'escaped))))))
  (check-equal? 200 (http-response-status (http-request client "GET" (url "/hello")))))

(test "cancelling mid-body"
  (let ([canceller (make-http-canceller)])
    (let ([c (guard (c [#t c])
               (call-with-http-response client "GET" (url "/hang") '() #f
                 (http-options [canceller canceller])
                 (lambda (r port)
                   (check-equal? (string->utf8 "data: first\n\n") (get-bytevector-n port 13))
                   (fork-thread (lambda () (sleep-ms 50) (http-cancel! canceller)))
                   (get-bytevector-some port)
                   'not-cancelled)))])
      (check (http-cancelled? c))
      (check (http-error? c))
      (check-equal? #f (http-error-code c))
      (check-equal? (url "/hang") (http-error-url c)))))

(test "cancelling a whole-body request, and a canceller already used"
  (let ([canceller (make-http-canceller)])
    (fork-thread (lambda () (sleep-ms 50) (http-cancel! canceller)))
    (let ([start (now-ms)])
      (check (http-cancelled?
               (guard (c [#t c])
                 (http-request client "GET" (url "/slow?ms=2000") '() #f
                   (http-options [canceller canceller])))))
      (check (< (- (now-ms) start) 1000)))
    (check (http-cancelled?
             (guard (c [#t c])
               (http-request client "GET" (url "/hello") '() #f
                 (http-options [canceller canceller])))))))

(test "fail-on-error raises before the receiver runs, with the body"
  (check (http-status-error?
           (guard (c [#t c])
             (call-with-http-response client "GET" (url "/status/500") '() #f
               (http-options [fail-on-error #t])
               (lambda (r p) 'received)))))
  (let ([c (guard (c [#t c])
             (call-with-http-response client "GET" (url "/late-error") '() #f
               (http-options [fail-on-error #t])
               (lambda (r p) 'received)))])
    (check (http-status-error? c))
    (check-equal? 529 (http-response-status (http-status-error-response c)))
    (check-equal? "{\"error\": \"overloaded\"}"
      (utf8->string (http-response-body (http-status-error-response c))))))

(test "a failed connection raises before the receiver runs"
  (check (http-error?
           (guard (c [#t c])
             (call-with-http-response client "GET" "http://127.0.0.1:1/" (lambda (r p) 'received))))))

(http-client-close! client)
(origin-stop! server)
