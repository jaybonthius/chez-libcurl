(import (chezscheme) (test) (libcurl) (origin))

(define base 18760)
(define server (start-origin base))
(define client (make-http-client))
(define (url path) (origin-url base 'http path))

;; Runs (work i) for i below n on threads of their own and returns the
;; results in order.
(define (in-parallel n work)
  (let ([results (make-vector n #f)])
    (for-each thread-join
      (map (lambda (i)
             (fork-thread
               (lambda ()
                 (vector-set! results i (guard (c [#t c]) (work i))))))
           (iota n)))
    (vector->list results)))

(test "many requests at once each get their own answer"
  (let ([answers (in-parallel 100
                   (lambda (i)
                     (let loop ([k 0] [ok #t])
                       (if (= k 5)
                           ok
                           (let* ([body (string->utf8 (format "request ~a.~a" i k))]
                                  [r (http-request client "POST" (url "/echo") '() body)])
                             (loop (+ k 1) (and ok (bytevector=? body (http-response-body r)))))))))])
    (check (for-all (lambda (a) (eq? a #t)) answers))))

(test "many streams at once"
  (let ([answers (in-parallel 50
                   (lambda (i)
                     (call-with-http-response client "GET" (url "/events?n=5&gap=20")
                       (lambda (r port) (utf8->string (get-bytevector-all port))))))])
    (check (for-all (lambda (a)
                      (equal? a "data: event 0\n\ndata: event 1\n\ndata: event 2\n\ndata: event 3\n\ndata: event 4\n\n"))
                    answers))))

(test "one canceller ends every request it was given"
  (let* ([canceller (make-http-canceller)]
         [options (http-options [canceller canceller])]
         [start (now-ms)]
         [answers (in-parallel 5
                    (lambda (i)
                      (when (= i 0) (sleep-ms 100) (http-cancel! canceller))
                      (http-request client "GET" (url "/slow?ms=3000") '() #f options)))])
    (check (for-all http-cancelled? answers))
    (check (< (- (now-ms) start) 2000))
    (check-equal? 200 (http-response-status (http-request client "GET" (url "/hello"))))))

(test "closing a client ends its requests in flight"
  (let* ([other (make-http-client)]
         [results (make-vector 3 #f)]
         [threads (map (lambda (i)
                         (fork-thread
                           (lambda ()
                             (vector-set! results i
                               (guard (c [#t c])
                                 (call-with-http-response other "GET" (url "/hang")
                                   (lambda (r port)
                                     (get-bytevector-n port 13)
                                     (get-bytevector-some port))))))))
                       (iota 3))])
    (sleep-ms 200)
    (http-client-close! other)
    (for-each thread-join threads)
    (check (for-all http-cancelled? (vector->list results)))
    (check-raises assertion-violation? (http-request other "GET" (url "/hello")))))

(test "several clients"
  (let ([clients (map (lambda (i) (make-http-client)) (iota 4))])
    (check (for-all (lambda (c) (= 200 (http-response-status (http-request c "GET" (url "/hello")))))
             clients))
    (for-each http-client-close! clients)))

(http-client-close! client)
(origin-stop! server)
