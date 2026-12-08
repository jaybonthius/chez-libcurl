(import (chezscheme) (test) (libcurl) (origin))

(define base 18800)
(define server (start-server-process base))
(define client (make-http-client))
(define url (origin-url base 'http "/hello"))

;; Frequent collections while threads post requests: a thread that waits
;; for a mutex with interrupts disabled stays active, and a collection then
;; waits for it while the mutex's holder waits for the collection.
(collect-trip-bytes (* 64 1024))

(define stop? #f)
(define requesters 16)
(define completed (make-vector requesters 0))

(define (requester i)
  (let loop ()
    (unless stop?
      (check-equal? 200 (http-response-status (http-request client "GET" url)))
      (vector-set! completed i (+ (vector-ref completed i) 1))
      (loop))))

(define (allocator)
  (let loop ([kept '()] [i 0])
    (unless stop?
      (loop (if (fx= 0 (fxmod i 100)) '() (cons (make-vector 16) kept)) (fx+ i 1)))))

(test "requests from many threads while collections run"
  (let ([threads (cons (fork-thread allocator)
                       (map (lambda (i) (fork-thread (lambda () (requester i))))
                            (iota requesters)))])
    (sleep (make-time 'time-duration 0 5))
    (set! stop? #t)
    (for-each thread-join threads)
    (check (for-all positive? (vector->list completed)))))

(http-client-close! client)
(server-process-stop! server)
