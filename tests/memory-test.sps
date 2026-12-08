(import (chezscheme) (test) (libcurl) (origin))

(define base 18770)
(define server (start-origin base))
(define client (make-http-client))
(define (url path) (origin-url base 'http path))
(define tls (http-options [ca-file "tests/tls/ca.pem"]))

;; Bytes the C heap has handed out and not had back: libcurl, OpenSSL and
;; H2O allocate there.
(define malloc-in-use
  (if (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx))
      (let ()
        (define-ftype statistics
          (struct [blocks-in-use unsigned] [size-in-use size_t] [max-size-in-use size_t]
                  [size-allocated size_t]))
        (define zone-statistics
          (foreign-procedure "malloc_zone_statistics" (uptr (* statistics)) void))
        (lambda ()
          (let ([p (make-ftype-pointer statistics (foreign-alloc (ftype-sizeof statistics)))])
            (zone-statistics 0 p)
            (let ([used (ftype-ref statistics (size-in-use) p)])
              (foreign-free (ftype-pointer-address p))
              used))))
      (let ()
        (define-ftype statistics
          (struct [arena size_t] [ordblks size_t] [smblks size_t] [hblks size_t] [hblkhd size_t]
                  [usmblks size_t] [fsmblks size_t] [uordblks size_t] [fordblks size_t]
                  [keepcost size_t]))
        (define mallinfo2 (foreign-procedure "mallinfo2" () (& statistics)))
        (lambda ()
          (let ([p (make-ftype-pointer statistics (foreign-alloc (ftype-sizeof statistics)))])
            (mallinfo2 p)
            (let ([used (+ (ftype-ref statistics (uordblks) p) (ftype-ref statistics (hblkhd) p))])
              (foreign-free (ftype-pointer-address p))
              used))))))

;; collect refuses to run while another thread is active; a rendezvous
;; waits for every thread to stop.
(define (in-use)
  (parameterize ([collect-request-handler (lambda () (collect (collect-maximum-generation)))])
    (collect-rendezvous))
  (values (malloc-in-use) (bytes-allocated)))

(call-with-port (open-file-output-port (string-append scratch-directory "/files/large.bin")
                  (file-options no-fail))
  (lambda (port) (put-bytevector port (make-bytevector (* 1024 1024) 5))))

;; Every way a request can end: whole and streamed bodies, bytevector and
;; port uploads, a stream left early, an error status, a refused
;; connection, a cancellation, redirects, decompression and TLS.
(define requests
  (vector
    (lambda (i) (http-request client "GET" (url "/hello")))
    (lambda (i) (http-request client "POST" (url "/echo") '(("x-n" . "1")) (string->utf8 (number->string i))))
    (lambda (i) (http-request client "PUT" (url "/echo") '() (open-bytevector-input-port (make-bytevector 1000 1))))
    (lambda (i) (call-with-http-response client "GET" (url "/chunked") (lambda (r p) (get-bytevector-all p))))
    (lambda (i) (call-with-http-response client "GET" (url "/files/large.bin") (lambda (r p) (get-bytevector-n p 4))))
    (lambda (i)
      (guard (c [(http-status-error? c) #t])
        (http-request client "GET" (url "/status/404") '() #f (http-options [fail-on-error #t]))))
    (lambda (i) (guard (c [(http-error? c) #t]) (http-request client "GET" "http://127.0.0.1:1/")))
    (lambda (i)
      (let ([canceller (make-http-canceller)])
        (http-cancel! canceller)
        (guard (c [(http-cancelled? c) #t])
          (http-request client "GET" (url "/hello") '() #f (http-options [canceller canceller])))))
    (lambda (i) (http-request client "GET" (url "/redirect/2")))
    (lambda (i) (http-request client "GET" (url "/gzip")))
    (lambda (i) (http-request client "GET" (origin-url base 'https "/hello") '() #f tls))))

(define (run! n)
  (do ([i 0 (fx+ i 1)]) ((fx= i n))
    ((vector-ref requests (fxmod i (vector-length requests))) i)))

(test "memory stays flat over 10,000 requests"
  (run! 2000)
  (let-values ([(c-before scheme-before) (in-use)])
    (run! 10000)
    (let-values ([(c-after scheme-after) (in-use)])
      (unless (and (< (- c-after c-before) (* 128 1024)) (< (- scheme-after scheme-before) (* 512 1024)))
        (printf "C heap ~a to ~a bytes, Scheme heap ~a to ~a bytes\n"
          c-before c-after scheme-before scheme-after))
      (check (< (- c-after c-before) (* 128 1024)))
      (check (< (- scheme-after scheme-before) (* 512 1024))))))

(http-client-close! client)
(origin-stop! server)
