(import (chezscheme) (libcurl))

(define arguments (command-line-arguments))
(define secure? (string=? (car arguments) "https"))
(define mode (cadr arguments))
(define port (string->number (caddr arguments)))

(define tls (http-options [ca-file "tests/tls/ca.pem"]))
(define (new-client) (if secure? (make-http-client tls) (make-http-client)))
(define base-url
  (if secure? (format "https://localhost:~a" (+ port 1)) (format "http://127.0.0.1:~a" port)))

(define clock-gettime (foreign-procedure "clock_gettime" (int u8*) int))
(define clock-monotonic (if (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx)) 6 1))

(define (monotonic-ns)
  (let ([ts (make-bytevector 16)])
    (clock-gettime clock-monotonic ts)
    (+ (* (bytevector-s64-native-ref ts 0) 1000000000) (bytevector-s64-native-ref ts 8))))

(define getpid (foreign-procedure "getpid" () int))

(define (resident-mb)
  (let-values ([(to from errors pid)
                (open-process-ports (format "ps -o rss= -p ~a" (getpid)) (buffer-mode block)
                  (native-transcoder))])
    (close-port to)
    (let ([kb (string->number (list->string (filter char-numeric? (string->list (get-string-all from)))))])
      (close-port from)
      (close-port errors)
      (round (/ kb 1024.)))))

(define (percentile samples p)
  (let ([v (list->vector (sort < samples))])
    (vector-ref v (min (- (vector-length v) 1) (exact (floor (* p (vector-length v))))))))

(define (us ns) (/ (round (/ ns 100.)) 10.))
(define (ms ns) (/ (round (/ ns 10000.)) 100.))

(define (report . fields)
  (printf "~a ~a~{ ~a~}\n" (car arguments) mode fields)
  (flush-output-port (current-output-port)))

(define (check-ok response)
  (unless (= 200 (http-response-status response))
    (errorf 'bench "status ~a" (http-response-status response))))

(define (latency client n url headers)
  (do ([i 0 (fx+ i 1)]) ((fx= i (quotient n 10)))
    (check-ok (http-request client "GET" url headers #f #f)))
  (let loop ([i 0] [samples '()])
    (if (fx= i n)
        (report (format "median-us=~a" (us (percentile samples .5)))
          (format "p99-us=~a" (us (percentile samples .99))))
        (let* ([start (monotonic-ns)]
               [r (http-request client "GET" url headers #f #f)]
               [end (monotonic-ns)])
          (check-ok r)
          (loop (fx+ i 1) (cons (- end start) samples))))))

;; The first request of a client runs on the client's new thread, whose
;; first TLS handshake costs more than later ones.
(define (new-clients n)
  (let ([url (format "https://127.0.0.1:~a/hello" (+ port 2))])
    (let loop ([i 0] [samples '()])
      (if (fx= i n)
          (report (format "median-us=~a" (us (percentile samples .5)))
            (format "p99-us=~a" (us (percentile samples .99))))
          (let* ([client (make-http-client tls)]
                 [start (monotonic-ns)]
                 [r (http-request client "GET" url)]
                 [end (monotonic-ns)])
            (http-client-close! client)
            (check-ok r)
            (loop (fx+ i 1) (if (fx< i (quotient n 10)) samples (cons (- end start) samples))))))))

(define big-size (* 100 1024 1024))

(define (big client whole?)
  (let ([url (string-append base-url "/files/big.bin")] [buffer (make-bytevector 65536)])
    (let loop ([i 0] [samples '()])
      (if (fx= i 5)
          (let ([median (percentile samples .5)])
            (report (format "median-ms=~a" (ms median))
              (format "MB/s=~a" (round (/ big-size 1.048576 (/ median 1000.))))
              (format "rss-mb=~a" (resident-mb))))
          (let* ([start (monotonic-ns)]
                 [bytes (if whole?
                            (bytevector-length (http-response-body (http-request client "GET" url '() #f #f)))
                            (call-with-http-response client "GET" url '() #f #f
                              (lambda (r port)
                                (let count ([total 0])
                                  (let ([n (get-bytevector-some! port buffer 0 65536)])
                                    (if (eof-object? n) total (count (+ total n))))))))]
                 [end (monotonic-ns)])
            (unless (= bytes big-size) (errorf 'bench "~a bytes" bytes))
            (loop (fx+ i 1) (cons (- end start) samples)))))))

(define (event-times text)
  (let loop ([start 0] [times '()])
    (let find ([i start])
      (cond
        [(> (+ i 2) (string-length text))
         (values (reverse times) (substring text start (string-length text)))]
        [(and (char=? (string-ref text i) #\newline) (char=? (string-ref text (+ i 1)) #\newline))
         (let* ([a (let skip ([j (+ start 6)]) (if (char=? (string-ref text j) #\space) (+ j 1) (skip (+ j 1))))]
                [b (let skip ([j a]) (if (char=? (string-ref text j) #\space) j (skip (+ j 1))))])
           (loop (+ i 2) (cons (string->number (substring text a b)) times)))]
        [else (find (+ i 1))]))))

(define (events client n gap)
  (let ([url (format "~a/events?n=~a&gap=~a" base-url n gap)] [buffer (make-bytevector 65536)])
    (let ([start (monotonic-ns)])
      (call-with-http-response client "GET" url '() #f #f
        (lambda (r port)
          (let loop ([first #f] [pieces 0] [count 0] [delays '()] [pending ""])
            (let ([k (get-bytevector-some! port buffer 0 65536)])
              (if (eof-object? k)
                  (let ([total (- (monotonic-ns) start)])
                    (unless (= count n) (errorf 'bench "~a events" count))
                    (report (format "gap-us=~a" gap) (format "pieces=~a" pieces)
                      (format "first-us=~a" (us first))
                      (format "delay-median-us=~a" (us (percentile delays .5)))
                      (format "delay-p99-us=~a" (us (percentile delays .99)))
                      (format "total-ms=~a" (ms total))))
                  (let ([now (monotonic-ns)] [text (make-bytevector k)])
                    (bytevector-copy! buffer 0 text 0 k)
                    (let-values ([(times rest) (event-times (string-append pending (utf8->string text)))])
                      (loop (or first (- now start)) (+ pieces 1) (+ count (length times))
                        (append (map (lambda (t) (- now t)) times) delays) rest)))))))))))

;; The threads wait for the first round before it is timed, so that it
;; measures opening the connections, not starting the threads.
(define (concurrent client n rounds)
  (let ([url (string-append base-url "/hello")] [mutex (make-mutex)] [started (make-condition)]
        [finished (make-condition)] [round 0] [done 0] [waiting 0])
    (for-each
      (lambda (i)
        (fork-thread
          (lambda ()
            (let loop ([seen 0])
              (let ([r (with-mutex mutex
                         (when (= seen 0)
                           (set! waiting (+ waiting 1))
                           (condition-signal finished))
                         (let wait () (when (= round seen) (condition-wait started mutex) (wait)))
                         round)])
                (unless (< r 0)
                  (check-ok (http-request client "GET" url '() #f #f))
                  (with-mutex mutex
                    (set! done (+ done 1))
                    (when (= done n) (condition-signal finished)))
                  (loop r)))))))
      (iota n))
    (with-mutex mutex
      (let wait () (when (< waiting n) (condition-wait finished mutex) (wait))))
    (let loop ([i 0] [samples '()])
      (if (fx= i rounds)
          (begin
            (with-mutex mutex (set! round -1) (condition-broadcast started))
            (let ([times (reverse samples)])
              (report (format "first-ms=~a" (ms (car times)))
                (format "median-ms=~a" (ms (percentile (cdr times) .5)))
                (format "p99-ms=~a" (ms (percentile (cdr times) .99))))))
          (let ([start (monotonic-ns)])
            (with-mutex mutex
              (set! done 0)
              (set! round (+ i 1))
              (condition-broadcast started)
              (let wait () (when (< done n) (condition-wait finished mutex) (wait))))
            (loop (fx+ i 1) (cons (- (monotonic-ns) start) samples)))))))

;; Loading the libraries leaves garbage whose first collection would land
;; in a measured request.
(collect (collect-maximum-generation))

(let ([client (new-client)])
  (cond
    [(string=? mode "latency-reused") (latency client 2000 (string-append base-url "/hello") '())]
    [(string=? mode "latency-reconnect")
     (latency client 500 (string-append base-url "/hello") '(("connection" . "close")))]
    ;; A server that keeps no sessions makes every handshake a full one.
    [(string=? mode "latency-handshake")
     (latency client 500 (format "https://127.0.0.1:~a/hello" (+ port 3)) '())]
    [(string=? mode "new-client") (new-clients 500)]
    [(string=? mode "big-whole") (big client #t)]
    [(string=? mode "big-stream") (big client #f)]
    [(string=? mode "events") (events client 1000 1000) (events client 10000 0)]
    [(string=? mode "concurrent") (concurrent client 100 21)]
    [else (errorf 'bench "unknown mode ~a" mode)])
  (http-client-close! client))
