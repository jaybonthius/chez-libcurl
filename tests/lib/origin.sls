(library (origin)
  (export start-origin origin-stop! start-server-process server-process-stop! origin-url scratch-directory compressible-text sleep-ms now-ms)
  (import (chezscheme) (h2o))

  (define (origin-url base kind path)
    (case kind
      [(http) (format "http://127.0.0.1:~a~a" base path)]
      [(https) (format "https://localhost:~a~a" (+ base 1) path)]
      [(wrong-host) (format "https://localhost:~a~a" (+ base 2) path)]
      [(expired) (format "https://localhost:~a~a" (+ base 3) path)]
      [(address) (format "https://127.0.0.1:~a~a" (+ base 4) path)]))

  (define scratch-directory
    (let ([dir (format "build/tests/~a" (path-root (path-last (car (command-line)))))])
      (system (format "rm -rf '~a' && mkdir -p '~a/files'" dir dir))
      dir))

  (define (sleep-ms ms)
    (sleep (make-time 'time-duration (* (modulo ms 1000) 1000000) (quotient ms 1000))))

  (define (now-ms)
    (let ([t (current-time 'time-monotonic)])
      (+ (* (time-second t) 1000) (quotient (time-nanosecond t) 1000000))))

  (define compressible-text
    (call-with-string-output-port
      (lambda (port)
        (do ([i 0 (fx+ i 1)]) ((fx= i 500))
          (fprintf port "line ~a of a body that compresses well\n" i)))))

  (define (query-number request name default)
    (let* ([query (request-query request)]
           [entry (and query (assoc name (query->alist query)))])
      (if entry (string->number (cdr entry)) default)))

  (define (path-number request prefix)
    (string->number
      (substring (request-path request) (string-length prefix)
        (string-length (request-path request)))))

  (define (hello request)
    (response 200 '(("content-type" . "text/plain")) "hello, world\n"))

  (define (echo request)
    (response 200
      (cons (cons "x-method" (request-method request))
            (map (lambda (h) (cons (string-append "x-request-" (car h)) (cdr h)))
                 (request-headers request)))
      (request-body request)))

  (define (status request)
    (let ([code (path-number request "/status/")])
      (response code '(("content-type" . "text/plain")) (format "status ~a\n" code))))

  (define (redirect request)
    (let ([n (path-number request "/redirect/")])
      (if (= n 0)
          (response 200 '() "redirected\n")
          (response 302 (list (cons "location" (format "/redirect/~a" (- n 1)))) ""))))

  (define (redirect-to-echo code)
    (lambda (request)
      (response code '(("location" . "/echo")) "")))

  (define (cookie request)
    (response 302 '(("location" . "/echo") ("set-cookie" . "session=abc; Path=/")) ""))

  (define (chunked request)
    (let ([stream (make-stream)])
      (for-each (lambda (part) (stream-send! stream part)) '("one " "two " "three"))
      (stream-close! stream)
      (stream-response 200 '(("content-type" . "text/plain")) stream)))

  (define (events request)
    (let ([n (query-number request "n" 3)]
          [gap (query-number request "gap" 10)]
          [stream (make-stream)])
      (fork-thread
        (lambda ()
          (let loop ([i 0])
            (when (< i n)
              (unless (= i 0) (sleep-ms gap))
              (stream-send! stream (format "data: event ~a\n\n" i))
              (loop (+ i 1))))
          (stream-close! stream)))
      (stream-response 200 '(("content-type" . "text/event-stream")) stream)))

  (define (hang request)
    (let ([stream (make-stream)])
      (stream-send! stream "data: first\n\n")
      (stream-response 200 '(("content-type" . "text/event-stream")) stream)))

  (define (late request)
    (let ([stream (make-stream)])
      (fork-thread
        (lambda ()
          (sleep-ms (query-number request "ms" 1000))
          (stream-send! stream "data: late\n\n")
          (stream-close! stream)))
      (stream-response 200 '(("content-type" . "text/event-stream")) stream)))

  (define (late-error request)
    (let ([stream (make-stream)])
      (fork-thread
        (lambda ()
          (sleep-ms 200)
          (stream-send! stream "{\"error\": \"overloaded\"}")
          (stream-close! stream)))
      (stream-response 529 '(("content-type" . "application/json")) stream)))

  (define (slow request)
    (sleep-ms (query-number request "ms" 1000))
    (response 200 '() "slow\n"))

  (define (slow-redirect request)
    (let ([n (path-number request "/slow-redirect/")])
      (sleep-ms 300)
      (if (= n 0)
          (response 200 '() "redirected\n")
          (response 302 (list (cons "location" (format "/slow-redirect/~a" (- n 1)))) ""))))

  (define (error-stall request)
    (let ([stream (make-stream)])
      (stream-send! stream "partial error")
      (stream-response 500 '(("content-type" . "text/plain")) stream)))

  (define (no-range request)
    (response 200 '() "0123456789"))

  (define (text request)
    (response 200 '(("content-type" . "text/plain")) compressible-text))

  (define (start-origin base)
    (let ([tls (lambda (port name)
                 (https-listener "127.0.0.1" port (format "tests/tls/~a.pem" name)
                   (format "tests/tls/~a-key.pem" name)))])
      (start-server
        (list (http-listener "127.0.0.1" base)
              (tls (+ base 1) "localhost")
              (tls (+ base 2) "wrong-host")
              (tls (+ base 3) "expired")
              (tls (+ base 4) "address"))
        (list (make-host '("localhost")
                (list (route "/hello" (loop-handler hello))
                      (route "/echo" (handler echo))
                      (route "/status/" (loop-handler status))
                      (route "/redirect/" (loop-handler redirect))
                      (route "/moved" (loop-handler (redirect-to-echo 301)))
                      (route "/found" (loop-handler (redirect-to-echo 302)))
                      (route "/see-other" (loop-handler (redirect-to-echo 303)))
                      (route "/temporary" (loop-handler (redirect-to-echo 307)))
                      (route "/permanent" (loop-handler (redirect-to-echo 308)))
                      (route "/cookie" (loop-handler cookie))
                      (route "/chunked" (loop-handler chunked))
                      (route "/events" (loop-handler events))
                      (route "/hang" (loop-handler hang))
                      (route "/slow" (handler slow))
                      (route "/late-error" (loop-handler late-error))
                      (route "/late" (loop-handler late))
                      (route "/redirect-late" (loop-handler (lambda (r) (response 302 '(("location" . "/late?ms=500")) ""))))
                      (route "/slow-redirect/" (handler slow-redirect))
                      (route "/error-stall" (loop-handler error-stall))
                      (route "/no-range" (loop-handler no-range))
                      (route "/gzip" (loop-handler text) (compress (encodings gzip)))
                      (route "/br" (loop-handler text) (compress (encodings br)))
                      (route "/zstd" (loop-handler text) (compress (encodings zstd)))
                      (route "/files" (files (string-append scratch-directory "/files")))))))))

  (define (origin-stop! server) (server-stop! server))

  ;; A server in another process answers several times faster than one
  ;; sharing the client's process, which some faults need to show.
  (define (start-server-process base)
    (let-values ([(to from errors pid)
                  (open-process-ports
                    (format "exec ~a ~a ~a/files" (getenv "SERVER") base scratch-directory)
                    (buffer-mode block) (native-transcoder))])
      (unless (equal? (get-line from) "ready")
        (errorf 'start-server-process "the server did not start: ~a" (get-string-all errors)))
      (list to from errors)))

  (define (server-process-stop! ports)
    (close-port (car ports))
    (get-string-all (cadr ports))
    (close-port (cadr ports))
    (close-port (caddr ports))))
