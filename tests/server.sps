(import (chezscheme) (h2o))

(define http-port (string->number (car (command-line-arguments))))
(define https-port (+ http-port 1))
(define address-port (+ http-port 2))
(define directory (cadr (command-line-arguments)))

(define clock-gettime (foreign-procedure "clock_gettime" (int u8*) int))
(define clock-monotonic (if (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx)) 6 1))

;; The client reads the same clock, so an event's delay is the client's
;; reading less the one the event carries.
(define (monotonic-ns)
  (let ([ts (make-bytevector 16)])
    (clock-gettime clock-monotonic ts)
    (+ (* (bytevector-s64-native-ref ts 0) 1000000000) (bytevector-s64-native-ref ts 8))))

(define (hello request)
  (response 200 '(("content-type" . "text/plain")) "hello, world\n"))

(define (query-number request name default)
  (let ([entry (and (request-query request) (assoc name (query->alist (request-query request))))])
    (if entry (string->number (cdr entry)) default)))

;; About 120 bytes an event, as a token event from a language model's API.
(define padding (make-string 80 #\x))

(define (events request)
  (let ([n (query-number request "n" 100)]
        [gap (query-number request "gap" 1000)]
        [stream (make-stream)])
    (fork-thread
      (lambda ()
        (let loop ([i 0])
          (when (< i n)
            (unless (or (= gap 0) (= i 0)) (sleep (make-time 'time-duration (* gap 1000) 0)))
            (stream-send! stream (format "data: ~a ~a ~a\n\n" i (monotonic-ns) padding))
            (loop (+ i 1))))
        (stream-close! stream)))
    (stream-response 200 '(("content-type" . "text/event-stream")) stream)))

(define (tls port name)
  (https-listener "127.0.0.1" port (format "tests/tls/~a.pem" name) (format "tests/tls/~a-key.pem" name)))

(define server
  (start-server
    (list (http-listener "127.0.0.1" http-port) (tls https-port "localhost") (tls address-port "address"))
    (list (make-host '("localhost")
            (list (route "/hello" (loop-handler hello))
                  (route "/events" (loop-handler events))
                  (route "/files" (files directory)))))
    (server-options [workers 4] [max-stream-buffer 100000000])))

(printf "ready\n")
(flush-output-port (current-output-port))
(get-line (current-input-port))
(server-stop! server)
