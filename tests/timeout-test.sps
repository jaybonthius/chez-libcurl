(import (chezscheme) (test) (libcurl) (origin))

(define base 18730)
(define server (start-origin base))
(define client (make-http-client))
(define (url path) (origin-url base 'http path))

(define (elapsed-ms thunk)
  (let ([start (now-ms)])
    (thunk)
    (- (now-ms) start)))

(test "a total timeout before the head"
  (let ([c #f])
    (let ([ms (elapsed-ms
                (lambda ()
                  (set! c (guard (c [#t c])
                            (http-request client "GET" (url "/slow?ms=3000") '() #f
                              (http-options [timeout 200]))))))])
      (check (http-timeout? c))
      (check (http-error? c))
      (check-equal? 'operation-timedout (http-error-code c))
      (check-equal? (url "/slow?ms=3000") (http-error-url c))
      (check (< ms 2000)))))

(test "a total timeout mid-body"
  (let ([c (guard (c [#t c])
             (call-with-http-response client "GET" (url "/hang") '() #f (http-options [timeout 300])
               (lambda (r port)
                 (get-bytevector-n port 13)
                 (get-bytevector-some port)
                 'not-timed-out)))])
    (check (http-timeout? c))))

(test "an idle timeout"
  (let* ([c #f]
         [ms (elapsed-ms
               (lambda ()
                 (set! c (guard (c [#t c])
                           (call-with-http-response client "GET" (url "/hang") '() #f
                             (http-options [idle-timeout 1000])
                             (lambda (r port)
                               (get-bytevector-n port 13)
                               (get-bytevector-some port)))))))])
    (check (http-timeout? c))
    (check-equal? #f (http-error-code c))
    (check-equal? "no data for 1000 ms" (condition-message c))
    (check (< 900 ms 2000)))
  (check-equal? 5
    (length
      (call-with-http-response client "GET" (url "/events?n=5&gap=300") '() #f
        (http-options [idle-timeout 1000])
        (lambda (r port)
          (let ([text (transcoded-port port (make-transcoder (utf-8-codec) (eol-style lf)))])
            (let loop ([events '()])
              (let ([line (get-line text)])
                (cond
                  [(eof-object? line) events]
                  [(string=? line "") (loop events)]
                  [else (loop (cons line events))])))))))))

(test "a request within its timeout"
  (check-equal? 200
    (http-response-status
      (http-request client "GET" (url "/slow?ms=50") '() #f (http-options [timeout 5000])))))

;; A listener with a backlog of zero that never accepts completes one
;; connection, then lets later attempts wait until they give up.
(define c-socket (foreign-procedure "socket" (int int int) int))
(define c-bind (foreign-procedure "bind" (int u8* int) int))
(define c-listen (foreign-procedure "listen" (int int) int))
(define c-close (foreign-procedure "close" (int) int))
(define c-setsockopt (foreign-procedure "setsockopt" (int int int u8* int) int))

(define (loopback-address port)
  (let ([address (make-bytevector 16 0)]
        [bsd? (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx))])
    (if bsd?
        (begin (bytevector-u8-set! address 0 16) (bytevector-u8-set! address 1 2))
        (bytevector-u16-native-set! address 0 2))
    (bytevector-u16-set! address 2 port (endianness big))
    (bytevector-u8-set! address 4 127)
    (bytevector-u8-set! address 7 1)
    address))

(test "a connect timeout"
  (let* ([port (+ base 9)]
         [bsd? (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx))]
         [fd (c-socket 2 1 0)])
    (c-setsockopt fd (if bsd? #xffff 1) (if bsd? 4 2) (bytevector 1 0 0 0) 4)
    (check-equal? 0 (c-bind fd (loopback-address port) 16))
    (check-equal? 0 (c-listen fd 0))
    (let ([first (fork-thread
                   (lambda ()
                     (guard (c [#t #f])
                       (http-request client "GET" (format "http://127.0.0.1:~a/" port) '() #f
                         (http-options [timeout 1500])))))])
      (sleep-ms 200)
      (let* ([c #f]
             [ms (elapsed-ms
                   (lambda ()
                     (set! c (guard (c [#t c])
                               (http-request client "GET" (format "http://127.0.0.1:~a/" port) '() #f
                                 (http-options [connect-timeout 300]))))))])
        (check (http-timeout? c))
        (check-equal? "Connection timed out after 300 milliseconds" (condition-message c))
        (check (< ms 1200)))
      (thread-join first))
    (c-close fd)))

(http-client-close! client)
(origin-stop! server)
