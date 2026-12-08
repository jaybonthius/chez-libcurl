(import (chezscheme) (test) (libcurl) (origin))

(define base 18740)
(define server (start-origin base))
(define client (make-http-client))
(define (url path) (origin-url base 'http path))

(define (write-file! name bytes)
  (call-with-port (open-file-output-port (string-append scratch-directory "/files/" name)
                    (file-options no-fail))
    (lambda (port) (put-bytevector port bytes))))

(define (pattern n)
  (let ([bytes (make-bytevector n)])
    (do ([i 0 (fx+ i 1)]) ((fx= i n) bytes)
      (bytevector-u8-set! bytes i (fxand (fx* i 7) 255)))))

(define large (pattern (* 64 1024 1024)))
(write-file! "large.bin" large)

(test "a large body"
  (let ([r (http-request client "GET" (url "/files/large.bin"))])
    (check-equal? 200 (http-response-status r))
    (check (bytevector=? large (http-response-body r)))))

(test "resuming a partial download"
  (let* ([from (- (bytevector-length large) 1000000)]
         [r (http-request client "GET" (url "/files/large.bin") '() #f
              (http-options [resume-from from]))])
    (check-equal? 206 (http-response-status r))
    (check-equal? (format "bytes ~a-~a/~a" from (- (bytevector-length large) 1) (bytevector-length large))
      (http-response-header r "content-range"))
    (let ([expected (make-bytevector 1000000)])
      (bytevector-copy! large from expected 0 1000000)
      (check (bytevector=? expected (http-response-body r))))))

(test "resuming a download already complete"
  (let ([r (http-request client "GET" (url "/files/large.bin") '() #f
             (http-options [resume-from (bytevector-length large)] [fail-on-error #t]))])
    (check-equal? 416 (http-response-status r)))
  (check (http-status-error?
           (guard (c [#t c])
             (http-request client "GET" (url "/status/416") '() #f (http-options [fail-on-error #t]))))))

(test "an error status answering a resume is the failure with fail-on-error, whole or streamed"
  (define (failure thunk) (guard (c [#t c]) (thunk)))
  (for-each
    (lambda (c)
      (check (http-status-error? c))
      (check-equal? 404 (and (http-status-error? c) (http-response-status (http-status-error-response c)))))
    (list (failure (lambda ()
                     (http-request client "GET" (url "/files/missing.bin") '() #f
                       (http-options [resume-from 5] [fail-on-error #t]))))
          (failure (lambda ()
                     (call-with-http-response client "GET" (url "/files/missing.bin") '() #f
                       (http-options [resume-from 5] [fail-on-error #t])
                       (lambda (r p) 'received)))))))

(test "a request that sends a body cannot resume"
  (let ([options (http-options [resume-from 5])])
    (for-each
      (lambda (method body)
        (check-raises assertion-violation?
          (http-request client method (url "/echo") '() body options))
        (check-raises assertion-violation?
          (call-with-http-response client method (url "/echo") '() body options
            (lambda (r port) 'received))))
      '("POST" "POST" "GET" "PUT" "PATCH" "DELETE")
      (list (string->utf8 "data") #f (string->utf8 "data") #f #f (string->utf8 "data")))))

(test "resume-from 0 is no resume, so a 416 fails with fail-on-error"
  (check-equal? #f
    (http-response-header
      (http-request client "GET" (url "/echo") '() #f (http-options [resume-from 0]))
      "x-request-range"))
  (check (http-status-error?
           (guard (c [#t c])
             (http-request client "GET" (url "/status/416") '() #f
               (http-options [resume-from 0] [fail-on-error #t]))))))

(test "resuming from a server without ranges fails"
  (check (http-error?
           (guard (c [#t c])
             (http-request client "GET" (url "/no-range") '() #f (http-options [resume-from 5]))))))

(test "gzip, brotli and zstd"
  (for-each
    (lambda (encoding)
      (let ([r (http-request client "GET" (url (string-append "/" encoding)))])
        (check-equal? encoding (http-response-header r "content-encoding"))
        (check-equal? compressible-text (utf8->string (http-response-body r)))))
    '("gzip" "br" "zstd")))

(test "decompression can be turned off"
  (let ([r (http-request client "GET" (url "/gzip") '(("accept-encoding" . "gzip")) #f
             (http-options [decompress #f]))])
    (check-equal? "gzip" (http-response-header r "content-encoding"))
    (check-equal? (bytevector #x1f #x8b)
      (let ([b (make-bytevector 2)]) (bytevector-copy! (http-response-body r) 0 b 0 2) b)))
  (let ([r (http-request client "GET" (url "/gzip") '() #f (http-options [decompress #f]))])
    (check-equal? #f (http-response-header r "content-encoding"))
    (check-equal? compressible-text (utf8->string (http-response-body r)))))

(test "a compressed body streamed"
  (check-equal? compressible-text
    (call-with-http-response client "GET" (url "/zstd")
      (lambda (r port) (utf8->string (get-bytevector-all port))))))

(test "an empty body"
  (write-file! "empty" (make-bytevector 0))
  (check-equal? (make-bytevector 0)
    (http-response-body (http-request client "GET" (url "/files/empty"))))
  (check (eof-object?
           (call-with-http-response client "GET" (url "/files/empty")
             (lambda (r port) (get-bytevector-all port))))))

(http-client-close! client)
(origin-stop! server)
