(import (chezscheme) (libcurl))

;; Each case is (id mode method url headers body options): mode is whole or
;; stream; body is #f, (bytes text), (port text) or (port-length text); options
;; is an alist of http-options and cancel-after, the milliseconds after which
;; a canceller fires. Each result is a line of
;; (id status headers url body? error milliseconds), and the body a file.
(define cases-file (car (command-line-arguments)))
(define out-dir (cadr (command-line-arguments)))

(define utf-8 (make-transcoder (utf-8-codec) (eol-style none)))

(define (now-ms)
  (let ([t (current-time 'time-monotonic)])
    (+ (* (time-second t) 1000) (quotient (time-nanosecond t) 1000000))))

(define (sleep-ms ms)
  (sleep (make-time 'time-duration (* (modulo ms 1000) 1000000) (quotient ms 1000))))

(define (get alist name default)
  (cond [(assq name alist) => cdr] [else default]))

(define (options-of alist canceller)
  (http-options
    [connect-timeout (get alist 'connect-timeout 30000)]
    [timeout (get alist 'timeout #f)]
    [idle-timeout (get alist 'idle-timeout #f)]
    [max-redirects (get alist 'max-redirects 10)]
    [fail-on-error (get alist 'fail-on-error #f)]
    [resume-from (get alist 'resume-from #f)]
    [decompress (get alist 'decompress #t)]
    [ca-file (get alist 'ca-file #f)]
    [no-proxy (get alist 'no-proxy #f)]
    [canceller canceller]))

(define (body-bytes spec)
  (let ([text (cadr spec)])
    (if (and (fx> (string-length text) 0) (char=? (string-ref text 0) #\*))
        (make-bytevector (string->number (substring text 1 (string-length text))) 117)
        (string->utf8 text))))

(define (body-of spec)
  (cond
    [(not spec) #f]
    [(eq? (car spec) 'bytes) (body-bytes spec)]
    [else (open-bytevector-input-port (body-bytes spec))]))

(define (headers-of spec headers)
  (if (and spec (eq? (car spec) 'port-length))
      (cons (cons "Content-Length" (number->string (bytevector-length (body-bytes spec)))) headers)
      headers))

(define (error-of c)
  (cond
    [(http-status-error? c) (list 'status-error (http-error-code c) (message-of c))]
    [(http-timeout? c) (list 'timeout (http-error-code c) (message-of c))]
    [(http-cancelled? c) (list 'cancelled (http-error-code c) (message-of c))]
    [(http-error? c) (list 'error (http-error-code c) (message-of c))]
    [(assertion-violation? c) (list 'assertion #f (message-of c))]
    [else (list 'other #f (message-of c))]))

(define (message-of c)
  (call-with-string-output-port (lambda (p) (display-condition c p))))

(define (write-body! id bytes)
  (call-with-port (open-file-output-port (format "~a/~a.body" out-dir id) (file-options no-fail))
    (lambda (p) (put-bytevector p bytes))))

(define client (make-http-client))

(define (run-case c out)
  (let* ([id (list-ref c 0)] [mode (list-ref c 1)] [method (list-ref c 2)] [url (list-ref c 3)]
         [headers (headers-of (list-ref c 5) (list-ref c 4))] [body (body-of (list-ref c 5))]
         [alist (list-ref c 6)]
         [canceller (and (assq 'cancel-after alist) (make-http-canceller))]
         [options (options-of alist canceller)]
         [start (now-ms)]
         [status #f] [response-headers '()] [response-url #f] [received #f])
    (define (take! r)
      (set! status (http-response-status r))
      (set! response-headers (http-response-headers r))
      (set! response-url (http-response-url r)))
    (when canceller
      (fork-thread (lambda () (sleep-ms (cdr (assq 'cancel-after alist))) (http-cancel! canceller))))
    (let ([failure
           (guard (e [#t (when (http-status-error? e)
                           (take! (http-status-error-response e))
                           (set! received (http-response-body (http-status-error-response e))))
                         (error-of e)])
             (case mode
               [(whole)
                (let ([r (http-request client method url headers body options)])
                  (take! r)
                  (set! received (http-response-body r)))]
               [(stream)
                (call-with-http-response client method url headers body options
                  (lambda (r port)
                    (take! r)
                    (let-values ([(out extract) (open-bytevector-output-port)])
                      (guard (e [#t (set! received (extract)) (raise e)])
                        (let loop ()
                          (let ([b (get-bytevector-some port)])
                            (unless (eof-object? b) (put-bytevector out b) (loop))))
                        (set! received (extract))))))])
             #f)])
      (when received (write-body! id received))
      (write (list id status response-headers response-url (and received #t) failure (- (now-ms) start))
        out)
      (newline out)
      (flush-output-port out))))

(let ([cases (call-with-port (open-file-input-port cases-file (file-options) (buffer-mode block) utf-8)
               (lambda (p)
                 (let loop ([acc '()])
                   (let ([x (read p)]) (if (eof-object? x) (reverse acc) (loop (cons x acc)))))))])
  (call-with-port (open-file-output-port (format "~a/results.ss" out-dir) (file-options no-fail)
                    (buffer-mode block) utf-8)
    (lambda (out) (for-each (lambda (c) (run-case c out)) cases))))
(http-client-close! client)
