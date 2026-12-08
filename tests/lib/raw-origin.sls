(library (raw-origin)
  (export start-raw-origin raw-origin-stop! read-request-head request-content-length
          read-body-slowly! write-all!)
  (import (chezscheme))

  ;; A listener whose connections a test answers byte for byte, for what
  ;; chez-h2o will not send: a header value that is not UTF-8, or a body
  ;; read slowly enough that the client's sends outlast the system's buffers.
  (define bsd? (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx)))

  (define c-socket
    (begin
      (load-shared-object #f)
      (foreign-procedure "socket" (int int int) int)))
  (define c-setsockopt (foreign-procedure "setsockopt" (int int int u8* int) int))
  (define c-bind (foreign-procedure "bind" (int u8* int) int))
  (define c-listen (foreign-procedure "listen" (int int) int))
  (define c-accept (foreign-procedure "accept" (int uptr uptr) int))
  (define c-recv (foreign-procedure "recv" (int uptr size_t int) ssize_t))
  (define c-send (foreign-procedure "send" (int u8* size_t int) ssize_t))
  (define c-close (foreign-procedure "close" (int) int))
  ;; A wait blocks the thread, so a collection must not wait for it; the
  ;; entry it reads is foreign memory, which a collection does not move.
  (define c-poll (foreign-procedure __collect_safe "poll" (uptr unsigned-long int) int))

  ;; Linux signals a write to a closed connection unless told not to; BSD
  ;; has no such flag.
  (define msg-nosignal (if bsd? 0 #x4000))

  (define (loopback-address port)
    (let ([address (make-bytevector 16 0)])
      (if bsd?
          (begin (bytevector-u8-set! address 0 16) (bytevector-u8-set! address 1 2))
          (bytevector-u16-native-set! address 0 2))
      (bytevector-u16-set! address 2 port (endianness big))
      (bytevector-u8-set! address 4 127)
      (bytevector-u8-set! address 7 1)
      address))

  (define (readable? fd ms)
    (let ([entry (foreign-alloc 8)])
      (foreign-set! 'int entry 0 fd)
      (foreign-set! 'short entry 4 1)
      (foreign-set! 'short entry 6 0)
      (let ([n (c-poll entry 1 ms)])
        (foreign-free entry)
        (= n 1))))

  (define-record-type raw-origin
    (fields fd (mutable stopped?)))

  ;; serve is called with each connection's descriptor on a thread of its
  ;; own; the connection is closed when it returns.
  (define (start-raw-origin port serve)
    (let ([fd (c-socket 2 1 0)])
      (c-setsockopt fd (if bsd? #xffff 1) (if bsd? 4 2) (bytevector 1 0 0 0) 4)
      (unless (and (= 0 (c-bind fd (loopback-address port) 16)) (= 0 (c-listen fd 16)))
        (errorf 'start-raw-origin "cannot listen on port ~a" port))
      (let ([origin (make-raw-origin fd #f)])
        (fork-thread
          (lambda ()
            (let loop ()
              (unless (raw-origin-stopped? origin)
                (when (readable? fd 100)
                  (let ([connection (c-accept fd 0 0)])
                    (when (>= connection 0)
                      (fork-thread (lambda () (serve connection) (c-close connection))))))
                (loop)))
            (c-close fd)))
        origin)))

  (define (raw-origin-stop! origin) (raw-origin-stopped?-set! origin #t))

  (define (receive fd buffer n)
    (if (readable? fd 5000) (c-recv fd buffer n 0) 0))

  (define (read-request-head fd)
    (let ([buffer (foreign-alloc 1)])
      (let loop ([bytes '()])
        (let ([n (if (and (>= (length bytes) 4) (equal? (list-head bytes 4) '(10 13 10 13)))
                     0
                     (receive fd buffer 1))])
          (if (> n 0)
              (loop (cons (foreign-ref 'unsigned-8 buffer 0) bytes))
              (begin
                (foreign-free buffer)
                (utf8->string (u8-list->bytevector (reverse bytes)))))))))

  (define (request-content-length head)
    (let loop ([lines (head-lines head)])
      (cond
        [(null? lines) 0]
        [(and (> (string-length (car lines)) 15)
              (string-ci=? (substring (car lines) 0 15) "content-length:"))
         (string->number
           (list->string (remp char-whitespace? (list-tail (string->list (car lines)) 15))))]
        [else (loop (cdr lines))])))

  (define (head-lines head)
    (let loop ([chars (string->list head)] [line '()] [lines '()])
      (cond
        [(null? chars) (reverse lines)]
        [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) lines))]
        [(char=? (car chars) #\return) (loop (cdr chars) line lines)]
        [else (loop (cdr chars) (cons (car chars) line) lines)])))

  ;; Reads at most piece bytes every gap ms until length bytes have come.
  (define (read-body-slowly! fd length piece gap)
    (let ([buffer (foreign-alloc piece)])
      (let loop ([left length])
        (when (> left 0)
          (let ([n (receive fd buffer (min piece left))])
            (when (> n 0)
              (sleep (make-time 'time-duration (* gap 1000000) 0))
              (loop (- left n))))))
      (foreign-free buffer)))

  (define (write-all! fd bytes)
    (let loop ([start 0])
      (when (< start (bytevector-length bytes))
        (let ([rest (make-bytevector (- (bytevector-length bytes) start))])
          (bytevector-copy! bytes start rest 0 (bytevector-length rest))
          (let ([n (c-send fd rest (bytevector-length rest) msg-nosignal)])
            (when (> n 0) (loop (+ start n)))))))))
