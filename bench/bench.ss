(define scheme (car (command-line-arguments)))
(define dependencies (cadr (command-line-arguments)))
(define port (caddr (command-line-arguments)))
(define directory "build/bench")
(define runs 3)

(define (libdirs level) (format "src::build/o~a/src:~a" level dependencies))

(define (lines-of port)
  (let loop ([lines '()])
    (let ([line (get-line port)])
      (if (eof-object? line) (reverse lines) (loop (cons line lines))))))

(define (run-client level protocol mode)
  (let-values ([(to from errors pid)
                (open-process-ports
                  (format "~a --libdirs '~a' --program build/o~a/bench/client.so ~a ~a ~a"
                    scheme (libdirs level) level protocol mode port)
                  (buffer-mode block) (native-transcoder))])
    (close-port to)
    (let ([lines (lines-of from)] [problems (get-string-all errors)])
      (close-port from)
      (close-port errors)
      (unless (eof-object? problems) (display problems (current-error-port)))
      lines)))

(define (parse line)
  (let ([words (let split ([chars (string->list line)] [word '()] [words '()])
                 (cond
                   [(null? chars) (reverse (if (null? word) words (cons (list->string (reverse word)) words)))]
                   [(char=? (car chars) #\space)
                    (split (cdr chars) '() (if (null? word) words (cons (list->string (reverse word)) words)))]
                   [else (split (cdr chars) (cons (car chars) word) words)]))])
    (let ([fields (map (lambda (w)
                         (let ([i (let find ([i 0]) (if (char=? (string-ref w i) #\=) i (find (+ i 1))))])
                           (cons (substring w 0 i) (substring w (+ i 1) (string-length w)))))
                       (cddr words))])
      (cons (format "~a ~a~a" (car words) (cadr words)
              (if (string=? (caar fields) "gap-us") (format " gap ~a" (cdar fields)) ""))
            (if (string=? (caar fields) "gap-us") (cdr fields) fields)))))

(define (median values)
  (list-ref (sort < values) (quotient (length values) 2)))

(define cases
  (append
    (map (lambda (mode) (cons 'http mode))
      '("latency-reused" "latency-reconnect" "big-whole" "big-stream" "events" "concurrent"))
    (map (lambda (mode) (cons 'https mode))
      '("latency-reused" "latency-reconnect" "latency-handshake" "new-client" "big-whole"
        "big-stream" "events" "concurrent"))))

(define (measure level)
  (let ([rows (make-hashtable string-hash string=?)] [order '()])
    (do ([r 0 (+ r 1)]) ((= r runs))
      (for-each
        (lambda (c)
          (for-each
            (lambda (line)
              (let ([row (parse line)])
                (unless (hashtable-contains? rows (car row)) (set! order (cons (car row) order)))
                (hashtable-update! rows (car row) (lambda (runs) (cons (cdr row) runs)) '())))
            (run-client level (car c) (cdr c))))
        cases))
    (map (lambda (key)
           (let ([samples (hashtable-ref rows key '())])
             (cons key
               (map (lambda (field)
                      (cons field (median (map (lambda (s) (string->number (cdr (assoc field s)))) samples))))
                    (map car (car samples))))))
         (reverse order))))

(system (format "mkdir -p ~a/files && test -f ~a/files/big.bin || head -c 104857600 /dev/urandom > ~a/files/big.bin"
          directory directory directory))

(define-values (server-in server-out server-errors server-pid)
  (open-process-ports
    (format "exec ~a --libdirs '~a' --program build/o2/tests/server.so ~a ~a/files"
      scheme (libdirs 2) port directory)
    (buffer-mode block) (native-transcoder)))
(unless (equal? (get-line server-out) "ready")
  (errorf 'bench "the server did not start: ~a" (get-string-all server-errors)))

(system (format "mkdir -p ~a/www && printf 'hello, world\\n' > ~a/www/hello" directory directory))

;; openssl's test server keeps no sessions with these flags, so that every
;; handshake is a full one.
(define-values (handshake-in handshake-out handshake-errors handshake-pid)
  (open-process-ports
    (format "cd ~a/www && exec openssl s_server -quiet -accept 127.0.0.1:~a -cert ~a/tests/tls/address.pem -key ~a/tests/tls/address-key.pem -no_cache -no_ticket -WWW"
      directory (+ (string->number port) 3) (current-directory) (current-directory))
    (buffer-mode block) (native-transcoder)))

(define o2 (measure 2))
(define o3 (measure 3))
(close-port server-in)
(get-string-all server-out)
(system (format "kill ~a" handshake-pid))

(printf "| measurement | optimize-level 2 | optimize-level 3 |\n|---|---|---|\n")
(for-each
  (lambda (a b)
    (printf "| ~a | ~{~a ~}| ~{~a ~}|\n" (car a)
      (map (lambda (f) (format "~a=~a" (car f) (cdr f))) (cdr a))
      (map (lambda (f) (format "~a=~a" (car f) (cdr f))) (cdr b))))
  o2 o3)
