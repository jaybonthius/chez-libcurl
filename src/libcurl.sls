(library (libcurl)
  (export
    make-http-client http-client? http-client-close!
    http-request call-with-http-response http-options

    http-response? http-response-status http-response-headers http-response-header
    http-response-body http-response-url

    make-http-canceller http-canceller? http-cancel!

    &http-error http-error? http-error-url
    &http-timeout http-timeout?
    &http-cancelled http-cancelled?
    &http-status-error http-status-error? http-status-error-response)
  (import (chezscheme) (libcurl layout) (libcurl ffi))

  (define-record-type http-response
    (nongenerative) (sealed #t)
    (fields status headers body url))

  (define (http-response-header response name)
    (unless (http-response? response)
      (assertion-violationf 'http-response-header "~s is not an HTTP response" response))
    (unless (string? name)
      (assertion-violationf 'http-response-header "~s is not a header name" name))
    (let ([header (assp (lambda (n) (string-ci=? n name)) (http-response-headers response))])
      (and header (cdr header))))

  (define-condition-type &http-error &i/o make-http-error http-error? (url http-error-url))
  (define-condition-type &http-timeout &http-error make-http-timeout http-timeout?)
  (define-condition-type &http-cancelled &http-error make-http-cancelled http-cancelled?)
  (define-condition-type &http-status-error &http-error make-http-status-error http-status-error?
    (response http-status-error-response))

  (define (failure make who url message)
    (condition (make url) (make-who-condition who) (make-message-condition message)))

  (define-record-type options
    (nongenerative) (sealed #t)
    (fields connect-timeout timeout max-redirects fail-on-error resume-from decompress ca-file
            canceller))

  (define (milliseconds? x) (and (fixnum? x) (fx> x 0)))
  (define (count? x) (and (fixnum? x) (fx>= x 0)))
  (define (text? x) (and (string? x) (not (string-index x #\nul))))

  (define (string-index s c)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length s)) #f]
        [(char=? (string-ref s i) c) i]
        [else (loop (fx+ i 1))])))

  (define default-options (make-options 30000 #f 10 #f #f #t #f #f))

  (define (option-value name value)
    (define (valid? ok?)
      (unless ok?
        (assertion-violationf 'http-options "~s is not a valid value for ~s" value name))
      value)
    (case name
      [(connect-timeout) (valid? (milliseconds? value))]
      [(timeout) (valid? (or (not value) (milliseconds? value)))]
      [(max-redirects) (valid? (count? value))]
      [(fail-on-error decompress) (valid? (boolean? value))]
      [(resume-from) (valid? (or (not value) (count? value)))]
      [(ca-file) (valid? (or (not value) (text? value)))]
      [(canceller) (valid? (or (not value) (http-canceller? value)))]))

  (define (build-options given)
    (define (pick name default)
      (cond [(assq name given) => (lambda (entry) (option-value name (cdr entry)))] [else default]))
    (let ([d default-options])
      (make-options
        (pick 'connect-timeout (options-connect-timeout d))
        (pick 'timeout (options-timeout d))
        (pick 'max-redirects (options-max-redirects d))
        (pick 'fail-on-error (options-fail-on-error d))
        (pick 'resume-from (options-resume-from d))
        (pick 'decompress (options-decompress d))
        (pick 'ca-file (options-ca-file d))
        (pick 'canceller (options-canceller d)))))

  (define-syntax http-options
    (lambda (x)
      (define names
        '(connect-timeout timeout max-redirects fail-on-error resume-from decompress ca-file
          canceller))
      (define (check-names given)
        (let loop ([given given] [seen '()])
          (unless (null? given)
            (let ([name (syntax->datum (car given))])
              (unless (memq name names)
                (syntax-violation 'http-options "unknown option" x (car given)))
              (when (memq name seen)
                (syntax-violation 'http-options "option given twice" x (car given)))
              (loop (cdr given) (cons name seen))))))
      (syntax-case x ()
        [(_ [name value] ...)
         (for-all identifier? #'(name ...))
         (begin
           (check-names #'(name ...))
           (with-syntax ([(temporary ...) (generate-temporaries #'(name ...))])
             #'(let* ([temporary value] ...)
                 (build-options (list (cons 'name temporary) ...)))))]
        [_ (syntax-violation 'http-options "expected (http-options [name value] ...)" x)])))

  (define-record-type (http-canceller make-http-canceller http-canceller?)
    (nongenerative) (sealed #t)
    (fields mutex (mutable cancelled?) (mutable transfers))
    (protocol (lambda (new) (lambda () (new (make-mutex) #f '())))))

  (define-record-type (http-client new-client http-client?)
    (nongenerative) (sealed #t)
    (fields multi mutex condition
            (mutable state) (mutable work) (mutable wake-sent?)
            (mutable write-entry) (mutable read-entry) (mutable callables)
            transfers))

  ;; libcurl forbids using an easy handle from two threads at once. The
  ;; caller's thread sets the handle up and, once start! has handed it off,
  ;; the loop thread alone uses and frees it. handed-off? is the caller's;
  ;; buffer, fill, paused and callback-failure are the loop thread's; the
  ;; fields after them are shared, under the transfer's mutex.
  (define-record-type transfer
    (nongenerative) (sealed #t)
    (fields who client url streaming? upload canceller fail-on-error?
            (mutable easy) (mutable slist) (mutable error-buffer) (mutable handed-off?)
            mutex condition
            (mutable buffer) (mutable fill) (mutable paused) (mutable callback-failure)
            (mutable response)
            (mutable outcome)
            (mutable pieces) (mutable last-piece) (mutable offset) (mutable queued)
            (mutable receive-stalled?)
            (mutable uploads) (mutable last-upload) (mutable upload-offset)
            (mutable upload-queued) (mutable upload-done?) (mutable send-stalled?))
    (protocol
      (lambda (new)
        (lambda (who client url streaming? upload canceller fail-on-error?)
          (new who client url streaming? upload canceller fail-on-error? 0 0 0 #f
               (make-mutex) (make-condition)
               #f 0 0 #f #f #f '() '() 0 0 #f '() '() 0 0 #f #f)))))

  (define receive-limit (* 1024 1024))
  (define upload-limit (* 256 1024))
  ;; A whole body's buffer is sized once from its Content-Length, but no
  ;; larger than this, so that a false length costs at most this much.
  (define initial-body-limit (* 256 1024 1024))

  (define (check-client who client)
    (unless (http-client? client) (assertion-violationf who "~s is not an HTTP client" client)))

  (define (make-http-client)
    (let ([multi (curl-multi-init)])
      (when (= multi 0) (error 'make-http-client "libcurl could not make a multi handle"))
      (let ([client (new-client multi (make-mutex) (make-condition) 'open '() #f 0 0 '()
                      (make-eqv-hashtable))])
        (make-callables! client)
        (fork-thread (lambda () (run-loop! client)))
        client)))

  (define (http-client-close! client)
    (check-client 'http-client-close! client)
    (with-mutex (http-client-mutex client)
      (when (eq? (http-client-state client) 'open)
        (http-client-state-set! client 'closing)
        (curl-multi-wakeup (http-client-multi client)))
      (let wait ()
        (unless (eq? (http-client-state client) 'closed)
          (condition-wait (http-client-condition client) (http-client-mutex client))
          (wait)))))

  ;; The work list is taken whole, so a wake is sent only when it becomes
  ;; non-empty. The mutex is taken with interrupts enabled: a thread waiting
  ;; for a mutex with interrupts disabled stays active, so a collection
  ;; would wait for it while the mutex's holder waits for the collection.
  (define post!
    (case-lambda
      [(client thunk) (post! client thunk void)]
      [(client thunk posted!)
       (with-mutex (http-client-mutex client)
         (with-interrupts-disabled
           (and (eq? (http-client-state client) 'open)
                (begin
                  (http-client-work-set! client (cons thunk (http-client-work client)))
                  (posted!)
                  (unless (http-client-wake-sent? client)
                    (http-client-wake-sent?-set! client #t)
                    (curl-multi-wakeup (http-client-multi client)))
                  #t))))]))

  (define (run-posted! client)
    (for-each (lambda (thunk) (thunk))
      (reverse
        (with-mutex (http-client-mutex client)
          (let ([work (http-client-work client)])
            (http-client-work-set! client '())
            (http-client-wake-sent?-set! client #f)
            work)))))

  (define (closing? client)
    (with-mutex (http-client-mutex client) (eq? (http-client-state client) 'closing)))

  ;; A condition that escapes the loop is a fault in this library; it ends
  ;; every transfer with it rather than leave their callers waiting.
  (define (run-loop! client)
    (let* ([multi (http-client-multi client)]
           [count (foreign-alloc 8)]
           [fault (guard (c [#t c])
                    (let loop ()
                      (run-posted! client)
                      (check-multi 'curl_multi_perform (curl-multi-perform multi count))
                      (complete-finished! client count)
                      (unless (closing? client)
                        (check-multi 'curl_multi_poll (curl-multi-poll multi 0 0 1000 0))
                        (loop)))
                    #f)])
      (with-mutex (http-client-mutex client) (http-client-state-set! client 'closing))
      (guard (c [#t (unless fault (set! fault c))]) (run-posted! client))
      (vector-for-each
        (lambda (t)
          (end! t (or fault
                      (failure make-http-cancelled (transfer-who t) (transfer-url t)
                        "the client was closed"))))
        (hashtable-values (http-client-transfers client)))
      (curl-multi-cleanup multi)
      (foreign-free count)
      (for-each unlock-object (http-client-callables client))
      (with-mutex (http-client-mutex client)
        (http-client-state-set! client 'closed)
        (condition-broadcast (http-client-condition client)))))

  (define (check-multi name code)
    (unless (= code curlm-ok) (errorf 'libcurl "~a failed with ~a" name code)))

  (define (complete-finished! client count)
    (let ([message (curl-multi-info-read (http-client-multi client) count)])
      (unless (= message 0)
        (when (= (foreign-ref 'int message curlmsg-msg) curlmsg-done)
          (let ([t (hashtable-ref (http-client-transfers client)
                     (foreign-ref 'uptr message curlmsg-easy-handle) #f)]
                [code (foreign-ref 'int message curlmsg-result)])
            (when t
              (end! t (if (= code curle-ok)
                          (begin (deliver-head! t) 'done)
                          (or (transfer-callback-failure t) (curl-failure t code)))))))
        (complete-finished! client count))))

  (define (curl-failure t code)
    (let ([detail (c-string->string (transfer-error-buffer t))])
      (failure (if (= code curle-operation-timedout) make-http-timeout make-http-error)
        (transfer-who t) (transfer-url t)
        (if (string=? detail "") (curl-easy-strerror code) detail))))

  (define (settle! t outcome)
    (with-mutex (transfer-mutex t)
      (and (not (transfer-outcome t))
           (begin
             (transfer-outcome-set! t outcome)
             (condition-broadcast (transfer-condition t))
             #t))))

  ;; Runs on the loop thread. The caller is woken before the handle is
  ;; freed, which it no longer needs.
  (define (end! t outcome)
    (let ([transfers (http-client-transfers (transfer-client t))])
      (when (hashtable-contains? transfers (transfer-easy t))
        (hashtable-delete! transfers (transfer-easy t))
        (settle! t outcome)
        (curl-multi-remove-handle (http-client-multi (transfer-client t)) (transfer-easy t))
        (release! t))))

  (define (release! t)
    (curl-easy-cleanup (transfer-easy t))
    (curl-slist-free-all (transfer-slist t))
    (foreign-free (transfer-error-buffer t))
    (transfer-easy-set! t 0)
    (transfer-slist-set! t 0)
    (transfer-error-buffer-set! t 0))

  (define (add! t)
    (cond
      [(with-mutex (transfer-mutex t) (transfer-outcome t)) (release! t)]
      [else
       (hashtable-set! (http-client-transfers (transfer-client t)) (transfer-easy t) t)
       (let ([code (curl-multi-add-handle (http-client-multi (transfer-client t)) (transfer-easy t))])
         (unless (= code curlm-ok)
           (end! t (failure make-http-error (transfer-who t) (transfer-url t)
                     (format "libcurl could not add the transfer (~a)" code)))))]))

  ;; Whether the loop thread owns the handle decides who frees it, so a stop
  ;; must not fall between the hand-off and its recording.
  (define (start! t)
    (unless (post! (transfer-client t) (lambda () (add! t))
              (lambda () (transfer-handed-off?-set! t #t)))
      (assertion-violation (transfer-who t) "the client is closed")))

  (define (cancel-transfer! t condition)
    (when (settle! t condition)
      (post! (transfer-client t) (lambda () (end! t condition)))))

  (define (http-cancel! canceller)
    (unless (http-canceller? canceller)
      (assertion-violationf 'http-cancel! "~s is not a canceller" canceller))
    (for-each
      (lambda (t)
        (cancel-transfer! t
          (failure make-http-cancelled (transfer-who t) (transfer-url t) "the request was cancelled")))
      (with-mutex (http-canceller-mutex canceller)
        (http-canceller-cancelled?-set! canceller #t)
        (let ([transfers (http-canceller-transfers canceller)])
          (http-canceller-transfers-set! canceller '())
          transfers))))

  (define (register! t)
    (let ([canceller (transfer-canceller t)])
      (when canceller
        (with-mutex (http-canceller-mutex canceller)
          (if (http-canceller-cancelled? canceller)
              (settle! t (failure make-http-cancelled (transfer-who t) (transfer-url t)
                           "the request was cancelled"))
              (http-canceller-transfers-set! canceller
                (cons t (http-canceller-transfers canceller))))))))

  ;; Runs on the caller's thread as the request's extent ends, however it
  ;; ends, and may run more than once.
  (define (abandon! t)
    (let ([canceller (transfer-canceller t)])
      (when canceller
        (with-mutex (http-canceller-mutex canceller)
          (http-canceller-transfers-set! canceller
            (remq t (http-canceller-transfers canceller))))))
    (if (transfer-handed-off? t)
        (cancel-transfer! t
          (failure make-http-cancelled (transfer-who t) (transfer-url t) "the request was abandoned"))
        (release! t)))

  ;; Runs on the loop thread, while the easy handle still holds the final
  ;; response.
  (define (deliver-head! t)
    (unless (with-mutex (transfer-mutex t) (transfer-response t))
      (let ([easy (transfer-easy t)])
        (let ([response (make-http-response (getinfo-integer easy curlinfo-response-code)
                          (response-headers easy)
                          #f
                          (or (getinfo-string easy curlinfo-effective-url) (transfer-url t)))])
          (with-mutex (transfer-mutex t)
            (transfer-response-set! t response)
            (condition-broadcast (transfer-condition t)))))))

  (define (response-headers easy)
    (let loop ([previous 0] [headers '()])
      (let ([header (curl-easy-nextheader easy curlh-header -1 previous)])
        (if (= header 0)
            (reverse headers)
            (loop header
              (cons (cons (string-downcase
                            (c-string->string (foreign-ref 'uptr header curl-header-name)))
                          (c-string->string (foreign-ref 'uptr header curl-header-value)))
                    headers))))))

  (define (make-callables! client)
    (define (callable code)
      (lock-object code)
      (http-client-callables-set! client (cons code (http-client-callables client)))
      (foreign-callable-entry-point code))
    ;; A condition must not unwind through libcurl's C frames; it ends the
    ;; transfer instead and is raised to the caller.
    (define (on-transfer easy failed-value handle)
      (let ([t (hashtable-ref (http-client-transfers client) easy #f)])
        (if t
            (guard (c [#t (transfer-callback-failure-set! t c) failed-value])
              (handle t))
            failed-value)))
    (http-client-write-entry-set! client
      (callable
        (foreign-callable __collect_safe
          (lambda (data size count easy)
            (on-transfer easy curl-writefunc-error
              (lambda (t) (receive! t data (* size count)))))
          (uptr size_t size_t uptr) size_t)))
    (http-client-read-entry-set! client
      (callable
        (foreign-callable __collect_safe
          (lambda (buffer size count easy)
            (on-transfer easy curl-readfunc-abort
              (lambda (t) (send! t buffer (* size count)))))
          (uptr size_t size_t uptr) size_t))))

  (define (receive! t data n)
    (cond
      [(transfer-streaming? t)
       (deliver-head! t)
       (let ([piece (make-bytevector n)])
         (memcpy-from-c (make-ftype-scheme-object-pointer piece 0) data n)
         (with-mutex (transfer-mutex t)
           (cond
             [(>= (transfer-queued t) receive-limit)
              (transfer-receive-stalled?-set! t #t)
              (transfer-paused-set! t (fxior (transfer-paused t) curlpause-recv))
              curl-writefunc-pause]
             [else
              (let ([cell (list piece)])
                (if (null? (transfer-pieces t))
                    (transfer-pieces-set! t cell)
                    (set-cdr! (transfer-last-piece t) cell))
                (transfer-last-piece-set! t cell))
              (transfer-queued-set! t (+ (transfer-queued t) n))
              (condition-broadcast (transfer-condition t))
              n])))]
      [else
       (let ([buffer (transfer-buffer t)] [fill (transfer-fill t)])
         (let ([buffer
                (cond
                  [(not buffer)
                   (let ([size (getinfo-integer (transfer-easy t) curlinfo-content-length-download-t)])
                     (make-bytevector
                       (max n (if (> size 0) (min size initial-body-limit) (* 64 1024)))))]
                  [(> (+ fill n) (bytevector-length buffer))
                   (let ([larger (make-bytevector (max (+ fill n) (* 2 (bytevector-length buffer))))])
                     (bytevector-copy! buffer 0 larger 0 fill)
                     larger)]
                  [else buffer])])
           (memcpy-from-c (make-ftype-scheme-object-pointer buffer fill) data n)
           (transfer-buffer-set! t buffer)
           (transfer-fill-set! t (+ fill n))
           n))]))

  (define (send! t buffer n)
    (with-mutex (transfer-mutex t)
      (cond
        [(pair? (transfer-uploads t))
         (let* ([piece (car (transfer-uploads t))]
                [offset (transfer-upload-offset t)]
                [k (min n (- (bytevector-length piece) offset))])
           (memcpy-to-c buffer (make-ftype-scheme-object-pointer piece offset) k)
           (if (= (+ offset k) (bytevector-length piece))
               (begin
                 (transfer-uploads-set! t (cdr (transfer-uploads t)))
                 (transfer-upload-offset-set! t 0))
               (transfer-upload-offset-set! t (+ offset k)))
           (transfer-upload-queued-set! t (- (transfer-upload-queued t) k))
           (condition-broadcast (transfer-condition t))
           k)]
        [(transfer-upload-done? t) 0]
        [else
         (transfer-send-stalled?-set! t #t)
         (transfer-paused-set! t (fxior (transfer-paused t) curlpause-send))
         (condition-broadcast (transfer-condition t))
         curl-readfunc-pause])))

  ;; Runs on the loop thread.
  (define (resume! t direction)
    (when (hashtable-contains? (http-client-transfers (transfer-client t)) (transfer-easy t))
      (let ([paused (fxand (transfer-paused t) (fxnot direction))])
        (transfer-paused-set! t paused)
        (let ([code (curl-easy-pause (transfer-easy t) paused)])
          (unless (= code curle-ok)
            (end! t (or (transfer-callback-failure t) (curl-failure t code))))))))

  ;; On the caller's thread, so that a slow port never holds up the loop
  ;; thread's other transfers.
  (define (pump-upload! t)
    (let ([piece (get-bytevector-some (transfer-upload t))])
      (when (with-mutex (transfer-mutex t)
              (if (eof-object? piece)
                  (transfer-upload-done?-set! t #t)
                  (let ([cell (list piece)])
                    (if (null? (transfer-uploads t))
                        (transfer-uploads-set! t cell)
                        (set-cdr! (transfer-last-upload t) cell))
                    (transfer-last-upload-set! t cell)
                    (transfer-upload-queued-set! t
                      (+ (transfer-upload-queued t) (bytevector-length piece)))))
              (and (transfer-send-stalled? t)
                   (begin (transfer-send-stalled?-set! t #f) #t)))
        (post! (transfer-client t) (lambda () (resume! t curlpause-send))))))

  (define (wants-upload? t)
    (and (transfer-upload t)
         (not (transfer-upload-done? t))
         (< (transfer-upload-queued t) upload-limit)))

  (define (await t ready?)
    (let loop ()
      (case (with-mutex (transfer-mutex t)
              (cond
                [(ready? t) 'ready]
                [(wants-upload? t) 'upload]
                [else (condition-wait (transfer-condition t) (transfer-mutex t)) 'again]))
        [(ready) (void)]
        [(upload) (pump-upload! t) (loop)]
        [else (loop)])))

  (define (raise-failure t)
    (let ([outcome (with-mutex (transfer-mutex t) (transfer-outcome t))])
      (when (condition? outcome) (raise outcome))))

  (define (check-status t response)
    (when (and (transfer-fail-on-error? t) (>= (http-response-status response) 400))
      (raise (condition
               (make-http-status-error (transfer-url t) response)
               (make-who-condition (transfer-who t))
               (make-message-condition
                 (format "the server answered ~a" (http-response-status response))))))
    response)

  (define (read-body! t bv start count)
    (let loop ()
      (let* ([resume? #f]
             [step (with-mutex (transfer-mutex t)
                     (cond
                       [(pair? (transfer-pieces t))
                        (let* ([piece (car (transfer-pieces t))]
                               [offset (transfer-offset t)]
                               [k (min count (- (bytevector-length piece) offset))])
                          (bytevector-copy! piece offset bv start k)
                          (if (= (+ offset k) (bytevector-length piece))
                              (begin
                                (transfer-pieces-set! t (cdr (transfer-pieces t)))
                                (transfer-offset-set! t 0))
                              (transfer-offset-set! t (+ offset k)))
                          (transfer-queued-set! t (- (transfer-queued t) k))
                          (when (and (transfer-receive-stalled? t)
                                     (< (transfer-queued t) (quotient receive-limit 2)))
                            (transfer-receive-stalled?-set! t #f)
                            (set! resume? #t))
                          k)]
                       [(condition? (transfer-outcome t)) (transfer-outcome t)]
                       [(transfer-outcome t) 0]
                       [(wants-upload? t) 'upload]
                       [else (condition-wait (transfer-condition t) (transfer-mutex t)) 'again]))])
        (when resume?
          (post! (transfer-client t) (lambda () (resume! t curlpause-recv))))
        (cond
          [(fixnum? step) step]
          [(condition? step) (raise step)]
          [(eq? step 'upload) (pump-upload! t) (loop)]
          [else (loop)]))))

  (define (check-request who client method url headers body options)
    (check-client who client)
    (unless (token? method) (assertion-violationf who "~s is not an HTTP method" method))
    (unless (text? url) (assertion-violationf who "~s is not a URL" url))
    (unless (and (list? headers)
                 (for-all (lambda (h)
                            (and (pair? h) (token? (car h)) (string? (cdr h))
                                 (not (exists (lambda (c) (string-index (cdr h) c))
                                        '(#\return #\newline #\nul)))))
                          headers))
      (assertion-violationf who "~s is not a list of header names and values" headers))
    (unless (or (not body) (bytevector? body) (and (input-port? body) (binary-port? body)))
      (assertion-violationf who "~s is not a bytevector or a binary input port" body))
    (when (and body (string=? method "HEAD"))
      (assertion-violationf who "a HEAD request has no body"))
    (unless (options? options)
      (assertion-violationf who "~s is not made by http-options" options)))

  (define (token? s)
    (and (string? s)
         (fx> (string-length s) 0)
         (let loop ([i 0])
           (or (fx= i (string-length s))
               (let ([c (string-ref s i)])
                 (and (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)
                          (memv c '(#\! #\# #\$ #\% #\& #\' #\* #\+ #\- #\. #\^ #\_ #\` #\| #\~)))
                      (loop (fx+ i 1))))))))

  (define (has-header? headers name)
    (exists (lambda (h) (string-ci=? (car h) name)) headers))

  ;; libcurl sends a header given an empty value only when it ends in a
  ;; semicolon; "name:" removes the header instead.
  (define (header-line name value)
    (if (string=? value "")
        (string-append name ";")
        (string-append name ": " value)))

  (define (new-transfer who client url body options streaming?)
    (make-transfer who client url streaming? (and (port? body) body) (options-canceller options)
      (options-fail-on-error options)))

  ;; A stop between an allocation and its recording would leak what was
  ;; allocated, so interrupts wait until both are done.
  (define (start-transfer! t method url headers body options)
    (with-interrupts-disabled
      (transfer-easy-set! t (curl-easy-init))
      (transfer-error-buffer-set! t (foreign-alloc curl-error-size)))
    (when (= (transfer-easy t) 0) (error (transfer-who t) "libcurl could not make an easy handle"))
    (foreign-set! 'unsigned-8 (transfer-error-buffer t) 0 0)
    (configure! t method url headers body options)
    (register! t)
    (start! t))

  (define (configure! t method url headers body options)
    (define easy (transfer-easy t))
    (define (check! option code)
      (unless (= code curle-ok)
        (assertion-violationf (transfer-who t) "libcurl refused option ~a: ~a" option
          (curl-easy-strerror code))))
    (define (option! option value)
      (check! option
        (cond
          [(string? value) (setopt-string easy option value)]
          [(bytevector? value) (setopt-bytevector easy option value)]
          [else (setopt-integer easy option value)])))
    (define (pointer-option! option address)
      (check! option (setopt-pointer easy option address)))
    (let ([client (transfer-client t)]
          [posting? (or body (member method '("POST" "PUT" "PATCH")))])
      (option! curlopt-url url)
      (option! curlopt-nosignal 1)
      ;; Pieces of 64 KB, against libcurl's 16 KB, make a quarter of the
      ;; hand-offs to a thread reading a stream.
      (option! curlopt-buffersize (* 64 1024))
      (pointer-option! curlopt-errorbuffer (transfer-error-buffer t))
      (pointer-option! curlopt-writefunction (http-client-write-entry client))
      (pointer-option! curlopt-writedata easy)
      ;; Cookies set on a redirect reach the next request of the same chain,
      ;; and no further: each transfer starts with an empty store.
      (option! curlopt-cookiefile "")
      (cond
        [(string=? method "HEAD") (option! curlopt-nobody 1)]
        [(string=? method "GET") (void)]
        [(string=? method "POST") (void)]
        [else (option! curlopt-customrequest method)])
      (when posting?
        (option! curlopt-post 1)
        (cond
          [(port? body)
           (pointer-option! curlopt-readfunction (http-client-read-entry client))
           (pointer-option! curlopt-readdata easy)
           (option! curlopt-postfieldsize-large -1)]
          [else
           (let ([bytes (or body (make-bytevector 0))])
             (option! curlopt-postfieldsize-large (bytevector-length bytes))
             (option! curlopt-copypostfields bytes))]))
      (cond
        [(fx= 0 (options-max-redirects options)) (option! curlopt-followlocation 0)]
        [else
         (option! curlopt-followlocation curlfollow-obeycode)
         (option! curlopt-maxredirs (options-max-redirects options))])
      (option! curlopt-connecttimeout-ms (options-connect-timeout options))
      (option! curlopt-timeout-ms (or (options-timeout options) 0))
      (when (options-resume-from options)
        (option! curlopt-resume-from-large (options-resume-from options)))
      (when (options-decompress options) (option! curlopt-accept-encoding ""))
      (when (options-ca-file options)
        (option! curlopt-cainfo (options-ca-file options))
        (pointer-option! curlopt-capath 0))
      (let ([lines (append
                     (map (lambda (h) (header-line (car h) (cdr h))) headers)
                     ;; libcurl would otherwise send a form's content type, and
                     ;; ask a large body to wait for 100 Continue for up to a
                     ;; second.
                     (if (and posting? (not (has-header? headers "content-type")))
                         '("Content-Type:")
                         '())
                     (if (has-header? headers "expect") '() '("Expect:")))])
        (for-each
          (lambda (line)
            (when (= 0 (with-interrupts-disabled
                         (let ([slist (curl-slist-append (transfer-slist t) line)])
                           (unless (= slist 0) (transfer-slist-set! t slist))
                           slist)))
              (error (transfer-who t) "libcurl could not add a header")))
          lines)
        (pointer-option! curlopt-httpheader (transfer-slist t)))))

  (define http-request
    (case-lambda
      [(client method url) (http-request client method url '() #f default-options)]
      [(client method url headers) (http-request client method url headers #f default-options)]
      [(client method url headers body)
       (http-request client method url headers body default-options)]
      [(client method url headers body options)
       (check-request 'http-request client method url headers body options)
       (let ([t (new-transfer 'http-request client url body options #f)])
         (dynamic-wind
           void
           (lambda ()
             (start-transfer! t method url headers body options)
             (await t transfer-outcome)
             (raise-failure t)
             (let ([head (transfer-response t)] [received (transfer-buffer t)])
               (check-status t
                 (make-http-response (http-response-status head) (http-response-headers head)
                   (cond
                     [(not received) (make-bytevector 0)]
                     [(= (transfer-fill t) (bytevector-length received)) received]
                     [else (bytevector-truncate! received (transfer-fill t))])
                   (http-response-url head)))))
           (lambda () (abandon! t))))]))

  (define call-with-http-response
    (case-lambda
      [(client method url receiver)
       (call-with-http-response client method url '() #f default-options receiver)]
      [(client method url headers receiver)
       (call-with-http-response client method url headers #f default-options receiver)]
      [(client method url headers body receiver)
       (call-with-http-response client method url headers body default-options receiver)]
      [(client method url headers body options receiver)
       (check-request 'call-with-http-response client method url headers body options)
       (unless (procedure? receiver)
         (assertion-violationf 'call-with-http-response "~s is not a procedure" receiver))
       (let* ([t (new-transfer 'call-with-http-response client url body options #t)]
              [port (make-custom-binary-input-port "http-response-body"
                      (lambda (bv start count) (read-body! t bv start count))
                      #f #f (lambda () (abandon! t)))])
         (dynamic-wind
           void
           (lambda ()
             (start-transfer! t method url headers body options)
             (await t (lambda (t) (or (transfer-response t) (transfer-outcome t))))
             (unless (transfer-response t) (raise-failure t))
             (receiver (check-status t (transfer-response t)) port))
           (lambda () (close-port port))))])))
