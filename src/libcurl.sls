(library (libcurl)
  (export
    make-http-client http-client? http-client-close!
    http-request call-with-http-response http-options

    http-response? http-response-status http-response-headers http-response-header
    http-response-body http-response-url

    make-http-canceller http-canceller? http-cancel!

    &http-error http-error? http-error-url http-error-code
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

  (define-condition-type &http-error &i/o make-http-error http-error?
    (url http-error-url) (code http-error-code))
  (define-condition-type &http-timeout &http-error make-http-timeout http-timeout?)
  (define-condition-type &http-cancelled &http-error make-http-cancelled http-cancelled?)
  (define-condition-type &http-status-error &http-error make-http-status-error http-status-error?
    (response http-status-error-response))

  (define (failure make who url code message)
    (condition (make url code) (make-who-condition who) (make-message-condition message)))

  (define (cancelled t message)
    (failure make-http-cancelled (transfer-who t) (transfer-url t) #f message))

  (define (error-name code)
    (if (and (fx>= code 0) (fx< code (vector-length curl-error-names)))
        (vector-ref curl-error-names code)
        'unknown))

  (define-record-type options
    (nongenerative) (sealed #t)
    (fields connect-timeout timeout idle-timeout max-redirects fail-on-error resume-from
            decompress ca-file no-proxy canceller))

  ;; An option not given is unset, so that a request's options fall back on
  ;; its client's, and the client's on the defaults.
  (define unset (list 'unset))

  (define default-options (make-options 30000 #f #f 10 #f #f #t #f #f #f))

  (define (merge-options given under)
    (define (pick get) (let ([value (get given)]) (if (eq? value unset) (get under) value)))
    (make-options
      (pick options-connect-timeout) (pick options-timeout) (pick options-idle-timeout)
      (pick options-max-redirects) (pick options-fail-on-error) (pick options-resume-from)
      (pick options-decompress) (pick options-ca-file) (pick options-no-proxy)
      (pick options-canceller)))

  (define (milliseconds? x) (and (fixnum? x) (fx> x 0)))
  (define (count? x) (and (fixnum? x) (fx>= x 0)))
  (define (text? x) (and (string? x) (not (string-index x #\nul))))

  (define (string-index s c)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length s)) #f]
        [(char=? (string-ref s i) c) i]
        [else (loop (fx+ i 1))])))

  (define (option-value name value)
    (define (valid? ok?)
      (unless ok?
        (assertion-violationf 'http-options "~s is not a valid value for ~s" value name))
      value)
    (case name
      [(connect-timeout) (valid? (milliseconds? value))]
      [(timeout idle-timeout) (valid? (or (not value) (milliseconds? value)))]
      [(max-redirects) (valid? (count? value))]
      [(fail-on-error decompress) (valid? (boolean? value))]
      [(resume-from) (valid? (or (not value) (count? value)))]
      [(ca-file no-proxy) (valid? (or (not value) (text? value)))]
      [(canceller) (valid? (or (not value) (http-canceller? value)))]))

  (define (build-options given)
    (define (pick name)
      (cond [(assq name given) => (lambda (entry) (option-value name (cdr entry)))] [else unset]))
    (make-options (pick 'connect-timeout) (pick 'timeout) (pick 'idle-timeout)
      (pick 'max-redirects) (pick 'fail-on-error) (pick 'resume-from) (pick 'decompress)
      (pick 'ca-file) (pick 'no-proxy) (pick 'canceller)))

  (define-syntax http-options
    (lambda (x)
      (define names
        '(connect-timeout timeout idle-timeout max-redirects fail-on-error resume-from decompress
          ca-file no-proxy canceller))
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

  ;; fault is the loop thread's until state is closed; idlers, the number of
  ;; transfers with an idle timeout, is the loop thread's.
  (define-record-type (http-client new-client http-client?)
    (nongenerative) (sealed #t)
    (fields multi options mutex condition transfers
            (mutable state) (mutable work) (mutable wake-sent?) (mutable fault) (mutable idlers)
            (mutable write-entry) (mutable read-entry) (mutable header-entry)
            (mutable callables))
    (protocol
      (lambda (new)
        (lambda (multi options)
          (new multi options (make-mutex) (make-condition) (make-eqv-hashtable)
               'open '() #f #f 0 0 0 0 '())))))

  ;; A queue is shared, under its transfer's mutex.
  (define-record-type queue
    (nongenerative) (sealed #t)
    (fields (mutable pieces) (mutable last) (mutable offset) (mutable size) (mutable stalled?))
    (protocol (lambda (new) (lambda () (new '() '() 0 0 #f)))))

  (define (queue-push! queue piece)
    (let ([cell (list piece)])
      (if (null? (queue-pieces queue))
          (queue-pieces-set! queue cell)
          (set-cdr! (queue-last queue) cell))
      (queue-last-set! queue cell)
      (queue-size-set! queue (fx+ (queue-size queue) (bytevector-length piece)))))

  (define (queue-take! queue limit copy!)
    (and (pair? (queue-pieces queue))
         (let* ([piece (car (queue-pieces queue))]
                [offset (queue-offset queue)]
                [k (fxmin limit (fx- (bytevector-length piece) offset))])
           (copy! piece offset k)
           (cond
             [(fx= (fx+ offset k) (bytevector-length piece))
              (queue-pieces-set! queue (cdr (queue-pieces queue)))
              (queue-offset-set! queue 0)]
             [else (queue-offset-set! queue (fx+ offset k))])
           (queue-size-set! queue (fx- (queue-size queue) k))
           k)))

  (define-record-type whole-body
    (nongenerative) (sealed #t)
    (fields (mutable buffer) (mutable fill))
    (protocol (lambda (new) (lambda () (new #f 0)))))

  (define-record-type upload
    (nongenerative) (sealed #t)
    (fields port queue (mutable done?))
    (protocol (lambda (new) (lambda (port) (new port (make-queue) #f)))))

  ;; libcurl forbids using an easy handle from two threads at once. The
  ;; caller's thread sets the handle up and, once start! has handed it off,
  ;; the loop thread alone uses it, until it frees it or settles the
  ;; transfer as owned, which hands it back. handed-off? is the caller's;
  ;; paused, head-delivered?, callback-failure, last-activity, bytes-moved
  ;; and a whole body are the loop thread's until the hand-back; response,
  ;; outcome, a streamed body and the upload are shared, under the
  ;; transfer's mutex.
  (define-record-type transfer
    (nongenerative) (sealed #t)
    (fields who client method url options download upload mutex condition
            (mutable easy) (mutable slist) (mutable error-buffer) (mutable handed-off?)
            (mutable paused) (mutable head-delivered?) (mutable callback-failure)
            (mutable last-activity) (mutable bytes-moved) (mutable response) (mutable outcome))
    (protocol
      (lambda (new)
        (lambda (who client method url options download upload)
          (new who client method url options download upload (make-mutex) (make-condition)
               0 0 0 #f 0 #f #f 0 '() #f #f)))))

  (define (streaming? t) (queue? (transfer-download t)))

  (define receive-limit (* 1024 1024))
  (define upload-limit (* 256 1024))
  (define error-body-limit (* 1024 1024))
  ;; A whole body's buffer is sized once from its Content-Length, as growing
  ;; it copies the body and holds two buffers at once. A false length costs
  ;; at most this much before the data shows it false; past it, a buffer
  ;; grows at most eightfold at a time.
  (define initial-body-limit (* 256 1024 1024))

  (define (check-client who client)
    (unless (http-client? client) (assertion-violationf who "~s is not an HTTP client" client)))

  (define (check-options who options)
    (unless (options? options)
      (assertion-violationf who "~s is not made by http-options" options)))

  (define make-http-client
    (case-lambda
      [() (make-http-client (http-options))]
      [(options)
       (check-options 'make-http-client options)
       (let ([multi (curl-multi-init)])
         (when (= multi 0) (error 'make-http-client "libcurl could not make a multi handle"))
         ;; Without quick exit, closing a client waits for its lookups in
         ;; progress, which can last the resolver's timeouts.
         (let ([code (curl-multi-setopt-integer multi curlmopt-quick-exit 1)])
           (unless (= code curlm-ok)
             (curl-multi-cleanup multi)
             (check-multi 'curl_multi_setopt code)))
         (let ([client (new-client multi (merge-options options default-options))])
           (make-callables! client)
           (fork-thread (lambda () (run-loop! client)))
           client))]))

  (define (http-client-close! client)
    (check-client 'http-client-close! client)
    (let ([fault (with-mutex (http-client-mutex client)
                   (when (eq? (http-client-state client) 'open)
                     (http-client-state-set! client 'closing)
                     (curl-multi-wakeup (http-client-multi client)))
                   (let wait ()
                     (unless (eq? (http-client-state client) 'closed)
                       (condition-wait (http-client-condition client) (http-client-mutex client))
                       (wait)))
                   (http-client-fault client))])
      (when fault (raise fault))))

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

  (define (check-multi name code)
    (unless (= code curlm-ok) (errorf 'libcurl "~a failed with ~a" name code)))

  (define (drive! client count)
    (let ([multi (http-client-multi client)])
      (let loop ()
        (run-posted! client)
        (check-multi 'curl_multi_perform (curl-multi-perform multi count))
        (complete-finished! client count)
        (unless (closing? client)
          (check-multi 'curl_multi_poll
            (curl-multi-poll multi 0 0 (if (fx= 0 (http-client-idlers client)) 1000 (end-idle! client)) 0))
          (loop)))))

  ;; A bytevector body is sent, and a redirect's head received on a
  ;; whole-body request, with no callback to see it, so libcurl's counts of
  ;; the bytes moved are read for activity too.
  (define (bytes-moved t)
    (let ([easy (transfer-easy t)])
      (list (getinfo-integer easy curlinfo-size-upload-t)
            (getinfo-integer easy curlinfo-size-download-t)
            (getinfo-integer easy curlinfo-header-size))))

  ;; libcurl's low-speed limit averages over several seconds, so a stream
  ;; that went quiet after a burst would pass it for longer than its idle
  ;; timeout.
  (define (end-idle! client)
    (let ([now (real-time)])
      (fold-left
        (lambda (wait t)
          (let ([idle (options-idle-timeout (transfer-options t))])
            (when idle
              (let ([moved (bytes-moved t)])
                (unless (equal? moved (transfer-bytes-moved t))
                  (transfer-bytes-moved-set! t moved)
                  (transfer-last-activity-set! t now))))
            (cond
              [(or (not idle) (fxlogtest (transfer-paused t) curlpause-recv)) wait]
              [(fx>= (fx- now (transfer-last-activity t)) idle)
               (end! t (transfer-failure t
                         (failure make-http-timeout (transfer-who t) (transfer-url t) #f
                           (format "no data for ~a ms" idle))))
               wait]
              [else (fxmin wait (fx- idle (fx- now (transfer-last-activity t))))])))
        1000
        (vector->list (hashtable-values (http-client-transfers client))))))

  ;; A condition that escapes the loop is a fault in this library. It ends
  ;; every transfer rather than leave their callers waiting, the thread
  ;; still frees what it holds and reaches closed, and http-client-close!
  ;; raises it.
  (define (run-loop! client)
    (let ([count (foreign-alloc 8)])
      (define-syntax recording
        (syntax-rules ()
          [(_ body ...)
           (guard (c [#t (unless (http-client-fault client) (http-client-fault-set! client c))])
             body ...)]))
      (recording (drive! client count))
      (with-mutex (http-client-mutex client) (http-client-state-set! client 'closing))
      (recording (run-posted! client))
      (vector-for-each
        (lambda (t)
          (recording (end! t (or (http-client-fault client) (cancelled t "the client was closed")))))
        (hashtable-values (http-client-transfers client)))
      (recording
        (check-multi 'curl_multi_cleanup (curl-multi-cleanup (http-client-multi client))))
      (foreign-free count)
      (for-each unlock-object (http-client-callables client))
      (with-mutex (http-client-mutex client)
        (http-client-state-set! client 'closed)
        (condition-broadcast (http-client-condition client)))))

  (define (complete-finished! client count)
    (let ([message (curl-multi-info-read (http-client-multi client) count)])
      (unless (= message 0)
        (when (= (foreign-ref 'int message curlmsg-msg) curlmsg-done)
          (let ([t (hashtable-ref (http-client-transfers client)
                     (foreign-ref 'uptr message curlmsg-easy-handle) #f)]
                [code (foreign-ref 'int message curlmsg-result)])
            (when t
              (cond
                [(not (= code curle-ok)) (end! t (transfer-failure t (curl-failure t code)))]
                [(streaming? t) (deliver-head! t) (end! t 'done)]
                [else (hand-back! t)]))))
        (complete-finished! client count))))

  ;; libcurl can end a transfer between an error status's head and its
  ;; body, as its range check does when an error answers a resume, and an
  ;; idle timeout can end it there too; with fail-on-error the status is the
  ;; failure, as curl --fail reports it. A stream's caller has the head, and
  ;; reads what body came itself.
  (define (transfer-failure t otherwise)
    (or (transfer-callback-failure t)
        (and (not (streaming? t))
             (let ([head (response-head t)])
               (and (failed-status? t (http-response-status head))
                    (status-failure t
                      (make-http-response (http-response-status head) (http-response-headers head)
                        (received-body (transfer-download t)) (http-response-url head))))))
        otherwise))

  (define (received-body download)
    (let ([received (whole-body-buffer download)] [fill (whole-body-fill download)])
      (cond
        [(not received) (make-bytevector 0)]
        [(fx= fill (bytevector-length received)) received]
        [else (bytevector-truncate! received fill)])))

  (define (curl-failure t code)
    (let ([detail (c-string->string (transfer-error-buffer t))])
      (failure (if (= code curle-operation-timedout) make-http-timeout make-http-error)
        (transfer-who t) (transfer-url t) (error-name code)
        (if (string=? detail "") (curl-easy-strerror code) detail))))

  (define (settle! t outcome)
    (with-mutex (transfer-mutex t)
      (and (not (transfer-outcome t))
           (begin
             (transfer-outcome-set! t outcome)
             (condition-broadcast (transfer-condition t))
             #t))))

  (define (active? t)
    (eq? t (hashtable-ref (http-client-transfers (transfer-client t)) (transfer-easy t) #f)))

  ;; Runs on the loop thread. The caller is woken before the handle is
  ;; freed, which it no longer needs.
  (define (end! t outcome)
    (when (active? t)
      (let ([client (transfer-client t)] [easy (transfer-easy t)])
        (forget! t)
        (settle! t outcome)
        (curl-multi-remove-handle (http-client-multi client) easy)
        (release! t))))

  ;; Runs on the loop thread, which then serves other transfers while the
  ;; caller reads the head and frees the handle.
  (define (hand-back! t)
    (let ([client (transfer-client t)] [easy (transfer-easy t)])
      (forget! t)
      (curl-multi-remove-handle (http-client-multi client) easy)
      (unless (settle! t 'owned) (release! t))))

  (define (forget! t)
    (let ([client (transfer-client t)])
      (hashtable-delete! (http-client-transfers client) (transfer-easy t))
      (when (options-idle-timeout (transfer-options t))
        (http-client-idlers-set! client (fx- (http-client-idlers client) 1)))))

  ;; Runs again when a winder is re-entered, so the fields are cleared
  ;; before what they held is freed.
  (define (release! t)
    (with-interrupts-disabled
      (let ([easy (transfer-easy t)] [slist (transfer-slist t)] [buffer (transfer-error-buffer t)])
        (transfer-easy-set! t 0)
        (transfer-slist-set! t 0)
        (transfer-error-buffer-set! t 0)
        (curl-easy-cleanup easy)
        (curl-slist-free-all slist)
        (foreign-free buffer))))

  (define (add! t)
    (cond
      [(with-mutex (transfer-mutex t) (transfer-outcome t)) (release! t)]
      [else
       (hashtable-set! (http-client-transfers (transfer-client t)) (transfer-easy t) t)
       (transfer-last-activity-set! t (real-time))
       (when (options-idle-timeout (transfer-options t))
         (http-client-idlers-set! (transfer-client t) (fx+ (http-client-idlers (transfer-client t)) 1)))
       (let ([code (curl-multi-add-handle (http-client-multi (transfer-client t)) (transfer-easy t))])
         (unless (= code curlm-ok)
           (end! t (failure make-http-error (transfer-who t) (transfer-url t) #f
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
      (lambda (t) (cancel-transfer! t (cancelled t "the request was cancelled")))
      (with-mutex (http-canceller-mutex canceller)
        (http-canceller-cancelled?-set! canceller #t)
        (let ([transfers (http-canceller-transfers canceller)])
          (http-canceller-transfers-set! canceller '())
          transfers))))

  (define (register! t)
    (let ([canceller (options-canceller (transfer-options t))])
      (when canceller
        (with-mutex (http-canceller-mutex canceller)
          (if (http-canceller-cancelled? canceller)
              (settle! t (cancelled t "the request was cancelled"))
              (http-canceller-transfers-set! canceller
                (cons t (http-canceller-transfers canceller))))))))

  ;; Runs on the caller's thread as the request's extent ends, however it
  ;; ends, and may run more than once.
  (define (abandon! t)
    (let ([canceller (options-canceller (transfer-options t))])
      (when canceller
        (with-mutex (http-canceller-mutex canceller)
          (http-canceller-transfers-set! canceller
            (remq t (http-canceller-transfers canceller))))))
    (cond
      [(not (transfer-handed-off? t)) (release! t)]
      [else
       (cancel-transfer! t (cancelled t "the request was abandoned"))
       (when (eq? 'owned (with-mutex (transfer-mutex t) (transfer-outcome t)))
         (release! t))]))

  (define (response-head t)
    (let ([easy (transfer-easy t)])
      (make-http-response (getinfo-integer easy curlinfo-response-code)
        (response-headers easy)
        #f
        (or (getinfo-string easy curlinfo-effective-url) (transfer-url t)))))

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

  ;; Runs on the loop thread.
  (define (deliver-head! t)
    (unless (transfer-head-delivered? t)
      (transfer-head-delivered?-set! t #t)
      (let ([response (response-head t)])
        (with-mutex (transfer-mutex t)
          (transfer-response-set! t response)
          (condition-broadcast (transfer-condition t))))))

  ;; libcurl passes on the head of every response a request gets, and the
  ;; head a caller waits for is the last: neither informational nor a
  ;; redirect libcurl follows, which it does for any 3xx with a Location.
  (define (final-head? t)
    (let* ([easy (transfer-easy t)] [status (getinfo-integer easy curlinfo-response-code)])
      (and (>= status 200)
           (not (and (<= 300 status 399)
                     (fx> (options-max-redirects (transfer-options t)) 0)
                     (= curlhe-ok
                        (curl-easy-header easy "location" 0 curlh-header -1 (make-bytevector 8))))))))

  (define (header-received! t data n)
    (when (and (not (transfer-head-delivered? t))
               (fx<= n 2)
               (memv (foreign-ref 'unsigned-8 data 0) '(10 13))
               (final-head? t))
      (deliver-head! t))
    n)

  (define (make-callables! client)
    (define (callable code)
      (lock-object code)
      (http-client-callables-set! client (cons code (http-client-callables client)))
      (foreign-callable-entry-point code))
    ;; A condition must not unwind through libcurl's C frames; it ends the
    ;; transfer instead and is raised to the caller.
    (define (on-transfer easy failed-value handle)
      (let ([t (hashtable-ref (http-client-transfers client) easy #f)])
        (cond
          [t
           (transfer-last-activity-set! t (real-time))
           (guard (c [#t (transfer-callback-failure-set! t c) failed-value])
             (handle t))]
          [else failed-value])))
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
          (uptr size_t size_t uptr) size_t)))
    (http-client-header-entry-set! client
      (callable
        (foreign-callable __collect_safe
          (lambda (data size count easy)
            (on-transfer easy 0
              (lambda (t) (header-received! t data (* size count)))))
          (uptr size_t size_t uptr) size_t))))

  (define (receive! t data n)
    (let ([download (transfer-download t)])
      (cond
        [(queue? download)
         ;; A response whose head was not taken for the last, such as a 3xx
         ;; with an empty Location, is the last once its body arrives.
         (deliver-head! t)
         (with-mutex (transfer-mutex t)
           (cond
             [(fx>= (queue-size download) receive-limit)
              (queue-stalled?-set! download #t)
              (transfer-paused-set! t (fxior (transfer-paused t) curlpause-recv))
              curl-writefunc-pause]
             [else
              (let ([piece (make-bytevector n)])
                (memcpy-from-c (make-ftype-scheme-object-pointer piece 0) data n)
                (queue-push! download piece))
              (condition-broadcast (transfer-condition t))
              n]))]
        [else
         (let* ([fill (whole-body-fill download)]
                [buffer (body-buffer t download (fx+ fill n))])
           (memcpy-from-c (make-ftype-scheme-object-pointer buffer fill) data n)
           (whole-body-fill-set! download (fx+ fill n))
           n)])))

  (define (body-buffer t body needed)
    (let ([buffer (whole-body-buffer body)])
      (if (and buffer (fx<= needed (bytevector-length buffer)))
          buffer
          (let* ([length (getinfo-integer (transfer-easy t) curlinfo-content-length-download-t)]
                 [size (if buffer (bytevector-length buffer) 0)]
                 [larger (make-bytevector
                           (cond
                             [(not buffer)
                              (max needed (if (> length 0) (min length initial-body-limit) (* 64 1024)))]
                             [(<= needed length (* 8 size)) length]
                             [else (max needed (* 2 size))]))])
            (when buffer (bytevector-copy! buffer 0 larger 0 (whole-body-fill body)))
            (whole-body-buffer-set! body larger)
            larger))))

  (define (send! t buffer n)
    (let* ([upload (transfer-upload t)] [queue (upload-queue upload)])
      (with-mutex (transfer-mutex t)
        (cond
          [(queue-take! queue n
             (lambda (piece offset k)
               (memcpy-to-c buffer (make-ftype-scheme-object-pointer piece offset) k)))
           => (lambda (k) (condition-broadcast (transfer-condition t)) k)]
          [(upload-done? upload) 0]
          [else
           (queue-stalled?-set! queue #t)
           (transfer-paused-set! t (fxior (transfer-paused t) curlpause-send))
           (condition-broadcast (transfer-condition t))
           curl-readfunc-pause]))))

  ;; Runs on the loop thread.
  (define (resume! t direction)
    (when (active? t)
      (let ([paused (fxand (transfer-paused t) (fxnot direction))])
        (transfer-paused-set! t paused)
        (transfer-last-activity-set! t (real-time))
        (let ([code (curl-easy-pause (transfer-easy t) paused)])
          (unless (= code curle-ok)
            (end! t (or (transfer-callback-failure t) (curl-failure t code))))))))

  ;; On the caller's thread, so that a slow port never holds up the loop
  ;; thread's other transfers.
  (define (pump-upload! t)
    (let* ([upload (transfer-upload t)]
           [queue (upload-queue upload)]
           [piece (get-bytevector-some (upload-port upload))])
      (when (with-mutex (transfer-mutex t)
              (if (eof-object? piece)
                  (upload-done?-set! upload #t)
                  (queue-push! queue piece))
              (and (queue-stalled? queue)
                   (begin (queue-stalled?-set! queue #f) #t)))
        (post! (transfer-client t) (lambda () (resume! t curlpause-send))))))

  (define (wants-upload? t)
    (let ([upload (transfer-upload t)])
      (and upload
           (not (upload-done? upload))
           (fx< (queue-size (upload-queue upload)) upload-limit))))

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

  ;; The transfer may fail before the error's body ends, and the status is
  ;; still the failure to report.
  (define (error-body port)
    (let-values ([(out extract) (open-bytevector-output-port)])
      (let loop ([left error-body-limit])
        (let ([bytes (and (fx> left 0)
                          (guard (c [(and (http-error? c) (not (http-cancelled? c))) (eof-object)])
                            (get-bytevector-some port)))])
          (unless (or (not bytes) (eof-object? bytes))
            (put-bytevector out bytes 0 (fxmin left (bytevector-length bytes)))
            (loop (fx- left (bytevector-length bytes))))))
      (extract)))

  (define (raise-failure t)
    (let ([outcome (with-mutex (transfer-mutex t) (transfer-outcome t))])
      (when (condition? outcome) (raise outcome))))

  ;; libcurl sends no range for an offset of 0.
  (define (resuming? options)
    (let ([from (options-resume-from options)]) (and from (> from 0))))

  ;; A 416 answering a resumed GET means the download was already complete,
  ;; as libcurl and curl --fail treat it.
  (define (failed-status? t status)
    (let ([options (transfer-options t)])
      (and (options-fail-on-error options)
           (>= status 400)
           (not (and (= status 416)
                     (resuming? options)
                     (string=? (transfer-method t) "GET"))))))

  (define (status-failure t response)
    (condition
      (make-http-status-error (transfer-url t) #f response)
      (make-who-condition (transfer-who t))
      (make-message-condition (format "the server answered ~a" (http-response-status response)))))

  (define (read-body! t bv start count)
    (let ([queue (transfer-download t)])
      (let loop ()
        (let* ([resume? #f]
               [step (with-mutex (transfer-mutex t)
                       (cond
                         [(queue-take! queue count
                            (lambda (piece offset k) (bytevector-copy! piece offset bv start k)))
                          => (lambda (k)
                               (when (and (queue-stalled? queue)
                                          (fx< (queue-size queue) (fxquotient receive-limit 2)))
                                 (queue-stalled?-set! queue #f)
                                 (set! resume? #t))
                               k)]
                         [(condition? (transfer-outcome t)) (transfer-outcome t)]
                         [(transfer-outcome t) 0]
                         [(wants-upload? t) 'upload]
                         [else
                          (condition-wait (transfer-condition t) (transfer-mutex t))
                          'again]))])
          (when resume?
            (post! (transfer-client t) (lambda () (resume! t curlpause-recv))))
          (cond
            [(fixnum? step) step]
            [(condition? step) (raise step)]
            [(eq? step 'upload) (pump-upload! t) (loop)]
            [else (loop)])))))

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
    (let ([length (header-value headers "content-length")])
      (when (and length (not (and (port? body) (digits? length))))
        (assertion-violationf who
          "~s gives a Content-Length, which only a port body may, as a decimal number" headers)))
    (when options (check-options who options)))

  (define (digits? s)
    (and (fx> (string-length s) 0)
         (for-all (lambda (c) (char<=? #\0 c #\9)) (string->list s))))

  (define (token? s)
    (and (string? s)
         (fx> (string-length s) 0)
         (let loop ([i 0])
           (or (fx= i (string-length s))
               (let ([c (string-ref s i)])
                 (and (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)
                          (memv c '(#\! #\# #\$ #\% #\& #\' #\* #\+ #\- #\. #\^ #\_ #\` #\| #\~)))
                      (loop (fx+ i 1))))))))

  (define (header-value headers name)
    (let ([header (assp (lambda (n) (string-ci=? n name)) headers)])
      (and header (cdr header))))

  ;; libcurl sends a header given an empty value only when it ends in a
  ;; semicolon; "name:", or a name with only whitespace after the colon,
  ;; removes the header instead.
  (define (header-line name value)
    (if (for-all (lambda (c) (memv c '(#\space #\tab))) (string->list value))
        (string-append name ";")
        (string-append name ": " value)))

  (define (resolve-options client options)
    (if options
        (merge-options options (http-client-options client))
        (http-client-options client)))

  (define (sends-body? method body)
    (or body (member method '("POST" "PUT" "PATCH"))))

  ;; libcurl refuses a resumed upload only when the transfer starts, as an
  ;; I/O error.
  (define (new-transfer who client method url body options streaming?)
    (let ([options (resolve-options client options)])
      (when (and (resuming? options) (sends-body? method body))
        (assertion-violationf who "a ~a request sends a body, so it cannot resume" method))
      (make-transfer who client method url options
        (if streaming? (make-queue) (make-whole-body))
        (and (port? body) (make-upload body)))))

  ;; A stop between an allocation and its recording would leak what was
  ;; allocated, so interrupts wait until both are done.
  (define (start-transfer! t headers body)
    (with-interrupts-disabled
      (transfer-easy-set! t (curl-easy-init))
      (transfer-error-buffer-set! t (foreign-alloc curl-error-size)))
    (when (= (transfer-easy t) 0) (error (transfer-who t) "libcurl could not make an easy handle"))
    (foreign-set! 'unsigned-8 (transfer-error-buffer t) 0 0)
    (configure! t headers body)
    (register! t)
    (start! t))

  (define (configure! t headers body)
    (define easy (transfer-easy t))
    (define method (transfer-method t))
    (define options (transfer-options t))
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
    (let ([client (transfer-client t)] [posting? (sends-body? method body)])
      (option! curlopt-url (transfer-url t))
      (option! curlopt-nosignal 1)
      ;; Pieces of 64 KB, against libcurl's 16 KB, make a quarter of the
      ;; hand-offs to a thread reading a stream.
      (option! curlopt-buffersize (* 64 1024))
      (pointer-option! curlopt-errorbuffer (transfer-error-buffer t))
      (pointer-option! curlopt-writefunction (http-client-write-entry client))
      (pointer-option! curlopt-writedata easy)
      (when (streaming? t)
        (pointer-option! curlopt-headerfunction (http-client-header-entry client))
        (pointer-option! curlopt-headerdata easy)
        (option! curlopt-suppress-connect-headers 1))
      ;; Cookies set on a redirect reach the next request of the same chain,
      ;; and no further: each transfer starts with an empty store.
      (option! curlopt-cookiefile "")
      (cond
        [(string=? method "HEAD") (option! curlopt-nobody 1)]
        ;; libcurl sends a body only with POST unless told the method.
        [(string=? method "GET") (when body (option! curlopt-customrequest "GET"))]
        [(string=? method "POST") (void)]
        [else (option! curlopt-customrequest method)])
      (cond
        ;; As a POST, 301 and 302 would turn it into a GET; as an upload of
        ;; nothing it keeps its method and still sends its length, 0.
        [(and (not body) (member method '("PUT" "PATCH")))
         (option! curlopt-upload 1)
         (option! curlopt-infilesize-large 0)]
        [posting?
         (option! curlopt-post 1)
         (cond
           [(port? body)
            (pointer-option! curlopt-readfunction (http-client-read-entry client))
            (pointer-option! curlopt-readdata easy)
            (option! curlopt-postfieldsize-large
              (let ([length (header-value headers "content-length")])
                (if length (string->number length 10) -1)))]
           [else
            (let ([bytes (or body (make-bytevector 0))])
              (option! curlopt-postfieldsize-large (bytevector-length bytes))
              (option! curlopt-copypostfields bytes))])])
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
      (when (options-no-proxy options) (option! curlopt-noproxy (options-no-proxy options)))
      (let ([lines (append
                     (map (lambda (h) (header-line (car h) (cdr h)))
                          (remp (lambda (h) (string-ci=? (car h) "content-length")) headers))
                     ;; libcurl would otherwise send a form's content type, and
                     ;; ask a large body to wait for 100 Continue for up to a
                     ;; second.
                     (if (and posting? (not (header-value headers "content-type")))
                         '("Content-Type:")
                         '())
                     (if (header-value headers "expect") '() '("Expect:")))])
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
      [(client method url) (http-request client method url '() #f #f)]
      [(client method url headers) (http-request client method url headers #f #f)]
      [(client method url headers body) (http-request client method url headers body #f)]
      [(client method url headers body options)
       (check-request 'http-request client method url headers body options)
       (let ([t (new-transfer 'http-request client method url body options #f)])
         (dynamic-wind
           void
           (lambda ()
             (start-transfer! t headers body)
             (await t transfer-outcome)
             (raise-failure t)
             (let ([head (response-head t)])
               (release! t)
               (let ([response
                      (make-http-response (http-response-status head) (http-response-headers head)
                        (received-body (transfer-download t)) (http-response-url head))])
                 (when (failed-status? t (http-response-status response))
                   (raise (status-failure t response)))
                 response)))
           (lambda () (abandon! t))))]))

  (define call-with-http-response
    (case-lambda
      [(client method url receiver)
       (call-with-http-response client method url '() #f #f receiver)]
      [(client method url headers receiver)
       (call-with-http-response client method url headers #f #f receiver)]
      [(client method url headers body receiver)
       (call-with-http-response client method url headers body #f receiver)]
      [(client method url headers body options receiver)
       (check-request 'call-with-http-response client method url headers body options)
       (unless (procedure? receiver)
         (assertion-violationf 'call-with-http-response "~s is not a procedure" receiver))
       (let* ([t (new-transfer 'call-with-http-response client method url body options #t)]
              [port (make-custom-binary-input-port "http-response-body"
                      (lambda (bv start count) (read-body! t bv start count))
                      #f #f (lambda () (abandon! t)))])
         (dynamic-wind
           void
           (lambda ()
             (start-transfer! t headers body)
             (await t (lambda (t) (or (transfer-response t) (transfer-outcome t))))
             (unless (transfer-response t) (raise-failure t))
             (let ([head (transfer-response t)])
               (when (failed-status? t (http-response-status head))
                 (raise (status-failure t
                          (make-http-response (http-response-status head)
                            (http-response-headers head)
                            (error-body port)
                            (http-response-url head)))))
               (receiver head port)))
           (lambda () (close-port port))))])))
