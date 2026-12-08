(library (libcurl ffi)
  (export
    curl-easy-init curl-easy-cleanup curl-easy-strerror curl-easy-pause curl-easy-header
    curl-easy-nextheader
    setopt-integer setopt-pointer setopt-string setopt-bytevector
    getinfo-integer getinfo-string
    curl-slist-append curl-slist-free-all
    curl-multi-init curl-multi-cleanup curl-multi-setopt-integer curl-multi-add-handle
    curl-multi-remove-handle curl-multi-perform curl-multi-poll curl-multi-wakeup
    curl-multi-info-read

    memcpy-from-c memcpy-to-c c-string->string)
  (import (chezscheme) (libcurl layout))

  (define c-dlopen
    (begin
      (load-shared-object #f)
      (foreign-procedure "dlopen" (string int) uptr)))
  (define c-dlsym (foreign-procedure "dlsym" (uptr string) uptr))
  (define c-dlerror (foreign-procedure "dlerror" () string))
  (define c-strlen (foreign-procedure "strlen" (uptr) size_t))
  (define memcpy-from-c
    (foreign-procedure "memcpy" (ftype-scheme-object-pointer uptr size_t) uptr))
  (define memcpy-to-c
    (foreign-procedure "memcpy" (uptr ftype-scheme-object-pointer size_t) uptr))

  (define strict-utf-8 (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode raise)))
  (define latin-1 (make-transcoder (latin-1-codec) (eol-style none)))

  ;; libcurl passes on the bytes a server sent, which need not be UTF-8.
  ;; Read as Latin-1, bytes that are not keep their values, where UTF-8's
  ;; replacement character would lose them.
  (define (c-string->string address)
    (let* ([n (c-strlen address)] [bv (make-bytevector n)])
      (memcpy-from-c (make-ftype-scheme-object-pointer bv 0) address n)
      (guard (c [(i/o-decoding-error? c) (bytevector->string bv latin-1)])
        (bytevector->string bv strict-utf-8))))

  ;; Chez looks a name given to foreign-procedure up in every object loaded,
  ;; where another libcurl may answer first; libcurl's functions are found
  ;; in this build's own handle instead.
  (define curl-library
    (let ([handle (c-dlopen curl-shared-object (fxior rtld-now rtld-local))])
      (when (= handle 0) (errorf 'libcurl "~a" (c-dlerror)))
      handle))

  (define (curl name)
    (let ([address (c-dlsym curl-library name)])
      (when (= address 0) (errorf 'libcurl "~a" (c-dlerror)))
      address))

  (define curl-global-init (foreign-procedure (curl "curl_global_init") (long) int))

  (define curl-easy-init (foreign-procedure (curl "curl_easy_init") () uptr))
  (define curl-easy-cleanup (foreign-procedure (curl "curl_easy_cleanup") (uptr) void))
  (define curl-easy-strerror (foreign-procedure (curl "curl_easy_strerror") (int) string))
  (define curl-easy-pause (foreign-procedure (curl "curl_easy_pause") (uptr int) int))
  (define curl-easy-header
    (foreign-procedure (curl "curl_easy_header") (uptr string size_t unsigned-int int u8*) int))
  (define curl-easy-nextheader
    (foreign-procedure (curl "curl_easy_nextheader") (uptr unsigned-int int uptr) uptr))

  ;; For long and curl_off_t options alike: both are 64 bits wide, as the
  ;; layout generator asserts.
  (define setopt-integer
    (foreign-procedure (__varargs_after 2) (curl "curl_easy_setopt") (uptr int integer-64) int))
  (define setopt-pointer
    (foreign-procedure (__varargs_after 2) (curl "curl_easy_setopt") (uptr int uptr) int))
  ;; libcurl copies a string option, and the copy option's bytes, before
  ;; returning.
  (define setopt-string
    (foreign-procedure (__varargs_after 2) (curl "curl_easy_setopt") (uptr int string) int))
  (define setopt-bytevector
    (foreign-procedure (__varargs_after 2) (curl "curl_easy_setopt") (uptr int u8*) int))

  (define getinfo
    (foreign-procedure (__varargs_after 2) (curl "curl_easy_getinfo") (uptr int u8*) int))

  (define (getinfo-integer easy info)
    (let ([bv (make-bytevector 8 0)])
      (getinfo easy info bv)
      (bytevector-s64-native-ref bv 0)))

  (define (getinfo-string easy info)
    (let ([bv (make-bytevector 8 0)])
      (getinfo easy info bv)
      (let ([address (bytevector-u64-native-ref bv 0)])
        (and (not (= address 0)) (c-string->string address)))))

  (define curl-slist-append (foreign-procedure (curl "curl_slist_append") (uptr string) uptr))
  (define curl-slist-free-all (foreign-procedure (curl "curl_slist_free_all") (uptr) void))

  (define curl-multi-init (foreign-procedure (curl "curl_multi_init") () uptr))
  ;; The cleanup waits for resolver threads unless the multi handle was made
  ;; with quick exit; other threads may collect meanwhile.
  (define curl-multi-cleanup
    (foreign-procedure __collect_safe (curl "curl_multi_cleanup") (uptr) int))
  (define curl-multi-setopt-integer
    (foreign-procedure (__varargs_after 2) (curl "curl_multi_setopt") (uptr int integer-64) int))
  (define curl-multi-add-handle
    (foreign-procedure (curl "curl_multi_add_handle") (uptr uptr) int))
  (define curl-multi-remove-handle
    (foreign-procedure (curl "curl_multi_remove_handle") (uptr uptr) int))
  ;; A TLS handshake or a large decompression keeps libcurl in C for a
  ;; while, and a wait for the network for longer: other threads may collect
  ;; meanwhile.
  (define curl-multi-perform
    (foreign-procedure __collect_safe (curl "curl_multi_perform") (uptr uptr) int))
  (define curl-multi-poll
    (foreign-procedure __collect_safe (curl "curl_multi_poll") (uptr uptr unsigned-int int uptr) int))
  (define curl-multi-wakeup (foreign-procedure (curl "curl_multi_wakeup") (uptr) int))
  (define curl-multi-info-read
    (foreign-procedure (curl "curl_multi_info_read") (uptr uptr) uptr))

  (let ([code (curl-global-init curl-global-default)])
    (unless (= code curle-ok)
      (errorf 'libcurl "curl_global_init failed with ~a" code))))
