(library (libcurl ffi)
  (export
    curl-easy-init curl-easy-cleanup curl-easy-strerror curl-easy-pause curl-easy-nextheader
    setopt-long setopt-off setopt-pointer setopt-string setopt-bytevector
    getinfo-long getinfo-off getinfo-string
    curl-slist-append curl-slist-free-all
    curl-multi-init curl-multi-cleanup curl-multi-add-handle curl-multi-remove-handle
    curl-multi-perform curl-multi-poll curl-multi-wakeup curl-multi-info-read

    memcpy-from-c memcpy-to-c c-string->string)
  (import (chezscheme) (libcurl layout))

  (define curl-library (load-shared-object curl-shared-object))

  (define c-strlen (foreign-procedure "strlen" (uptr) size_t))
  (define memcpy-from-c
    (foreign-procedure "memcpy" (ftype-scheme-object-pointer uptr size_t) uptr))
  (define memcpy-to-c
    (foreign-procedure "memcpy" (uptr ftype-scheme-object-pointer size_t) uptr))

  (define (c-string->string address)
    (let* ([n (c-strlen address)] [bv (make-bytevector n)])
      (memcpy-from-c (make-ftype-scheme-object-pointer bv 0) address n)
      (utf8->string bv)))

  (define curl-global-init (foreign-procedure "curl_global_init" (long) int))
  (define curl-version-info (foreign-procedure "curl_version_info" (int) uptr))

  (define curl-easy-init (foreign-procedure "curl_easy_init" () uptr))
  (define curl-easy-cleanup (foreign-procedure "curl_easy_cleanup" (uptr) void))
  (define curl-easy-strerror (foreign-procedure "curl_easy_strerror" (int) string))
  ;; Unpausing can deliver buffered data to the write callback before it
  ;; returns.
  (define curl-easy-pause (foreign-procedure __collect_safe "curl_easy_pause" (uptr int) int))
  (define curl-easy-nextheader
    (foreign-procedure "curl_easy_nextheader" (uptr unsigned-int int uptr) uptr))

  (define setopt-long
    (foreign-procedure (__varargs_after 2) "curl_easy_setopt" (uptr int long) int))
  (define setopt-off
    (foreign-procedure (__varargs_after 2) "curl_easy_setopt" (uptr int integer-64) int))
  (define setopt-pointer
    (foreign-procedure (__varargs_after 2) "curl_easy_setopt" (uptr int uptr) int))
  ;; libcurl copies a string option, and the copy option's bytes, before
  ;; returning.
  (define setopt-string
    (foreign-procedure (__varargs_after 2) "curl_easy_setopt" (uptr int string) int))
  (define setopt-bytevector
    (foreign-procedure (__varargs_after 2) "curl_easy_setopt" (uptr int u8*) int))

  (define getinfo
    (foreign-procedure (__varargs_after 2) "curl_easy_getinfo" (uptr int u8*) int))

  (define (getinfo-integer easy info)
    (let ([bv (make-bytevector 8 0)])
      (getinfo easy info bv)
      (bytevector-s64-native-ref bv 0)))

  (define getinfo-long getinfo-integer)
  (define getinfo-off getinfo-integer)

  (define (getinfo-string easy info)
    (let ([bv (make-bytevector 8 0)])
      (getinfo easy info bv)
      (let ([address (bytevector-u64-native-ref bv 0)])
        (and (not (= address 0)) (c-string->string address)))))

  (define curl-slist-append (foreign-procedure "curl_slist_append" (uptr string) uptr))
  (define curl-slist-free-all (foreign-procedure "curl_slist_free_all" (uptr) void))

  (define curl-multi-init (foreign-procedure "curl_multi_init" () uptr))
  (define curl-multi-cleanup (foreign-procedure "curl_multi_cleanup" (uptr) int))
  (define curl-multi-add-handle (foreign-procedure "curl_multi_add_handle" (uptr uptr) int))
  (define curl-multi-remove-handle
    (foreign-procedure __collect_safe "curl_multi_remove_handle" (uptr uptr) int))
  (define curl-multi-perform (foreign-procedure __collect_safe "curl_multi_perform" (uptr uptr) int))
  (define curl-multi-poll
    (foreign-procedure __collect_safe "curl_multi_poll" (uptr uptr unsigned int uptr) int))
  (define curl-multi-wakeup (foreign-procedure "curl_multi_wakeup" (uptr) int))
  (define curl-multi-info-read (foreign-procedure "curl_multi_info_read" (uptr uptr) uptr))

  (let ([code (curl-global-init curl-global-default)])
    (unless (= code curle-ok)
      (errorf 'libcurl "curl_global_init failed with ~a" code)))
  ;; Chez looks a foreign name up in every shared object loaded, so another
  ;; libcurl loaded first would answer for this one.
  (let ([found (foreign-ref 'unsigned-32 (curl-version-info curlversion-now)
                 version-info-version-num)])
    (unless (= found curl-version-number)
      (errorf 'libcurl "expected libcurl ~x from ~a, found ~x" curl-version-number
        curl-shared-object found))))
