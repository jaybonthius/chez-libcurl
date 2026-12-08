(library (system-libcurl)
  (export system-curl-version)
  (import (chezscheme))

  (define system-curl-version
    (begin
      (load-shared-object
        (if (memq (machine-type) '(ta6osx tarm64osx a6osx arm64osx))
            "/usr/lib/libcurl.4.dylib"
            "libcurl.so.4"))
      (foreign-procedure "curl_version" () string))))
