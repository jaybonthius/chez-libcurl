#include <stddef.h>
#include <stdio.h>
#include <curl/curl.h>

/* The binding passes long and curl_off_t options as 64-bit integers. */
_Static_assert(sizeof(long) == 8, "long");
_Static_assert(sizeof(curl_off_t) == 8, "curl_off_t");

#define CONSTANT(name, value) printf("    (define %s %lld)\n", name, (long long)(value))
/* The binding reads each field with a fixed width; the assertion stops the
   build when libcurl changes a field's width. */
#define FIELD(name, type, member, width)                                       \
    do {                                                                       \
        _Static_assert(sizeof(((type *)0)->member) == (width), name);          \
        printf("    (define %s %zu)\n", name, offsetof(type, member));         \
    } while (0)

static const char *names[] = {
    "curl-shared-object", "curl-version-number", "curlversion-now",
    "curl-global-default",
    "curle-ok", "curle-write-error", "curle-read-error", "curle-operation-timedout",
    "curl-error-size",
    "curlm-ok", "curlmsg-done",
    "curl-writefunc-pause", "curl-writefunc-error", "curl-readfunc-pause", "curl-readfunc-abort",
    "curlpause-recv", "curlpause-send",
    "curlopt-url", "curlopt-nosignal", "curlopt-errorbuffer",
    "curlopt-writefunction", "curlopt-writedata", "curlopt-readfunction", "curlopt-readdata",
    "curlopt-httpheader", "curlopt-customrequest", "curlopt-nobody", "curlopt-post",
    "curlopt-postfieldsize-large", "curlopt-copypostfields",
    "curlopt-followlocation", "curlfollow-obeycode", "curlopt-maxredirs",
    "curlopt-connecttimeout-ms", "curlopt-timeout-ms", "curlopt-resume-from-large",
    "curlopt-accept-encoding", "curlopt-http-content-decoding",
    "curlopt-cainfo", "curlopt-capath", "curlopt-cookiefile",
    "curlopt-suppress-connect-headers", "curlopt-buffersize",
    "curlinfo-response-code", "curlinfo-effective-url", "curlinfo-content-length-download-t",
    "curlh-header", "curlhe-ok",
    "curlmsg-msg", "curlmsg-easy-handle", "curlmsg-result",
    "curl-header-name", "curl-header-value",
    "version-info-version-num",
};

int main(void)
{
    printf("(library (libcurl layout)\n  (export");
    for (size_t i = 0; i != sizeof(names) / sizeof(names[0]); ++i)
        printf("%s%s", i % 4 == 0 ? "\n    " : " ", names[i]);
    printf(")\n  (import (chezscheme))\n");

    printf("    (define curl-shared-object \"%s\")\n", CURL_SHARED_OBJECT);
    CONSTANT("curl-version-number", LIBCURL_VERSION_NUM);
    CONSTANT("curlversion-now", CURLVERSION_NOW);
    CONSTANT("curl-global-default", CURL_GLOBAL_DEFAULT);

    CONSTANT("curle-ok", CURLE_OK);
    CONSTANT("curle-write-error", CURLE_WRITE_ERROR);
    CONSTANT("curle-read-error", CURLE_READ_ERROR);
    CONSTANT("curle-operation-timedout", CURLE_OPERATION_TIMEDOUT);
    CONSTANT("curl-error-size", CURL_ERROR_SIZE);
    CONSTANT("curlm-ok", CURLM_OK);
    CONSTANT("curlmsg-done", CURLMSG_DONE);
    CONSTANT("curl-writefunc-pause", CURL_WRITEFUNC_PAUSE);
    CONSTANT("curl-writefunc-error", CURL_WRITEFUNC_ERROR);
    CONSTANT("curl-readfunc-pause", CURL_READFUNC_PAUSE);
    CONSTANT("curl-readfunc-abort", CURL_READFUNC_ABORT);
    CONSTANT("curlpause-recv", CURLPAUSE_RECV);
    CONSTANT("curlpause-send", CURLPAUSE_SEND);

    CONSTANT("curlopt-url", CURLOPT_URL);
    CONSTANT("curlopt-nosignal", CURLOPT_NOSIGNAL);
    CONSTANT("curlopt-errorbuffer", CURLOPT_ERRORBUFFER);
    CONSTANT("curlopt-writefunction", CURLOPT_WRITEFUNCTION);
    CONSTANT("curlopt-writedata", CURLOPT_WRITEDATA);
    CONSTANT("curlopt-readfunction", CURLOPT_READFUNCTION);
    CONSTANT("curlopt-readdata", CURLOPT_READDATA);
    CONSTANT("curlopt-httpheader", CURLOPT_HTTPHEADER);
    CONSTANT("curlopt-customrequest", CURLOPT_CUSTOMREQUEST);
    CONSTANT("curlopt-nobody", CURLOPT_NOBODY);
    CONSTANT("curlopt-post", CURLOPT_POST);
    CONSTANT("curlopt-postfieldsize-large", CURLOPT_POSTFIELDSIZE_LARGE);
    CONSTANT("curlopt-copypostfields", CURLOPT_COPYPOSTFIELDS);
    CONSTANT("curlopt-followlocation", CURLOPT_FOLLOWLOCATION);
    CONSTANT("curlfollow-obeycode", CURLFOLLOW_OBEYCODE);
    CONSTANT("curlopt-maxredirs", CURLOPT_MAXREDIRS);
    CONSTANT("curlopt-connecttimeout-ms", CURLOPT_CONNECTTIMEOUT_MS);
    CONSTANT("curlopt-timeout-ms", CURLOPT_TIMEOUT_MS);
    CONSTANT("curlopt-resume-from-large", CURLOPT_RESUME_FROM_LARGE);
    CONSTANT("curlopt-accept-encoding", CURLOPT_ACCEPT_ENCODING);
    CONSTANT("curlopt-http-content-decoding", CURLOPT_HTTP_CONTENT_DECODING);
    CONSTANT("curlopt-cainfo", CURLOPT_CAINFO);
    CONSTANT("curlopt-capath", CURLOPT_CAPATH);
    CONSTANT("curlopt-cookiefile", CURLOPT_COOKIEFILE);
    CONSTANT("curlopt-suppress-connect-headers", CURLOPT_SUPPRESS_CONNECT_HEADERS);
    CONSTANT("curlopt-buffersize", CURLOPT_BUFFERSIZE);
    CONSTANT("curlinfo-response-code", CURLINFO_RESPONSE_CODE);
    CONSTANT("curlinfo-effective-url", CURLINFO_EFFECTIVE_URL);
    CONSTANT("curlinfo-content-length-download-t", CURLINFO_CONTENT_LENGTH_DOWNLOAD_T);
    CONSTANT("curlh-header", CURLH_HEADER);
    CONSTANT("curlhe-ok", CURLHE_OK);

    _Static_assert(sizeof(CURLMSG) == 4, "CURLMSG");
    _Static_assert(sizeof(CURLcode) == 4, "CURLcode");
    FIELD("curlmsg-msg", CURLMsg, msg, 4);
    FIELD("curlmsg-easy-handle", CURLMsg, easy_handle, 8);
    FIELD("curlmsg-result", CURLMsg, data.result, 4);
    FIELD("curl-header-name", struct curl_header, name, 8);
    FIELD("curl-header-value", struct curl_header, value, 8);
    FIELD("version-info-version-num", curl_version_info_data, version_num, 4);

    printf("  )\n");
    return 0;
}
