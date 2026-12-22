#include <ctype.h>
#include <dlfcn.h>
#include <stddef.h>
#include <stdio.h>
#include <curl/curl.h>

/* The binding passes long and curl_off_t options as 64-bit integers. */
_Static_assert(sizeof(long) == 8, "long");
_Static_assert(sizeof(curl_off_t) == 8, "curl_off_t");

static const char *names[100];
static char definitions[32768];
static size_t count, used;

static void define(const char *name, const char *format, long long value)
{
    names[count++] = name;
    used += (size_t)snprintf(definitions + used, sizeof definitions - used,
                             "    (define %s ", name);
    used += (size_t)snprintf(definitions + used, sizeof definitions - used, format, value);
    used += (size_t)snprintf(definitions + used, sizeof definitions - used, ")\n");
}

#define CONSTANT(name, value) define(name, "%lld", (long long)(value))
/* The binding reads each field with a fixed width; the assertion stops the
   build when libcurl changes a field's width. */
#define FIELD(name, type, member, width)                                       \
    do {                                                                       \
        _Static_assert(sizeof(((type *)0)->member) == (width), name);          \
        CONSTANT(name, offsetof(type, member));                                \
    } while (0)

static const char *error_names[CURL_LAST];

static void define_error_names(void)
{
#define CODE(c) error_names[c] = #c;
#include "codes.h"
#undef CODE
    names[count++] = "curl-error-names";
    used += (size_t)snprintf(definitions + used, sizeof definitions - used,
                             "    (define curl-error-names '#(");
    for (int i = 0; i != CURL_LAST; ++i) {
        if (i != 0)
            definitions[used++] = ' ';
        for (const char *c = error_names[i] + 6; *c; ++c)
            definitions[used++] = *c == '_' ? '-' : (char)tolower((unsigned char)*c);
    }
    used += (size_t)snprintf(definitions + used, sizeof definitions - used, "))\n");
}

int main(void)
{
    names[count++] = "curl-shared-object";
    used += (size_t)snprintf(definitions, sizeof definitions,
                             "    (define curl-shared-object \"%s\")\n", CURL_SHARED_OBJECT);
    CONSTANT("rtld-now", RTLD_NOW);
    CONSTANT("rtld-local", RTLD_LOCAL);
    CONSTANT("curl-global-default", CURL_GLOBAL_DEFAULT);

    CONSTANT("curle-ok", CURLE_OK);
    CONSTANT("curle-operation-timedout", CURLE_OPERATION_TIMEDOUT);
    CONSTANT("curl-error-size", CURL_ERROR_SIZE);
    CONSTANT("curlm-ok", CURLM_OK);
    CONSTANT("curlmsg-done", CURLMSG_DONE);
    CONSTANT("curlmopt-quick-exit", CURLMOPT_QUICK_EXIT);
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
    CONSTANT("curlopt-headerfunction", CURLOPT_HEADERFUNCTION);
    CONSTANT("curlopt-headerdata", CURLOPT_HEADERDATA);
    CONSTANT("curlopt-httpheader", CURLOPT_HTTPHEADER);
    CONSTANT("curlopt-customrequest", CURLOPT_CUSTOMREQUEST);
    CONSTANT("curlopt-nobody", CURLOPT_NOBODY);
    CONSTANT("curlopt-post", CURLOPT_POST);
    CONSTANT("curlopt-postfieldsize-large", CURLOPT_POSTFIELDSIZE_LARGE);
    CONSTANT("curlopt-copypostfields", CURLOPT_COPYPOSTFIELDS);
    CONSTANT("curlopt-upload", CURLOPT_UPLOAD);
    CONSTANT("curlopt-infilesize-large", CURLOPT_INFILESIZE_LARGE);
    CONSTANT("curlopt-followlocation", CURLOPT_FOLLOWLOCATION);
    CONSTANT("curlfollow-obeycode", CURLFOLLOW_OBEYCODE);
    CONSTANT("curlopt-maxredirs", CURLOPT_MAXREDIRS);
    CONSTANT("curlopt-connecttimeout-ms", CURLOPT_CONNECTTIMEOUT_MS);
    CONSTANT("curlopt-timeout-ms", CURLOPT_TIMEOUT_MS);
    CONSTANT("curlopt-resume-from-large", CURLOPT_RESUME_FROM_LARGE);
    CONSTANT("curlopt-accept-encoding", CURLOPT_ACCEPT_ENCODING);
    CONSTANT("curlopt-cainfo", CURLOPT_CAINFO);
    CONSTANT("curlopt-capath", CURLOPT_CAPATH);
    CONSTANT("curlopt-noproxy", CURLOPT_NOPROXY);
    CONSTANT("curlopt-cookiefile", CURLOPT_COOKIEFILE);
    CONSTANT("curlopt-suppress-connect-headers", CURLOPT_SUPPRESS_CONNECT_HEADERS);
    CONSTANT("curlopt-buffersize", CURLOPT_BUFFERSIZE);
    CONSTANT("curlinfo-response-code", CURLINFO_RESPONSE_CODE);
    CONSTANT("curlinfo-effective-url", CURLINFO_EFFECTIVE_URL);
    CONSTANT("curlinfo-content-length-download-t", CURLINFO_CONTENT_LENGTH_DOWNLOAD_T);
    CONSTANT("curlinfo-size-upload-t", CURLINFO_SIZE_UPLOAD_T);
    CONSTANT("curlinfo-size-download-t", CURLINFO_SIZE_DOWNLOAD_T);
    CONSTANT("curlinfo-header-size", CURLINFO_HEADER_SIZE);
    CONSTANT("curlh-header", CURLH_HEADER);
    CONSTANT("curlhe-ok", CURLHE_OK);

    _Static_assert(sizeof(CURLMSG) == 4, "CURLMSG");
    _Static_assert(sizeof(CURLcode) == 4, "CURLcode");
    FIELD("curlmsg-msg", CURLMsg, msg, 4);
    FIELD("curlmsg-easy-handle", CURLMsg, easy_handle, 8);
    FIELD("curlmsg-result", CURLMsg, data.result, 4);
    FIELD("curl-header-name", struct curl_header, name, 8);
    FIELD("curl-header-value", struct curl_header, value, 8);
    define_error_names();

    printf("(library (libcurl layout)\n  (export");
    for (size_t i = 0; i != count; ++i)
        printf("%s%s", i % 4 == 0 ? "\n    " : " ", names[i]);
    printf(")\n  (import (chezscheme))\n%s  )\n", definitions);
    return 0;
}
