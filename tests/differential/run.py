import hashlib
import json
import os
import re
import shutil
import socket
import subprocess
import sys
import threading
import time
from urllib.parse import quote

HERE = os.path.dirname(os.path.abspath(__file__))
SCHEME = os.environ["SCHEME"]
LIBDIRS = os.environ["LIBDIRS"]
CURL = os.path.abspath(os.environ["CURL"])
OUT = os.path.abspath(os.environ.get("OUT", "build/differential"))
PORT = int(os.environ.get("PORT", "18900"))
BASE = "http://127.0.0.1:%d" % PORT
CERTIFICATES = os.path.abspath("tests/tls")

# libcurl reads proxies from the environment, and curl its CA file too, so
# that one side could see what the other does not; curl's -q, first, skips
# its configuration file.
ENVIRONMENT = {k: v for k, v in os.environ.items()
               if k.lower() not in ("http_proxy", "https_proxy", "all_proxy", "no_proxy", "curl_ca_bundle",
                                    "ssl_cert_file", "ssl_cert_dir")}

with open("build/gen/libcurl/layout.sls") as f:
    CODE_NAMES = re.search(r"curl-error-names '#\(([^)]*)\)", f.read()).group(1).split()

# Each intended difference: the cases it covers, the difference each of
# them must show, and why. A difference not listed fails the suite, and so
# does a listed one that no longer shows.
INTENDED = [
    (r"^redir-30[78]-POST-port(-length)?-(whole|stream)$",
     r"^error: library \['error', 'send-fail-rewind'\], curl ok$",
     "A port body is read once, so a 307 or 308, which sends the body again, fails; curl reads"
     " --data-binary's file into memory first."),
    (r"^redir-30[123]-POST-port-(whole|stream)$",
     r"^headers: .*'x-request-transfer-encoding', 'chunked'.*$",
     "curl chunks a body only through a Transfer-Encoding header of its caller's, which it keeps"
     " on the GET a 301, 302 or 303 makes; libcurl's own chunking ends with the body."),
    (r"^body-resume-(post|post-none|put-none|patch-none|get-body|delete-body)-(whole|stream)$",
     r"^error: library \['assertion', None\], curl \['error', 'bad-function-argument'\]$",
     "A resume with a request body is an argument error, refused before the transfer like a HEAD"
     " with a body; libcurl refuses it only when the transfer starts."),
    (r"^body-resume-delete-416$",
     r"^error: library \['status-error', None\], curl ok$",
     "fail-on-error exempts a 416 answering a resume only for GET; curl exempts any method sent"
     " without a body."),
    (r"^tls-missing-ca-file-(whole|stream)$",
     r"^error: library \['error', 'ssl-cacert-badfile'\], curl \['error', 'failed-init'\]$",
     "The library passes a CA file to libcurl, which fails the transfer; curl checks the file"
     " before it starts."),
    (r"^err-big-500-True-stream$",
     r"^body: library 1048576 bytes .*, curl 3000000 bytes .*$",
     "With fail-on-error a stream's error body is read up to 1 MB before the failure is raised;"
     " curl --fail reads none."),
]


def url(path):
    return BASE + path


def case(id, url_, mode="whole", method="GET", headers=(), body=None, curl=True, expect=None, environment=(),
         **options):
    return dict(id=id, mode=mode, method=method, url=url_, headers=list(headers), body=body,
                options=options, curl=curl, expect=expect, environment=dict(environment))


def both(id, url_, **kw):
    return [case(id + "-" + mode, url_, mode, **kw) for mode in ("whole", "stream")]


def matrix():
    targets = {
        "ranged": "/file?size=1000",
        "norange": "/file?size=1000&ranges=0",
        "s404": "/status/404",
        "s500": "/status/500",
        "gzip": "/file?text=1&enc=gzip",
        "gzipforced": "/file?text=1&enc=gzip&force=1",
        "br": "/file?text=1&enc=br",
        "zstd": "/file?text=1&enc=zstd",
        "chunked": "/file?size=1000&chunked=1",
    }
    out = []
    for tname, target in targets.items():
        for resume in (None, 400, 1000, 1500, 11):
            if resume == 11 and tname not in ("s404", "s500"):
                continue
            for redirect in (False, True):
                for decompress in (True, False):
                    for fail in (False, True):
                        for mode in ("whole", "stream"):
                            u = ("/redirect/302/1?to=" + quote(target, safe="")) if redirect else target
                            options = dict(decompress=decompress, fail_on_error=fail)
                            if resume is not None:
                                options["resume_from"] = resume
                            id = "m-%s-r%s-%s-%s-%s-%s" % (tname, resume, "redir" if redirect else "direct",
                                                          "dec" if decompress else "raw",
                                                          "fail" if fail else "nofail", mode)
                            out.append(case(id, url(u), mode, **options))
    return out


def redirects():
    out = []
    for code in (301, 302, 303, 307, 308):
        for method, body in (("GET", None), ("GET", ("bytes", "a body")), ("HEAD", None),
                             ("POST", ("bytes", "data")), ("POST", None), ("PUT", ("bytes", "data")),
                             ("PUT", None), ("PATCH", ("bytes", "data")), ("PATCH", None),
                             ("DELETE", None), ("DELETE", ("bytes", "data")),
                             ("POST", ("port", "port data")), ("POST", ("port-length", "port data"))):
            out += both("redir-%d-%s-%s" % (code, method, body[0] if body else "nobody"),
                        url("/redirect/%d/1" % code), method=method, body=body)
    for n, limit in ((3, 3), (4, 3), (1, 0), (2, 1), (11, 10), (10, 10)):
        for fail in (False, True):
            out.append(case("redir-limit-%d-of-%d-%s" % (n, limit, "fail" if fail else "nofail"),
                            url("/redirect/302/%d" % n), max_redirects=limit, fail_on_error=fail))
    out += both("redir-to-404-fail", url("/redirect/302/2?to=/status/404"), fail_on_error=True)
    out += both("redir-body", url("/redirect/302/1?body=1&to=/hello"))
    out.append(case("redir-cookie", url("/redirect/302/2?cookie=1")))
    out.append(case("redir-cookie-again", url("/echo")))
    cross = "http://localhost:%d/echo" % PORT
    out += both("redir-cross-host-auth", url("/redirect/302/1?to=" + quote(cross, safe="")),
                headers=[("Authorization", "Bearer secret"), ("Cookie", "c=1"), ("X-Custom", "kept")])
    out += both("redir-same-host-auth", url("/redirect/302/1?to=/echo"),
                headers=[("Authorization", "Bearer secret"), ("Cookie", "c=1")])
    out.append(case("redir-two-locations", url("/broken/two-locations")))
    out += both("redir-unsupported-scheme", url("/redirect/302/1?to=" + quote("ftp://127.0.0.1/x", safe="")))
    out.append(case("redir-304-location", url("/redirect/304/1")))
    return out


def bodies():
    out = []
    for method in ("POST", "PUT", "PATCH", "DELETE", "GET"):
        for body in (("bytes", ""), ("bytes", "x" * 100000), ("port", ""), ("port", "y" * 300000),
                     ("port-length", "z" * 1000)):
            out.append(case("body-%s-%s-%d" % (method, body[0], len(body[1])), url("/echo"),
                            method=method, body=body))
    for method in ("PUT", "PATCH", "DELETE", "POST"):
        out.append(case("body-%s-none" % method, url("/echo"), method=method))
    out.append(case("body-header-spaces", url("/echo"),
                    headers=[("X-Spaces", "   "), ("X-Tabs", " \t "), ("X-Empty", "")]))
    out.append(case("body-early-413-bytes", url("/early?code=413"), method="POST", body=("bytes", "q" * 2000000)))
    out.append(case("body-early-413-port", url("/early?code=413"), method="POST", body=("port", "q" * 2000000)))
    out.append(case("body-early-413-port-fail", url("/early?code=413"), method="POST",
                    body=("port", "q" * 2000000), fail_on_error=True))
    out += both("body-resume-post", url("/echo"), method="POST", body=("bytes", "data"), resume_from=5)
    out += both("body-resume-post-none", url("/echo"), method="POST", resume_from=5)
    out += both("body-resume-put-none", url("/echo"), method="PUT", resume_from=5)
    out += both("body-resume-patch-none", url("/echo"), method="PATCH", resume_from=5)
    out += both("body-resume-get-body", url("/echo"), body=("bytes", "data"), resume_from=5)
    out += both("body-resume-delete-body", url("/echo"), method="DELETE", body=("bytes", "data"), resume_from=5)
    out.append(case("body-resume-delete-416", url("/file?size=1000"), method="DELETE", resume_from=1000,
                    fail_on_error=True))
    out.append(case("body-resume-delete", url("/file?size=1000"), method="DELETE", resume_from=400))
    out.append(case("body-resume-head", url("/file?size=1000"), method="HEAD", resume_from=400))
    out.append(case("body-resume-zero-416", url("/status/416"), resume_from=0, fail_on_error=True))
    out.append(case("body-resume-zero", url("/file?size=1000"), resume_from=0))
    return out


def responses():
    out = []
    for kind in ("dup", "fold", "long", "many", "latin1", "utf8", "empty", "trailer", "early-hints", "nul"):
        out += both("hdr-" + kind, url("/headers/" + kind))
    out.append(case("hdr-too-long", url("/headers/long?n=400000")))
    out.append(case("hdr-too-many", url("/headers/many?n=20000")))
    for target in ("/hello", "/status/404", "/file?size=1000&enc=gzip", "/file?size=1000&chunked=1"):
        for fail in (False, True):
            out += both("head-%s-%s" % (target.replace("/", "_"), fail), url(target), method="HEAD",
                        fail_on_error=fail)
    for kind in ("short", "chunk-cut", "chunk-bad", "http09", "bad-status", "close-delimited", "bad-gzip",
                 "unknown-enc", "error-short", "reset"):
        for fail in (False, True):
            for decompress in (True, False):
                out += both("broken-%s-%s-%s" % (kind, fail, decompress), url("/broken/" + kind),
                            fail_on_error=fail, decompress=decompress)
    for fail in (False, True):
        out += both("err-gzip-500-%s" % fail, url("/status/500?enc=gzip&size=5000"), fail_on_error=fail)
        out += both("err-big-500-%s" % fail, url("/status/500?size=3000000"), fail_on_error=fail)
        out += both("err-chunked-500-%s" % fail, url("/status/500?chunked=1"), fail_on_error=fail)
    return out


def timeouts():
    out = []
    out += both("to-total-before-head", url("/hang?ms=3000"), timeout=300)
    out += both("to-total-mid-body", url("/hang?ms=3000&head=1"), timeout=300)
    out += both("to-error-head-stall-fail", url("/status/500?stall=3000"), timeout=500, fail_on_error=True)
    out.append(case("to-error-head-stall-nofail", url("/status/500?stall=3000"), timeout=500))
    out.append(case("to-redirect-slow", url("/redirect/302/3?delay=200&to=/hello"), timeout=400))
    out.append(case("to-connect-refused", "http://127.0.0.1:1/", connect_timeout=300))
    for i, (u, options) in enumerate([("/status/404", dict(fail_on_error=True)),
                                      ("/file?size=1000", dict(resume_from=1000)),
                                      ("/file?size=1000&ranges=0", dict(resume_from=400)),
                                      ("/hang?ms=600&head=1", dict(timeout=200)),
                                      ("/status/404", dict(fail_on_error=True, resume_from=5))]):
        out.append(case("reuse-%d-error" % i, url(u), **options))
        out.append(case("reuse-%d-after" % i, url("/conn")))
        out.append(case("reuse-%d-again" % i, url("/conn")))
    return out


def tls():
    out = []
    ca = os.path.join(CERTIFICATES, "ca.pem")
    for name, offset in (("localhost", 1), ("wrong-host", 2), ("expired", 3)):
        u = "https://localhost:%d/hello" % (PORT + offset)
        out += both("tls-%s-ca" % name, u, ca_file=ca)
        out += both("tls-%s-system" % name, u)
    out += both("tls-missing-ca-file", "https://localhost:%d/hello" % (PORT + 1), ca_file="/nonexistent.pem")
    out += both("tls-plain-to-tls-port", "http://127.0.0.1:%d/hello" % (PORT + 1))
    out += both("tls-tls-to-plain-port", "https://127.0.0.1:%d/hello" % PORT, ca_file=ca)
    return out


# The proxy answers every request itself, with what it was asked, so a body
# tells which way the request went and what the proxy saw of it.
PROXY_PORT = PORT + 9


def start_proxy():
    listener = socket.create_server(("127.0.0.1", PROXY_PORT))

    def serve():
        while True:
            c, _ = listener.accept()
            with c:
                head = b""
                while b"\r\n\r\n" not in head:
                    piece = c.recv(65536)
                    if not piece:
                        break
                    head += piece
                body = b"proxy: " + b"\n".join(sorted(head.split(b"\r\n")))
                c.sendall(b"HTTP/1.1 200 OK\r\nContent-Length: %d\r\nConnection: close\r\n\r\n" % len(body) + body)
    threading.Thread(target=serve, daemon=True).start()


def proxies():
    out = []
    proxy = "http://127.0.0.1:%d" % PROXY_PORT
    key = [("Authorization", "Bearer secret")]
    urls = {"address": BASE + "/echo", "name": "http://localhost:%d/echo" % PORT, "other": "http://vendor.test/echo"}
    lists = {"unset": None, "all": "*", "empty": "", "address": "127.0.0.1", "network": "127.0.0.0/8",
             "name": "localhost", "commas": "example.test,127.0.0.1", "spaces": "example.test localhost",
             "domain": ".test", "port": "127.0.0.1:%d" % PORT, "other": "example.test"}
    for ename, environment in (("proxy", {"http_proxy": proxy}), ("all", {"ALL_PROXY": proxy}),
                               ("except", {"http_proxy": proxy, "no_proxy": "127.0.0.1"})):
        for uname, u in urls.items():
            for lname, hosts in lists.items():
                options = {} if hosts is None else dict(no_proxy=hosts)
                if uname == "other" and lname in ("all", "domain"):
                    continue
                out.append(case("proxy-%s-%s-%s" % (ename, uname, lname), u, headers=key, environment=environment,
                                **options))
    return out


# curl has no idle timeout and no cancellation: these run through the
# library alone, each with the outcome it must have and the status a whole
# and a streamed request report; a whole request that fails reports none.
def library_only():
    out = []
    slow = url("/slowread?chunk=1048576&gap=50")
    for kind in ("bytes", "port-length"):
        out += both("idle-upload-" + kind, slow, method="POST", body=(kind, "*50331648"), curl=False,
                    expect=("ok", 200, 200), idle_timeout=1000)
    out += both("idle-redirect-chain", url("/redirect/302/4?delay=300&to=/hello"), curl=False,
                expect=("ok", 200, 200), idle_timeout=500)
    out += both("idle-before-head", url("/echo?delay=800"), curl=False, expect=("timeout", None, None),
                idle_timeout=500)
    out += both("idle-mid-body", url("/hang?ms=3000&head=1"), curl=False, expect=("timeout", None, 200),
                idle_timeout=500)
    out += both("idle-slow-error-fail", url("/status/500?stall=3000"), curl=False,
                expect=("status-error", 500, 500), idle_timeout=500, fail_on_error=True)
    out += both("cancel-before-head", url("/hang?ms=3000"), curl=False, expect=("cancelled", None, None),
                cancel_after=200)
    out += both("cancel-mid-body", url("/hang?ms=3000&head=1"), curl=False, expect=("cancelled", None, 200),
                cancel_after=200)
    out += both("cancel-during-redirect", url("/redirect/302/3?delay=300&to=/hello"), curl=False,
                expect=("cancelled", None, None), cancel_after=400)
    out += both("cancel-error-body-fail", url("/status/500?stall=3000"), curl=False,
                expect=("cancelled", None, None), cancel_after=300, fail_on_error=True)
    return out


def body_data(text):
    return b"u" * int(text[1:]) if text.startswith("*") else text.encode()


def scheme_value(v):
    if v is None or v is False:
        return "#f"
    if v is True:
        return "#t"
    if isinstance(v, int):
        return str(v)
    if isinstance(v, str):
        return json.dumps(v)
    raise TypeError(v)


def scheme_case(c):
    headers = "(" + " ".join("(%s . %s)" % (scheme_value(n), scheme_value(v)) for n, v in c["headers"]) + ")"
    body = "#f" if not c["body"] else "(%s %s)" % (c["body"][0], scheme_value(c["body"][1]))
    options = "(" + " ".join("(%s . %s)" % (k.replace("_", "-"), scheme_value(v))
                             for k, v in c["options"].items()) + ")"
    return "(%s %s %s %s %s %s %s)" % (scheme_value(c["id"]), c["mode"], scheme_value(c["method"]),
                                       scheme_value(c["url"]), headers, body, options)


# The environment is the driver's, so the cases of each environment have a
# driver of their own.
def run_library(cases):
    out = {}
    environments = []
    for c in cases:
        if c["environment"] not in environments:
            environments.append(c["environment"])
    for e in environments:
        out.update(run_driver([c for c in cases if c["environment"] == e], e))
    return out


def run_driver(cases, environment):
    with open(os.path.join(OUT, "cases.ss"), "w", encoding="utf-8") as f:
        for c in cases:
            f.write(scheme_case(c) + "\n")
    r = subprocess.run([SCHEME, "--libdirs", LIBDIRS, "--program", os.path.join(HERE, "driver.sps"),
                        os.path.join(OUT, "cases.ss"), OUT], env={**ENVIRONMENT, **environment}, capture_output=True, text=True)
    if r.returncode != 0 or r.stderr.strip():
        sys.exit("the driver failed (%d):\n%s" % (r.returncode, r.stderr[-3000:]))
    with open(os.path.join(OUT, "results.ss"), encoding="utf-8") as f:
        return parse_results(f.read())


def parse_results(text):
    tokens = re.findall(r'"(?:\\.|[^"\\])*"|\(|\)|[^\s()]+', text)
    pos = 0

    def read():
        nonlocal pos
        t = tokens[pos]
        pos += 1
        if t == "(":
            items = []
            while tokens[pos] != ")":
                if tokens[pos] == ".":
                    pos += 1
                    tail = read()
                    pos += 1
                    return (items[0], tail)
                items.append(read())
            pos += 1
            return items
        if t.startswith('"'):
            return json.loads(re.sub(r"\\x([0-9a-fA-F]+);", lambda m: "\\u%04x" % int(m.group(1), 16), t))
        if t == "#f":
            return None
        if t == "#t":
            return True
        try:
            return int(t)
        except ValueError:
            return t

    out = {}
    while pos < len(tokens):
        r = read()
        out[r[0]] = dict(status=r[1], headers=[tuple(h) for h in (r[2] or [])], url=r[3], error=r[5])
    return out


def whitespace(value):
    return value.strip(" \t") == ""


def curl_args(c, tag, fail):
    o = c["options"]
    path = lambda suffix: os.path.join(OUT, c["id"] + tag + suffix)
    args = [CURL, "-q", "-sS", "-o", path(".curl.body"), "-D", path(".curl.head"),
            "-w", "%{http_code}\\n%{url_effective}\\n", "-b", ""]
    # -L is CURLFOLLOW_ALL, which keeps a custom method after a 301 to 303;
    # the library follows as --follow does, with CURLFOLLOW_OBEYCODE.
    if o.get("max_redirects", 10) > 0:
        args += ["--follow", "--max-redirs", str(o.get("max_redirects", 10))]
    if fail:
        args.append("--fail")
    if o.get("resume_from") is not None:
        args += ["-C", str(o["resume_from"])]
    if o.get("decompress", True):
        args.append("--compressed")
    if o.get("ca_file"):
        args += ["--cacert", o["ca_file"]]
    if o.get("no_proxy") is not None:
        args += ["--noproxy", o["no_proxy"]]
    if o.get("timeout"):
        args += ["--max-time", "%.3f" % (o["timeout"] / 1000)]
    args += ["--connect-timeout", "%.3f" % (o.get("connect_timeout", 30000) / 1000)]
    method, body = c["method"], c["body"]
    headers = list(c["headers"])
    if method == "HEAD":
        args.append("--head")
    elif method != "POST" and (method != "GET" or body is not None):
        args += ["-X", method]
    if body is not None or method in ("POST", "PUT", "PATCH"):
        upload = path(".upload")
        with open(upload, "wb") as f:
            f.write(body_data(body[1]) if body else b"")
        # The library sends a PUT or PATCH without a body as an upload of
        # nothing, and anything else with a body as a POST.
        if body is None and method in ("PUT", "PATCH"):
            args += ["-T", upload]
        else:
            args += ["--data-binary", "@" + upload]
        if body and body[0] == "port":
            headers.append(("Transfer-Encoding", "chunked"))
        if not any(n.lower() == "content-type" for n, _ in headers):
            headers.append(("Content-Type", None))
    for name in ("User-Agent", "Expect"):
        if not any(n.lower() == name.lower() for n, _ in headers):
            headers.append((name, None))
    for n, v in headers:
        args += ["-H", "%s:" % n if v is None else ("%s;" % n if whitespace(v) else "%s: %s" % (n, v))]
    args.append(c["url"])
    return args


# Each value is read as the library reads it: UTF-8, or Latin-1 when it is
# not UTF-8.
def header_text(raw):
    try:
        return raw.decode("utf-8")
    except UnicodeDecodeError:
        return raw.decode("latin-1")


def parse_head_dump(path):
    if not os.path.exists(path):
        return []
    with open(path, "rb") as f:
        raw = f.read()
    heads = [b for b in re.split(rb"\r?\n\r?\n", raw) if b.startswith(b"HTTP/")]
    if not heads:
        return []
    out = []
    for line in re.split(rb"\r?\n", heads[-1])[1:]:
        if line[:1] in (b" ", b"\t") and out:
            out[-1] = (out[-1][0], out[-1][1] + " " + header_text(line.strip()))
        elif b":" in line:
            n, v = line.split(b":", 1)
            out.append((n.decode("latin-1").lower(), header_text(v.strip())))
    return out


def run_curl_once(c, fail, tag=""):
    for suffix in (".curl.body", ".curl.head"):
        p = os.path.join(OUT, c["id"] + tag + suffix)
        if os.path.exists(p):
            os.remove(p)
    args = curl_args(c, tag, fail)
    r = subprocess.run(args, env={**ENVIRONMENT, **c["environment"]}, capture_output=True, timeout=60)
    lines = r.stdout.decode("latin-1").split("\n")
    status = int(lines[0]) if lines and lines[0].isdigit() else None
    code = r.returncode
    if code == 0:
        error = None
    elif code == 22:
        error = ["status-error", None]
    elif code == 28:
        error = ["timeout", "operation-timedout"]
    else:
        error = ["error", CODE_NAMES[code] if code < len(CODE_NAMES) else code]
    body_path = os.path.join(OUT, c["id"] + tag + ".curl.body")
    body = b""
    if os.path.exists(body_path):
        with open(body_path, "rb") as f:
            body = f.read()
    return dict(status=status or None, headers=parse_head_dump(os.path.join(OUT, c["id"] + tag + ".curl.head")),
                url=lines[1] if len(lines) > 1 else None, body=body, error=error, args=args)


# --fail is libcurl's own check, with the 416 exemption the library keeps;
# the status, headers and body come from a run without it.
def run_curl(c):
    plain = run_curl_once(c, False)
    if c["options"].get("fail_on_error"):
        failing = run_curl_once(c, True, ".fail")
        plain["error"], plain["args"] = failing["error"], failing["args"]
    return plain


def library_body(id):
    p = os.path.join(OUT, id + ".body")
    if not os.path.exists(p):
        return None
    with open(p, "rb") as f:
        return f.read()


def describe_body(b):
    if b is None:
        return "none"
    return "%d bytes sha1 %s %r" % (len(b), hashlib.sha1(b).hexdigest()[:10], b[:24])


def error_class(e):
    return e[0] if e else "ok"


def compare(c, lib, cu):
    diffs = []
    lb = library_body(c["id"])
    le, ce = lib["error"], cu["error"]
    lclass, cclass = error_class(le), error_class(ce)
    if lclass != cclass or (le and ce and le[1] != ce[1] and lclass != "status-error"):
        diffs.append("error: library %s, curl %s" % (le and le[:2] or "ok", ce and ce[:2] or "ok"))
    if (lib["status"] or 0) != (cu["status"] or 0) and not (lib["status"] is None and lclass != "ok"):
        diffs.append("status: library %s, curl %s" % (lib["status"], cu["status"]))
    if lclass in ("ok", "status-error") and lb is not None and lb != cu["body"] and c["method"] != "HEAD":
        diffs.append("body: library %s, curl %s" % (describe_body(lb), describe_body(cu["body"])))
    if lclass == "ok" and cclass == "ok":
        lh = [(n, v) for n, v in lib["headers"] if n != "x-peer-port"]
        ch = [(n, v) for n, v in cu["headers"] if n != "x-peer-port"]
        if lh != ch:
            diffs.append("headers: library %s, curl %s" % (lh, ch))
        if lib["url"] != cu["url"]:
            diffs.append("url: library %s, curl %s" % (lib["url"], cu["url"]))
    return diffs


def check_expected(c, lib):
    kind, whole, stream = c["expect"]
    status = whole if c["mode"] == "whole" else stream
    if error_class(lib["error"]) != kind or lib["status"] != status:
        return ["outcome: library %s with status %s, expected %s with status %s"
                % (lib["error"] and lib["error"][:2] or "ok", lib["status"], kind, status)]
    return []


def main():
    shutil.rmtree(OUT, ignore_errors=True)
    os.makedirs(OUT)
    cases = matrix() + redirects() + bodies() + responses() + timeouts() + tls() + proxies() + library_only()
    assert len({c["id"] for c in cases}) == len(cases), "case names repeat"
    start_proxy()
    server = subprocess.Popen([sys.executable, os.path.join(HERE, "server.py"), str(PORT), CERTIFICATES],
                              stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True)
    try:
        if server.stdout.readline().strip() != "ready":
            sys.exit("the server did not start")
        start = time.monotonic()
        lib = run_library(cases)
        report = {}
        for c in cases:
            l = lib.get(c["id"])
            if l is None:
                report[c["id"]] = ["library: no result"]
            elif c["curl"]:
                report[c["id"]] = compare(c, l, run_curl(c))
            else:
                report[c["id"]] = check_expected(c, l)
    finally:
        server.stdin.close()
        server.wait()
    with open(os.path.join(OUT, "report.json"), "w") as f:
        json.dump(report, f, indent=1)
    failures = []
    for id, diffs in report.items():
        for d in diffs:
            if not any(re.search(cp, id) and re.search(dp, d) for cp, dp, _ in INTENDED):
                failures.append("%s: %s" % (id, d[:600]))
    for cp, dp, reason in INTENDED:
        covered = [id for id in report if re.search(cp, id)]
        if not covered:
            failures.append("intended difference matches no case: %s" % cp)
        for id in covered:
            if not any(re.search(dp, d) for d in report[id]):
                failures.append("%s: intended difference no longer shows: %s" % (id, reason))
    intended = sum(1 for id in report if any(re.search(cp, id) for cp, _, _ in INTENDED))
    print("differential: %d cases, %d through curl, %d with an intended difference, %d failures, %.0f s"
          % (len(cases), sum(1 for c in cases if c["curl"]), intended, len(failures), time.monotonic() - start))
    for f in failures:
        print("FAIL " + f)
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
