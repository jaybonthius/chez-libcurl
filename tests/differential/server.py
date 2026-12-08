import gzip
import os
import socket
import socketserver
import ssl
import struct
import sys
import threading
import time
import zlib
from http.server import BaseHTTPRequestHandler
from urllib.parse import parse_qs, urlsplit

HERE = os.path.dirname(os.path.abspath(__file__))


def pattern(n):
    return bytes((i * 7) & 255 for i in range(n))


TEXT = b"".join(b"line %d of a body that compresses well\n" % i for i in range(500))

# Python's standard library has no brotli or zstd encoder, so TEXT comes
# encoded with those from files made by the brotli and zstd programs.
def read_fixture(name):
    with open(os.path.join(HERE, name), "rb") as f:
        return f.read()


FIXTURES = {"br": read_fixture("text.br"), "zstd": read_fixture("text.zst")}


def encode(data, enc):
    if enc == "gzip":
        return gzip.compress(data, mtime=0)
    if enc == "deflate":
        return zlib.compress(data)
    if enc in FIXTURES:
        assert data == TEXT, "only TEXT has a %s encoding" % enc
        return FIXTURES[enc]
    return data


class Handler(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *args):
        pass

    def read_body(self):
        if self.headers.get("transfer-encoding", "").lower() == "chunked":
            out = b""
            while True:
                size = int(self.rfile.readline().strip().split(b";")[0], 16)
                if size == 0:
                    while self.rfile.readline() not in (b"\r\n", b"\n", b""):
                        pass
                    return out
                out += self.rfile.read(size)
                self.rfile.readline()
        n = int(self.headers.get("content-length", "0") or 0)
        return self.rfile.read(n) if n else b""

    def raw(self, data):
        self.wfile.write(data)
        self.wfile.flush()

    def send(self, status, headers, body, reason=None):
        lines = ["HTTP/1.1 %d %s" % (status, reason or self.responses.get(status, ("X",))[0])]
        names = [h[0].lower() for h in headers]
        if ("content-length" not in names and "transfer-encoding" not in names
                and status not in (204, 304) and not 100 <= status < 200):
            headers = headers + [("Content-Length", str(len(body)))]
        lines += ["%s: %s" % h for h in headers]
        self.raw(("\r\n".join(lines) + "\r\n\r\n").encode("latin-1"))
        if self.command != "HEAD" and body:
            self.raw(body)

    def do_GET(self):
        self.route()

    do_HEAD = do_POST = do_PUT = do_PATCH = do_DELETE = do_GET

    def route(self):
        url = urlsplit(self.path)
        q = {k: v[-1] for k, v in parse_qs(url.query).items()}
        name = url.path.strip("/").split("/")[0]
        handler = getattr(self, "r_" + name.replace("-", "_"), None)
        if not handler:
            self.read_body()
            return self.send(404, [("Content-Type", "text/plain")], b"no such route\n")
        return handler(url.path, q)

    # /file: size bytes, or TEXT with text=1; ranges unless ranges=0; the
    # encoding enc when the request accepts it, or always with force=1, when
    # ranges count the encoded bytes, as for an object stored compressed.
    def r_file(self, path, q):
        self.read_body()
        data = TEXT if q.get("text") else pattern(int(q.get("size", "1000")))
        enc = q.get("enc")
        headers = [("Content-Type", "application/octet-stream")]
        if enc and (q.get("force") == "1" or enc in self.headers.get("accept-encoding", "")):
            data = encode(data, enc)
            headers.append(("Content-Encoding", enc))
        rng = self.headers.get("range")
        if rng and q.get("ranges", "1") == "1":
            start = int(rng.split("=")[1].split("-")[0])
            if start >= len(data):
                return self.send(416, [("Content-Range", "bytes */%d" % len(data)),
                                       ("Content-Type", "text/plain")], b"range not satisfiable\n")
            return self.send(206, headers + [("Content-Range", "bytes %d-%d/%d"
                                                % (start, len(data) - 1, len(data)))], data[start:])
        if q.get("chunked") == "1":
            self.send(200, headers + [("Transfer-Encoding", "chunked")], b"")
            if self.command == "HEAD":
                return
            for i in range(0, len(data), 4096):
                piece = data[i:i + 4096]
                self.raw(b"%x\r\n" % len(piece) + piece + b"\r\n")
            return self.raw(b"0\r\n\r\n")
        return self.send(200, headers, data)

    # /status/CODE: a line, or size bytes; ranges ignored; stall=MS sends
    # the head and part of the body, then waits.
    def r_status(self, path, q):
        self.read_body()
        code = int(path.split("/")[2])
        body = pattern(int(q["size"])) if "size" in q else b"status %d\n" % code
        headers = [("Content-Type", "text/plain")]
        if q.get("enc") and q["enc"] in self.headers.get("accept-encoding", ""):
            body = encode(body, q["enc"])
            headers.append(("Content-Encoding", q["enc"]))
        if q.get("stall"):
            headers.append(("Content-Length", str(len(body) + 100)))
            self.send(code, headers, b"")
            self.raw(body)
            time.sleep(float(q["stall"]) / 1000)
            self.close_connection = True
            return
        if q.get("chunked") == "1":
            self.send(code, headers + [("Transfer-Encoding", "chunked")], b"")
            return self.raw(b"%x\r\n" % len(body) + body + b"\r\n0\r\n\r\n")
        return self.send(code, headers, body)

    # /redirect/CODE/N?to=PATH: N redirects of CODE, then PATH.
    def r_redirect(self, path, q):
        self.read_body()
        parts = path.split("/")
        code, n = int(parts[2]), int(parts[3])
        if q.get("delay"):
            time.sleep(float(q["delay"]) / 1000)
        if n > 1:
            target = "/redirect/%d/%d?%s" % (code, n - 1, urlsplit(self.path).query)
        else:
            target = q.get("to", "/echo")
        headers = [("Location", target)]
        if q.get("cookie"):
            headers.append(("Set-Cookie", "hop=%d; Path=/" % n))
        return self.send(code, headers, b"redirect body\n" if q.get("body") == "1" else b"")

    def r_echo(self, path, q):
        body = self.read_body()
        if q.get("delay"):
            time.sleep(float(q["delay"]) / 1000)
        headers = [("X-Method", self.command), ("X-Body-Length", str(len(body))), ("X-Path", self.path)]
        headers += [("X-Request-" + k, v) for k, v in self.headers.items()]
        return self.send(200, headers, body)

    def r_headers(self, path, q):
        self.read_body()
        kind = path.split("/")[2]
        if kind == "dup":
            return self.send(200, [("Set-Cookie", "a=1"), ("X-Dup", "one"), ("Set-Cookie", "b=2"),
                                   ("X-Dup", "two")], b"ok\n")
        if kind == "fold":
            return self.raw(b"HTTP/1.1 200 OK\r\nX-Folded: first\r\n  second\r\n\tthird\r\n"
                            b"Content-Length: 3\r\n\r\nok\n")
        if kind == "long":
            return self.send(200, [("X-Long", "v" * int(q.get("n", "90000")))], b"ok\n")
        if kind == "many":
            return self.send(200, [("X-H%d" % i, str(i)) for i in range(int(q.get("n", "1000")))], b"ok\n")
        if kind == "latin1":
            return self.raw(b"HTTP/1.1 200 OK\r\nContent-Disposition: attachment; filename=\"caf\xe9.txt\"\r\n"
                            b"Content-Length: 3\r\n\r\nok\n")
        if kind == "utf8":
            return self.raw(b"HTTP/1.1 200 OK\r\nContent-Disposition: attachment; filename=\"caf\xc3\xa9.txt\"\r\n"
                            b"Content-Length: 3\r\n\r\nok\n")
        if kind == "empty":
            return self.raw(b"HTTP/1.1 200 OK\r\nX-Empty:\r\nX-Spaces:   \r\nX-Trail: value   \r\n"
                            b"Content-Length: 3\r\n\r\nok\n")
        if kind == "trailer":
            return self.raw(b"HTTP/1.1 200 OK\r\nTrailer: X-Sum\r\nTransfer-Encoding: chunked\r\n\r\n"
                            b"3\r\nok\n\r\n0\r\nX-Sum: 42\r\n\r\n")
        if kind == "early-hints":
            self.raw(b"HTTP/1.1 103 Early Hints\r\nLink: </a.css>; rel=preload\r\n\r\n")
            return self.send(200, [("X-Final", "yes")], b"ok\n")
        if kind == "nul":
            return self.raw(b"HTTP/1.1 200 OK\r\nX-Nul: a\x00b\r\nContent-Length: 3\r\n\r\nok\n")

    def r_broken(self, path, q):
        self.read_body()
        kind = path.split("/")[2]
        self.close_connection = True
        replies = {
            "short": b"HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\n" + b"x" * 50,
            "chunk-cut": b"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n10\r\n" + b"x" * 8,
            "chunk-bad": b"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\nxx\r\n0\r\n\r\n",
            "http09": b"just some bytes\n",
            "bad-status": b"HTTP/1.1 abc Weird\r\nContent-Length: 0\r\n\r\n",
            "close-delimited": b"HTTP/1.1 200 OK\r\nConnection: close\r\n\r\nuntil close\n",
            "bad-gzip": b"HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\nContent-Length: 10\r\n\r\n0123456789",
            "unknown-enc": b"HTTP/1.1 200 OK\r\nContent-Encoding: compress\r\nContent-Length: 10\r\n\r\n0123456789",
            "two-locations": b"HTTP/1.1 302 Found\r\nLocation: /echo\r\nLocation: /hello\r\nContent-Length: 0\r\n\r\n",
            "error-short": b"HTTP/1.1 500 Internal\r\nContent-Length: 100\r\n\r\n" + b"e" * 20,
        }
        if kind == "reset":
            # A reset alone: one after a reply, or after the FIN a server's
            # close sends first, reaches the client before or after it reads
            # what came first, so that its failure would depend on timing.
            self.connection.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
            os.close(self.connection.detach())
            return
        self.raw(replies[kind])

    # Answers before reading the request's body, then reads it to its end:
    # a close with the body unread would reset the connection, and the
    # client could lose the answer.
    def r_early(self, path, q):
        self.close_connection = True
        self.raw(b"HTTP/1.1 %d Early\r\nContent-Length: 6\r\nConnection: close\r\n\r\nearly\n"
                 % int(q.get("code", "413")))
        while self.rfile.read1(65536):
            pass

    # Reads the request's body chunk bytes every gap ms, so that a client's
    # sends outlast the system's buffers.
    def r_slowread(self, path, q):
        n = int(self.headers.get("content-length", "0"))
        chunk, gap = int(q.get("chunk", "65536")), float(q.get("gap", "100")) / 1000
        got = 0
        while got < n:
            piece = self.rfile.read(min(chunk, n - got))
            if not piece:
                break
            got += len(piece)
            time.sleep(gap)
        return self.send(200, [("X-Got", str(got))], b"read\n")

    def r_hang(self, path, q):
        self.read_body()
        if q.get("head") == "1":
            self.raw(b"HTTP/1.1 200 OK\r\nContent-Length: 1000\r\n\r\nfirst")
        time.sleep(float(q.get("ms", "5000")) / 1000)
        self.close_connection = True

    def r_hello(self, path, q):
        self.read_body()
        return self.send(200, [("Content-Type", "text/plain")], b"hello, world\n")

    def r_conn(self, path, q):
        self.read_body()
        return self.send(200, [("X-Peer-Port", str(self.client_address[1]))], b"conn\n")


class Server(socketserver.ThreadingMixIn, socketserver.TCPServer):
    daemon_threads = True
    allow_reuse_address = True

    def handle_error(self, request, client_address):
        pass


# Listens on port for HTTP, and on the three ports after it for HTTPS with
# the certificates for localhost, for another name, and expired; serves
# until its standard input closes.
def main():
    port, certificates = int(sys.argv[1]), sys.argv[2]
    servers = [Server(("127.0.0.1", port), Handler)]
    for offset, name in ((1, "localhost"), (2, "wrong-host"), (3, "expired")):
        server = Server(("127.0.0.1", port + offset), Handler)
        context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        context.load_cert_chain(os.path.join(certificates, name + ".pem"),
                                os.path.join(certificates, name + "-key.pem"))
        server.socket = context.wrap_socket(server.socket, server_side=True)
        servers.append(server)
    for server in servers:
        threading.Thread(target=server.serve_forever, daemon=True).start()
    print("ready", flush=True)
    sys.stdin.read()


if __name__ == "__main__":
    main()
