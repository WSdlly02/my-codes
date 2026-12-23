"""Local stand-in for jwxt.shmtu.edu.cn: an HTTP CONNECT proxy that terminates TLS with a
throwaway certificate and hands each request to `server.handler`. Never touches the real site."""
import glob
import http.client
import json
import os
from pathlib import Path
import shutil
import socket
import socketserver
import ssl
import subprocess
import threading
import time


ROOT = Path(__file__).resolve().parents[1]
# Resolve before the tests change the daemon's working directory.
DAEMON = Path(os.environ.get("COURSE_ELECTIOND_BIN", ROOT / "target/debug/course-electiond")).resolve()


def until(predicate, timeout=12):
    end = time.monotonic() + timeout
    while not predicate():
        assert time.monotonic() < end, "condition timed out"
        time.sleep(.04)


def free_port():
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


def wait_tcp(addr, timeout=12):
    host, port = addr.rsplit(":", 1)
    port = int(port)
    def ready():
        try:
            with socket.create_connection((host, port), timeout=0.2):
                return True
        except OSError:
            return False
    until(ready, timeout=timeout)


def post(addr, command, expected_status=200):
    """Return the complete JSON envelope, or the daemon's plain-text error."""
    host, port = addr.rsplit(":", 1)
    connection = http.client.HTTPConnection(host, int(port), timeout=20)
    try:
        connection.request("POST", "/v1/command", json.dumps(command),
                           {"Content-Type": "application/json"})
        response = connection.getresponse()
        text = response.read().decode()
        assert response.status == expected_status, (response.status, text)
        return json.loads(text) if expected_status == 200 else text
    finally:
        connection.close()


def page(token):
    return f'<input value="{token}" name="elecSessionTime" type="hidden">'


class Tunnel(socketserver.StreamRequestHandler):
    def handle(self):
        first = self.rfile.readline()
        if first not in self.server.allowed_connect:
            self.server.errors.append(f"unexpected CONNECT: {first!r}")
            return
        while self.rfile.readline().strip():
            pass
        self.wfile.write(b"HTTP/1.1 200 Connection established\r\n\r\n")
        self.wfile.flush()
        with self.server.tls.wrap_socket(self.connection, server_side=True) as connection:
            self.server.handler(connection, self.client_address, self.server)


class Proxy(socketserver.ThreadingTCPServer):
    daemon_threads = True


def find_openssl():
    """openssl may be missing from PATH (e.g. under nix); fall back to the nix store."""
    found = shutil.which("openssl")
    if found:
        return found
    for candidate in sorted(glob.glob("/nix/store/*openssl*/bin/openssl"), reverse=True):
        if os.path.isfile(candidate) and os.access(candidate, os.X_OK):
            return candidate
    raise SystemExit("找不到 openssl（本测试需要它生成临时自签证书）")


def start_proxy(directory, handler, hosts=("jwxt.shmtu.edu.cn",)):
    """Starts the proxy; returns it and an environment that routes a child process through it."""
    cwd = Path(directory)
    cert, key = cwd / "cert.pem", cwd / "key.pem"
    subprocess.run(
        [find_openssl(), "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
         "-keyout", str(key), "-out", str(cert), "-subj", "/CN=jwxt.shmtu.edu.cn",
         "-addext", "subjectAltName=" + ",".join(f"DNS:{host}" for host in hosts),
         "-addext", "basicConstraints=critical,CA:FALSE"],
        check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    proxy = Proxy(("127.0.0.1", 0), Tunnel)
    proxy.allowed_connect = {f"CONNECT {host}:443 HTTP/1.1\r\n".encode() for host in hosts}
    proxy.handler = handler
    proxy.errors = []
    proxy.tls = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    proxy.tls.load_cert_chain(cert, key)
    threading.Thread(target=proxy.serve_forever, daemon=True).start()
    env = os.environ.copy()
    for name in ("HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY", "http_proxy", "https_proxy", "all_proxy"):
        env[name] = f"http://127.0.0.1:{proxy.server_address[1]}"
    env.update(NO_PROXY="127.0.0.1,localhost", no_proxy="127.0.0.1,localhost", SSL_CERT_FILE=str(cert), SSL_CERT_DIR=directory)
    return proxy, env
