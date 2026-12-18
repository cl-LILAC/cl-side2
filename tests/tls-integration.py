"""A local server checks exactly when an authenticated Upgrade becomes visible."""
import base64
import hashlib
import os
from pathlib import Path
import socket
import ssl
import subprocess
import tempfile
import time


def certificate(root, label):
    crt, key = root / (label + ".pem"), root / (label + ".key")
    subprocess.run(["openssl", "req", "-x509", "-days", "1", "-nodes", "-newkey", "ec",
                    "-pkeyopt", "ec_paramgen_curve:P-256", "-config", os.devnull,
                    "-subj", "/CN=localhost", "-addext", "subjectAltName=DNS:localhost",
                    "-keyout", key, "-out", crt], check=True, capture_output=True)
    return crt, key


def main():
    with tempfile.TemporaryDirectory(prefix="cl-side2-tls-") as tmp, socket.socket() as listener:
        root = Path(tmp)
        cert, key = certificate(root, "server")
        other, _ = certificate(root, "other")
        ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        ctx.minimum_version = ssl.TLSVersion.TLSv1_3
        ctx.load_cert_chain(cert, key)
        listener.bind(("127.0.0.1", 0))
        listener.listen()
        listener.settimeout(8)
        with socket.socket() as closed:
            closed.bind(("127.0.0.1", 0))
            unused = closed.getsockname()[1]
        client = subprocess.Popen([os.environ.get("SBCL", "sbcl"), "--noinform", "--script",
                                   "tests/tls-client.lisp", str(listener.getsockname()[1]),
                                   str(unused), cert, other])
        try:
            for _ in range(2):
                with listener.accept()[0] as raw:
                    raw.settimeout(3)
                    try:
                        with ctx.wrap_socket(raw, server_side=True):
                            raise AssertionError("untrusted TLS peer was accepted")
                    except ssl.SSLError as exc:
                        assert "ALERT" in exc.reason
            with listener.accept()[0] as raw, ctx.wrap_socket(raw, server_side=True) as peer:
                peer.settimeout(3)
                assert peer.version() == "TLSv1.3"
                request = b""
                while b"\r\n\r\n" not in request:
                    chunk = peer.recv(4096)
                    assert chunk
                    request += chunk
                assert request.count(b"Authorization: Bearer only-after-verification\r\n") == 1
                assert request.startswith(b"GET /v2 HTTP/1.1\r\n")
                nonce = request.split(b"Sec-WebSocket-Key: ")[1].split(b"\r\n")[0]
                accept = base64.b64encode(hashlib.sha1(
                    nonce + b"258EAFA5-E914-47DA-95CA-C5AB0DC85B11").digest())
                peer.sendall(b"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n"
                             b"Connection: Upgrade\r\nSec-WebSocket-Protocol: side2.v2\r\n"
                             b"Sec-WebSocket-Accept: " + accept + b"\r\n\r\n")
                peer.recv(256)
            # No hooks must never expose a raw HTTP request.
            with listener.accept()[0] as raw:
                raw.settimeout(3)
                assert raw.recv(4096) == b""
            with listener.accept()[0] as raw:
                raw.settimeout(4)
                start = time.monotonic()
                data = bytearray()
                while True:
                    chunk = raw.recv(4096)
                    if not chunk:
                        break
                    data.extend(chunk)
                assert time.monotonic() - start < 3.5
                assert data[:1] == b"\x16" and b"Authorization" not in data
            assert client.wait(timeout=4) == 0
        finally:
            if client.poll() is None:
                client.kill()
                client.wait()
    print("WSS verified DNS, IP rejection, issuer rejection, fallback, adapter failure and timeout")


if __name__ == "__main__":
    main()
