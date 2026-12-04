"""Check the credential-free worker against temporary local TLS certificates.

Uses an already installed OpenSSL executable only to generate disposable keys.
No provider, host credentials or external network is involved.
"""

import argparse
import json
import os
from pathlib import Path
import socket
import ssl
import subprocess
import sys
import tempfile
import threading
import traceback


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--openssl", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(mode=0o700, parents=True, exist_ok=False)
    checks = []

    def check(name, condition):
        checks.append({"name": name, "passed": bool(condition)})
        if not condition:
            raise AssertionError(name)

    try:
        with tempfile.TemporaryDirectory(prefix="pylon-tls-check-") as temporary:
            root = Path(temporary)
            cert, key = root / "cert.pem", root / "key.pem"
            result = subprocess.run([str(args.openssl), "req", "-x509", "-newkey", "rsa:2048", "-nodes",
                "-keyout", str(key), "-out", str(cert), "-days", "1", "-subj", "/CN=localhost",
                "-addext", "subjectAltName=DNS:localhost"], capture_output=True, text=True, timeout=20)
            (output / "certificate-generation.stderr").write_text(result.stderr)
            check("temporary certificate generated", result.returncode == 0)
            context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
            context.load_cert_chain(cert, key)
            payloads, errors = [], []
            listener = socket.socket()
            listener.bind(("127.0.0.1", 0))
            listener.listen()
            listener.settimeout(10)
            port = listener.getsockname()[1]

            def serve():
                try:
                    for _ in range(3):
                        raw, _ = listener.accept()
                        raw.settimeout(5)
                        try:
                            with context.wrap_socket(raw, server_side=True) as connection:
                                try:
                                    payloads.append(connection.recv(1))
                                except (ConnectionResetError, BrokenPipeError):
                                    # A TLS-only client may close without close_notify.
                                    payloads.append(b"")
                        except ssl.SSLError:
                            raw.close()  # Expected for the two rejected certificates.
                except Exception:
                    errors.append(traceback.format_exc())
                finally:
                    listener.close()

            server = threading.Thread(target=serve)
            server.start()
            environment = {"PATH": os.environ["PATH"], "HOME": temporary,
                           "SSL_CERT_DIR": str(root / "no-default-certs")}
            try:
                for label, host, trusted, certificates in (
                        ("valid", "localhost", True, cert),
                        ("hostname-mismatch", "127.0.0.1", False, cert),
                        ("untrusted-ca", "localhost", False, Path("/etc/ssl/certs/ca-certificates.crt"))):
                    result = subprocess.run([sys.executable, "-I", str(Path(__file__).with_name("check_network.py")),
                        host, str(port)], env={**environment, "SSL_CERT_FILE": str(certificates)},
                        capture_output=True, text=True, timeout=10)
                    (output / f"{label}.stdout").write_text(result.stdout)
                    (output / f"{label}.stderr").write_text(result.stderr)
                    report = json.loads(result.stdout)
                    check(f"{label}: expected TLS result and exit", report["tls"] == trusted
                          and result.returncode == (0 if trusted else 1))
                    if not trusted:
                        check(f"{label}: verification enforced", report.get("error") == "SSLCertVerificationError")
            finally:
                server.join(timeout=12)
                (output / "tls-server.log").write_text("\n".join(errors))
            check("TLS server stopped without errors", not server.is_alive() and not errors)
            check("successful TLS handshake sends no application data", payloads == [b""])
            with socket.socket() as closed:
                closed.bind(("127.0.0.1", 0))
                closed_port = closed.getsockname()[1]
            result = subprocess.run([sys.executable, "-I", str(Path(__file__).with_name("check_network.py")),
                "127.0.0.1", str(closed_port)], env=environment, capture_output=True, text=True, timeout=10)
            (output / "tcp-failure.stdout").write_text(result.stdout)
            report = json.loads(result.stdout)
            check("TCP refusal never reports TLS success", report["dns"] and not report["tcp"]
                  and not report["tls"] and result.returncode == 1)
            for label, url in (("HTTP", "http://example.invalid"),
                    ("userinfo", "https://user:fixture@example.invalid"),
                    ("query", "https://example.invalid/?token=fixture"),
                    ("fragment", "https://example.invalid/#fixture"),
                    ("invalid-port", "https://example.invalid:99999"),
                    ("zero-port", "https://example.invalid:0")):
                result = subprocess.run([sys.executable, str(Path(__file__).with_name("home_init.py")),
                    "--state", str(root / "absent-state"), "check-network", "--codex", sys.executable,
                    "--url", url], capture_output=True, text=True, timeout=5)
                (output / f"{label}.stderr").write_text(result.stderr)
                check(f"refuses {label} before opening state", result.returncode == 1
                      and ("network check requires HTTPS" in result.stderr or "Port out of range" in result.stderr))
        status = "passed"
    except Exception:
        (output / "failure.log").write_text(traceback.format_exc())
        status = "failed"
    (output / "report.json").write_text(json.dumps({"status": status, "checks": checks,
        "scope": "local TLS and CLI validation; no Podman pasta or authentication"}, indent=2) + "\n")
    print(json.dumps({"status": status, "checks": len(checks)}))
    return 0 if status == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
