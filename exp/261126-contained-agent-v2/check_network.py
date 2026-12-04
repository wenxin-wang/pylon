"""Check DNS, TCP and verified TLS without credentials or HTTP requests.

home_init runs this source with the fixture's isolated Python. Output contains
only the selected host, port, completed checks and an error class on failure.
"""

import json
import socket
import ssl
import sys


def check(host, port):
    report = {"host": host, "port": port, "dns": False, "tcp": False, "tls": False}
    try:
        socket.getaddrinfo(host, port, type=socket.SOCK_STREAM)
        report["dns"] = True
        # create_default_context uses SSL_CERT_FILE supplied by the entrypoint;
        # hostname and certificate-chain verification remain enabled.
        context = ssl.create_default_context()
        with socket.create_connection((host, port), timeout=10) as connection:
            report["tcp"] = True
            with context.wrap_socket(connection, server_hostname=host) as secure:
                report["tls"] = True
                report["protocol"] = secure.version()
    except (OSError, ValueError) as error:
        report["error"] = type(error).__name__
    return report


if __name__ == "__main__":
    result = check(sys.argv[1], int(sys.argv[2]))
    print(json.dumps(result), flush=True)
    raise SystemExit(0 if result["tls"] else 1)
