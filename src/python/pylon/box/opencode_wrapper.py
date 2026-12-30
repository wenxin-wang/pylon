#!/usr/bin/python3 -I
"""Let Paseo replace a long-lived OpenCode server once its sessions and projects are idle."""

import base64
import json
import os
import re
import signal
import subprocess
import sys
import threading
import time
import urllib.error
import urllib.parse
import urllib.request


POLL_SECONDS = 2.0
IDLE_CONFIRM_SECONDS = 1.0
LISTENING = re.compile(rb"server listening on (http://(?:127\.0\.0\.1|localhost|\[::1\]):\d+)\r?\n")


def find_real_opencode(path_env, self_path):
    wrapper = os.path.realpath(self_path)
    for directory in path_env.split(os.pathsep):
        candidate = os.path.join(directory, "opencode")
        real = os.path.realpath(candidate)
        if real != wrapper and os.path.isfile(candidate) and os.access(candidate, os.X_OK):
            return candidate, real
    return None, None


def _seconds(name, default):
    try:
        value = float(os.environ.get(name, default))
    except ValueError:
        return default
    return value if 0 < value <= threading.TIMEOUT_MAX else default


class _NoRedirect(urllib.request.HTTPRedirectHandler):
    # Only the original loopback endpoint can receive credentials or confirm idle.
    def redirect_request(self, *args):
        return None


def _get_json(opener, url, headers):
    request = urllib.request.Request(url, headers=headers)
    with opener.open(request, timeout=2.0) as response:
        if response.status != 200:
            return None
        return json.load(response)


def _location_idle(opener, server_url, headers, directory):
    query = urllib.parse.urlencode({"location[directory]": directory})
    for endpoint, busy in (("shell", ("running",)), ("pty", (None, "running"))):
        body = _get_json(opener, f"{server_url}/api/{endpoint}?{query}", headers)
        if not isinstance(body, dict) or not isinstance(body.get("data"), list):
            return False
        for item in body["data"]:
            if not isinstance(item, dict) or item.get("status") in busy:
                return False
    for endpoint in ("permission/request", "form"):
        body = _get_json(opener, f"{server_url}/api/{endpoint}?{query}", headers)
        if not isinstance(body, dict) or body.get("data") != []:
            return False
    return True


def _idle(server_url):
    try:
        headers = {}
        password = os.environ.get("OPENCODE_PASSWORD") or os.environ.get("OPENCODE_SERVER_PASSWORD")
        if password:
            token = base64.b64encode(("opencode:" + password).encode()).decode("ascii")
            headers["Authorization"] = "Basic " + token
        opener = urllib.request.build_opener(urllib.request.ProxyHandler({}), _NoRedirect())
        sessions = _get_json(opener, server_url + "/api/session/active", headers)
        if not isinstance(sessions, dict) or sessions.get("data") != {}:
            return False

        # Background commands and pending requests can outlive a session turn.
        locations = _get_json(opener, server_url + "/api/debug/location", headers)
        if not isinstance(locations, list):
            return False
        directories = []
        for location in locations:
            directory = location.get("directory") if isinstance(location, dict) else None
            if not isinstance(directory, str) or not directory:
                return False
            directories.append(directory)
        return all(_location_idle(opener, server_url, headers, directory)
                   for directory in dict.fromkeys(directories))
    except urllib.error.HTTPError as error:
        error.close()
        return False
    except Exception:
        # A failed probe must neither interrupt a turn nor log request details.
        return False


def _serve(initial_real, argv, self_path):
    poll = _seconds("PYLON_OPENCODE_RELOAD_POLL_SECONDS", POLL_SECONDS)
    confirm = _seconds("PYLON_OPENCODE_RELOAD_IDLE_SECONDS", IDLE_CONFIRM_SECONDS)
    proc = None
    server_url = None
    stopping = None
    reloading = False

    def forward_stdout():
        nonlocal server_url
        pending = b""
        with proc.stdout:
            while chunk := os.read(proc.stdout.fileno(), 4096):
                sys.stdout.buffer.write(chunk)
                sys.stdout.buffer.flush()
                if server_url is None:
                    pending += chunk
                    match = LISTENING.search(pending)
                    if match:
                        server_url = match[1].decode("ascii")
                    # Keep only enough for a listening line split across reads.
                    pending = pending[-128:]

    def stop(signum, frame=None):
        nonlocal stopping
        if stopping is None:
            stopping = signum
            signal.alarm(5)
        if proc is None:
            return  # Repeat the signal once Popen returns.
        if signum == signal.SIGTERM:
            proc.terminate()
        else:
            proc.send_signal(signum)

    def changed():
        _, current = find_real_opencode(os.environ.get("PATH", ""), self_path)
        return current is not None and current != initial_real

    def watch_profile():
        nonlocal reloading
        idle_once = False
        while stopping is None and proc.poll() is None:
            time.sleep(confirm if idle_once else poll)
            if stopping is not None or proc.poll() is not None:
                return
            if not changed() or not server_url or not _idle(server_url):
                idle_once = False
                continue
            # The profile may have disappeared or rolled back during the request.
            if not changed():
                idle_once = False
                continue
            if idle_once:
                if stopping is None and proc.poll() is None:
                    reloading = True
                    stop(signal.SIGTERM)
                return
            idle_once = True

    signal.signal(signal.SIGTERM, stop)
    signal.signal(signal.SIGINT, stop)
    signal.signal(signal.SIGALRM, lambda *_: proc.kill())
    proc = subprocess.Popen(
        [initial_real, *argv], stdin=sys.stdin, stdout=subprocess.PIPE, stderr=sys.stderr,
    )
    if stopping is not None:
        stop(stopping)
    output = threading.Thread(target=forward_stdout, daemon=True)
    output.start()
    # Keep the wait independent of both the polling interval and any HTTP timeout.
    threading.Thread(target=watch_profile, daemon=True).start()
    code = proc.wait()
    signal.alarm(0)
    output.join(timeout=1)
    if reloading:
        return 0
    return code if code >= 0 else 128 - code


def main(argv):
    self_path = os.path.realpath(__file__)
    _, real = find_real_opencode(os.environ.get("PATH", ""), self_path)
    if real is None:
        print("opencode: command not found", file=sys.stderr)
        return 127
    if (os.environ.get("PYLON_OPENCODE_WRAPPER") == "0" or not argv or argv[0] != "serve"
            or "-h" in argv or "--help" in argv):
        os.execv(real, [real, *argv])
    return _serve(real, argv, self_path)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
