"""Serve one box's Unix login socket. Executed by the host Python with -I."""

import errno
import os
from pathlib import Path
import select
import signal
import socket
import subprocess
import sys


def serve(listener, box_pid, agent_pid, command):
    # Retain each connected socket so closing the listener also disconnects
    # established SSH sessions, including a client still authenticating.
    sessions = {}
    stopping = False

    def stop(signum, frame):
        nonlocal stopping
        stopping = True

    signal.signal(signal.SIGTERM, stop)
    box = os.pidfd_open(box_pid)
    agent = os.pidfd_open(agent_pid)
    try:
        listener.setblocking(False)
        listener.listen()
        Path("ready").touch(exist_ok=False)
        while not stopping:
            ready, _, _ = select.select([box, agent, listener], [], [], 0.25)
            if box in ready or agent in ready:
                if box in ready and agent not in ready:
                    signal.pidfd_send_signal(agent, signal.SIGTERM)
                break
            for process in list(sessions):
                if process.poll() is not None:
                    sessions.pop(process).close()
            if listener in ready and not stopping:
                try:
                    conn, _ = listener.accept()
                except BlockingIOError:
                    continue
                conn.setblocking(True)
                if len(sessions) >= 32:
                    conn.close()
                    continue
                process = subprocess.Popen(command, stdin=conn, stdout=conn, stderr=subprocess.DEVNULL)
                sessions[process] = conn
    finally:
        listener.close()
        disconnected = True
        for conn in sessions.values():
            try:
                conn.shutdown(socket.SHUT_RDWR)
            except OSError as error:
                if error.errno != errno.ENOTCONN:
                    disconnected = False
            conn.close()
        for process in sessions:
            if process.poll() is None:
                process.terminate()
        for process in sessions:
            try:
                process.wait(timeout=0.1)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait()
        Path("host").unlink(missing_ok=True)
        if disconnected:
            Path("ready").rename("closed")


if __name__ == "__main__":
    fd, box_pid, agent_pid = map(int, sys.argv[1:4])
    serve(socket.socket(fileno=fd), box_pid, agent_pid, sys.argv[4:])
