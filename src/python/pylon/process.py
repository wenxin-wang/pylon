"""Run Git helper processes in their own process group with timeout cleanup."""

from contextlib import contextmanager
import os
import signal
import subprocess
import threading

_PROTECTED_SIGNALS = {signal.SIGTERM, signal.SIGINT}
_state = threading.local()


@contextmanager
def single_threaded_signals():
    previous = getattr(_state, "enabled", False)
    _state.enabled = True
    try:
        yield
    finally:
        _state.enabled = previous


def _signal_protection_enabled():
    return getattr(_state, "enabled", False) and threading.active_count() == 1


def _kill_group(proc):
    try:
        os.killpg(proc.pid, signal.SIGKILL)
    except (ProcessLookupError, PermissionError):
        try:
            proc.kill()
        except ProcessLookupError:
            pass
    try:
        proc.wait(timeout=5)
    except subprocess.TimeoutExpired:
        pass
    for stream in (proc.stdin, proc.stdout, proc.stderr):
        if stream is not None:
            try:
                stream.close()
            except OSError:
                pass


def run_process(argv, *, input=None, text=False, timeout=None, env=None, cwd=None):
    previous_mask = None
    blocked = False
    if _signal_protection_enabled():
        try:
            previous_mask = signal.pthread_sigmask(signal.SIG_BLOCK, _PROTECTED_SIGNALS)
            blocked = True
        except (AttributeError, OSError, ValueError):
            pass

    def child_mask():
        if previous_mask is not None:
            try:
                signal.pthread_sigmask(signal.SIG_SETMASK, previous_mask)
            except (OSError, ValueError):
                pass

    proc = None
    restored = False
    try:
        proc = subprocess.Popen(
            argv,
            stdin=subprocess.PIPE if input is not None else subprocess.DEVNULL,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=text, env=env, cwd=cwd, start_new_session=True,
            preexec_fn=child_mask if blocked else None,
        )
        if blocked:
            restored = True
            signal.pthread_sigmask(signal.SIG_SETMASK, previous_mask)
        stdout, stderr = proc.communicate(input=input, timeout=timeout)
    except BaseException:
        if proc is not None:
            _kill_group(proc)
        raise
    finally:
        if blocked and not restored:
            signal.pthread_sigmask(signal.SIG_SETMASK, previous_mask)
    return subprocess.CompletedProcess(argv, proc.returncode, stdout, stderr)
