"""Select one Home generation and run its programs in an explicit environment."""

import argparse
import json
import os
from pathlib import Path
import pwd
import sys


def prepare():
    raw_home = os.environ.get("HOME", "")
    if not raw_home or not Path(raw_home).is_absolute():
        raise ValueError("HOME must name an existing absolute directory")
    home = Path(raw_home).resolve(strict=True)
    if not home.is_dir():
        raise ValueError("HOME must be a directory")
    generation = (home / ".guix-home").resolve(strict=True)
    profile = generation / "profile"
    programs = {
        name: profile / "bin" / name
        for name in ("paseo", "codex", "bash", "git", "ps", "env", "dirname", "readlink")
    }
    for program in programs.values():
        if not os.access(program, os.X_OK):
            raise ValueError(f"required executable missing: {program}")
    certs = profile / "etc/ssl/certs"
    bundle = certs / "ca-certificates.crt"
    if not bundle.is_file():
        raise ValueError(f"CA bundle missing: {bundle}")

    user = pwd.getpwuid(os.getuid()).pw_name
    environment = {
        "HOME": str(home),
        "USER": user,
        "LOGNAME": user,
        "HOME_ENVIRONMENT": str(generation),
        "GUIX_PROFILE": str(profile),
        "PATH": str(profile / "bin"),
        "SHELL": str(programs["bash"]),
        "LANG": "C.UTF-8",
        "TMPDIR": "/tmp",
        "XDG_CONFIG_HOME": str(home / ".config"),
        "XDG_CACHE_HOME": str(home / ".cache"),
        "XDG_DATA_HOME": str(home / ".local/share"),
        "XDG_STATE_HOME": str(home / ".local/state"),
        "PASEO_HOME": str(home / ".paseo"),
        "CODEX_HOME": str(home / ".codex"),
        "SSL_CERT_DIR": str(certs),
        "SSL_CERT_FILE": str(bundle),
        "GIT_SSL_CAINFO": str(bundle),
        "NODE_EXTRA_CA_CERTS": str(bundle),
    }
    return home, generation, programs, environment


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--listen", help="Paseo deployment listen address")
    parser.add_argument("--no-relay", action="store_true")
    parser.add_argument("program", choices=("check", "paseo", "codex", "shell"))
    parser.add_argument("args", nargs=argparse.REMAINDER)
    options = parser.parse_args()
    try:
        home, generation, programs, environment = prepare()
        if options.listen:
            environment["PASEO_LISTEN"] = options.listen
        if options.no_relay:
            environment["PASEO_RELAY_ENABLED"] = "false"
        if options.program == "check":
            print(json.dumps({
                "generation": str(generation),
                "programs": {k: str(v.resolve(strict=True)) for k, v in programs.items()},
                "environment": environment,
            }, indent=2))
            return
        program = programs["bash" if options.program == "shell" else options.program]
        for name in ("PASEO_HOME", "CODEX_HOME"):
            Path(environment[name]).mkdir(mode=0o700, exist_ok=True)
        if options.program == "paseo":
            config = Path(environment["PASEO_HOME"]) / "config.json"
            if not config.exists():
                template = generation / "files/.config/pylon/paseo-example.json"
                # Seed mutable configuration once; subsequent launches preserve it.
                with config.open("x") as destination:
                    destination.write(template.read_text())
                config.chmod(0o600)
        os.chdir(home)
        os.execve(program, [str(program), *options.args], environment)
    except (OSError, ValueError) as error:
        print(f"paseo-home: {error}", file=sys.stderr)
        sys.exit(1)


if __name__ == "__main__":
    main()
