"""Prepare an explicit first-use HOME and enter it through the disposable fixture.

This is project working material, not box-manager. Each entry gets a new rootfs;
only STATE/home and the explicitly selected agent policy snapshot survive.
"""

import argparse
import fcntl
import json
import os
from pathlib import Path
import pwd
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import tomllib
from urllib.parse import urlsplit

from agent_policy_snapshots import copy_skill, policy_paths, selected_skills

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "home-ssh-box_20261203"))
from run import Probe

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src/python"))
from pylon.agent import codex_auth


def native(path):
    if path is None:
        raise ValueError("required tool is missing from PATH")
    path = Path(path).resolve(strict=True)
    with path.open("rb") as stream:
        if not str(path).startswith("/gnu/store/") or stream.read(4) != b"\x7fELF":
            raise ValueError("use a native /gnu/store executable, not a host wrapper")
    return path


def config_seed(path):
    text = path.read_text() if path else ""
    data = tomllib.loads(text)
    # Import model selection, not host hooks, trust, MCPs, secrets or permissions.
    scalars = {"model", "model_provider", "model_reasoning_effort", "web_search",
               "personality", "cli_auth_credentials_store"}
    if data.keys() - scalars - {"features", "model_providers"}:
        raise ValueError("seed may contain only model/provider settings, hooks feature and file auth storage")
    if any(not isinstance(data[key], str) for key in data.keys() & scalars):
        raise ValueError("seed model settings must be strings")
    if data.get("cli_auth_credentials_store", "file") != "file":
        raise ValueError("this fixture keeps auth inside its HOME; use file storage")
    features = data.get("features", {})
    if not isinstance(features, dict) or features.keys() - {"hooks"} or any(
            not isinstance(value, bool) for value in features.values()):
        raise ValueError("seed features may contain only hooks = true/false")
    providers = data.get("model_providers", {})
    if not isinstance(providers, dict):
        raise ValueError("model_providers must be a table")
    for provider in providers.values():
        if not isinstance(provider, dict) or provider.keys() - {
                "name", "base_url", "wire_api", "requires_openai_auth"}:
            raise ValueError("seed provider may contain only name, base_url, wire_api and requires_openai_auth")
        if any(not isinstance(value, bool if key == "requires_openai_auth" else str)
               for key, value in provider.items()):
            raise ValueError("invalid provider setting type")
        url = urlsplit(provider.get("base_url", "https://api.openai.com/v1"))
        if (url.scheme not in ("http", "https") or not url.hostname
                or url.username or url.password or url.query or url.fragment):
            raise ValueError("provider URL must be HTTP(S) without credentials, query or fragment")
    if "cli_auth_credentials_store" not in data:
        text = 'cli_auth_credentials_store = "file"\n' + text
    if "features" not in data:
        text += "\n[features]\nhooks = true\n"
    return text


def home_path(path):
    """Expand the owner's HOME, independently of the calling process's HOME."""
    owner_home = Path(pwd.getpwuid(os.getuid()).pw_dir)
    value = str(path)
    if value == "~" or value.startswith("~/"):
        path = owner_home / value[2:]
    elif value.startswith("~"):
        raise ValueError("named-user HOME expansion is not supported")
    path = Path(os.path.abspath(path))
    if path == owner_home or not path.is_relative_to(owner_home):
        raise ValueError("this fixture supports paths below the owner's HOME only")
    return path


def prepare(state, repositories, *, preferences=None, skills=(), config=None,
            agent_policy_snapshots=False, source_revision="unverified", box_config=None):
    seed = config_seed(config)
    auth_mode = codex_auth.read_config(box_config)
    owner_home = Path(pwd.getpwuid(os.getuid()).pw_dir)
    targets = [home_path(path) for path in repositories]
    if not targets:
        raise ValueError("select at least one local repository")
    reserved = [owner_home / name for name in
                (".codex", ".claude", ".agents", ".config", ".cache", ".local/state/agents")]
    for index, target in enumerate(targets):
        if any(target.is_relative_to(other) or other.is_relative_to(target)
               for other in reserved + targets[:index]):
            raise ValueError("repository targets overlap each other or fixture configuration")
    selected = selected_skills(skills)
    layout_format = 5 if agent_policy_snapshots else 4
    paths = policy_paths(state, layout_format)
    # Exclusive creation is deliberate: rerunning init must never overwrite trust,
    # refreshed auth, databases, or changes made inside this HOME.
    state.mkdir(mode=0o700, parents=True, exist_ok=False)
    try:
        home = state / "home"
        home.mkdir(mode=0o700)
        for relative in (".codex", ".claude", ".agents", ".local/state/agents"):
            (home / relative).mkdir(mode=0o700, parents=True, exist_ok=True)
        (home / ".codex/config.toml").write_text(seed)
        (home / ".codex/config.toml").chmod(0o600)
        if agent_policy_snapshots:
            from agent_policy_snapshots import initialize
            initialize(state, selected, preferences, source_revision)
        else:
            policy = paths.directory
            (policy / "skills").mkdir(parents=True)
            for name, source in selected.items():
                copy_skill(source, policy / "skills" / name)
            if preferences:
                shutil.copyfile(preferences.resolve(strict=True), policy / "preferences.md")
                for relative in (".codex/AGENTS.md", ".claude/CLAUDE.md"):
                    (home / relative).symlink_to(paths.mount / "preferences.md")
            for relative in (".agents/skills", ".claude/skills"):
                (home / relative).symlink_to(paths.mount / "skills")
        git = native(shutil.which("git"))
        environment = {"PATH": str(git.parent), "HOME": str(home), "LC_ALL": "C",
                       "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": "/dev/null"}

        def run_git(*arguments, check=True):
            result = subprocess.run([str(git), *map(str, arguments)], env=environment,
                                    capture_output=True, text=True, timeout=60)
            if check and result.returncode:
                raise RuntimeError(result.stderr)
            return result

        for target in targets:
            source = target.resolve(strict=True)
            destination = home / target.relative_to(owner_home)
            destination.parent.mkdir(parents=True, exist_ok=True)
            run_git("clone", "--no-hardlinks", "--dissociate", "--", source, destination)
            origin = run_git("-C", source, "config", "--get", "remote.origin.url", check=False)
            if origin.returncode not in (0, 1):
                raise RuntimeError(origin.stderr)
            url = origin.stdout.strip()
            # A host-local origin would refer to the clone itself at the same
            # absolute path inside the box. Keep only a forge/SSH remote.
            if re.match(r"^(?:https?|ssh|git)://", url) or (
                    "://" not in url and not url.startswith("file:")
                    and re.fullmatch(r"[^/:\s]+:[^:\s].*", url)):
                run_git("-C", destination, "remote", "set-url", "origin", url)
            else:
                run_git("-C", destination, "remote", "remove", "origin")
        codex_auth.initialize(home, auth_mode)
        (state / "fixture.json").write_text(json.dumps({"format": layout_format,
            "repositories": list(map(str, targets)),
            "skills": sorted(selected), "preferences": bool(preferences), "codex_auth": auth_mode}) + "\n")
        (state / "runs").mkdir(mode=0o700)
        (state / "entry.lock").touch(mode=0o600)
    except BaseException:
        shutil.rmtree(state)
        raise


def configure_codex_auth(state, config):
    """Explicitly apply first-use auth settings to an already prepared HOME."""
    mode = codex_auth.read_config(config)
    info = state.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid() or info.st_mode & 0o077:
        raise ValueError("expected this user's private fixture directory")
    with (state / "entry.lock").open("r+") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        metadata = json.loads((state / "fixture.json").read_text())
        # The runtime relies on file storage; do not change the box's user config.
        try:
            settings = tomllib.loads((state / "home/.codex/config.toml").read_text())
        except (UnicodeError, tomllib.TOMLDecodeError):
            raise ValueError("invalid box Codex configuration") from None
        if settings.get("cli_auth_credentials_store", "file") != "file":
            raise ValueError("box Codex must use file credential storage")
        result = codex_auth.initialize(state / "home", mode)
        metadata["codex_auth"] = mode
        with tempfile.NamedTemporaryFile(mode="w", dir=state, prefix=".fixture-", delete=False) as stream:
            temporary = Path(stream.name)
            try:
                json.dump(metadata, stream)
                stream.write("\n")
                stream.flush()
                os.fsync(stream.fileno())
                temporary.replace(state / "fixture.json")
            finally:
                temporary.unlink(missing_ok=True)
        return mode, result


def enter(state, backend, binary, arguments, *, podman=None, network=False,
          terminal=False, program=None, notes=None, capture=False, ca_bundle=None, directory=None,
          timeout=None, network_check=False, github_credentials=None, gh=None):
    metadata = json.loads((state / "fixture.json").read_text())
    if state.stat().st_uid != os.getuid() or state.stat().st_mode & 0o077:
        raise ValueError("expected this user's private fixture directory")
    paths = policy_paths(state, metadata["format"])
    repositories = [home_path(path) for path in metadata["repositories"]]
    directory = home_path(directory) if directory is not None else repositories[0]
    if not any(directory.is_relative_to(path) for path in repositories):
        raise ValueError("--directory must be inside a selected repository")
    if network and backend != "podman":
        raise ValueError("external network is available only through the Podman fixture")
    binary = native(binary)
    with (state / "entry.lock").open("r+") as lock:
        # One interactive process at a time in this minimal harness. This does not
        # claim the production HOME supports concurrent sessions yet.
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        output = Path(tempfile.mkdtemp(prefix="entry-", dir=state / "runs"))
        root = Path(tempfile.mkdtemp(prefix="pylon-box-"))
        probe = None
        try:
            probe = Probe(output, root, backend, podman)
            probe.report.update(network="pasta" if network else "none",
                scope="credential-free DNS/TCP/TLS; no HTTP or login" if network_check
                      else "foreground first-use HOME entry")
            probe.save()
            # The reused fixture cleans only its temporary runtime. rm does not
            # follow this symlink into the persistent HOME.
            (root / "home-a").symlink_to(state / "home", target_is_directory=True)
            if backend == "podman":
                probe.podman = probe.podman_command(root)
                info = probe.command(probe.podman + ["info", "--format=json"])
                if not json.loads(info.stdout)["host"]["security"]["rootless"]:
                    raise ValueError("use rootless Podman as an ordinary host user")
                probe.podman_ready = True
            agent, _ = probe.agent("a")  # Empty and dedicated; no host identities.
            trust = root / "trust"
            trust.mkdir()
            mounts = [(paths.directory, str(paths.mount), True)]
            if notes:
                if not notes.is_dir():
                    raise ValueError("--notes must be a directory")
                mounts.append((notes.resolve(strict=True), str(probe.home / ".local/state/agents"), False))
            git = native(shutil.which("git"))
            # Keep the host PATH private, while exposing installed native tools
            # needed by Codex's own sandbox and ordinary repository searches.
            entry_tools = {name: native(path) for name in ("bwrap", "rg", "find")
                           if (path := shutil.which(name)) is not None}
            probe.report["entry_tools"] = {name: str(path) for name, path in entry_tools.items()}
            probe.save()
            environment = {"PATH": os.pathsep.join(dict.fromkeys([
                    *([str(probe.home / ".local/bin")] if metadata["format"] in (3, 5) else []),
                    str(binary.parent), str(git.parent),
                    *(str(path.parent) for path in entry_tools.values()), probe.env["PATH"]])),
                "CODEX_HOME": str(probe.home / ".codex"),
                "XDG_CONFIG_HOME": str(probe.home / ".config"),
                "XDG_DATA_HOME": str(probe.home / ".local/share"),
                "XDG_STATE_HOME": str(probe.home / ".local/state"),
                "XDG_CACHE_HOME": str(probe.home / ".cache"),
                "TERM": "xterm-256color"}
            if github_credentials is not None:
                info = github_credentials.lstat()
                if (not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid()
                        or info.st_mode & 0o077
                        or not (github_credentials / "credentials.sock").is_socket()):
                    raise ValueError("--github-credentials needs a private host-owned socket directory")
                repository = Path(__file__).resolve().parents[2]
                gh = native(gh or shutil.which("gh"))
                client_bin = root / "github-client"
                client_bin.mkdir()
                launcher = client_bin / "pylon"
                launcher.write_text(f"#!{probe.python}\nimport runpy\n"
                    'runpy.run_path("/run/pylon/bin/pylon", run_name="__main__")\n')
                launcher.chmod(0o755)
                mounts.extend([
                    (github_credentials.resolve(strict=True), "/run/box-credentials", True),
                    (repository / "src/python", "/run/pylon/src/python", True),
                    (repository / "bin/pylon", "/run/pylon/bin/pylon", True),
                    (client_bin, "/run/pylon/client-bin", True)])
                environment["PATH"] = os.pathsep.join([
                    "/run/pylon/client-bin", str(gh.parent), environment["PATH"]])
                environment["GH_CONFIG_DIR"] = "/tmp/pylon-gh"
                probe.report["github_credentials"] = {"socket": "/run/box-credentials/credentials.sock",
                    "client": "/run/pylon/client-bin/pylon", "gh": str(gh)}
                probe.save()
            if network:
                # TLS roots are an explicit system input, never the user's keyring.
                certificates = ca_bundle or Path("/etc/ssl/certs/ca-certificates.crt")
                if not certificates.is_file():
                    raise ValueError("system CA bundle missing; provide --ca-bundle FILE")
                certificates = certificates.resolve(strict=True)
                mounts.append((certificates, "/run/box-ca.pem", True))
                environment["SSL_CERT_FILE"] = "/run/box-ca.pem"
            argv = probe.box_command("a", 1, agent, trust, extra_mounts=mounts,
                environment=environment, network="pasta" if network else "none")
            # Podman prepares resolv.conf for its network; bwrap is offline.
            if terminal and backend == "podman":
                argv.insert(argv.index("run") + 1, "--tty")
            command = [str(native(program) if program else binary), *map(str, arguments)]
            # A fixed shell program changes cwd; user arguments remain argv data.
            argv += [probe.tools["sh"], "-c", 'cd "$1" && shift && exec "$@"',
                     "entry", str(directory), *command]
            process = subprocess.Popen(argv, env=probe.env, text=True,
                stdout=subprocess.PIPE if capture else None, stderr=subprocess.PIPE if capture else None)
            probe.processes.append(process)
            try:
                stdout, stderr = process.communicate(timeout=timeout)
            except subprocess.TimeoutExpired:
                probe.report.update(status="timed_out", network="pasta" if network else "none")
                probe.save()
                raise RuntimeError(f"entry exceeded {timeout} seconds; see {output / 'report.json'}") from None
            result = subprocess.CompletedProcess(command, process.returncode, stdout, stderr)
            probe.report.update(status="exited", exit_code=result.returncode,
                                network="pasta" if network else "none")
            if network_check:
                # Only check-network opts in; never record interactive Codex I/O.
                probe.report["network_check"] = json.loads(stdout) if stdout else {"status": "worker failed"}
            probe.save()
            return result
        except Exception as error:
            if probe and probe.report["status"] != "timed_out":
                probe.report.update(status="failed", error=type(error).__name__)
                probe.save()
            raise
        finally:
            try:
                if probe:
                    probe.close()
                if root.exists():
                    shutil.rmtree(root)
                if probe:
                    probe.report["cleanup"] = {"status": "passed"}
                    probe.save()
            except BaseException:
                (output / "cleanup-failure.txt").write_text(str(root) + "\n")
                if probe:
                    probe.report["cleanup"] = {"status": "failed", "temporary_directory": str(root)}
                    probe.save()
                raise


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--state", type=Path, required=True)
    commands = parser.add_subparsers(dest="action", required=True)
    init = commands.add_parser("init")
    init.add_argument("--repository", type=Path, action="append", required=True,
                      help="local repository below HOME; repeat for multiple clones at their host paths")
    init.add_argument("--preferences", type=Path)
    init.add_argument("--skill", action="append", default=[], metavar="NAME=DIRECTORY")
    init.add_argument("--codex-config", type=Path)
    init.add_argument("--box-config", type=Path, help="TOML initialization settings; codex.auth = copy-host (default) or login")
    init.add_argument("--agent-policy-snapshots", action="store_true",
                      help="opt into fixed-selection snapshots and writable skills directories")
    init.add_argument("--source-revision", default="unverified", help="provenance label; no approval check")
    auth = commands.add_parser("configure-codex-auth", help="apply explicit auth settings to an idle existing HOME; never overwrite credentials")
    auth.add_argument("--box-config", type=Path, required=True)
    update = commands.add_parser("update-agent-policy", help="publish a complete snapshot of the same exports")
    update.add_argument("--preferences", type=Path)
    update.add_argument("--skill", action="append", default=[], metavar="NAME=DIRECTORY")
    update.add_argument("--source-revision", default="unverified")
    commands.add_parser("prune-agent-policy", help="remove old snapshots while no fixture entry is running")
    run = commands.add_parser("enter")
    run.add_argument("--backend", choices=("bwrap", "podman"), required=True)
    run.add_argument("--codex", type=Path, required=True)
    run.add_argument("--podman", default=shutil.which("podman"))
    run.add_argument("--network", action="store_true", help="Podman pasta; no v2 destination rules yet")
    run.add_argument("--ca-bundle", type=Path, help="TLS CA bundle; default /etc/ssl/certs/ca-certificates.crt")
    run.add_argument("--notes", type=Path, help="explicit read/write shared session-notes directory")
    run.add_argument("--directory", type=Path, help="box working directory; default: first selected repository")
    run.add_argument("--github-credentials", type=Path, help="explicit per-box socket directory, mounted read-only")
    run.add_argument("--gh", type=Path, help="native gh ELF; required if the host gh is an identity wrapper")
    run.add_argument("arguments", nargs=argparse.REMAINDER, help="native Codex arguments after --")
    network = commands.add_parser("check-network", help="credential-free DNS/TCP/TLS check in Podman pasta")
    network.add_argument("--codex", type=Path, required=True)
    network.add_argument("--podman", default=shutil.which("podman"))
    network.add_argument("--ca-bundle", type=Path)
    network.add_argument("--url", required=True, help="HTTPS service URL; no credentials, query or fragment")
    args = parser.parse_args()
    state = args.state.resolve()
    try:
        if args.action in ("init", "update-agent-policy"):
            skills = []
            for value in args.skill:
                name, separator, path = value.partition("=")
                if not separator:
                    raise ValueError("--skill requires NAME=DIRECTORY")
                skills.append((name, Path(path)))
            if args.action == "init":
                prepare(state, args.repository, preferences=args.preferences, skills=skills, config=args.codex_config,
                        agent_policy_snapshots=args.agent_policy_snapshots, source_revision=args.source_revision,
                        box_config=args.box_config)
                print(json.dumps({"state": str(state), "status": "initialized"}))
            else:
                from agent_policy_snapshots import publish
                generation = publish(state, skills, args.preferences, args.source_revision)
                print(json.dumps({"state": str(state), "status": "published", "generation": generation}))
            return 0
        if args.action == "configure-codex-auth":
            mode, result = configure_codex_auth(state, args.box_config)
            print(json.dumps({"state": str(state), "codex_auth": mode, "status": result}))
            return 0
        if args.action == "prune-agent-policy":
            from agent_policy_snapshots import prune
            print(json.dumps({"state": str(state), "status": "pruned", "removed": prune(state)}))
            return 0
        if args.action == "check-network":
            url = urlsplit(args.url)
            if (url.scheme != "https" or not url.hostname or url.username is not None
                    or url.password is not None or url.query or url.fragment):
                raise ValueError("network check requires HTTPS without credentials, query or fragment")
            port = url.port if url.port is not None else 443
            if not 1 <= port <= 65535:
                raise ValueError("Port out of range 1-65535")
            os.umask(0o077)
            source = Path(__file__).with_name("check_network.py").read_text()
            result = enter(state, "podman", args.codex,
                ["-I", "-c", source, url.hostname, str(port)],
                program=Path(sys.executable), podman=args.podman,
                network=True, ca_bundle=args.ca_bundle, capture=True, timeout=40, network_check=True)
            sys.stdout.write(result.stdout)
            sys.stderr.write(result.stderr)
            return result.returncode
        arguments = args.arguments
        if arguments[:1] == ["--"]:
            arguments = arguments[1:]
        os.umask(0o077)
        # The native Guix binary has no npm package layout for the shared daemon.
        # Keep this foreground fixture on the supported direct CLI path.
        return enter(state, args.backend, args.codex, ["--no-daemon", *arguments], podman=args.podman,
                     network=args.network, notes=args.notes, ca_bundle=args.ca_bundle,
                     directory=args.directory,
                     github_credentials=args.github_credentials, gh=args.gh,
                     terminal=sys.stdin.isatty() and sys.stdout.isatty()).returncode
    except (OSError, ValueError, RuntimeError, subprocess.SubprocessError) as error:
        parser.exit(1, f"{error}\n")


if __name__ == "__main__":
    raise SystemExit(main())
