"""Build a committed, harmless task and check it without the developer environment."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile

EXPERIMENT = "exp/store-artifact_20261201"
INPUTS = ("task.scm", "task.py", "probe_support.py", "payload.txt")


def export_source(repo, revision, destination):
    commit = subprocess.check_output(
        ["git", "rev-parse", "--verify", f"{revision}^{{commit}}"], cwd=repo, text=True
    ).strip()
    destination.mkdir()
    hashes = {}
    for name in INPUTS:
        content = subprocess.check_output(
            ["git", "show", f"{commit}:{EXPERIMENT}/{name}"], cwd=repo
        )
        (destination / name).write_bytes(content)
        hashes[name] = hashlib.sha256(content).hexdigest()
    provenance = {"commit": commit, "directory": EXPERIMENT, "sha256": hashes}
    (destination / "provenance.json").write_text(
        json.dumps(provenance, sort_keys=True, indent=2) + "\n"
    )
    return provenance


def check(condition, description):
    if not condition:
        raise RuntimeError(description)


def store_item(path):
    parts = Path(path).parts
    check(len(parts) >= 4 and parts[:3] == ("/", "gnu", "store"),
          f"not a store path: {path}")
    return str(Path(*parts[:4]))


def run(args):
    repo = Path(subprocess.check_output(
        ["git", "rev-parse", "--show-toplevel"], text=True
    ).strip())
    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=False)
    report = {"status": "running", "checks": []}
    report_path = output / "report.json"

    def save():
        temporary = report_path.with_suffix(".tmp")
        temporary.write_text(json.dumps(report, sort_keys=True, indent=2) + "\n")
        temporary.replace(report_path)

    # Do not allow local package/module overrides to silently alter the build.
    build_env = {k: v for k, v in os.environ.items() if not k.startswith(
        ("GUILE_", "GUIX_PACKAGE_PATH", "GUIX_EXTENSIONS_PATH", "GUIX_BUILD_OPTIONS")
    )}
    build_env["GUILE_AUTO_COMPILE"] = "0"

    def command(name, argv, *, env=None, cwd=None):
        report["step"] = name
        save()
        with (output / "commands.jsonl").open("a") as log:
            log.write(json.dumps({"step": name, "argv": list(map(str, argv))}) + "\n")
        with (output / f"{name}.stdout").open("wb") as stdout, \
                (output / f"{name}.stderr").open("wb") as stderr:
            result = subprocess.run(argv, cwd=cwd or repo, env=env, stdout=stdout,
                                    stderr=stderr, check=False)
        check(result.returncode == 0,
              f"{name} exited {result.returncode}; see {name}.stderr")
        return (output / f"{name}.stdout").read_text().strip()

    try:
        source = output / "source"
        report["source"] = export_source(repo, args.revision, source)
        guix = shutil.which(args.guix)
        check(guix is not None, "guix not found; pass --guix /absolute/path/to/guix")
        report["guix"] = str(Path(guix).resolve())
        report["guix_version"] = command("guix-version", [guix, "--version"], env=build_env)
        drv = command("derive", [guix, "build", "--no-offload", "--derivations",
                                 "--root=" + str(output / "derivation-root"),
                                 "-f", str(source / "task.scm")], env=build_env)
        check(drv.endswith(".drv") and "\n" not in drv, "expected one derivation")
        store_item(drv)
        report["derivation"] = drv
        command("channels", [guix, "describe", "--format=channels"], env=build_env)
        report["channels_sha256"] = hashlib.sha256(
            (output / "channels.stdout").read_bytes()
        ).hexdigest()

        # Re-export in a different directory; reject any dependence on its location.
        with tempfile.TemporaryDirectory(prefix="store-task-source-") as temporary:
            other = Path(temporary) / "other"
            export_source(repo, report["source"]["commit"], other)
            same = command("derive-again", [guix, "build", "--derivations", "-f",
                                            str(other / "task.scm")], env=build_env)
            check(same == drv, "same committed inputs gave different derivations")
            report["checks"].append("same source in another directory gives the same derivation")
            (other / "payload.txt").write_text("changed-data\n")
            changed = command("derive-changed", [guix, "build", "--derivations", "-f",
                                                str(other / "task.scm")], env=build_env)
            check(changed != drv, "changed input did not change the derivation")
            report["checks"].append("changed input gives a different derivation")

        artifact = command("build", [guix, "build", "--no-offload",
                                     "--root=" + str(output / "result"), drv], env=build_env)
        check(store_item(artifact) == artifact, "expected one top-level store artifact")
        report["artifact"] = artifact
        check((output / "result").resolve() == Path(artifact), "result root mismatch")
        check((output / "derivation-root").resolve() == Path(drv), "derivation root mismatch")
        # --list-roots scans the client's filesystem, which may not include the
        # daemon's gcroots directory. Query and check the daemon's view instead.
        command("roots", [guix, "repl", "--", str(Path(__file__).with_name("roots.scm")),
                          str(output / "result"), str(output / "derivation-root")],
                env=build_env)
        report["checks"].append("artifact and derivation have registered GC roots")

        # The store copy must remain usable when the original export disappears.
        shutil.rmtree(source)
        with tempfile.TemporaryDirectory(prefix="store-task-runtime-") as temporary:
            empty = Path(temporary)
            clean = json.loads(command("run-clean", [artifact + "/probe"], env={}, cwd=empty))
            check(clean["commit"] == report["source"]["commit"], "source commit mismatch")
            check(clean["artifact"] == artifact, "entry point used another artifact")
            check(clean["message"] == "store-artifact-probe:first:packaged-data", "unexpected result")
            report["checks"].append("packaged interpreter, module, tool and data run with an empty environment")
            poison = empty / "poison"
            poison.mkdir()
            (poison / "probe_support.py").write_text("raise RuntimeError('injected module')\n")
            (poison / "cat").write_text("#!/bin/sh\nexit 97\n")
            (poison / "cat").chmod(0o755)
            noisy = {"PATH": str(poison), "PYTHONPATH": str(poison),
                     "PYTHONHOME": str(poison), "HOME": str(poison)}
            injected = json.loads(command("run-poisoned", [artifact + "/probe"], env=noisy, cwd=poison))
            check(injected == clean, "caller environment changed the result")
            report["checks"].append("caller PATH, Python environment and current directory do not replace dependencies")
            repeat = json.loads(command("run-repeat", [artifact + "/probe", "--label", "repeat"],
                                        env={}, cwd=empty))
            check(repeat == {**clean, "message": "store-artifact-probe:repeat:packaged-data"},
                  "repeat invocation failed")
            report["checks"].append("the same artifact supports a second independent invocation")

        closure = command("closure", [guix, "gc", "--requisites", artifact], env=build_env)
        items = set(closure.splitlines())
        for path in (artifact, clean["python"], clean["tool"]):
            check(store_item(path) in items, f"missing runtime dependency: {path}")
        report["checks"].append("Guix runtime closure includes interpreter and external tool")
        report["status"] = "passed"
    except (OSError, ValueError, KeyError, RuntimeError, subprocess.CalledProcessError) as error:
        report["status"] = "failed"
        report["error"] = str(error)
    finally:
        save()
    print(f"{report['status']}: {report_path}")
    return 0 if report["status"] == "passed" else 1


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--revision", default="HEAD", help="committed source revision")
    parser.add_argument("--guix", default="guix", help="Guix from the intended channel profile")
    parser.add_argument("--output", type=Path, required=True, help="new directory for logs and GC roots")
    raise SystemExit(run(parser.parse_args()))
