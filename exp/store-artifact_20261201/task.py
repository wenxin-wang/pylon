"""Read packaged data through a packaged tool; print JSON, with no side effects."""

import argparse
import json
from pathlib import Path
import subprocess
import sys

artifact = Path(__file__).resolve().parent
# Python -I omits the script directory. Only add our immutable module directory.
sys.dont_write_bytecode = True
sys.path.insert(0, str(artifact))
from probe_support import message


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--label", choices=("first", "repeat"), default="first")
    args = parser.parse_args()
    runtime = json.loads((artifact / "runtime.json").read_text())
    provenance = json.loads((artifact / "provenance.json").read_text())
    payload = subprocess.check_output(
        [runtime["cat"], str(artifact / "payload.txt")], text=True, env={}
    ).strip()
    print(json.dumps({
        "message": message(args.label, payload),
        "commit": provenance["commit"],
        "python": sys.executable,
        "tool": runtime["cat"],
        "artifact": str(artifact),
    }, sort_keys=True))


if __name__ == "__main__":
    main()
