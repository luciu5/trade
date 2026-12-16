"""Resolve and verify the exact dependencies used by trade's release QA."""

import argparse
import json
import os
from pathlib import Path
import re


def unique_pins(entries):
    pins = dict(entries)
    if len(pins) != len(entries):
        raise ValueError("Duplicate dependency in release-dependencies.json")
    return pins


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("resolve", "verify"))
    args = parser.parse_args()
    pin_file = Path(__file__).with_name("release-dependencies.json")
    packages = ("antitrust", "coordination")

    try:
        pins = json.loads(pin_file.read_text(encoding="utf-8"),
                          object_pairs_hook=unique_pins)
        if not isinstance(pins, dict) or set(pins) != set(packages):
            raise ValueError("Release pins must contain exactly antitrust and coordination")
        if any(not isinstance(sha, str) or not re.fullmatch(r"[0-9a-fA-F]{40}", sha)
               for sha in pins.values()):
            raise ValueError("Release pins must be full 40-character commit SHAs")
    except (OSError, ValueError) as error:
        parser.error(str(error))

    pins = {name: pins[name].lower() for name in packages}
    if args.action == "verify":
        if any(os.environ.get(f"{name.upper()}_REQUESTED_REF", "").lower() != sha
               for name, sha in pins.items()):
            parser.error("Selected dependency SHAs do not match ci/release-dependencies.json")
        return

    with open(os.environ["GITHUB_ENV"], "a", encoding="utf-8") as env_file, \
         open(os.environ["GITHUB_OUTPUT"], "a", encoding="utf-8") as output_file:
        for name, sha in pins.items():
            print(f"{name.upper()}_REQUESTED_REF={sha}", file=env_file)
            print(f"{name}={sha}", file=output_file)


if __name__ == "__main__":
    main()
