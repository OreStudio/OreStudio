#!/usr/bin/env python3
"""Fetch the engine packages that are too large for git, and vendor them.

usage: fetch_engine_packages.py <destination directory> <engine version> ...

external/ore/packages/manifest.json gives each such package a url and a sha256.
A package is downloaded once per user, into ORES_ENGINE_PACKAGE_CACHE or
~/.cache/ores/engine-packages, and every checkout links it from there. A file
whose sha256 differs from the manifest is never vendored.
"""
import hashlib
import json
import os
import shutil
import sys
import tempfile
import urllib.request
from pathlib import Path

MANIFEST = Path(__file__).resolve().parents[2] / "external/ore/packages/manifest.json"


def sha256_of(path):
    with open(path, "rb") as handle:
        return hashlib.file_digest(handle, "sha256").hexdigest()


def fetch(package, cache):
    """The package's file in the cache, downloaded when it is absent or damaged."""
    target = cache / package["file"]
    if target.exists() and sha256_of(target) == package["sha256"]:
        return target
    cache.mkdir(parents=True, exist_ok=True)
    # A unique name in the cache directory, so two checkouts that fetch at once
    # never write one file and the rename is atomic.
    handle, partial = tempfile.mkstemp(dir=cache, prefix=package["file"] + ".")
    try:
        with os.fdopen(handle, "wb") as out:
            with urllib.request.urlopen(package["url"], timeout=60) as reply:
                shutil.copyfileobj(reply, out, 1 << 20)
        found = sha256_of(partial)
        if found != package["sha256"]:
            raise SystemExit(f"{package['url']}: sha256 is {found}, not {package['sha256']}")
        os.replace(partial, target)
    finally:
        Path(partial).unlink(missing_ok=True)
    return target


def vendor(source, destination):
    target = destination / source.name
    if target.exists() and os.path.samefile(source, target):
        return
    target.unlink(missing_ok=True)
    try:
        os.link(source, target)
    except OSError:
        shutil.copyfile(source, target)


def main(argv):
    if len(argv) < 2:
        raise SystemExit(__doc__)
    destination = Path(argv[0])
    remote = {p["engine_version"]: p
              for p in json.loads(MANIFEST.read_text())["packages"] if "url" in p}
    unknown = [v for v in argv[1:] if v not in remote]
    if unknown:
        raise SystemExit(f"No package to fetch for {', '.join(unknown)}. "
                         f"The manifest gives a url for: {', '.join(sorted(remote))}.")
    cache = Path(os.environ.get("ORES_ENGINE_PACKAGE_CACHE")
                 or Path.home() / ".cache/ores/engine-packages")
    destination.mkdir(parents=True, exist_ok=True)
    for version in argv[1:]:
        vendor(fetch(remote[version], cache), destination)
        print(f"{remote[version]['file']} is in {destination}")


if __name__ == "__main__":
    main(sys.argv[1:])
