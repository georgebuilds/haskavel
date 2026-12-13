#!/usr/bin/env python3
"""Rebuild the nine release sdists from an exact Git revision and check their public hashes."""

import argparse
import hashlib
import io
import pathlib
import subprocess
import tarfile
import tempfile

PACKAGES = ("contract", "core", "inertia", "test", "cli", "driver-s3", "driver-redis", "oauth", "miso")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--source-ref", required=True, help="Git tag or candidate commit")
    parser.add_argument("--expected-commit", required=True, help="Expected full peeled commit SHA")
    parser.add_argument("--archives", required=True, type=pathlib.Path, help="Downloaded archives and SHA256SUMS.txt")
    args = parser.parse_args()
    commit = subprocess.check_output(["git", "rev-parse", "--verify", args.source_ref + "^{commit}"], text=True).strip()
    if commit != args.expected_commit:
        raise SystemExit(f"Git ref resolves to {commit}, expected {args.expected_commit}")
    archives = args.archives.resolve()
    with tempfile.TemporaryDirectory() as scratch:
        root = pathlib.Path(scratch)
        sources, rebuilt = root / "src", root / "rebuilt"
        sources.mkdir()
        rebuilt.mkdir()
        blob = subprocess.check_output(["git", "archive", commit])
        with tarfile.open(fileobj=io.BytesIO(blob)) as git_archive:
            git_archive.extractall(sources, filter="data")
        for project, packages in (("cabal.project.drivers", PACKAGES[:-1]), ("cabal.project.wasm", PACKAGES[-1:])):
            subprocess.run(
                ["cabal", "sdist", "--project-file=" + project, "--output-directory=" + str(rebuilt),
                 *["haskavel-" + package for package in packages]],
                cwd=sources, check=True,
            )
        actual = {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in rebuilt.glob("*.tar.gz")}
        if len(actual) != len(PACKAGES):
            raise SystemExit(f"Expected nine rebuilt archives, found {len(actual)}")
        declared = {}
        for line in (archives / "SHA256SUMS.txt").read_text().splitlines():
            digest, name = line.split()
            name = name.removeprefix("*")
            if name in declared:
                raise SystemExit(f"Duplicate checksum entry for {name}")
            declared[name] = digest
        if actual != declared or set(actual) != {p.name for p in archives.glob("*.tar.gz")}:
            raise SystemExit("Archive names or declared checksums differ from the exact Git source")
        for name, digest in sorted(actual.items()):
            if hashlib.sha256((archives / name).read_bytes()).hexdigest() != digest:
                raise SystemExit(f"Downloaded archive differs from Git source: {name}")
            print(f"{digest}  {name}")
        print(f"Verified nine archive payloads and SHA256SUMS.txt against {commit}")


if __name__ == "__main__":
    main()
