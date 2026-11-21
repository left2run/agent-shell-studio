"""Stage only the dependencies selected for this build. Never activate the input ELPA."""

import hashlib
import os
from pathlib import Path, PurePosixPath
import re
import shutil
import subprocess
import tarfile
import tempfile


TOOLS = Path(__file__).resolve().parent
CACHE = TOOLS.parent / ".build" / "downloads"
ARCHIVES = {"gnu": "https://elpa.gnu.org/packages/",
            "nongnu": "https://elpa.nongnu.org/nongnu/"}
FETCH_ENV = {"PATH": os.pathsep.join((os.defpath, "/opt/homebrew/bin", "/usr/local/bin")),
             "LC_ALL": "C"}
PROFILES = ("0.84.1", "0.98.2")
MAGIT = ("4.0.0", "4.7.2")


def download(url):
    return subprocess.run(["curl", "-qfsSL", "--retry", "2", "--connect-timeout", "15",
                           "--max-time", "180", url], env=FETCH_ENV,
                          stdout=subprocess.PIPE, check=True).stdout


def archive(name, version, origin, digest, offline):
    git = "@" in origin
    filename = f"{name}-{version}.tar" + (".gz" if git else "")
    path = CACHE / digest / filename
    if path.exists():
        if hashlib.sha256(path.read_bytes()).hexdigest() != digest:
            raise ValueError(f"Invalid SHA256: {path}")
        return path
    if offline:
        raise ValueError(f"{name} is not available offline. Prime this profile with make deps.")
    print(f"Fetching {name} {version}", flush=True)
    if git:
        repo, commit = origin.split("@")
        data = download(f"https://codeload.github.com/{repo}/tar.gz/{commit}")
    else:
        base = ARCHIVES[origin.removesuffix("-lz")] + filename
        try:
            data = None if origin.endswith("-lz") else download(base)
        except subprocess.CalledProcessError as exc:
            if exc.returncode != 22:
                raise
            data = None
        if data is None:  # ELPA moves historical versions to .tar.lz.
            data = subprocess.run(["xz", "-dc"], input=download(base + ".lz"), env=FETCH_ENV,
                                  stdout=subprocess.PIPE, check=True).stdout
    if hashlib.sha256(data).hexdigest() != digest:
        raise ValueError(f"Invalid SHA256 for downloaded {filename}")
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(dir=path.parent, delete=False) as temp:
        temp.write(data)
    os.replace(temp.name, path)
    return path


def unpack(path, dest, git):
    with tarfile.open(path) as tar:
        for item in tar:
            parts = PurePosixPath(item.name).parts
            if not item.isfile() or len(parts) < 2:
                continue
            if parts[0] == "/" or ".." in parts:
                raise ValueError(f"Unsafe archive member: {item.name}")
            rel = Path(*parts[1:])
            # Match the upstream MELPA layout, not its test or build directories.
            if git and (len(rel.parts) != 1 or rel.suffix != ".el"
                        or rel.stem.endswith(("-test", "-tests"))):
                continue
            out = dest / rel
            out.parent.mkdir(parents=True, exist_ok=True)
            with tar.extractfile(item) as source, out.open("wb") as target:
                shutil.copyfileobj(source, target)


def stage(dest, profile, magit, groups, elpa=None, offline=False):
    if profile not in PROFILES:
        raise ValueError(f"Unknown Agent Shell profile {profile}; choose from {PROFILES}")
    if magit not in MAGIT:
        raise ValueError(f"Unknown Magit version {magit}; choose from {MAGIT}")
    if elpa and not elpa.is_dir():
        raise ValueError(f"STUDIO_ELPA is not a directory: {elpa}")
    dest.mkdir(parents=True, exist_ok=True)
    for row in (TOOLS / "deps.lock").read_text().splitlines():
        if not row or row.startswith("#"):
            continue
        group, name, version, origin, digest = row.split()
        if group not in {"core", profile, magit, *groups}:
            continue
        if elpa:
            if name == "git-commit" and any(elpa.glob("magit-[0-9]*/git-commit.el")):
                continue  # Later Magit releases include this former package.
            candidates = [p for p in elpa.glob(f"{name}-[0-9]*")
                          if (p / f"{name}.el").is_file()]
            if candidates:
                source = max(candidates, key=lambda p: tuple(map(int, re.findall(
                    r"\d+", p.name[len(name):]))))
                copy = shutil.copytree(source, dest / source.name, ignore=shutil.ignore_patterns(
                    ".git", "*.elc", "*.eln", "*-autoloads.el", "eln-cache"))
                copy.chmod(copy.stat().st_mode | 0o700)
                continue
            # Never fill in a missing runtime from a different installation.
            # Only backfill the lint tool and built-in ELPA updates when cached.
            if name not in ("seq", "let-alist", "package-lint"):
                continue
            if name != "package-lint" and not (CACHE / digest).exists():
                continue  # Validate the built-in version in this particular Emacs.
        path = archive(name, version, origin, digest, offline or bool(elpa))
        unpack(path, dest / f"{name}-{version}", "@" in origin)
