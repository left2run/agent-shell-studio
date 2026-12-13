"""Stage only the dependencies selected for this build. Never activate the input ELPA."""

import hashlib
import json
import os
from pathlib import Path, PurePosixPath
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
PROFILES = ("0.84.1", "0.98.2", "1.0.5")
MAGIT = ("4.0.0", "4.7.2")


def emacs_executable():
    emacs = shutil.which(os.getenv("EMACS") or "emacs")
    if not emacs:
        raise ValueError("Emacs executable not found; set EMACS=/absolute/path/to/emacs")
    return str(Path(emacs).absolute())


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


def stage_local(dest, elpa, groups, rows):
    roots = ["agent-shell", "magit"]
    if "helm" in groups:
        roots.append("helm")
    if "lint" in groups:
        roots.append("package-lint")
    with tempfile.TemporaryDirectory(prefix="studio-elpa-", dir="/tmp") as tmp:
        run = Path(tmp).resolve()
        fallback = run / "fallback"
        fallback.mkdir()
        # The only permitted backfills are the lint tool and built-in updates.
        # Use the normal checksum gate, never the network or another user ELPA.
        for group, name, version, origin, digest in rows:
            if (name not in ("seq", "let-alist", "package-lint")
                    or group not in {"core", *groups}
                    or any(p.is_dir() for p in elpa.glob(f"{name}-[0-9]*"))):
                continue
            if name != "package-lint" and not (CACHE / digest).exists():
                continue
            path = archive(name, version, origin, digest, offline=True)
            unpack(path, fallback / f"{name}-{version}", "@" in origin)

        result = subprocess.run(
            [emacs_executable(), "-Q", "--batch", f"--init-directory={run / '.emacs.d'}",
             "-l", str(TOOLS / "byte-only.el"), "-l", str(TOOLS / "local-elpa.el"),
             str(elpa.resolve()), str(fallback), *roots],
            cwd=run, env={"HOME": str(run), "TMPDIR": str(run), "PATH": os.defpath,
                          "LANG": "en_US.UTF-8"}, capture_output=True, text=True)
        if result.returncode:
            raise ValueError(result.stderr.strip() or "Cannot resolve STUDIO_ELPA")
        for source in map(Path, json.loads(result.stdout)):
            copy = shutil.copytree(source, dest / source.name, ignore=shutil.ignore_patterns(
                ".git", "*.elc", "*.eln", "*-autoloads.el", "eln-cache"))
            copy.chmod(copy.stat().st_mode | 0o700)


def stage(dest, profile, magit, groups, elpa=None, offline=False):
    if profile not in PROFILES:
        raise ValueError(f"Unknown Agent Shell profile {profile}; choose from {PROFILES}")
    if magit not in MAGIT:
        raise ValueError(f"Unknown Magit version {magit}; choose from {MAGIT}")
    if elpa and not elpa.is_dir():
        raise ValueError(f"STUDIO_ELPA is not a directory: {elpa}")
    dest.mkdir(parents=True, exist_ok=True)
    rows = [row.split() for row in (TOOLS / "deps.lock").read_text().splitlines()
            if row and not row.startswith("#")]
    if elpa:
        return stage_local(dest, elpa, groups, rows)
    for group, name, version, origin, digest in rows:
        if group not in {"core", profile, magit, *groups}:
            continue
        path = archive(name, version, origin, digest, offline)
        unpack(path, dest / f"{name}-{version}", "@" in origin)
