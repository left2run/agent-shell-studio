"""Run an isolated Studio build. Python 3.9+, curl and xz 5.4+ for fetching."""

import argparse
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

from archive import PACKAGE_DOCUMENTS
from deps import MAGIT, PROFILES, TOOLS, emacs_executable, stage


def environment(run, command, profile):
    home = run / "home"
    env = {"PATH": os.defpath, "TZ": "UTC", "LANG": "en_US.UTF-8",
           "HOME": str(home), "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": os.devnull,
           "GIT_CEILING_DIRECTORIES": str(run.parent), "GIT_TERMINAL_PROMPT": "0",
           "GIT_AUTHOR_NAME": "Studio Test", "GIT_AUTHOR_EMAIL": "studio@example.invalid",
           "GIT_COMMITTER_NAME": "Studio Test", "GIT_COMMITTER_EMAIL": "studio@example.invalid",
           "STUDIO_BUILD_COMMAND": command, "STUDIO_BUILD_ROOT": str(run),
           "STUDIO_BUILD_TOOLS": str(TOOLS), "STUDIO_BUILD_PYTHON": sys.executable,
           "STUDIO_EXPECT_AGENT": profile, "STUDIO_EXPECT_EMACS": os.getenv("STUDIO_EXPECT_EMACS", "")}
    for var, directory in (("TMPDIR", "tmp"), ("XDG_CONFIG_HOME", "config"),
                           ("XDG_CACHE_HOME", "cache"), ("XDG_STATE_HOME", "state"),
                           ("XDG_DATA_HOME", "data"), ("XDG_RUNTIME_DIR", "runtime")):
        path = run / directory
        path.mkdir(mode=0o700)
        env[var] = str(path)
    (home / "Downloads").mkdir(parents=True)
    return env


def preflight_git(run, env):
    override = os.getenv("STUDIO_GIT")
    if override:
        git = Path(override)
        if not git.is_absolute() or not git.is_file() or not os.access(git, os.X_OK):
            raise ValueError("STUDIO_GIT must be an absolute path to an executable Git")
        # Expose only the chosen executable, not its (possibly user-owned) bin directory.
        bin_dir = run / "bin"
        bin_dir.mkdir()
        (bin_dir / "git").symlink_to(git)
        env["PATH"] = str(bin_dir) + os.pathsep + env["PATH"]
    git = shutil.which("git", path=env["PATH"])
    if not git:
        raise ValueError("Git is not on the isolated PATH; set STUDIO_GIT=/absolute/path/to/git")
    result = subprocess.run([git, "--version"], cwd=run, env=env, capture_output=True, text=True)
    version = result.stdout.strip()
    if result.returncode or not re.match(r"^git version [0-9]+\.[0-9]+", version):
        raise ValueError(f"Git preflight failed for {git}; check STUDIO_GIT ({result.stderr.strip() or version})")
    print(version, flush=True)


def run_command(command):
    match = None
    if command.endswith("-focused"):
        command = command.removesuffix("-focused")
        match = os.getenv("STUDIO_TEST_MATCH", "").strip()
        if not match:
            raise ValueError("Set STUDIO_TEST_MATCH to part of an ERT test name")
    project = Path.cwd()
    build = project / ".build"
    build.mkdir(exist_ok=True)
    profile = os.getenv("STUDIO_AGENT_VERSION") or PROFILES[0]
    magit = os.getenv("STUDIO_MAGIT_VERSION") or MAGIT[-1]
    local = None if command == "deps" else os.getenv("STUDIO_ELPA")
    offline = os.getenv("STUDIO_OFFLINE") == "1"
    # Never inherit TMPDIR: it may be under the caller's home or a Git checkout.
    with tempfile.TemporaryDirectory(prefix="agent-shell-studio-", dir="/tmp") as tmp:
        run = Path(tmp).resolve()
        expect = profile if not local else os.getenv("STUDIO_AGENT_VERSION", "")
        env = environment(run, command, expect)
        if match:
            env["STUDIO_TEST_MATCH"] = match
        if command in ("doctor", "test", "test-helm"):
            preflight_git(run, env)
        init = run / "home" / ".emacs.d"
        tools = {"test-helm": {"helm"}, "lint": {"lint"}, "deps": {"helm", "lint"}}.get(command, set())
        stage(init / "elpa", profile, magit, tools, Path(local).resolve() if local else None, offline)
        source = run / "src"
        source.mkdir()
        if command not in ("deps", "doctor"):
            for path in sorted(project.glob("agent-shell-studio*.el")):
                if not path.name.endswith(("-autoloads.el", "-pkg.el")):
                    shutil.copyfile(path, source / path.name)
        if command in ("test", "test-helm") and (project / "test").is_dir():
            shutil.copytree(project / "test", source / "test", ignore=shutil.ignore_patterns(
                "*.elc", "*.eln", "*~", ".#*"))
        if command == "package":
            for filename in PACKAGE_DOCUMENTS:
                destination = source / filename
                destination.parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(project / filename, destination)
        subprocess.run([emacs_executable(), "-Q", "--batch",
                        f"--init-directory={init}", "-l", str(TOOLS / "byte-only.el"),
                        "-l", str(TOOLS / "batch.el")],
                       cwd=run, env=env, check=True)
        if command in ("deps", "package"):
            # Always do final renames on the output filesystem, even if /tmp is tmpfs.
            with tempfile.TemporaryDirectory(prefix="stage-", dir=build) as work:
                staged = Path(work)
                if command == "deps":
                    label = profile if magit == MAGIT[-1] else f"{profile}-magit-{magit}"
                    output = build / "deps" / label
                    output.parent.mkdir(exist_ok=True)
                    shutil.move(str(init / "elpa"), staged / "elpa")
                    if output.exists():
                        output.rename(staged / "previous")
                    (staged / "elpa").rename(output)
                    print(f"Verified source ELPA with autoloads: {output}")
                else:
                    output = build / "archive"
                    output.mkdir(exist_ok=True)
                    for path in sorted((run / "archive").iterdir(),
                                       key=lambda p: p.name == "archive-contents"):
                        shutil.move(str(path), staged / path.name)
                        os.replace(staged / path.name, output / path.name)
                    print(f"Verified local package archive: {output}")
    return 0


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", choices=("test", "test-helm", "test-focused",
                                            "test-helm-focused", "lint", "package", "doctor", "deps"))
    try:
        sys.exit(run_command(parser.parse_args().command))
    except (ValueError, OSError, subprocess.CalledProcessError) as exc:
        sys.exit(str(exc))
