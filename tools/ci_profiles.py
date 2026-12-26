"""Run all the locked Agent Shell profiles against one CI Emacs build."""

from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

from deps import PROFILES, TOOLS


def check_profile(profile, root):
    # Package output and the harness's cache-corruption tests need private trees.
    source = root / profile
    shutil.copytree(TOOLS.parent, source, ignore=shutil.ignore_patterns(".git", ".build", "__pycache__"))
    env = {**os.environ, "STUDIO_AGENT_VERSION": profile}
    emacs = env["STUDIO_EXPECT_EMACS"]
    with (root / f"{profile}.log").open("w") as log:
        def make(*args, **extra):
            return subprocess.run(
                ["make", *args], cwd=source, env={**env, **extra},
                stdout=log, stderr=subprocess.STDOUT).returncode == 0

        passed = make("deps")
        env["STUDIO_OFFLINE"] = "1"
        if passed:
            passed = make("doctor")
        if passed and emacs == "29.1":
            elpa = source / ".build" / "deps" / f"{profile}-magit-4.0.0"
            passed = make("doctor", STUDIO_ELPA=str(elpa), STUDIO_MAGIT_VERSION="")
        if passed:
            passed = make("-k", "test", "test-helm", "lint", "package")
        if emacs == "31.1":
            # Keep the harness independent of preceding failures.
            passed = make("harness-test") and passed
    return passed


def main():
    with tempfile.TemporaryDirectory(prefix="studio-profiles-") as work:
        root = Path(work)
        with ThreadPoolExecutor(max_workers=len(PROFILES)) as pool:
            jobs = {profile: pool.submit(check_profile, profile, root) for profile in PROFILES}
            failed = []
            for profile, job in jobs.items():
                passed = job.result()
                if not passed:
                    failed.append(profile)
                print(f"::group::Agent Shell {profile} — {'passed' if passed else 'failed'}", flush=True)
                with (root / f"{profile}.log").open() as log:
                    shutil.copyfileobj(log, sys.stdout)
                print("::endgroup::", flush=True)
        if failed:
            sys.exit("Failed Agent Shell profiles: " + ", ".join(failed))


if __name__ == "__main__":
    main()
