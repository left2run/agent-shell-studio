"""Build the package.el tar or the standalone Studio prelude download."""

import gzip
from pathlib import Path
import sys
import tarfile
import tempfile


PACKAGE_DOCUMENTS = ("COPYING", "README.org", "GUIDE.org", "prelude/walkthrough.gif")


def add_file(archive, path, name, mode=0o644):
    info = tarfile.TarInfo(name)
    info.size = path.stat().st_size
    info.mode = mode
    with path.open("rb") as stream:
        archive.addfile(info, stream)


def pack(out, source):
    files = list(source.glob("*.el"))
    files.extend(source / name for name in PACKAGE_DOCUMENTS)
    with tarfile.open(out, "w", format=tarfile.USTAR_FORMAT) as archive:
        for path in sorted(files):
            add_file(archive, path, f"{out.stem}/{path.relative_to(source)}")


def pack_prelude(project):
    """Bundle the profile, its scripted agent and the Studio sources it runs."""
    name = "agent-shell-studio-prelude"
    output = project / ".build" / (name + ".tar.gz")
    output.parent.mkdir(exist_ok=True)
    libraries = [path for path in project.glob("agent-shell-studio*.el")
                 if not path.name.endswith(("-autoloads.el", "-pkg.el"))]
    profile = project / "prelude"
    files = [*libraries, *profile.glob("studio-prelude*.el"), profile / "init.el",
             profile / "lib/agent-shell-spinner.el", profile / "lib/agent-shell-mermaid.el",
             profile / "launch",
             profile / "sample/test_concurrent_refresh.py.in", project / "tools/shot_agent.py"]
    files.extend(project / document for document in PACKAGE_DOCUMENTS)
    with tempfile.TemporaryDirectory(dir=output.parent) as staging:
        staged = Path(staging) / output.name
        with gzip.GzipFile(staged, "wb", mtime=0) as compressed:
            with tarfile.open(fileobj=compressed, mode="w", format=tarfile.USTAR_FORMAT) as archive:
                for path in sorted(files):
                    mode = 0o755 if path == profile / "launch" else 0o644
                    add_file(archive, path, f"{name}/{path.relative_to(project)}", mode)
        staged.replace(output)
    return output


if __name__ == "__main__":
    if sys.argv[1:] == ["--prelude"]:
        print(pack_prelude(Path.cwd()))
    else:
        pack(Path(sys.argv[1]), Path(sys.argv[2]))
