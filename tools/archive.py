"""Write a deterministic package.el tar from the disposable source directory."""

from pathlib import Path
import sys
import tarfile


PACKAGE_DOCUMENTS = ("COPYING", "README.org", "GUIDE.org")


def pack(out, source):
    files = list(source.glob("*.el"))
    files.extend(source / name for name in PACKAGE_DOCUMENTS)
    with tarfile.open(out, "w", format=tarfile.USTAR_FORMAT) as archive:
        for path in sorted(files):
            info = tarfile.TarInfo(f"{out.stem}/{path.name}")
            info.size = path.stat().st_size
            info.mode = 0o644
            with path.open("rb") as stream:
                archive.addfile(info, stream)


if __name__ == "__main__":
    pack(Path(sys.argv[1]), Path(sys.argv[2]))
