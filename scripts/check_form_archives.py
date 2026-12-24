"""Check actual Python distributions against the compiler's release index."""

import sys
import tarfile
import zipfile
from pathlib import Path, PurePosixPath

if __package__:
    from .forms_sync import SPEC, released_files
else:
    from forms_sync import SPEC, released_files


def check_archive(path: Path) -> None:
    """Require exactly the released JSON assets in the package, with no dev copies."""
    if path.suffix == ".whl":
        with zipfile.ZipFile(path) as wheel:
            names = wheel.namelist()
        prefix = "tenforty/forms/"
    else:
        with tarfile.open(path) as sdist:
            names = sdist.getnames()
        prefix = f"{path.name.removesuffix('.tar.gz')}/src/tenforty/forms/"
    wanted = {
        prefix + name for name in released_files(SPEC / "generated/released.json")
    }
    found = set()
    for name in names:
        parts = PurePosixPath(name).parts
        if "tenforty-spec" in parts or "development" in parts:
            raise ValueError(f"Spec file shipped in {path}: {name}")
        if name.endswith(".json") and (
            name.startswith(prefix) or "us_tax_graph_" in name
        ):
            found.add(name)
    if found != wanted:
        raise ValueError(
            f"Unexpected or missing graphs in {path}: {sorted(found ^ wanted)}"
        )


if __name__ == "__main__":
    for archive in sys.argv[1:]:
        check_archive(Path(archive))
