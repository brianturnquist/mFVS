"""Snapshot and fingerprint model sources for the parity suite.
"""

from __future__ import annotations

import difflib
import gzip
import hashlib
from pathlib import Path
import re
import shutil
import subprocess
import tarfile


ROOT = Path(__file__).resolve().parents[2]
REFERENCE = "c210536536d81fd9b46dccb9a571f0de1e55e944"
REFERENCE_NVEL = "38548071d5aa652bb90c7f111f86b427f798a1c9"
SP19_REFERENCE = "513a51c53ab74d14cbd5bd0b5aaf257c9a5687e2"
SP19_REFERENCE_NVEL = "2503c0de71cb07b7d04c4d2edba38a3ff27237fc"
SP14_REFERENCE = "5d5becbfee71de588709e85d9a5bc34bd5844c8c"
# The last commit of the latest finished FIX task (COMPLETION_PLAN.md). It was
# SP17 (3ecc8af7, NVEL 2503c0de) until FIX02 changed results.
CORRECTED_REFERENCE = "14be73c2431af3e87e53eb1164d92696368bdddd"
CORRECTED_REFERENCE_NVEL = "18b62a2b5c1254974151838cd199b4925e5ccc60"
COMMON_SOURCE_LIST = "FVS_common_sources.txt"


def source_entries(manifest: Path) -> list[str]:
    """Read the native selection followed by the common sources, in link order."""
    entries = manifest.read_text().split()
    common = manifest.with_name(COMMON_SOURCE_LIST)
    if common.is_file():
        entries.extend(common.read_text().split())
    return entries


def git(repo: Path, *args: str) -> str:
    return subprocess.check_output(["git", "-C", str(repo), *args], text=True).strip()


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def archive(repo: Path, revision: str, target: Path, tar_path: Path) -> None:
    target.mkdir(parents=True, exist_ok=True)
    with tar_path.open("wb") as stream:
        subprocess.run(
            ["git", "-C", str(repo), "archive", revision], stdout=stream, check=True
        )
    with tarfile.open(tar_path) as stream:
        # Older commits contain generated results. They are not build inputs
        # and must not be copied into another verification workspace.
        members = (entry for entry in stream
                   if entry.name != "tests/parity/evidence"
                   and not entry.name.startswith("tests/parity/evidence/"))
        stream.extractall(target, members=members, filter="data")
    tar_path.unlink()


def copy_working_tree(repo: Path, target: Path) -> None:
    """Include new source files as well as tracked files; omit parity receipts."""
    target.mkdir(parents=True, exist_ok=True)
    names = subprocess.check_output(
        ["git", "-C", str(repo), "ls-files", "-z", "--cached", "--others",
         "--exclude-standard"]
    ).decode().split("\0")
    for name in sorted(set(names)):
        if not name or name.startswith("tests/parity/evidence/"):
            continue
        source = repo / name
        if not source.is_file():
            continue
        destination = target / name
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(source, destination)


def reference_square_rewrites(snapshot: Path) -> list[tuple[Path, str, str]]:
    """Apply R04's authorized square arithmetic to the pinned F77 reference.

    All 174 selected sites were inspected: their bases are real, and none has
    a double-precision exponent. Integer **2 therefore preserves each result's
    kind, including SF_TAPER's double-precision A3. This is not a general
    Fortran rewrite: integer bases or mixed kinds would need conversions.
    Strings, comments and fixed-form sequence fields must remain untouched.
    """
    token = re.compile(r"'([^']|'')*'|\"([^\"]|\"\")*\"|!.*|"
                       r"(\*\*\s*)(2\.0*(?:[eE][+-]?0+)?)(?![\w.])")
    selected = sorted({(manifest.parent / name).resolve()
                       for manifest in (snapshot / "bin").glob("FVS??_sourceList.txt")
                       for name in source_entries(manifest)
                       if name.lower().endswith((".f", ".for", ".f90"))})
    changes = []
    for path in selected:
        before = path.read_bytes().decode("latin1")
        lines = []
        for line in before.splitlines(keepends=True):
            fixed = path.suffix.lower() != ".f90"
            if fixed and line[:1] in ("c", "C", "*", "!"):
                lines.append(line)
                continue
            code, tail = (line[:72], line[72:]) if fixed else (line, "")
            rewritten = token.sub(lambda m: m[3] + "2" if m[3] else m[0], code)
            if fixed and tail.rstrip("\r\n"):
                # Shorter exponents must not pull sequence columns into code.
                rewritten = rewritten.ljust(72)
            lines.append(rewritten + tail)
        after = "".join(lines)
        if before != after:
            changes.append((path, before, after))
    return changes


def reference_accommodations(snapshot: Path) -> str:
    """Apply documented link and R04 arithmetic accommodations to the oracle."""
    additions = [
        "../vdbsqlite/dbsreference.f",
        "../dbsqlite/dbs_fiavbc_atrtls.f",
        "../dbsqlite/dbs_fiavbc_cutlst.f",
        "../dbsqlite/dbs_fiavbc_trls.f",
    ]
    patch = []
    for variant in ("bc", "on"):
        relative = f"bin/FVS{variant}_sourceList.txt"
        path = snapshot / relative
        before = path.read_bytes().decode()
        requested = additions + (["../volume/NVEL/wdbkwtdata.inc"] if variant == "bc" else [])
        missing = [name for name in requested if name not in before.split()]
        for name in missing:
            if not (path.parent / name).is_file():
                raise RuntimeError(f"Reference link input is missing: {name}")
        after = before
        if missing:
            after += ("" if after.endswith("\n") else "\n") + "\n".join(missing) + "\n"
            path.write_bytes(after.encode())
        for line in difflib.unified_diff(
            before.splitlines(keepends=True), after.splitlines(keepends=True),
            fromfile=f"a/{relative}", tofile=f"b/{relative}",
        ):
            patch.append(line if line.endswith("\n") else line + "\n\\ No newline at end of file\n")
    for path, before, after in reference_square_rewrites(snapshot):
        path.write_bytes(after.encode("latin1"))
        relative = str(path.relative_to(snapshot))
        patch.extend(difflib.unified_diff(
            before.splitlines(keepends=True), after.splitlines(keepends=True),
            fromfile=f"a/{relative}", tofile=f"b/{relative}",
        ))
    return "".join(patch)


def selected_inputs(snapshot: Path, variant: str) -> dict[str, str]:
    """Hash manifests, include classification, and every selected input file."""
    manifest = snapshot / "bin" / f"FVS{variant}_sourceList.txt"
    paths = [manifest, snapshot / "bin/makefile"]
    common = manifest.with_name(COMMON_SOURCE_LIST)
    if common.is_file():
        paths.append(common)
    # Build helpers can change selected objects and must invalidate run caches.
    paths.extend(path for path in (snapshot / "bin/fvsbuild.c", snapshot / "bin/shared_compile.py",
                                   snapshot / "bin/build_dependencies.py") if path.exists())
    includes = snapshot / "bin/fortran_includes.txt"
    if includes.exists():
        paths.append(includes)
    selected = [(manifest.parent / name).resolve() for name in source_entries(manifest)]
    paths.extend(selected)
    basenames = [p.name for p in selected]
    if len(basenames) != len(set(basenames)):
        raise RuntimeError(f"Duplicate selected basename for {variant}")
    return {str(p.relative_to(snapshot)): sha256(p) for p in paths}
