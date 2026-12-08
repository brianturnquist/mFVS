"""Run the test decks on two versions of FVS and compare everything they write.

By default the working tree is compared with HEAD. Either side can be any
commit, of mFVS or of upstream F77 FVS. "upstream" means UPSTREAM, the last
upstream commit whose changes mFVS has ported:

  check_suite.py --cache-dir DIR                        did my change alter results?
  check_suite.py --cache-dir DIR --reference upstream   where does mFVS differ from F77?
  check_suite.py --cache-dir DIR --reference upstream --candidate upstream/main
                                                        what did new upstream commits change?

Both versions run the same decks: the reference's if it is upstream FVS,
otherwise the candidate's. Builds and results stay in the cache directory.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
import tarfile
import tempfile

sys.dont_write_bytecode = True  # keep the repository free of __pycache__

from compare_outputs import UUID, compare_directories
from run_fvs import STATUS_PREFIX, crashed

# The last upstream commit ported to mFVS. Update it after each port.
UPSTREAM = "5d725206"
ROOT = Path(__file__).resolve().parents[2]
WINDOWS = sys.platform == "win32"
STATUS_LINE = re.compile(r"^(make.*Error \d+|STOP\b.*|Test .* ended)")
PROCESS_STATUS = re.compile(re.escape(STATUS_PREFIX) + r"(-?\d+)")
UUID_BYTES = re.compile(UUID.pattern.encode())
HEADING_BYTES = re.compile(rb"FOREST VEGETATION SIMULATOR     VERSION [^\n\0]*")
# Files that upstream's BC and ON source lists lack, without which they do not link.
CANADIAN_LINK_FILES = ["../vdbsqlite/dbsreference.f", "../dbsqlite/dbs_fiavbc_atrtls.f",
                       "../dbsqlite/dbs_fiavbc_cutlst.f", "../dbsqlite/dbs_fiavbc_trls.f"]


def git(repo: Path, *args: str) -> str:
    return subprocess.check_output(["git", "-C", str(repo), *args], text=True).strip()


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def is_upstream(tree: Path) -> bool:
    """Upstream FVS has one source list and program per variant; mFVS has one for all."""
    return not (tree / "bin/FVS_sourceList.txt").is_file()


# ---------------------------------------------------------------- sources

def archive(repo: Path, revision: str, target: Path) -> None:
    target.mkdir(parents=True, exist_ok=True)
    tar_path = target.with_suffix(".tar")
    with tar_path.open("wb") as stream:
        subprocess.run(["git", "-C", str(repo), "archive", revision], stdout=stream, check=True)
    with tarfile.open(tar_path) as stream:
        stream.extractall(target, filter="data")
    tar_path.unlink()


def copy_working_tree(repo: Path, target: Path) -> None:
    """Copy tracked and new files, but nothing that Git ignores."""
    names = subprocess.check_output(["git", "-C", str(repo), "ls-files", "-z", "--cached", "--others",
                                     "--exclude-standard"]).decode().split("\0")
    for name in filter(None, set(names)):
        if (repo / name).is_file():
            (target / name).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(repo / name, target / name)


def rewrite_squares(tree: Path) -> None:
    """Write real squares in F77 as X**2 rather than X**2., as mFVS does.

    The two can round differently, which would hide real differences. Strings,
    comments and fixed-form sequence fields stay untouched.
    """
    token = re.compile(r"'([^']|'')*'|\"([^\"]|\"\")*\"|!.*|"
                       r"(\*\*\s*)(2\.0*(?:[eE][+-]?0+)?)(?![\w.])")
    selected = {(manifest.parent / name).resolve() for manifest in (tree / "bin").glob("FVS??_sourceList.txt")
                for name in manifest.read_text().split() if name.lower().endswith((".f", ".for", ".f90"))}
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
                rewritten = rewritten.ljust(72)  # keep sequence columns out of the code
            lines.append(rewritten + tail)
        after = "".join(lines)
        if after != before:
            path.write_bytes(after.encode("latin1"))


def snapshot(revision: str | None, target: Path) -> None:
    """Put one version, with its own NVEL, into an empty directory."""
    shutil.rmtree(target, ignore_errors=True)
    if revision is None:
        copy_working_tree(ROOT, target)
        copy_working_tree(ROOT / "volume/NVEL", target / "volume/NVEL")
        return
    archive(ROOT, revision, target)
    archive(ROOT / "volume/NVEL", git(ROOT, "ls-tree", revision, "volume/NVEL").split()[2], target / "volume/NVEL")
    if is_upstream(target):
        for variant, extra in (("bc", ["../volume/NVEL/wdbkwtdata.inc"]), ("on", [])):
            manifest = target / f"bin/FVS{variant}_sourceList.txt"
            names = manifest.read_text().split()
            names += [name for name in CANADIAN_LINK_FILES + extra
                      if name not in names and (manifest.parent / name).is_file()]
            manifest.write_text("\n".join(names) + "\n")
        rewrite_squares(target)


# ---------------------------------------------------------------- builds and runs

def make_command(*arguments: str) -> list[str]:
    """On Windows, MSYS make hands recipes these settings only as command-line variables."""
    command = ["make", *arguments]
    if WINDOWS:
        scratch = os.environ.get("TMP") or tempfile.gettempdir()
        command += ["OS=Windows_NT", f"TMP={scratch}", f"TEMP={scratch}", f"GFORTRAN_TMPDIR={scratch}"]
    return command


def inventory(directory: Path) -> dict[str, str]:
    return {path.relative_to(directory).as_posix(): sha256(path)
            for path in sorted(directory.rglob("*")) if path.is_file()}


def build(tree: Path, target: str, jobs: int, env: dict[str, str], log_path: Path, cmake: list[str] | None) -> Path:
    """Build with Make, or with CMake if given its configure arguments."""
    folder = tree / ("bin" if cmake is None else "cmake-build")
    commands = ([make_command("-C", str(folder), f"{target}.setup", f"-j{jobs}")] if cmake is None else
                [["cmake", "-S", str(tree / "bin"), "-B", str(folder), *cmake],
                 ["cmake", "--build", str(folder), "--parallel", str(jobs)]])
    program = folder / (target + (".exe" if WINDOWS else ""))
    with log_path.open("wb") as log:
        built = all(subprocess.run(command, cwd=tree, env=env, stdout=log, stderr=subprocess.STDOUT).returncode == 0
                    for command in commands)
    if not built or not program.is_file():
        raise RuntimeError(f"{target} build failed; see {log_path}")
    return program


def run_decks(directory: Path, variant: str, program: Path, options: str, log_path: Path,
              env: dict[str, str]) -> list[str]:
    """Run a deck makefile with the given program and return its status lines."""
    makefile = directory / "makefile"
    arguments = (Path(sys.executable).as_posix(), "-B", Path(__file__).with_name("run_fvs.py").as_posix(),
                 Path(os.path.relpath(program, directory)).as_posix())
    launcher = " ".join(shlex.quote(arg).replace("$", "$$") for arg in arguments) + options
    # Recipes call ../../bin/FVSxx in upstream FVS and ../../bin/FVS --variant=xx in mFVS.
    recipe = rf"(?m)^(\t[-@+ \t]*)\.\./\.\./bin/FVS(?:{variant}|[ \t]+--variant={variant})(?=\s|$)"
    text, invocations = re.subn(recipe, lambda m: m[1] + launcher, makefile.read_text())
    if not invocations:
        raise RuntimeError(f"{makefile} has no FVS recipe for {variant}")
    makefile.write_text(text)
    with log_path.open("wb") as log:
        run = subprocess.run(make_command("--ignore-errors", "-j1"), cwd=directory, env=env,
                             stdin=subprocess.DEVNULL, stdout=log, stderr=subprocess.STDOUT, timeout=3600)
    lines = log_path.read_text(errors="replace").splitlines()
    status = [line for line in lines if PROCESS_STATUS.fullmatch(line) or STATUS_LINE.match(line)]
    if run.returncode or sum(bool(PROCESS_STATUS.fullmatch(line)) for line in status) != invocations:
        raise RuntimeError(f"the {variant} decks did not finish; see {log_path}")
    return status


def stored(store: Path) -> bool:
    """Whether a cached run is complete. Systems that clean /tmp can remove part of one."""
    names = store / "outputs.json"
    return names.is_file() and all((store / "files" / name).is_file() for name in json.loads(names.read_text()))


def run_variant(tree: Path, variant: str, store: Path, program: Path | None, jobs: int, env: dict[str, str]) -> None:
    """Run one variant's decks and keep the files they write."""
    shutil.rmtree(store, ignore_errors=True)
    (store / "files").mkdir(parents=True)
    options = f" --variant={variant}" if program else ""
    program = program or build(tree, f"FVS{variant}", jobs, env, store / "build.log", None)
    directory = tree / f"tests/FVS{variant}"
    before = inventory(directory)
    status = run_decks(directory, variant, program, options, store / "suite.log", env)
    (store / "files/suite-status.txt").write_text("\n".join(status) + "\n")
    outputs = ["suite-status.txt"]
    for name, digest in inventory(directory).items():
        if name != "makefile" and before.get(name) != digest:
            (store / "files" / name).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(directory / name, store / "files" / name)
            outputs.append(name)
    (store / "outputs.json").write_text(json.dumps(sorted(outputs)))


def run_version(revision: str | None, tree: Path, cache: Path, args: argparse.Namespace, toolchain: str,
                env: dict[str, str], cmake: list[str] | None) -> dict[str, Path]:
    """Build one version, run the decks that are not cached and return each variant's results."""
    upstream = is_upstream(tree)
    sources = {name: digest for name, digest in inventory(tree).items()
               if not name.startswith("tests/") and not name.endswith(".md")}
    stores = {}
    for variant in args.variants:
        identity = [toolchain, sources, inventory(tree / f"tests/FVS{variant}"), cmake]
        stores[variant] = cache / "runs" / hashlib.sha256(json.dumps(identity).encode()).hexdigest()[:24]
    pending = [variant for variant in args.variants if not stored(stores[variant])]
    print(f"{revision[:8] if revision else 'Working tree'}: running {len(pending)} of {len(args.variants)} variants; "
          "the rest are cached", flush=True)
    if pending:
        program = None if upstream else build(tree, "FVS", args.workers * args.jobs, env,
                                              cache / f"build-{tree.name}.log", cmake)
        with ThreadPoolExecutor(max_workers=args.workers) as pool:
            list(pool.map(lambda variant: run_variant(tree, variant, stores[variant], program, args.jobs, env), pending))
    return stores


# ---------------------------------------------------------------- comparison

def restart_bytes(path: Path) -> bytes:
    """Mask run identifiers and report headings in a restart file, keeping every offset."""
    seen: dict[bytes, bytes] = {}
    return UUID_BYTES.sub(lambda m: seen.setdefault(m[0], (b"<UUID-%04d>" % len(seen)).ljust(36)),
                          HEADING_BYTES.sub(lambda m: b"<HEADING>".ljust(len(m[0])), path.read_bytes()))


def compare(left: Path, right: Path, restarts: bool) -> tuple[int, list[str]]:
    """The number of files compared, and one line per difference between two stored runs."""
    names = [{name for name in json.loads((side / "outputs.json").read_text())
              if restarts or not name.endswith(".stop")} for side in (left, right)]
    common = names[0] & names[1]
    differences = [f"{name}: only in {'reference' if name in names[0] else 'candidate'}"
                   for name in sorted(names[0] ^ names[1])]
    stops = {name for name in common if name.endswith(".stop")}
    differences += [f"{name}: restart file differs" for name in sorted(stops)
                    if restart_bytes(left / "files" / name) != restart_bytes(right / "files" / name)]
    others = sorted(common - stops)
    try:
        result = compare_directories(left / "files", right / "files", others, others)
    except (ValueError, OSError) as error:
        return len(names[0] | names[1]), differences + [f"cannot compare: {error}"]
    for error in result["errors"]:
        if error["kind"] == "sqlite":
            sides = [result["files"][error["file"]][side]["tables"] for side in ("left", "right")]
            tables = [name for name in sorted(sides[0] | sides[1]) if sides[0].get(name) != sides[1].get(name)]
            differences.append(f"{error['file']}: tables differ: {', '.join(tables) or 'schema only'}")
        else:
            differences.append(f"{error['file']}: first difference at line {error['first_differing_line']}")
    return len(names[0] | names[1]), differences


def crashes(store: Path) -> int:
    status = (store / "files/suite-status.txt").read_text().splitlines()
    return sum(crashed(int(match[1])) for line in status if (match := PROCESS_STATUS.fullmatch(line)))


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--cache-dir", type=Path, required=True,
                        help="temporary directory outside the repository; reuse it between runs")
    parser.add_argument("--reference", default="HEAD", metavar="REV", help='commit, or "upstream" (default HEAD)')
    parser.add_argument("--candidate", metavar="REV", help='commit, or "upstream" (default the working tree)')
    variants = sorted(path.parent.name[3:] for path in (ROOT / "tests").glob("FVS??/makefile"))
    parser.add_argument("--variants", nargs="+", choices=variants, default=variants, metavar="XX")
    parser.add_argument("--cmake", action="store_true", help="build the candidate with CMake instead of Make")
    parser.add_argument("--cmake-arg", action="append", default=[], metavar="ARG",
                        help="CMake configure argument, repeatable; write it as --cmake-arg=ARG")
    parser.add_argument("--workers", type=int, default=4, help="variants run at once (default 4)")
    parser.add_argument("--jobs", type=int, default=4, help="compiler processes per worker (default 4)")
    args = parser.parse_args()
    cache = args.cache_dir.resolve()
    if cache.is_relative_to(ROOT):
        parser.error("use a cache directory outside the repository")
    tools = ("gfortran", "gcc", "make", "sqlite3") + (("cmake",) if args.cmake else ())
    for tool in tools:
        if not shutil.which(tool):
            parser.error(f"{tool} is required")
    toolchain = " | ".join(subprocess.check_output([tool, "--version"], text=True).splitlines()[0] for tool in tools[:4])
    # Remove settings that the makefile reads, and fix the locale and time zone.
    env = {k: v for k, v in os.environ.items()
           if k not in ("OS", "OSARCH", "OSTYPE", "mingw64", "sourceFileList", "sourceList")}
    env.update({"LC_ALL": "C", "TZ": "UTC"})

    (cache / "runs").mkdir(parents=True, exist_ok=True)
    trees = {side: cache / "trees" / side for side in ("reference", "candidate")}
    revisions = {side: name and git(ROOT, "rev-parse", "--verify", (UPSTREAM if name == "upstream" else name) + "^{commit}")
                 for side, name in (("reference", args.reference), ("candidate", args.candidate))}
    for side, tree in trees.items():
        snapshot(revisions[side], tree)
    upstream = {side: is_upstream(tree) for side, tree in trees.items()}
    if args.cmake and upstream["candidate"]:
        parser.error("--cmake needs an mFVS candidate")
    source, target = ("reference", "candidate") if upstream["reference"] else ("candidate", "reference")
    for variant in args.variants:
        folder = f"tests/FVS{variant}"
        shutil.rmtree(trees[target] / folder, ignore_errors=True)
        shutil.copytree(trees[source] / folder, trees[target] / folder)
    try:
        stores = {side: run_version(revisions[side], tree, cache, args, toolchain, env,
                                    args.cmake_arg if args.cmake and side == "candidate" else None)
                  for side, tree in trees.items()}
    except (RuntimeError, subprocess.TimeoutExpired) as error:
        print(f"FAIL: {error}")
        return 1
    shutil.rmtree(cache / "trees")

    # F77 restart files have another layout, and differ between F77 versions with the same results.
    restarts = not any(upstream.values())
    failed = []
    for variant in args.variants:
        left, right = (stores[side][variant] for side in ("reference", "candidate"))
        count, differences = compare(left, right, restarts)
        for side, store in (("reference", left), ("candidate", right)):
            if number := crashes(store):
                differences.append(f"{number} crashed runs in the {side}; see {store / 'suite.log'}")
        if not differences:
            print(f"PASS {variant}: {count} files match")
            continue
        failed.append(variant)
        print(f"DIFF {variant}: {len(differences)} differences in {count} files")
        print("".join(f"       {line}\n" for line in differences), end="")
        print(f"       reference {left / 'files'}\n       candidate {right / 'files'}")
    names = [(revisions[side] or "working tree")[:12] for side in ("candidate", "reference")]
    print(f"{'DIFF' if failed else 'PASS'} {len(args.variants) - len(failed)}/{len(args.variants)} variants match; "
          f"{names[0]} vs {names[1]}" + (f"; different: {' '.join(failed)}" if failed else ""))
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
