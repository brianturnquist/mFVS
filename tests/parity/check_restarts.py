"""Compare a resumed run with the uninterrupted run of every test deck (FIX07).

  python3 -B tests/parity/check_restarts.py /path/to/built/tree
  python3 -B tests/parity/check_restarts.py /path/to/built/tree --points 2 6 --decks 'bc-|on-'

Each deck runs straight through, then stops with a stop file and resumes in a
new process. All files that the two runs write must hold the same rows and
lines. Stands that stop together finish in a different order, so order does not
count. Run identifiers, dates and times are masked. A stop turns off the
sample-tree table, so DELOTAB turns it off in both runs.

The stop year is a fraction of the way through the first stand's summary. Stop
point 7 comes before the first cycle, so it always uses the first year. Decks
without a summary are skipped. Input databases that a makefile builds are built
here with its sqlite3 command.
"""

from __future__ import annotations

import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
import filecmp
from pathlib import Path
import re
import shutil
import sqlite3
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True

MASK = re.compile(r"[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}|\d\d-\d\d-\d{4}|\d\d:\d\d:\d\d")
BUILT_INPUT = re.compile(r'^\tsqlite3 (\S+) "(ATTACH .*)"$', re.M)
RUN_COLUMNS = {"caseid", "rundatetime"}


def lines(path: Path) -> Counter:
    return Counter(MASK.sub("", line).rstrip() for line in path.read_text(errors="replace").splitlines())


def tables(path: Path) -> dict[str, Counter]:
    connection = sqlite3.connect(path)
    connection.text_factory = lambda value: value.decode("utf-8", "replace")
    found = {}
    for (table,) in connection.execute("select name from sqlite_master where type = 'table'").fetchall():
        names = [row[1] for row in connection.execute(f'pragma table_info("{table}")')]
        keep = ",".join(f'"{name}"' for name in names if name.lower() not in RUN_COLUMNS) or "1"
        found[table] = Counter(repr(row) for row in connection.execute(f'select {keep} from "{table}"'))
    connection.close()
    return found


def contents(folder: Path, inputs: Path) -> dict[str, Counter]:
    """The lines or rows of every file that the runs wrote."""
    found = {}
    for path in sorted(folder.rglob("*")):
        name = str(path.relative_to(folder))
        source = inputs / name
        if not path.is_file() or path.suffix in (".stop", ".key") or not path.stat().st_size:
            continue
        if source.is_file() and filecmp.cmp(path, source, shallow=False):
            continue
        with path.open("rb") as stream:
            database = stream.read(15) == b"SQLite format 3"
        if database:
            found.update({f"{name}:{table}": rows for table, rows in tables(path).items()})
        else:
            found[name] = lines(path)
    return found


def prepare(folder: Path, key: Path) -> None:
    shutil.copytree(key.parent, folder)
    text = key.read_text(errors="replace")
    (folder / key.name).write_text(re.sub(r"(?mi)^(PROCESS\s*)$", "DELOTAB           2\n\\1", text))
    for database, statements in BUILT_INPUT.findall((key.parent / "makefile").read_text()):
        if database in text.split():
            (folder / database).unlink(missing_ok=True)
            subprocess.run(["sqlite3", database, statements], cwd=folder, check=True)


def run(program: Path, folder: Path, variant: str, *options: str) -> int:
    return subprocess.run([program, f"--variant={variant}", *options], cwd=folder, stdin=subprocess.DEVNULL,
                          stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=1800).returncode


def summary_years(folder: Path, stem: str) -> list[int]:
    """The first stand's summary years, from the summary file or the main output."""
    for name, skip, pattern in ((f"{stem}.sum", "-999", r"\s*(\d{4})\b"),
                                (f"{stem}.out", "STAND ID", r"\s*(\d{4})\s+\d+\s+\d+\s")):
        years: list[int] = []
        path = folder / name
        for line in path.read_text(errors="replace").splitlines() if path.is_file() else []:
            match = re.match(pattern, line)
            if years and (line.startswith(skip) or (match and int(match[1]) <= years[-1])):
                break
            if match:
                years.append(int(match[1]))
        if len(years) > 1:
            return years
    return []


def check(program: Path, key: Path, points: list[int], fraction: float, work: Path) -> list[str] | None:
    """The differences at each stop point, or None for a deck that cannot be tested."""
    variant = key.parent.name[3:]
    deck = f"{variant}-{key.stem}"
    straight = work / deck / "straight"
    prepare(straight, key)
    status = run(program, straight, variant, f"--keywordfile={key.name}")
    years = summary_years(straight, key.stem)
    if not years:
        return None
    expected = contents(straight, key.parent)
    problems = []
    for point in points:
        year = years[0 if point == 7 else min(len(years) - 2, int((len(years) - 1) * fraction))]
        resumed = work / deck / f"point{point}"
        prepare(resumed, key)
        run(program, resumed, variant, f"--keywordfile={key.name}", f"--stoppoint={point},{year},check.stop")
        ended = run(program, resumed, variant, "--restart=check.stop")
        found = contents(resumed, key.parent)
        if ended < 0 <= status:
            problems.append(f"point {point}, {year}: the resumed run crashed")
        for name in sorted(set(expected) | set(found)):
            lost, added = (a - b for a, b in ((expected.get(name, Counter()), found.get(name, Counter())),
                                             (found.get(name, Counter()), expected.get(name, Counter()))))
            if lost or added:
                problems.append(f"point {point}, {year}: {name}: {lost.total()} lines or rows lost, {added.total()} added")
        shutil.rmtree(resumed)
    return problems


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("tree", type=Path, help="source tree with a finished build in its bin folder")
    parser.add_argument("--points", type=int, nargs="+", default=list(range(1, 8)))
    parser.add_argument("--fraction", type=float, default=0.4, help="position of the stop year (default 0.4)")
    parser.add_argument("--decks", default="", help="regular expression for variant-deck names, such as ie-iet01")
    parser.add_argument("--workers", type=int, default=8)
    args = parser.parse_args()
    tree = args.tree.resolve()
    keys = [key for key in sorted(tree.glob("tests/FVS??/*.key"))
            if re.search(args.decks, f"{key.parent.name[3:]}-{key.stem}")]
    failed, skipped = 0, []
    with tempfile.TemporaryDirectory(prefix="mfvs-restarts-") as name, ThreadPoolExecutor(args.workers) as pool:
        results = pool.map(lambda key: check(tree / "bin/FVS", key, args.points, args.fraction, Path(name)), keys)
        for key, problems in zip(keys, results):
            deck = f"{key.parent.name[3:]}-{key.stem}"
            if problems is None:
                skipped.append(deck)
            elif problems:
                failed += 1
                print(f"FAIL {deck}", *problems, sep="\n     ")
    print(f"{len(keys) - failed - len(skipped)} decks match, {failed} differ, {len(skipped)} skipped: {', '.join(skipped)}")
    sys.exit(1 if failed or len(skipped) == len(keys) else 0)


if __name__ == "__main__":
    main()
