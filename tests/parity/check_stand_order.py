"""Check that one stand does not change the next (FIX08a).

  python3 -B tests/parity/check_stand_order.py /path/to/built/tree
  python3 -B tests/parity/check_stand_order.py /path/to/built/tree --variants ie on

Each deck runs alone, and then after every other deck of its variant in the same
keyword file. Its summary and database rows must not change. FVS_Error is not
compared, because its messages give keyword record numbers.

Between the decks, the check closes the tree file, and TREEDATA names its unit:
a later stand otherwise reads the last unit used, as intended. DELOTAB turns off
the sample-tree table. Decks with very large tables follow only a few others. A
pair is skipped if the first deck ends the run, as some test decks must. Decks
whose input database is built by the makefile are left out.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
from check_restarts import tables

SKIP = re.compile(r"Limit|maxActs|negative")
LARGE = re.compile(r"DBReportTest|YSM-Sky|StandStructure|calibStats|NestedAdd|EconDB")
BEFORE_LARGE = re.compile(r"BCRestart|BCFire|IEFix07|iet01|IEFix08|fireTest")
ENDS_RUN = {"IEDiag"}


def stands(key: Path) -> str:
    """The deck up to its STOP record."""
    text = re.split(r"(?mi)^STOP *$", key.read_text(errors="replace").replace("\r", ""))[0].rstrip("\n") + "\n"
    text = re.sub(r"(?mi)^TREEDATA *$", "TREEDATA         2.0", text)
    return re.sub(r"(?mi)^(PROCESS\s*)$", "DELOTAB           2\n\\1", text)


def outputs(text: str) -> set[str]:
    return {name.strip() for name in re.findall(r"(?mi)^DSNOUT[^\n]*\n([^\n]+)", text)}


def has_input(key: Path) -> bool:
    """Whether the deck's input databases exist."""
    names = re.findall(r"(?mi)^DSNIN[^\n]*\n([^\n]+)", key.read_text(errors="replace").replace("\r", ""))
    return all((key.parent / name.strip()).is_file() for name in names)


def run(tree: Path, key: Path, text: str, results: set[str], written: set[str]) -> tuple[list[str], dict]:
    """Run TEXT in a copy of KEY's folder. Return the summary and the tables of RESULTS."""
    with tempfile.TemporaryDirectory(prefix="mfvs-order-") as name:
        folder = Path(name) / "run"
        shutil.copytree(key.parent, folder, ignore=shutil.ignore_patterns("*.out", "*.sum", "*.trl", "*.stop", *written))
        if key.with_suffix(".tre").is_file():
            shutil.copy(key.with_suffix(".tre"), folder / "order.tre")
        (folder / "order.key").write_text(text + "STOP\n")
        subprocess.run([tree / "bin/FVS", f"--variant={key.parent.name[3:]}", "--keywordfile=order.key"], cwd=folder,
                       stdin=subprocess.DEVNULL, capture_output=True, timeout=600)
        summary = folder / "order.sum"
        lines = summary.read_text(errors="replace").splitlines() if summary.is_file() else []
        found = {f"{result}:{table}": rows for result in results if (folder / result).is_file()
                 for table, rows in tables(folder / result).items() if table != "FVS_Error"}
    return [line.rstrip() for line in lines if not line.startswith("-999")], found


def compare(job: tuple[Path, Path, list[Path]]) -> tuple[int, int, list[str]]:
    """Run KEY alone and after each deck in FIRSTS."""
    tree, key, firsts = job
    text = stands(key)
    results = outputs(text)
    summary, found = run(tree, key, text, results, results)
    pairs, skipped, problems = 0, 0, []
    if not summary and not found:
        return 0, len(firsts), []
    for first in firsts:
        before = stands(first)
        names = outputs(before)
        for name in names:
            before = before.replace(name, "first_" + name)
        after, now = run(tree, key, f"{before}CLOSE           21.0\nREWIND           2.0\n{text}", results, results | names)
        if first.stem in ENDS_RUN or summary and len(after) <= len(summary):
            skipped += 1
            continue
        pairs += 1
        changed = [name for name, rows in found.items() if now.get(name) != rows]
        if summary and after[-len(summary):] != summary:
            changed.insert(0, "summary")
        if changed:
            problems.append(f"{key.parent.name[3:]} {key.stem} changes after {first.stem}: {', '.join(changed)}")
    return pairs, skipped, problems


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("tree", type=Path, help="source tree with a finished build in its bin folder")
    parser.add_argument("--variants", nargs="+", default=["??"])
    options = parser.parse_args()
    tree = options.tree.resolve()
    jobs = []
    for folder in sorted({path for variant in options.variants for path in (tree / "tests").glob(f"FVS{variant}")}):
        keys = [key for key in sorted(folder.glob("*.key")) if not SKIP.search(key.stem) and has_input(key)]
        jobs += [(tree, key, [first for first in keys if not LARGE.search(first.stem)
                              and (not LARGE.search(key.stem) or BEFORE_LARGE.search(first.stem))]) for key in keys]
    with ProcessPoolExecutor() as pool:
        results = list(pool.map(compare, jobs))
    problems = [problem for result in results for problem in result[2]]
    print("\n".join(problems + [f"{sum(r[0] for r in results)} pairs of decks, {len(problems)} differ, "
                                f"{sum(r[1] for r in results)} skipped"]))
    sys.exit(1 if problems else 0)


if __name__ == "__main__":
    main()
