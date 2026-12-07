"""Prove the suite comparator rejects real changes to stored suite runs.

The suite stores each variant's deck outputs, restart files and FVS exit
statuses under CACHE_DIR/runs. This check copies a stored IE run twice and
compares the copies with check_suite.compare(), which is what the suite
uses. An unchanged copy and a copy whose header metadata (version, date and
time) was rewritten must compare equal. Each negative control changes one
model value, status, file or restart byte and must be reported. A second
part checks the header normalization on every distinct header line of the
stored IE and ON listings. Stored runs are never modified.

Since MOD27 this reads the suite's stored runs; the earlier version read a
runs.json from the retired evidence format (see Git before MOD27).
"""

from __future__ import annotations

import argparse
import json
import math
from pathlib import Path
import re
import shutil
import sqlite3
import sys
import tempfile

from check_suite import UUID_BYTES, compare
from compare_outputs import HEADER_END, normalize_text


NEGATIVE = ["model_text_value", "summary_header_count", "text_whitespace", "model_date_text",
            "header_title", "database_value_one_ulp", "database_schema", "database_case_link",
            "database_row_multiplicity", "missing_output", "extra_output", "exit_status",
            "restart_byte"]
POSITIVE = ["unchanged", "header_metadata"]


def stored_runs(cache: Path, marker: str) -> list[Path]:
    """Stored runs whose outputs include MARKER, newest first."""
    found = []
    for listing in (cache / "runs").glob("*/outputs.json"):
        try:
            if marker in json.loads(listing.read_text()):
                found.append(listing.parent)
        except (OSError, ValueError):
            continue
    return sorted(found, key=lambda path: path.stat().st_mtime, reverse=True)


def outputs(run: Path) -> list[str]:
    return json.loads((run / "outputs.json").read_text())


def set_outputs(run: Path, names: list[str]) -> None:
    (run / "outputs.json").write_text(json.dumps(sorted(names), indent=1) + "\n")


def rewrite_lines(path: Path, change) -> None:
    lines = path.read_bytes().splitlines(keepends=True)
    change(lines)
    path.write_bytes(b"".join(lines))


def header_index(lines: list[bytes]) -> int:
    return next(i for i, line in enumerate(lines) if line.lstrip().startswith(b"FOREST VEGETATION SIMULATOR"))


def metadata(line: bytes) -> bytes:
    changed = re.sub(rb"\d{2}-\d{2}-\d{4}", b"12-31-2030", line.replace(b"unknown", b"changed"))
    return re.sub(rb"\d{2}:\d{2}:\d{2}", b"23:59:59", changed)


def mutate(run: Path, name: str) -> str:
    """Apply one control to the copied run; return a description."""
    files = run / "files"
    if name == "unchanged":
        return "no change"
    if name == "header_metadata":
        def change(lines):
            for i, line in enumerate(lines):
                if line.lstrip().startswith(b"FOREST VEGETATION SIMULATOR"):
                    lines[i] = metadata(line)
        rewrite_lines(files / "iet01.out", change)
        return "iet01.out headers: version, date and time rewritten"
    if name == "model_text_value":
        def change(lines):
            index = next(i for i, line in enumerate(lines) if line.startswith(b"1990"))
            lines[index] = lines[index].replace(b"1990", b"1991", 1)
        rewrite_lines(files / "iet01.sum", change)
        return "iet01.sum: first 1990 record becomes 1991"
    if name == "summary_header_count":
        def change(lines):
            lines[0] = lines[0].replace(b"-999   11", b"-999   12", 1)
        rewrite_lines(files / "iet01.sum", change)
        return "iet01.sum: header cycle count 11 becomes 12"
    if name == "text_whitespace":
        def change(lines):
            lines[1] = b" " + lines[1]
        rewrite_lines(files / "iet01.sum", change)
        return "iet01.sum: one leading blank"
    if name == "model_date_text":
        # A timestamp-shaped model record is not a recognized header.
        def change(lines):
            lines.append(b"MODEL OBSERVATION DATE 11-14-2026 04:40:54\n")
        rewrite_lines(files / "iet01.sum", change)
        return "iet01.sum: timestamp-shaped model line appended"
    if name == "header_title":
        def change(lines):
            index = header_index(lines)
            lines[index] = lines[index].replace(b" -- ", b" -X ", 1)
        rewrite_lines(files / "iet01.out", change)
        return "iet01.out: variant title in the first header"
    if name.startswith("database_"):
        with sqlite3.connect(files / "iet01_out.db") as connection:
            if name == "database_value_one_ulp":
                rowid, old = connection.execute(
                    "SELECT rowid,QMD FROM FVS_Summary WHERE typeof(QMD)='real' ORDER BY rowid LIMIT 1"
                ).fetchone()
                connection.execute("UPDATE FVS_Summary SET QMD=? WHERE rowid=?",
                                   (math.nextafter(old, math.inf), rowid))
                return f"FVS_Summary.QMD {old.hex()} up one ULP"
            if name == "database_schema":
                connection.execute("ALTER TABLE FVS_Summary ADD COLUMN unexpected_model_value REAL")
                return "FVS_Summary gains a column"
            if name == "database_case_link":
                rowid, old = connection.execute(
                    "SELECT rowid,CaseID FROM FVS_TreeList ORDER BY rowid LIMIT 1").fetchone()
                new = connection.execute("SELECT CaseID FROM FVS_Cases WHERE CaseID<>? LIMIT 1",
                                         (old,)).fetchone()[0]
                connection.execute("UPDATE FVS_TreeList SET CaseID=? WHERE rowid=?", (new, rowid))
                return "first FVS_TreeList row linked to another case"
            if name == "database_row_multiplicity":
                connection.execute("INSERT INTO FVS_Summary SELECT * FROM FVS_Summary LIMIT 1")
                return "FVS_Summary row duplicated"
    if name == "missing_output":
        (files / "iet01.trl").unlink()
        set_outputs(run, [n for n in outputs(run) if n != "iet01.trl"])
        return "iet01.trl removed"
    if name == "extra_output":
        (files / "iet01.extra").write_bytes(b"")
        set_outputs(run, outputs(run) + ["iet01.extra"])
        return "empty iet01.extra added"
    if name == "exit_status":
        status = files / "suite-status.txt"
        text = status.read_text()
        if "FVS process status 20" not in text:
            raise ValueError("stored IE run has no status-20 record")
        status.write_text(text.replace("FVS process status 20", "FVS process status 21", 1))
        return "first status 20 becomes 21"
    if name == "restart_byte":
        stop = sorted(n for n in outputs(run) if n.endswith(".stop"))[0]
        data = bytearray((files / stop).read_bytes())
        masked = {i for m in UUID_BYTES.finditer(bytes(data)) for i in range(m.start(), m.end())}
        offset = next(i for i in range(len(data) // 2, len(data)) if i not in masked)
        data[offset] ^= 1
        (files / stop).write_bytes(bytes(data))
        return f"{stop}: one bit at offset {offset}"
    raise ValueError(name)


def header_checks(run: Path, label: str) -> list[dict]:
    checks = []
    for name in sorted(n for n in outputs(run) if n.endswith(".out")):
        lines = (run / "files" / name).read_bytes().splitlines(keepends=True)
        for header in sorted({line for line in lines if line.lstrip().startswith(b"FOREST VEGETATION SIMULATOR")}):
            before, counts = normalize_text(header, {})
            after, _ = normalize_text(metadata(header), {})
            title, _ = normalize_text(header.replace(b"VERSION ON", b"VERSION XX") if b"VERSION ON" in header
                                      else header.replace(b" -- ", b" -X ", 1), {})
            residual_rejected = True
            end = HEADER_END.search(header.decode("latin1").rstrip("\r\n"))
            if end:
                # Title characters can survive either gap between metadata
                # fields. Each remains significant, including TT's final S.
                for group in ("separator", "clock_separator"):
                    for offset, character in enumerate(end[group]):
                        if character.isspace():
                            continue
                        position = end.start(group) + offset
                        mutated = header[:position] + b"?" + header[position + 1:]
                        residual_rejected &= normalize_text(mutated, {})[0] != before
            passed = (metadata(header) != header and before == after and counts.get("grohed_metadata") == 1
                      and title != before and residual_rejected)
            checks.append({"run": label, "file": name, "passed": passed})
    return checks


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--cache-dir", type=Path, help="check_suite.py cache; use its newest stored IE and ON runs")
    parser.add_argument("--ie-run", type=Path, help="A stored IE run directory (CACHE_DIR/runs/KEY)")
    parser.add_argument("--on-run", type=Path, help="A stored ON run directory, for the header checks")
    args = parser.parse_args()
    ie, on = args.ie_run, args.on_run
    if args.cache_dir:
        ie = ie or next(iter(stored_runs(args.cache_dir, "iet01_out.db")), None)
        on = on or next(iter(stored_runs(args.cache_dir, "ONFocused.out")), None)
    if ie is None:
        parser.error("give --cache-dir with a stored IE run, or --ie-run")
    print(f"IE run: {ie}")
    failures = 0
    with tempfile.TemporaryDirectory(prefix="mfvs-comparator-controls-") as temporary:
        root = Path(temporary)
        left = root / "left"
        shutil.copytree(ie, left)
        for name in POSITIVE + NEGATIVE:
            right = root / name
            shutil.copytree(ie, right)
            detail = mutate(right, name)
            differences = compare(left, right, "ie", original_defects=False)
            ok = not differences if name in POSITIVE else bool(differences)
            failures += not ok
            verdict = "accepted" if not differences else "rejected"
            print(f"{'PASS' if ok else 'FAIL'}: {name} {verdict} ({detail})"
                  + (f": {differences[0]}" if differences else ""), flush=True)
            shutil.rmtree(right)
    headers = header_checks(ie, "ie")
    if on is not None:
        print(f"ON run: {on}")
        headers += header_checks(on, "on")
    bad = [check for check in headers if not check["passed"]]
    failures += len(bad)
    for check in bad:
        print(f"FAIL: header normalization in {check['run']} {check['file']}")
    print(f"{'PASS' if not bad else 'FAIL'}: {len(headers) - len(bad)}/{len(headers)} listing header checks")
    print("comparator controls passed" if not failures else f"{failures} comparator controls failed")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
