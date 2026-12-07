"""Report code that the 24 defaults' decks never execute (DOR08).

The tool builds the working tree twice in a disposable directory: once as
usual, and once at -O0 with gcov. Both programs run every deck makefile in
tests/FVSxx, and their outputs must match. The counts of all decks and
variants are combined, so code is reported only if no variant ran it.

Not executed is not the same as unreachable. Most of the reported code handles
keywords, species, sites and errors that the decks do not contain. The
"no code" list is stronger: GNU Fortran emitted nothing for those statements,
because no path in the routine leads to them or a constant condition excludes
them.
"""

from __future__ import annotations

import argparse
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys

sys.dont_write_bytecode = True  # keep the repository free of __pycache__

from check_merged_families import gcov_command
from check_suite import DEFAULT_PROGRAM, build_and_run, compare, inventory, make_command, snapshot, variants_in
from dormant_code import SPECIFICATION, procedure_report
from module_inventory import ROOT, STRINGS, build_index

# ENTRY hosts look to gcov as if they end before they start. That is an error
# by default, but their counts are correct. Blank local character variables
# keep the result of bug 114 the same in every coverage run.
COVERAGE = "-O0 -ffp-contract=off -finit-character=32 --coverage -Wno-error=coverage-invalid-line-number"
# Outputs that differ from the ordinary build because of a recorded bug.
EXPECTED = {
    # Bug 114: ordinary ON writes no FVS_InvReference rows in these decks.
    "on": ["ONGevorkiantz.db: tables differ: FVS_InvReference", "ONNatcrs.db: tables differ: FVS_InvReference"],
}
CASE = re.compile(r"^(\s*)(case\s*(?:\(|default\b)|end\s*select\b)", re.I)
SELECT = re.compile(r"^(?:\w+\s*:\s*)?select\s*case\b", re.I)
IF = re.compile(r"^(?:\w+\s*:\s*)?(else\s*)?if\s*\(", re.I)
# Statements that only mark structure. gcov may give them a neighbor's count.
STRUCTURE = re.compile(r"^(?:else\s*$|else\s+\w+\s*$|end\b|end(?:if|do|select|where|forall|associate|block)\b|"
                       r"case\b|contains\b|continue\b|module\b|program\b|"
                       r"(?:(?:pure|elemental|recursive|impure)\s+)*(?:subroutine|function)\b|"
                       r".*\bfunction\s+\w+\s*\()", re.I)
# Statements that always need code of their own. RETURN, GOTO and similar
# jumps can share another statement's code.
ACTION = re.compile(r"^(?:call|write|read|print|open|close|rewind|inquire|backspace)\b|"
                    r"^\w+\s*(?:\([^=]*\))?(?:%\w+(?:\([^=]*\))?)*\s*=(?!=)", re.I)
DEBUG = re.compile(r"\b\w*(?:DEBUG|DEBU|DBG)\w*\b|\bLDEB\b", re.I)


def pad_cases(text: str) -> str:
    """Put a CONTINUE before each CASE or END SELECT that closes a CASE body.

    gcov credits the code after END SELECT to the last line of a CASE body, so
    a statement there can look as if it ran. The CONTINUE takes that count, on
    the same line, so line numbers do not change.
    """
    lines, opened = [], False
    for line in text.split("\n"):
        code = line.strip()
        if code and not code.startswith(("!", "#")):
            if (match := CASE.match(line)) and not opened:
                line = match[1] + "continue; " + line[match.end(1):]
            # The header of a SELECT can be continued over several lines.
            opened = bool(SELECT.match(code)) or opened and not CASE.match(code)
        lines.append(line)
    return "\n".join(lines)


def run(tree: Path, stores: Path, variants: list[str], workers: int, jobs: int, options: list[str],
        env: dict[str, str]) -> None:
    log = stores.with_name(stores.name + "-build.log")
    with log.open("wb") as stream:
        built = subprocess.run(make_command("FVS.setup", f"-j{jobs}", *options), cwd=tree / "bin", env=env,
                               stdout=stream, stderr=subprocess.STDOUT)
    program = tree / "bin" / ("FVS.exe" if sys.platform == "win32" else "FVS")
    if built.returncode or not program.is_file():
        raise SystemExit(f"build failed; see {log}")
    # The linked library and build helpers never run, so counts start here.
    for path in (tree / "bin").rglob("*.gcda"):
        path.unlink()
    stores.mkdir()

    def decks(variant: str) -> None:
        build_and_run(tree, variant, inventory(tree / "tests" / f"FVS{variant}"), stores / variant,
                      jobs, env, DEFAULT_PROGRAM, program)

    with ThreadPoolExecutor(max_workers=workers) as pool:
        list(pool.map(decks, variants))


def collect(tree: Path, jobs: int) -> dict[str, dict]:
    """gcov's line and function records by repository path."""
    gcov, build = gcov_command(), tree / "bin/FVS_buildDir"
    notes = sorted(build.rglob("*.gcno"))
    root = tree.resolve()

    def read(note: Path) -> list[dict]:
        output = subprocess.run([gcov, "--json-format", "--stdout", "--branch-probabilities", str(note)],
                                cwd=note.parent, check=True, capture_output=True, text=True).stdout
        data = json.loads(output)
        for item in data["files"]:
            item["path"] = (Path(data["current_working_directory"]) / item["file"]).resolve()
        return data["files"]

    sources: dict[str, dict] = {}
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        for files in pool.map(read, notes):
            for item in files:
                if not item["path"].is_relative_to(root):
                    continue
                record = sources.setdefault(item["path"].relative_to(root).as_posix(),
                                            {"lines": defaultdict(list), "functions": defaultdict(int),
                                             "names": defaultdict(int)})
                for line in item["lines"]:
                    record["lines"][line["line_number"]].append(line)
                for function in item["functions"]:
                    record["functions"][function["start_line"]] += function["execution_count"]
                    # gcov can place a module's ENTRY points on another line.
                    name = re.sub(r"^__\w+?_MOD_|_$", "", function["name"])
                    record["names"][name.upper()] += function["execution_count"]
    return sources


def condition_end(code: str, start: int) -> int:
    """Index after the parenthesis that closes the one before start."""
    masked, depth = STRINGS.sub(lambda m: " " * len(m[0]), code), 1
    while depth and start < len(masked):
        depth += (masked[start] == "(") - (masked[start] == ")")
        start += 1
    return start


def examine(unit: dict, record: dict, following: dict[int, int]) -> dict:
    """Classify a procedure's executable statements and decisions."""
    result = {"statements": 0, "missed": [], "debug": 0, "no_code": [], "outcomes": 0, "missed_outcomes": []}
    ran = record["functions"].get(unit["line"], 0) > 0
    started = False   # statement functions come before the first statement with code
    blocks: list[bool] = []   # open IF blocks: does the condition test a debug switch?
    for line, code in unit["code"]:
        if re.match(r"format\s*\(", code, re.I):
            continue
        condition = IF.match(code)
        body, block = "", False
        if condition:
            end = condition_end(code, condition.end())
            body = code[end:].strip()
            block = bool(re.match(r"then\b", body, re.I))
            debug = bool(DEBUG.search(STRINGS.sub(" ", code[:end])))
            if condition[1] and blocks:
                blocks[-1] = debug
        elif re.match(r"^else\s*$", code, re.I) and blocks:
            blocks[-1] = False
        elif re.match(r"^end\s*if\b", code, re.I) and blocks:
            blocks.pop()
        inside = any(blocks[:-1] if condition and condition[1] else blocks)
        if condition and block and not condition[1]:
            blocks.append(debug)
        if not condition and not SELECT.match(code) and (STRUCTURE.match(code) or SPECIFICATION.match(code)
                                                         and not ACTION.match(code)):
            continue
        found = [item for number in range(line, following[line]) for item in record["lines"].get(number, [])]
        started = started or bool(found)
        if not started and ACTION.match(code):
            continue
        result["statements"] += 1
        if not found:
            if condition or ACTION.match(code):
                result["no_code"].append(line)
            continue
        if not any(item["count"] for item in found):
            result["missed"].append(line)
            result["debug"] += inside
            continue
        ran = True
        if not (condition or SELECT.match(code) or re.match(r"^(?:\w+\s*:\s*)?do\s*while\b|^go\s*to\s*\(", code, re.I)):
            continue
        branches = [branch for item in found for branch in item["branches"]]
        if condition and not block:
            # The controlled statement can have branches of its own.
            branches = [b for b in branches if b["source_block_id"] == branches[0]["source_block_id"]]
        result["outcomes"] += len(branches)
        missed = sum(not branch["count"] for branch in branches)
        if missed:
            result["missed_outcomes"].append({"line": line, "outcomes": missed,
                                              "debug": inside or bool(condition) and debug})
    result["ran"] = ran
    return result


def build_report(tree: Path, variants: list[str], jobs: int) -> dict:
    index = build_index(include_code=True)
    sources = collect(tree, jobs)
    dormant = {(record["source"], record["line"]) for record in procedure_report(index)[0]}
    numbers = defaultdict(set)
    for unit in index["units"]:
        numbers[unit["source"]].update(line for line, _ in unit["code"])
        numbers[unit["source"]].update((unit["line"], unit["end_line"] + 1))
    following = {}
    for source, lines in numbers.items():
        ordered = sorted(lines)
        following[source] = dict(zip(ordered, [*(max(b, a + 1) for a, b in zip(ordered, ordered[1:])), ordered[-1] + 1]))
    families: dict[str, dict] = {}
    for unit in index["units"]:
        if unit["kind"] not in ("subroutine", "function", "program"):
            continue
        group = families.setdefault(unit["family"], {"routines": 0, "entries": 0, "procedures": [],
                                                     "entries_not_called": []})
        record = sources.get(unit["source"], {"lines": {}, "functions": {}, "names": {}})
        result = examine(unit, record, following[unit["source"]])
        group["routines"] += 1
        group["procedures"].append({"name": unit["name"], "source": unit["source"], "line": unit["line"],
                                    "unreached": (unit["source"], unit["line"]) in dormant, **result})
        for entry in unit["entries"]:
            source = entry.get("source", unit["source"])
            group["entries"] += 1
            if not record["names"].get(entry["name"], 0):
                group["entries_not_called"].append({"name": entry["name"], "source": source, "line": entry["line"],
                                                    "host": unit["name"], "host_ran": result["ran"]})
    return {"variants": variants, "families": dict(sorted(families.items()))}


def print_report(report: dict, selected: str | None) -> None:
    columns = ("routines", "not run", "no path", "ENTRYs", "not called", "statements", "in unrun", "in run", "debug",
               "no code", "outcomes", "missed")
    print(f"{'family':32s}" + "".join(f"{name:>11s}" for name in columns))
    total: Counter = Counter()
    for name, group in report["families"].items():
        ran = [p for p in group["procedures"] if p["ran"]]
        idle = [p for p in group["procedures"] if not p["ran"]]
        row = {"routines": group["routines"], "not run": len(idle), "no path": sum(p["unreached"] for p in idle),
               "ENTRYs": group["entries"], "not called": len(group["entries_not_called"]),
               "statements": sum(p["statements"] for p in group["procedures"]),
               "in unrun": sum(p["statements"] for p in idle),
               "in run": sum(len(p["missed"]) for p in ran), "debug": sum(p["debug"] for p in ran),
               "no code": sum(len(p["no_code"]) for p in ran),
               "outcomes": sum(p["outcomes"] for p in ran),
               "missed": sum(m["outcomes"] for p in ran for m in p["missed_outcomes"])}
        total.update(row)
        if not selected or selected == name:
            print(f"{name:32s}" + "".join(f"{row[column]:>11,d}" for column in columns))
    if not selected:
        print(f"{'total':32s}" + "".join(f"{total[column]:>11,d}" for column in columns))
        return
    group = report["families"][selected]
    for p in group["procedures"]:
        where = f"{p['name']} {p['source']}:{p['line']}"
        if not p["ran"]:
            print(f"  Not run: {where} ({p['statements']} statements"
                  + (", no path from a root)" if p["unreached"] else ")"))
            continue
        for title, lines in (("statements not run", p["missed"]), ("no code", p["no_code"]),
                             ("outcomes not taken", [m["line"] for m in p["missed_outcomes"]])):
            if lines:
                print(f"  {where}: {title} at " + ", ".join(map(str, lines)))
    for entry in group["entries_not_called"]:
        print(f"  ENTRY not called: {entry['name']} {entry['source']}:{entry['line']} (host {entry['host']})")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--work", type=Path, required=True,
                        help="Disposable directory outside the repository; a finished run there is reused")
    parser.add_argument("--workers", type=int, default=8, help="Variants tested at once")
    parser.add_argument("--jobs", type=int, default=8, help="Compiler and gcov processes")
    parser.add_argument("--family", help="Also list the routines and lines of one inventory family")
    parser.add_argument("--json", type=Path, metavar="FILE", help="Write all source locations to FILE")
    args = parser.parse_args()
    work = args.work.resolve()
    if work.is_relative_to(ROOT):
        parser.error("Use a work directory outside the repository")
    saved, variants = work / "report.json", variants_in(ROOT)
    if not saved.is_file():
        env = {k: v for k, v in os.environ.items()
               if k not in ("OS", "OSARCH", "OSTYPE", "mingw64", "sourceFileList", "sourceList")
               and not k.startswith("GCOV_")}
        env.update({"LC_ALL": "C", "TZ": "UTC"})
        work.mkdir(parents=True, exist_ok=True)
        for state, options in (("ordinary", []), ("coverage", [f"FVS_FOPT={COVERAGE}", "LD=gfortran --coverage"])):
            print(f"Building and running the {state} program", flush=True)
            shutil.rmtree(work / f"{state}-runs", ignore_errors=True)
            snapshot(state, None, work / state)
            if state == "coverage":
                for path in (work / state).rglob("*.f90"):
                    text = path.read_bytes().decode("latin1")
                    if (padded := pad_cases(text)) != text:
                        path.write_bytes(padded.encode("latin1"))
            run(work / state, work / f"{state}-runs", variants, args.workers, args.jobs, options, env)
        failed = False
        for variant in variants:
            found = compare(work / "ordinary-runs" / variant, work / "coverage-runs" / variant, variant, False)
            expected = EXPECTED.get(variant, [])
            for line in sorted(set(found) ^ set(expected)):
                print(f"FAIL {variant}: {'missing expected difference: ' if line in expected else ''}{line}")
                failed = True
        if failed:
            return 1
        print(f"PASS {len(variants)} variants: the coverage program's outputs match the ordinary program's, "
              f"apart from {sum(map(len, EXPECTED.values()))} expected differences")
        saved.write_text(json.dumps(build_report(work / "coverage", variants, args.jobs)))
    report = json.loads(saved.read_text())
    if args.family and args.family not in report["families"]:
        parser.error("unknown family " + args.family)
    print_report(report, args.family)
    if args.json:
        args.json.write_text(json.dumps(report, indent=1) + "\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
