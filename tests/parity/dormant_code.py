"""Repeat the DOR01 lexical audit over the current source selection."""

from __future__ import annotations

import argparse
from collections import Counter, defaultdict
import json
from pathlib import Path
import re
import subprocess

from module_inventory import ROOT, STRINGS, WORD, build_index, family, statements


METHOD = (
    "The audit over-approximates reachability. Every identifier in executable Fortran code can be a "
    "reference, including bare procedure arguments and pointer targets. A name "
    "can reach every matching definition, so the unreached set is a lower "
    "bound under the stated roots. CPP alternatives and all ENTRY paths in a "
    "reached host are considered together. Comments, strings, declarations, "
    "USE and interface statements supply no edges. Roots are the main program, "
    "MOD09 API procedures, names in selected C/C++ sources and headers, "
    "and Fortran BIND(C) procedures."
)
FORTRAN = {".f", ".for", ".f90", ".inc"}
C_SOURCE = {".c", ".cpp", ".h", ".hpp"}
NVEL = Path("volume/NVEL")
SPECIFICATION = re.compile(
    r"^(?:integer|real|double\s+precision|double\s+complex|logical|character|complex|"
    r"type|class|allocatable|asynchronous|bind|codimension|common|contains|contiguous|data|"
    r"dimension|entry|equivalence|external|format|implicit|import|include|"
    r"intent|intrinsic|namelist|optional|parameter|pointer|private|procedure|"
    r"protected|public|save|target|use|value|volatile)\b|^#", re.I
)
C_NONCODE = re.compile(
    r'//[^\n]*|/\*.*?\*/|(?:u8|[LuU])?R"(?P<delimiter>[^\s()\\]{0,16})\(.*?\)(?P=delimiter)"'
    r"""|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'""",
    re.S,
)
BIND_C = re.compile(r"\bbind\s*\(\s*c\b", re.I)
ENTRY = re.compile(r"^entry\b", re.I)
DATA_INDEX = re.compile(r"\b(\w+)\s*=")
RENAME = re.compile(r"\b(\w+)\s*=>\s*(\w+)", re.I)
# Fixed-form remnants in free-form files often retain six columns after !.
# Requiring visible statement syntax avoids flagging most prose in those blocks.
COMMENT_CODE = re.compile(
    r"^(?:\d+\s+)?(?:call\s+\w+(?:\s*\(|\s*$)|if\s*\(.*\)\s*then\b|write\s*\(|"
    r"end\s*(?:if|do)\s*$|[a-z]\w*\s*=\s*[^=\s]|"
    r"(?:integer|real|logical|double\s+precision|character|complex)\b\s*"
    r"(?:\([^)]*\)\s*|\*\d+\s*)?(?:::|\s+\w+))", re.I
)


def identifiers(code: str) -> set[str]:
    return set(WORD.findall(STRINGS.sub(" ", code).upper()))


def executable_names(code: str) -> set[str]:
    # Scopes, interface bodies, and quoted ! and ; have already been handled
    # by the source index. ENTRY and specification statements name declarations.
    if SPECIFICATION.match(code):
        return set()
    return identifiers(code)


def c_names(path: str) -> set[str]:
    code = (ROOT / path).read_text(encoding="latin1").replace("\\\n", "")
    words = set(WORD.findall(C_NONCODE.sub(" ", code).upper()))
    # The C shims may spell an external name with GNU Fortran's trailing '_'.
    return words | {word[:-1] for word in words if word.endswith("_")}


def procedure_report(index: dict) -> tuple[list[dict], list[dict], list[dict]]:
    units = {unit["id"]: unit for unit in index["units"]}
    bodies = {uid: unit for uid, unit in units.items()
              if unit["kind"] in {"program", "subroutine", "function"}}
    # The index maps both ENTRY names and generic interfaces to their bodies.
    definitions = {name: bodies.keys() & ids for name, ids in index["definitions"].items()}
    named_by = defaultdict(set)

    foreign_names = set()
    for path in index["files"]:
        if Path(path).suffix.lower() in C_SOURCE:
            foreign_names.update(c_names(path))

    roots, edges, callers = {}, {}, defaultdict(set)
    for uid, unit in bodies.items():
        # Include fragments can supply executable code and ENTRY declarations
        # (e.g. DGCONS). Keep their references with the containing body.
        source_code = list(unit["code"])
        for path in unit["include_sources"]:
            source_code.extend(statements(path))

        reasons = []
        if unit["kind"] == "program":
            reasons.append("main program")
        if unit["family"] == "MOD09:API":
            reasons.append("MOD09 API")
        if foreign_names.intersection({unit["name"], *(e["name"] for e in unit["entries"])}):
            reasons.append("C/C++")
        signatures = [unit["signature"], *(code for _, code in source_code if ENTRY.match(code))]
        if any(BIND_C.search(STRINGS.sub(" ", code)) for code in signatures):
            reasons.append("BIND(C)")
        if reasons:
            roots[uid] = reasons

        # USE renames contribute when the local spelling occurs in executable code.
        words = {word for _, code in source_code for word in executable_names(code)}
        renames = [(local, original) for host in unit["host_scopes"] for use in units[host]["uses"]
                   for local, original in RENAME.findall(use.upper())]
        names = words | {original for local, original in renames if local in words}
        targets = set()
        for name in names & definitions.keys():
            named_by[name].add(uid)
            targets.update(definitions[name])
        edges[uid] = targets
        for target in targets - {uid}:
            callers[target].add(uid)

    reached, pending = set(), list(roots)
    while pending:
        uid = pending.pop()
        if uid not in reached:
            reached.add(uid)
            pending.extend(edges[uid] - reached)

    entries, procedures = [], []
    for uid, unit in bodies.items():
        name, source, line = unit["name"], unit["source"], unit["line"]
        record = {"name": name, "source": source, "line": line, "family": unit["family"]}
        if uid not in reached:
            # An edge can name the caller through a generic or a host's ENTRY.
            procedures.append({**record, "lines": unit["end_line"] - line + 1,
                               "referenced_by": sorted(callers[uid])})
        for entry in unit["entries"]:
            entry_name = entry["name"]
            if entry_name not in foreign_names and not (named_by[entry_name] - {uid}):
                entries.append({**record, "name": entry_name, "line": entry["line"],
                                "source": entry.get("source", source),
                                "host": uid, "host_reached": uid in reached})

    root_records = [{"unit": uid, "reasons": reasons} for uid, reasons in roots.items()]
    return procedures, entries, root_records


def module_report(index: dict) -> tuple[int, list[dict]]:
    units = {unit["id"]: unit for unit in index["units"]}
    modules = {(unit["source"], unit["name"]): unit for unit in units.values()
               if unit["kind"] == "module"}
    total, unused = 0, []
    for state in index["module_state"]:
        module = modules[state["source"], state["module"]]
        # The index resolves module-state visibility for executable references.
        # The module's own scope has no executable code, only PUBLIC/PRIVATE lists.
        # Initialization is not a use, but DATA needs its implied-DO indices.
        # EQUIVALENCE members stay because another name can use their storage.
        members = set(module["persistent_locals"])
        total += len(members)
        for user in state["users"]:
            if user["unit"] != module["id"]:
                members.difference_update(user["references"])
        for initializer in module["data"]:
            objects = " ".join(STRINGS.sub(" ", initializer["code"]).upper().split("/")[::2])
            members.difference_update(DATA_INDEX.findall(objects))
        for alias in module["equivalence"]:
            members.difference_update(identifiers(alias["code"]))
        for name in sorted(members):
            declaration = state["declarations"][name]
            line = next((line for line, code in module["code"] if code == declaration), module["line"])
            unused.append({"name": name, "module": module["name"], "source": module["source"],
                           "family": module["family"], "line": line, "declaration": declaration})
    return total, unused


def common_report(index: dict) -> tuple[int, list[dict]]:
    """COMMON members that no scope references, under any scope's name for them."""
    units = {unit["id"]: unit for unit in index["units"]}
    blocks = defaultdict(list)
    for layout in index["common_layouts"]:
        blocks[layout["name"]].append(layout)
    total, unused = 0, []
    for name, layouts in blocks.items():
        # test_module_inventory.py requires the same storage in every layout,
        # so a position is the same member in each of them.
        used = {position for layout in layouts for position, member in enumerate(layout["members"])
                if any(member in units[uid]["common_references"] for uid in layout["consumers"])}
        first = layouts[0]
        total += len(first["members"])
        unused.extend({"name": member, "common": name, "source": first["source"],
                       "family": family(first["source"]), "line": first["statements"][0]["line"]}
                      for position, member in enumerate(first["members"]) if position not in used)
    return total, unused


def comment_report(paths: set[str]) -> tuple[int, list[dict]]:
    total, files = 0, []
    for path in sorted(paths):
        suffix = Path(path).suffix.lower()
        if suffix not in FORTRAN:
            continue
        lines = []
        for number, line in enumerate((ROOT / path).read_text(encoding="latin1").splitlines(), 1):
            if suffix in {".f", ".for"} and line.startswith(("C", "c", "*")):
                body = line[1:]
            elif line.lstrip().startswith("!"):
                body = line.lstrip()[1:]
            else:
                continue
            total += 1
            if not body[:1].isspace() or len(body) - len(body.lstrip()) >= 6:
                if COMMENT_CODE.match(body.strip()):
                    lines.append(number)
        if lines:
            files.append({"source": path, "family": family(path), "lines": lines})
    return total, files


def tracked_files(directory: Path) -> set[str]:
    names = subprocess.check_output(["git", "-C", str(ROOT / directory), "ls-files", "-z"])
    return {(directory / name).as_posix() for name in names.decode().split("\0")
            if name and (ROOT / directory / name).is_file()}


def orphan_report(selected: set[str]) -> tuple[list[dict], list[str], dict]:
    tracked = tracked_files(Path(".")) | tracked_files(NVEL)
    # Exclude archived notes and test clients. The historical file tally
    # covers compilation sources and C headers, excluding include fragments.
    candidates = {path for path in tracked - selected
                  if Path(path).parts[0] not in {"tests", "changeNotes"}
                  and Path(path).suffix.lower() in (FORTRAN - {".inc"}) | C_SOURCE}
    # Make and CMake compile this helper separately from the model manifest.
    auxiliary = sorted(candidates & {"bin/fvsbuild.c"})
    orphans, seen = [], defaultdict(list)
    for path in sorted(candidates - set(auxiliary)):
        content = (ROOT / path).read_bytes()
        # NVEL has byte-identical copies of volMT under paths differing only
        # in case. Tally them once on both case-sensitive and macOS checkouts.
        copies = seen[path.casefold()]
        for original, data in copies:
            if data == content:
                original["aliases"].append(path)
                break
        else:
            try:
                group = family(path)
            except ValueError:
                group = "unassigned:" + Path(path).parent.as_posix()
            record = {"source": path, "family": group, "lines": len(content.splitlines()),
                      "aliases": []}
            copies.append((record, content))
            orphans.append(record)
    # The historical changeNotes tally used newline counts (wc -l).
    history = [ROOT / path for path in tracked if path.startswith("changeNotes/")]
    return orphans, auxiliary, {"files": len(history),
                                "lines": sum(path.read_bytes().count(b"\n") for path in history)}


def build_report() -> dict:
    index = build_index(include_code=True)
    procedures, entries, roots = procedure_report(index)
    module_names, unused = module_report(index)
    common_names, unused_common = common_report(index)
    selected = set(index["files"])
    comment_lines, comments = comment_report(selected)
    orphans, auxiliary, history = orphan_report(selected)
    groups = defaultdict(lambda: {"unreached": [], "entries": [], "commented_code": [],
                                 "orphans": [], "unused_module_names": [],
                                 "unused_common_members": []})
    for category, records in (("unreached", procedures), ("entries", entries),
                              ("commented_code", comments), ("orphans", orphans),
                              ("unused_module_names", unused),
                              ("unused_common_members", unused_common)):
        for record in records:
            groups[record["family"]][category].append(record)
    return {
        "method": METHOD,
        "indexed_units": dict(Counter(unit["kind"] for unit in index["units"])),
        "entry_names": sum(len(unit["entries"]) for unit in index["units"]),
        "module_names": module_names,
        "common_members": common_names,
        "comment_lines": comment_lines,
        "families": dict(sorted(groups.items())),
        "roots": roots,
        "auxiliary_sources": auxiliary,
        "change_notes": history,
    }


def print_report(report: dict, selected_family: str | None) -> None:
    print(report["method"])
    families = report["families"]
    unit_counts = report["indexed_units"]
    procedures = unit_counts.get("subroutine", 0) + unit_counts.get("function", 0)
    history = report["change_notes"]
    print(f"Indexed {procedures:,} procedures, {unit_counts.get('program', 0)} programs, "
          f"{unit_counts.get('block data', 0)} BLOCK DATA units, {report['entry_names']:,} ENTRY names, "
          f"{report['module_names']:,} module state names, {report['common_members']} COMMON members "
          f"and {report['comment_lines']:,} comment lines.")
    print(f"Excluded changeNotes: {history['files']:,} files / {history['lines']:,} lines.")
    print("Auxiliary build sources: " + ", ".join(report["auxiliary_sources"]))
    print("Commented-code matches require review. Orphans are tracked sources outside the FVS build selection.")
    print()
    for name, group in families.items():
        if selected_family and selected_family != name:
            continue
        unreached = group["unreached"]
        comments = group["commented_code"]
        dormant_only = sum(bool(record["referenced_by"]) for record in unreached)
        print(f"{name}: {len(unreached)} unreached / {sum(r['lines'] for r in unreached):,} lines "
              f"({dormant_only} referenced only by dormant code), "
              f"{len(group['entries'])} ENTRY without outside reference, "
              f"{sum(len(r['lines']) for r in comments):,} commented-code candidates "
              f"in {len(comments)} files, {len(group['orphans'])} orphan files, "
              f"{len(group['unused_module_names'])} unused module names, "
              f"{len(group['unused_common_members'])} unused COMMON members")
        for record in unreached:
            callers = ", ".join(record["referenced_by"]) or "no outside reference"
            print(f"  {record['name']} {record['source']}:{record['line']} ({callers})")
        for record in group["entries"]:
            print(f"  ENTRY {record['name']} {record['source']}:{record['line']} (host {record['host']})")
        for record in group["orphans"]:
            print(f"  Orphan {record['source']} ({record['lines']:,} lines)")
        for record in group["unused_module_names"]:
            print(f"  Unused {record['module']}::{record['name']} {record['source']}:{record['line']}")
        for record in group["unused_common_members"]:
            print(f"  Unused /{record['common']}/ {record['name']} {record['source']}:{record['line']}")
        if selected_family:
            for record in comments:
                lines = ", ".join(str(line) for line in record["lines"])
                print(f"  Commented-code candidates in {record['source']} at {lines}")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    output = parser.add_mutually_exclusive_group()
    output.add_argument("--json", action="store_true", help="print all findings as JSON")
    output.add_argument("--family", help="print findings and comment locations for one inventory family")
    args = parser.parse_args()
    report = build_report()
    if args.family and args.family not in report["families"]:
        parser.error("no findings for family " + args.family)
    if args.json:
        print(json.dumps(report, indent=2))
    else:
        print_report(report, args.family)


if __name__ == "__main__":
    main()
