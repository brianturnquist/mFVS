"""Compare the state storage of two versions at every point a caller can see.

The reference is SP17, whose state was in COMMON blocks (MOD25), or any
later commit whose state is in modules (FIX01). The tool looks at the
reference's sources to decide which.

MOD18-MOD24 moved the named COMMON blocks of the SP17 program into modules.
This comparison with SP17 proves, member by member, that the moved storage holds the same
bytes as the SP17 COMMON storage at every point where a caller can observe
it:

* after the library loads (module DATA and declaration initializers);
* after variant selection (the selected BLKINIT routines);
* after the command line is set;
* after every return from FVS, in every deck invocation of each default.

A deck invocation without --stoppoint or --restart stops at every stop point, so the
trace covers each stand's initialization, every cycle and the next stand.
Invocations that write or read a restart file run as the program does, with
no extra stops, so the restart stream is the suite's.

The tool generates a layout probe for each tree. For SP17 the probe declares
each COMMON from its include file or from the inline declarations in the
SP17 source index. For the working tree it imports each member from the
owner module that `module_inventory.STATE_OWNERS` names. Private module
variables are located from the library symbol table. Each probe reports
LOC and SIZEOF for every member; a traced process then hashes those bytes
at each checkpoint. The probes are compiled into disposable snapshots, never
into the repository.

Members that differ between two reference runs (clock and run identifiers)
are masked and listed. Everything else must match exactly. The static part
of the check also requires one owner per member, equal sizes, no overlap
that SP17 did not have, and no exported COMMON block outside the documented
library boundary.

With module storage on both sides, each module in `STATE_OWNERS` gets a
generated procedure that reports LOC and SIZEOF for all its variables,
private ones included. Variables that only one version declares cannot be
compared and are listed. Use this form to check a change against the commit
before it, once model fixes have moved the results away from SP17.

For the Phase 9 comparison, --with-bug-92 applies only the FIAVBC substring
guard to the disposable SP17 sources. This lets DBCN remain in the exact
comparison after the repair deliberately stops writing to its last byte.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor
import ctypes as C
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys

sys.dont_write_bytecode = True  # keep the repository free of __pycache__

from check_suite import make_command, repair_bug_114, snapshot, variants_in
from module_inventory import LIVE_COMMON, STATE_BOUNDARY, STATE_OWNERS
from prepare_builds import CORRECTED_REFERENCE, ROOT, git

PROBE = "mfvs_state_probe/state_probe.f90"
LAYOUT = "mfvs_state_layout.txt"
ENTRY = "mfvsStateLayout"
DIGEST = 8
DARWIN = sys.platform == "darwin"
# SP17 COMMON blocks that no scope included, so no library had their storage.
# MOD26 retired their includes.
NO_STORAGE = {"FMOPCM", "HVDNCM"}
# SP17 storage that no statement referenced, removed by DOR07.
RETIRED_BLOCKS = {"INFO"}
RETIRED_MEMBERS = {"DBSCOM": {"RTREEDATA"}, "VOLMET": {"HMERC"}}
# A second view of the same SP17 COMMON (BC's VLM names LOG's HH as HT).
SECOND_VIEWS = {("TAPER", "canada/bc/log_mod.f90:338:VLM")}
# Private members stored only through a public EQUIVALENCE view of the same
# extent; the probe measures that view.
PUBLIC_VIEWS = {("RDRANN_MOD", "S1"): "SEED1"}


# ---------------------------------------------------------------- indexes

def index(tree: Path) -> dict:
    """Run the tree's own source index, without a probe from an earlier run."""
    sources = tree / "bin/FVS_common_sources.txt"
    original, stamp = sources.read_bytes(), sources.stat()
    lines = original.decode().split()
    try:
        if f"../{PROBE}" in lines:
            sources.write_text("\n".join(line for line in lines if line != f"../{PROBE}") + "\n")
        output = subprocess.run([sys.executable, "-B", "tests/parity/module_inventory.py", "--json"],
                                cwd=tree, check=True, capture_output=True, text=True).stdout
    finally:
        if sources.read_bytes() != original:
            sources.write_bytes(original)
            os.utime(sources, ns=(stamp.st_atime_ns, stamp.st_mtime_ns))
    return json.loads(output)


def reference_layouts(data: dict) -> list[dict]:
    """SP17 COMMON layouts with storage, in source order, one view each."""
    layouts = []
    for layout in data["common_layouts"]:
        if layout["name"] in STATE_BOUNDARY | NO_STORAGE | RETIRED_BLOCKS:
            continue
        if (layout["name"], layout["scope"]) in SECOND_VIEWS:
            continue
        retired = RETIRED_MEMBERS.get(layout["name"], set())
        layouts.append({**layout, "members": [name for name in layout["members"] if name.upper() not in retired]})
    names = [layout["name"] for layout in layouts]
    duplicates = {name for name in names if names.count(name) > 1}
    if duplicates:
        raise SystemExit(f"more than one SP17 view of {sorted(duplicates)}")
    missing = set(names) - set(STATE_OWNERS)
    if missing:
        raise SystemExit(f"no recorded owner for SP17 COMMON {sorted(missing)}")
    return layouts


# ---------------------------------------------------------------- probes

def wrap(statement: str, indent: str = "  ") -> list[str]:
    """Split a long free-form statement at commas outside parentheses."""
    lines, current, depth = [], indent, 0
    for part in re.split(r"(,)", statement):
        depth += part.count("(") - part.count(")")
        if len(current) + len(part) > 100 and part != "," and depth == 0 and current.strip():
            lines.append(current + "&")
            current = indent + "  &"
        current += part
    lines.append(current)
    return lines


def put_lines(block: str, members: list[str]) -> list[str]:
    return [f"  call MFVS_PROBE_PUT(u, '{block}', '{name}', loc({name}), sizeof({name}))"
            for name in members]


PROBE_HEADER = """\
! Generated by tests/parity/check_state_images.py for a disposable snapshot.
module MFVS_STATE_PROBE_IO
  implicit none
contains
  subroutine MFVS_PROBE_PUT(u, block, member, address, bytes)
    integer, intent(in) :: u
    character(*), intent(in) :: block, member
    integer(8), intent(in) :: address, bytes
    write(u, '(a,1x,a,1x,i0,1x,i0)') block, member, address, bytes
  end subroutine MFVS_PROBE_PUT
end module MFVS_STATE_PROBE_IO
"""


def probe_entry(names: list[str]) -> str:
    calls = "\n".join(f"  call {name}(u)" for name in names)
    return (f"\nsubroutine MFVS_STATE_LAYOUT() bind(C, name='{ENTRY}')\n"
            "  implicit none\n  integer :: u\n"
            f"  open(newunit=u, file='{LAYOUT}', status='replace', action='write')\n"
            f"{calls}\n  close(u)\nend subroutine MFVS_STATE_LAYOUT\n")


def reference_probe(data: dict, layouts: list[dict]) -> str:
    """Declare each SP17 COMMON as one of its consumers did."""
    units = {unit["id"]: unit for unit in data["units"]}
    by_include: dict[str, list[dict]] = {}
    inline = []
    for layout in layouts:
        (inline if layout["scope"] else by_include.setdefault(layout["source"], [])).append(layout)
    parts, names = [PROBE_HEADER], []
    for number, (source, group) in enumerate(sorted(by_include.items()), 1):
        include = Path(source).name
        # The consumer with the fewest includes before this one, counting its
        # host's includes first, supplies the parameters in the original order.
        def context(unit: dict) -> list[str]:
            chain = []
            while unit:
                chain[:0] = unit.get("includes", [])
                unit = units.get(unit.get("parent"))
            seen = []
            for item in chain:
                if item not in seen:
                    seen.append(item)
            return seen[:seen.index(include) + 1]
        prefix = min((context(unit) for unit in data["units"] if include in unit.get("includes", [])),
                     key=len)
        name = f"MFVS_PROBE_REF_{number}"
        names.append(name)
        body = [f"subroutine {name}(u)", "  use MFVS_STATE_PROBE_IO, only: MFVS_PROBE_PUT",
                "  integer :: u"]
        body += [f"  include '{item}'" for item in prefix]
        for layout in group:
            body += put_lines(layout["name"], layout["members"])
        body.append(f"end subroutine {name}")
        parts.append("\n".join(body) + "\n")
    for number, layout in enumerate(inline, 1):
        name = f"MFVS_PROBE_INLINE_{number}"
        names.append(name)
        declarations = []
        for member in layout["members"]:
            statement = layout["declarations"][member]
            if not statement.startswith("implicit default") and statement not in declarations:
                declarations.append(statement)
        scope = units[layout["scope"]]
        body = [f"subroutine {name}(u)", "  use MFVS_STATE_PROBE_IO, only: MFVS_PROBE_PUT",
                "  integer :: u"]
        body += [f"  include '{item}'" for item in ["PRGPRM.f90"] if "MAXSP" in str(declarations)
                 or any(item in scope.get("includes", []) for item in ["PRGPRM.f90"])]
        for statement in declarations:
            body += wrap(statement)
        for statement in layout["statements"]:
            body += wrap(statement["code"])
        body += put_lines(layout["name"], layout["members"])
        body.append(f"end subroutine {name}")
        parts.append("\n".join(body) + "\n")
    parts.append(probe_entry(names))
    return "\n".join(parts)


def owner_symbols(library: Path) -> dict[str, tuple[int, bool, bool]]:
    """Library symbols: lower-case name -> (address, external, data)."""
    listing = subprocess.run(["nm", "-m" if DARWIN else "-a", str(library)],
                             check=True, capture_output=True, text=True).stdout
    symbols = {}
    for line in listing.splitlines():
        if DARWIN:
            match = re.match(r"([0-9a-f]+) \((__\w+),\w+\) (external|non-external).* _(\S+)$", line)
            if match:
                symbols[match[4]] = (int(match[1], 16), match[3] == "external",
                                     match[2].startswith("__DATA"))
        else:
            fields = line.split()
            if len(fields) == 3:
                symbols[fields[2]] = (int(fields[0], 16), fields[1].isupper(),
                                      fields[1].upper() in "BCDGS")
    return symbols


def candidate_members(data: dict, layouts: list[dict]) -> tuple[dict, list[str]]:
    """Resolve each SP17 member to its owner module declaration."""
    declared = {item["module"]: {name.upper() for name in item["declarations"]}
                for item in data["module_state"]}
    # SP17 already had some names in two blocks; each block's owner is
    # expected to declare its own copy of such a name.
    owners_of: dict[str, set[str]] = {}
    for layout in layouts:
        for member in layout["members"]:
            owners_of.setdefault(member.upper(), set()).add(STATE_OWNERS[layout["name"]])
    plan, problems = {}, []
    for layout in layouts:
        owner = STATE_OWNERS[layout["name"]]
        names = declared.get(owner, set())
        for member in layout["members"]:
            if member.upper() not in names:
                problems.append(f"{layout['name']}.{member}: not declared by {owner}")
            others = sorted(module for module, values in declared.items()
                            if module != owner and member.upper() in values)
            unexpected = [module for module in others if module not in owners_of[member.upper()]]
            if unexpected:
                problems.append(f"{layout['name']}.{member}: also declared by {', '.join(unexpected)}")
            plan[(layout["name"], member)] = (owner, others)
    return plan, problems


def candidate_probe(plan: dict, symbols: dict) -> tuple[str, dict]:
    """Import public members; report private ones for the symbol-table path."""
    by_owner: dict[str, list[tuple[str, str]]] = {}
    private = {}
    for (block, member), (owner, _) in plan.items():
        symbol = f"__{owner.lower()}_MOD_{member.lower()}"
        if symbol in symbols and not symbols[symbol][1]:
            private[(block, member)] = symbol
        else:
            by_owner.setdefault(owner, []).append((block, member))
    parts, names = [PROBE_HEADER], []
    for number, (owner, members) in enumerate(sorted(by_owner.items()), 1):
        name = f"MFVS_PROBE_CUR_{number}"
        names.append(name)
        view = {member: PUBLIC_VIEWS.get((owner, member), member) for _, member in members}
        imported = sorted(set(view.values()))
        body = [f"subroutine {name}(u)", "  use MFVS_STATE_PROBE_IO, only: MFVS_PROBE_PUT"]
        body += wrap(f"use {owner}, only: " + ", ".join(imported))
        body += ["  implicit none", "  integer :: u"]
        for block, member in members:
            body.append(f"  call MFVS_PROBE_PUT(u, '{block}', '{member}', loc({view[member]}), "
                        f"sizeof({view[member]}))")
        body.append(f"end subroutine {name}")
        parts.append("\n".join(body) + "\n")
    parts.append(probe_entry(names))
    return "\n".join(parts), private


MODULE_PROBE = re.compile(r"  ! MFVS state probe begin\n.*?  ! MFVS state probe end\n", re.S)


def module_probe(tree: Path, data: dict) -> str:
    """Add a reporting procedure to every state module of a disposable tree."""
    parts, names = [], []
    owners = set(STATE_OWNERS.values())
    for number, item in enumerate(sorted((item for item in data["module_state"] if item["module"] in owners),
                                         key=lambda item: item["module"]), 1):
        module, path, name = item["module"], tree / item["source"], f"MFVS_PROBE_MOD_{number}"
        original = path.read_bytes().decode("latin1")
        text = MODULE_PROBE.sub("", original)
        start = re.search(rf"(?im)^[ \t]*module[ \t]+{module}\b.*\n", text)
        end = re.search(rf"(?im)^[ \t]*end[ \t]*module[ \t]+{module}\b", text)
        if not start or not end:
            raise SystemExit(f"cannot find module {module} in {path}")
        contains = re.compile(r"(?im)^[ \t]*contains[ \t]*(?:!.*)?$").search(text, start.end(), end.start())
        procedure = [f"  subroutine {name}(MFVS_UNIT)", "    integer, intent(in) :: MFVS_UNIT"]
        procedure += [f"    write(MFVS_UNIT, '(a,2(1x,i0))') '{module} {member}', &\n"
                      f"         loc({member}), sizeof({member})" for member in sorted(item["declarations"])]
        procedure.append(f"  end subroutine {name}")

        def marked(*lines: str) -> str:
            return "\n".join(["  ! MFVS state probe begin", *lines, "  ! MFVS state probe end"]) + "\n"

        at = contains.start() if contains else end.start()
        text = (text[:at] + marked(f"  public :: {name}", *([] if contains else ["contains"]))
                + text[at:end.start()] + marked(*procedure) + text[end.start():])
        if text != original:
            path.write_bytes(text.encode("latin1"))
        parts.append(f"subroutine {name}_CALL(u)\n  use {module}, only: {name}\n  implicit none\n"
                     f"  integer :: u\n  call {name}(u)\nend subroutine {name}_CALL\n")
        names.append(f"{name}_CALL")
    return "\n".join(["! Generated by tests/parity/check_state_images.py for a disposable snapshot.",
                      *parts, probe_entry(names)])


def build(tree: Path, jobs: int, log: Path, probe: str | None = None) -> Path:
    """Build FVS.so in a disposable snapshot, optionally with the probe."""
    sources = tree / "bin/FVS_common_sources.txt"
    entry = f"../{PROBE}"
    lines = sources.read_text().split()
    if probe is not None:
        (tree / PROBE).parent.mkdir(exist_ok=True)
        if not (tree / PROBE).is_file() or (tree / PROBE).read_text() != probe:
            (tree / PROBE).write_text(probe)
        if entry not in lines:
            sources.write_text("\n".join(lines + [entry]) + "\n")
    with log.open("ab") as stream:
        result = subprocess.run(make_command("FVS.setup", f"-j{jobs}"), cwd=tree / "bin",
                                stdout=stream, stderr=subprocess.STDOUT)
    library = tree / "bin" / ("FVS.dll" if sys.platform == "win32" else "FVS.so")
    if result.returncode or not library.is_file():
        raise SystemExit(f"build failed in {tree}; see {log}")
    return library


def layout_table(library: Path, private: dict, sizes: dict | None, work: Path) -> dict:
    """Member -> (offset from the probe entry, bytes), measured in a fresh process."""
    work.mkdir(parents=True, exist_ok=True)
    script = ("import ctypes as C,sys\nlib=C.CDLL(sys.argv[1])\nf=getattr(lib,sys.argv[2])\n"
              "f()\nprint(C.cast(f,C.c_void_p).value)\n")
    base = int(subprocess.run([sys.executable, "-c", script, str(library), ENTRY], cwd=work,
                              check=True, capture_output=True, text=True).stdout.split()[-1])
    table = {}
    for line in (work / LAYOUT).read_text().splitlines():
        block, member, address, size = line.split()
        table[(block, member)] = (int(address) - base, int(size))
    if private:
        symbols = owner_symbols(library)
        entry = symbols[ENTRY][0]
        for key, symbol in private.items():
            if sizes is None or key not in sizes:
                raise SystemExit(f"no reference size for private member {key}")
            table[key] = (symbols[symbol][0] - entry, sizes[key][1])
    return table


def static_checks(reference: dict, candidate: dict, plan: dict, problems: list[str],
                  library: Path) -> list[str]:
    """One owner, the same size and no new overlaps for every member."""
    failures = list(problems)
    for key in reference:
        if key not in candidate:
            failures.append(f"{'.'.join(key)}: no candidate storage")
        elif candidate[key][1] != reference[key][1]:
            failures.append(f"{'.'.join(key)}: {reference[key][1]} bytes in the reference, "
                            f"{candidate[key][1]} now")

    def overlaps(table: dict) -> set[tuple]:
        spans = sorted((offset, offset + size, key) for key, (offset, size) in table.items() if size)
        found, reach = set(), None
        for start, end, key in spans:
            if reach and start < reach[0]:
                found.add(tuple(sorted((reach[1], key))))
            if reach is None or end > reach[0]:
                reach = (end, key)
        return found

    new = overlaps(candidate) - overlaps(reference)
    failures += [f"new overlap: {'.'.join(a)} and {'.'.join(b)}" for a, b in sorted(new)]
    # GNU Fortran names a COMMON block's storage <name>_; module variables
    # are __<module>_MOD_<name> and EQUIVALENCE storage contains a dot.
    exported = sorted(symbol for symbol, (_, external, data) in owner_symbols(library).items()
                      if external and data and re.fullmatch(r"[a-z][a-z0-9_]*_", symbol))
    allowed = {name.lower() + "_" for name in LIVE_COMMON}
    failures += [f"exported COMMON block {symbol}" for symbol in exported if symbol not in allowed]
    return failures


# ---------------------------------------------------------------- traces

HARNESS = r'''
import ctypes as C, hashlib, json, os, struct, sys
library, variant, table, trace, traced = sys.argv[1:6]
command = " ".join(sys.argv[6:]).encode()
rows = json.load(open(table))
lib = C.CDLL(library)
base = C.cast(getattr(lib, "mfvsStateLayout"), C.c_void_p).value
spans = [(base + offset, size) for offset, size in rows]
out = open(trace, "ab")
def mark(label, value=0):
    digest = b"".join(hashlib.blake2b(C.string_at(a, n), digest_size=%d).digest() for a, n in spans)
    out.write(json.dumps([label, value]).encode() + b"\n" + digest)
    out.flush()
ptr = C.POINTER(C.c_int)
rc = C.c_int(-100)
out.write(json.dumps({"command": command.decode(), "members": len(spans)}).encode() + b"\n")
mark("load")
lib.fvsSelectVariantC.argtypes = [C.c_char_p, ptr, ptr]
lib.fvsSelectVariantC(variant.encode(), C.byref(C.c_int(len(variant))), C.byref(rc))
mark("selected", rc.value)
lib.fvsSetCmdLineC.argtypes = [C.c_char_p, ptr, ptr]
lib.fvsSetCmdLineC(command, C.byref(C.c_int(len(command))), C.byref(rc))
mark("cmdline", rc.value)
if rc.value == 0:
    if traced == "1":
        lib.fvssetstoppointcodes_(C.byref(C.c_int(-1)), C.byref(C.c_int(0)))
    point, year = C.c_int(), C.c_int()
    for _ in range(100000):
        lib.fvs_(C.byref(rc))
        lib.fvsgetrestartcode_(C.byref(point))
        mark("fvs", [rc.value, point.value])
        if rc.value != 0:
            break
code = C.c_int()
lib.fvsgeticcode_(C.byref(code))
mark("end", code.value)
out.close()
''' % DIGEST


def read_trace(path: Path) -> list[tuple]:
    """[(command, [(label, value, digests), ...]), ...] for each invocation."""
    if not path.is_file():
        return []
    raw = path.read_bytes()
    runs, at = [], 0
    while at < len(raw):
        end = raw.index(b"\n", at)
        item = json.loads(raw[at:end])
        at = end + 1
        if isinstance(item, dict):
            runs.append((item["command"], []))
            width = item["members"] * DIGEST
            continue
        runs[-1][1].append((item[0], item[1], raw[at:at + width]))
        at += width
    return runs


def run_decks(tree: Path, decks: Path, variant: str, library: Path, table: Path,
              trace: Path, log: Path) -> None:
    """Run a deck folder's makefile with each FVS invocation replaced by the harness."""
    if decks.exists():
        shutil.rmtree(decks)
    shutil.copytree(tree / "tests" / f"FVS{variant}", decks)
    harness = decks.parent / "harness.py"
    harness.write_text(HARNESS)
    makefile = decks / "makefile"
    text = makefile.read_text()
    pattern = rf"(?m)^(\t[-@+ \t]*)\.\./\.\./bin/FVS[ \t]+--variant={variant}(?=\s)([^\n]*)$"

    def replace(match: re.Match) -> str:
        arguments = match[2]
        traced = "0" if re.search(r"--(stoppoint|restart)\b", arguments) else "1"
        launch = " ".join(shlex.quote(str(item)) for item in
                          (sys.executable, "-B", harness, library, variant, table, trace, traced))
        return f"{match[1]}{launch.replace('$', '$$')}{arguments}"

    text, count = re.subn(pattern, replace, text)
    if not count:
        raise SystemExit(f"{makefile} has no FVS recipe for {variant}")
    makefile.write_text(text)
    if trace.exists():
        trace.unlink()
    with log.open("wb") as stream:
        subprocess.run(make_command("--ignore-errors", "-j1"), cwd=decks, stdout=stream,
                       stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL, timeout=7200)


def describe(label, value) -> str:
    return label if label != "fvs" else f"return rc={value[0]} stop point={value[1]}"


def compare_variant(names: list[tuple], first: list, second: list, candidate: list) -> tuple[list, set]:
    """Exact comparison, masking members that differ between two reference runs."""
    failures, masked = [], set()
    if [c for c, _ in first] != [c for c, _ in second]:
        return [f"reference runs differ in their invocations"], masked
    for (command, a), (_, b) in zip(first, second):
        if len(a) != len(b):
            failures.append(f"{command}: reference runs stopped at {len(a)} and {len(b)} points")
            continue
        for (_, _, x), (_, _, y) in zip(a, b):
            for i in range(len(names)):
                if x[i * DIGEST:(i + 1) * DIGEST] != y[i * DIGEST:(i + 1) * DIGEST]:
                    masked.add(i)
    if [c for c, _ in first] != [c for c, _ in candidate]:
        return failures + ["candidate ran different invocations: "
                           f"{[c for c, _ in candidate]} vs {[c for c, _ in first]}"], masked
    for (command, a), (_, b) in zip(first, candidate):
        steps_a = [(label, value) for label, value, _ in a]
        steps_b = [(label, value) for label, value, _ in b]
        if steps_a != steps_b:
            failures.append(f"{command}: checkpoints differ ({len(steps_a)} reference, {len(steps_b)} now)")
            continue
        for number, ((label, value, x), (_, _, y)) in enumerate(zip(a, b)):
            if x == y:
                continue
            members = [names[i] for i in range(len(names)) if i not in masked
                       and x[i * DIGEST:(i + 1) * DIGEST] != y[i * DIGEST:(i + 1) * DIGEST]]
            if members:
                shown = ", ".join(".".join(m) for m in members[:8])
                failures.append(f"{command}: checkpoint {number} ({describe(label, value)}): {shown}"
                                + (f" and {len(members) - 8} more" if len(members) > 8 else ""))
                break
    return failures, masked


def lifetimes(names: list[tuple], sizes: dict, runs: list) -> dict[tuple, str]:
    """The first checkpoint at which each member's bytes are not all zero."""
    zero = [hashlib.blake2b(bytes(sizes[key][1]), digest_size=DIGEST).digest() for key in names]
    first: dict[tuple, str] = {}
    for _, points in runs:
        for label, _, digests in points:
            for i, key in enumerate(names):
                if key not in first and digests[i * DIGEST:(i + 1) * DIGEST] != zero[i]:
                    first[key] = label
    return first


# ---------------------------------------------------------------- owners

RESTART = re.compile(r"^(GETSTD|CHGET|VARGET|VARCHGET|CVGET|MSPPGT|MSCHGET|RDPPGT|FMPPGET|ECNGET|"
                     r"DBSPPGET|DBSCHGET|CLGET|DMPPGT)(_\w+)?$")
STAND = re.compile(r"^(GRINIT|INITRE|\w*INIT|\w*INI|\w*IN0)(_\w+)?$")


def load_initialized(tree: Path, source: str) -> set[str]:
    """Names given values by DATA or a declaration initializer in a module."""
    names = set()
    text = (tree / source).read_text(errors="replace")
    joined = re.sub(r"&\s*\n\s*&?", " ", re.sub(r"!.*", "", text))
    for line in joined.splitlines():
        data = re.match(r"\s*data\s+(.*)", line, re.I)
        if data:
            for item in re.findall(r"(?:^|/\s*,?\s*)\(?\s*([A-Za-z]\w*)", data[1]):
                names.add(item.upper())
        declaration = re.match(r"\s*(integer|real|logical|character|double precision)\b[^:]*::(.*)",
                               line, re.I)
        if declaration and "parameter" not in line.lower():
            for item in re.findall(r"([A-Za-z]\w*)\s*(?:\([^)]*\))?\s*=(?!=)", declaration[2]):
                names.add(item.upper())
    return names


def owner_report(tree: Path, data: dict) -> tuple[list[dict], list[str]]:
    """Initialization owners of every module that received former COMMON storage."""
    units = {unit["id"]: unit for unit in data["units"]}
    named = {}
    for unit in data["units"]:
        named.setdefault(unit["name"].upper(), []).append(unit["id"])
    selected = {i for i, unit in units.items() if re.fullmatch(r"BLKINIT_[A-Z]{2}", unit["name"].upper())}
    stack = list(selected)
    while stack:
        for call in units[stack.pop()].get("calls", []):
            for target in named.get(call["name"].upper(), []):
                if target not in selected:
                    selected.add(target)
                    stack.append(target)
    selection = {units[i]["name"].upper() for i in selected} - {
        units[i]["name"].upper() for i in selected if units[i]["name"].upper().startswith("BLKINIT")}
    state = {item["module"]: item for item in data["module_state"]}
    rows, conflicts = [], []
    for owner in sorted(set(STATE_OWNERS.values())):
        item = state[owner]
        loaded = load_initialized(tree, item["source"]) & {n.upper() for n in item["declarations"]}
        writers = {}
        for user in item["users"]:
            name = units[user["unit"]]["name"].upper() if user["unit"] in units else user["unit"]
            if user["assignments"] and name != owner:
                writers.setdefault(name, set()).update(a.upper() for a in user["assignments"])
        chosen = {name for name in writers if name in selection}
        # A contained helper reached from an initializer writes for its host
        # (COPY_TABLES in CUBRDS, MRG02); list the host.
        hosts = {}
        for name in chosen:
            for uid in named.get(name, []):
                unit = units[uid]
                while unit.get("parent") in units and units[unit["parent"]]["kind"] != "module":
                    unit = units[unit["parent"]]
                hosts[name] = unit["name"].upper()
        stand = {name for name in writers if STAND.match(name) and name not in selection}
        restart = {name for name in writers if RESTART.match(name)}
        other = set(writers) - chosen - stand - restart
        for name in sorted(chosen):
            for member in sorted(loaded & writers[name]):
                conflicts.append(f"{owner}.{member}: module DATA and {name}")
        rows.append({"owner": owner, "source": item["source"],
                     "blocks": sorted(b for b, o in STATE_OWNERS.items() if o == owner),
                     "load": sorted(loaded), "selection": sorted({hosts.get(n, n) for n in chosen}),
                     "stand": sorted(stand),
                     "restart": sorted(restart), "other_writers": len(other)})
    return rows, conflicts


def families(names: list[str]) -> str:
    """BLKDAT_AK ... BLKDAT_WS -> BLKDAT_xx (24)."""
    groups: dict[str, list[str]] = {}
    for name in names:
        stem = re.sub(r"_[A-Z]{2}$", "_xx", name) if re.search(r"_[A-Z]{2}$", name) else name
        groups.setdefault(stem, []).append(name)
    return ", ".join(stem if len(v) == 1 and stem == v[0] else f"{stem} ({len(v)})"
                     for stem, v in sorted(groups.items()))


# ---------------------------------------------------------------- driver

def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--work", type=Path,
                        help="disposable folder for the snapshots, probes and traces")
    parser.add_argument("--reference", default=CORRECTED_REFERENCE,
                        help="SP17, or a later commit with module storage (default: the corrected pin)")
    parser.add_argument("--variants", nargs="*", help="defaults to check (default: all 24)")
    parser.add_argument("--jobs", type=int, default=6)
    parser.add_argument("--workers", type=int, default=4)
    parser.add_argument("--reference-tree", type=Path,
                        help="use this disposable reference snapshot instead of extracting one")
    parser.add_argument("--candidate-tree", type=Path,
                        help="use this disposable working-tree snapshot instead of copying one")
    parser.add_argument("--with-bug-92", action="store_true",
                        help="apply the FIAVBC substring guard to the disposable SP17 reference")
    parser.add_argument("--report", type=Path, help="write member owners and first-set points as JSON")
    parser.add_argument("--owners", action="store_true",
                        help="print the working tree's initialization owners and exit (no build)")
    args = parser.parse_args()
    if args.owners:
        rows, conflicts = owner_report(ROOT, index(ROOT))
        print("| Owner | Former blocks | Load-time DATA | Variant selection | Stand initialization "
              "| Restart readers | Other writers |")
        print("|---|---|---|---|---|---|---:|")
        for row in rows:
            print(f"| `{row['owner']}` | {', '.join(row['blocks'])} | {len(row['load']) or ''} "
                  f"| {families(row['selection'])} | {families(row['stand'])} "
                  f"| {families(row['restart'])} | {row['other_writers']} |")
        for conflict in conflicts:
            print("REVIEW", conflict)
        return
    if args.work is None:
        parser.error("--work is required unless --owners is given")
    work = args.work.resolve()
    work.mkdir(parents=True, exist_ok=True)
    trees = {"reference": (args.reference_tree or work / "reference").resolve(),
             "candidate": (args.candidate_tree or work / "candidate").resolve()}
    log = work / "build.log"
    if args.reference_tree is None:
        # Any commit, with its own NVEL. Pass the full hash to git archive.
        snapshot("immediate", git(ROOT, "rev-parse", args.reference), trees["reference"])
    if args.candidate_tree is None:
        snapshot("candidate", None, trees["candidate"])
    for tree in trees.values():
        if (tree / ".git").exists() or tree == ROOT.resolve():
            raise SystemExit(f"{tree} is a checkout; the probe needs a disposable snapshot")
    if args.with_bug_92:
        # Before NAM04 the module had the _mod name, and some commits also have
        # a wrapper under the plain name.
        path = trees["reference"] / "fiavbc/nvb_region_check_mod.f90"
        if not path.is_file():
            path = trees["reference"] / "fiavbc/nvb_region_check.f90"
        original = b"    ECOREG(I:I) = '0'\n    ECOREG = ECOREG(:I)\n"
        guarded = b"    if (I.gt.0) then\n       ECOREG(I:I) = '0'\n       ECOREG = ECOREG(:I)\n    end if\n"
        source = path.read_bytes()
        if source.count(original) == 1:
            path.write_bytes(source.replace(original, guarded, 1))
        elif source.count(guarded) != 1:
            raise SystemExit(f"Cannot identify the bug 92 substring in {path}")
        print("State reference includes the bug 92 substring guard", flush=True)
    variants = args.variants or variants_in(trees["candidate"])

    ref_index, cur_index = index(trees["reference"]), index(trees["candidate"])
    if any(layout["name"] in STATE_OWNERS for layout in ref_index["common_layouts"]):
        if args.reference_tree is None:
            repair_bug_114(trees["reference"])
        layouts = reference_layouts(ref_index)
        ref_library = build(trees["reference"], args.jobs, log, reference_probe(ref_index, layouts))
        reference = layout_table(ref_library, {}, None, work / "layout-reference")
        plan, problems = candidate_members(cur_index, layouts)
        cur_library = build(trees["candidate"], args.jobs, log)
        source, private = candidate_probe(plan, owner_symbols(cur_library))
        cur_library = build(trees["candidate"], args.jobs, log, source)
        candidate = layout_table(cur_library, private, reference, work / "layout-candidate")
        print(f"{len(reference)} members of {len(layouts)} SP17 COMMON layouts; "
              f"{len(private)} private module variables located by symbol")
    else:
        ref_library = build(trees["reference"], args.jobs, log, module_probe(trees["reference"], ref_index))
        cur_library = build(trees["candidate"], args.jobs, log, module_probe(trees["candidate"], cur_index))
        reference = layout_table(ref_library, {}, None, work / "layout-reference")
        candidate = layout_table(cur_library, {}, None, work / "layout-candidate")
        for side, table, other in (("reference", reference, candidate), ("working tree", candidate, reference)):
            only = sorted(".".join(key) for key in set(table) - set(other))
            if only:
                print(f"NOT COMPARED, only in the {side}: {', '.join(only)}")
        reference = {key: value for key, value in reference.items() if key in candidate}
        candidate = {key: candidate[key] for key in reference}
        if not reference:
            raise SystemExit("the two versions have no state module variables in common")
        plan, problems = {}, []
        print(f"{len(reference)} variables of {len({module for module, _ in reference})} state modules")

    failures = static_checks(reference, candidate, plan, problems, cur_library)
    names = sorted(reference, key=lambda key: reference[key][0])
    shared = {key: sorted(others) for key, (_, others) in plan.items() if others}
    if shared:
        modules = sorted({module for values in shared.values() for module in values})
        print(f"{len(shared)} members share a name with a member of another SP17 block; "
              f"each keeps its own owner ({', '.join(modules)})")
    for failure in failures:
        print("FAIL", failure)
    for side, table in (("reference", reference), ("candidate", candidate)):
        rows = [table[key] for key in names]
        (work / f"table-{side}.json").write_text(json.dumps(rows))

    def check(variant: str) -> tuple[str, list, set, list]:
        traces = {}
        for side, run in (("reference", 1), ("reference", 2), ("candidate", 1)):
            library = ref_library if side == "reference" else cur_library
            folder = work / "runs" / variant
            folder.mkdir(parents=True, exist_ok=True)
            trace = folder / f"{side}-{run}.trace"
            run_decks(trees["candidate"], folder / "deck", variant, library,
                      work / f"table-{side}.json", trace, folder / f"{side}-{run}.log")
            traces[(side, run)] = read_trace(trace)
        found, masked = compare_variant(names, traces[("reference", 1)], traces[("reference", 2)],
                                        traces[("candidate", 1)])
        return variant, found, masked, traces[("candidate", 1)]

    total_masked: dict[tuple, set] = {}
    report_runs = []
    status = 0 if not failures else 1
    with ThreadPoolExecutor(args.workers) as pool:
        for variant, found, masked, runs in pool.map(check, variants):
            points = sum(len(points) for _, points in runs)
            for i in masked:
                total_masked.setdefault(names[i], set()).add(variant)
            report_runs.extend(runs)
            if found or not runs:
                status = 1
                print(f"FAIL {variant}: {len(runs)} invocations, {points} checkpoints")
                for line in found[:10] or ["no invocation traced"]:
                    print("    ", line)
            else:
                print(f"PASS {variant}: {len(runs)} invocations, {points} checkpoints, "
                      f"{len(masked)} masked members")
    if total_masked:
        print("Masked (differ between two reference runs):",
              ", ".join(f"{'.'.join(key)} [{len(v)}]" for key, v in sorted(total_masked.items())))
    if args.report:
        first = lifetimes(names, reference, report_runs)
        args.report.write_text(json.dumps(
            [{"block": b, "member": m, "owner": STATE_OWNERS.get(b, b), "bytes": reference[(b, m)][1],
              "first_set": first.get((b, m), "never")} for b, m in names], indent=1))
    print("PASS state images" if status == 0 else "FAIL state images")
    sys.exit(status)


if __name__ == "__main__":
    main()
