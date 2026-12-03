"""Check MOD10/MOD11: procedures moved verbatim into modules, callers importing them.

Each MOD10/MOD11 batch moved whole source files into modules. For a legacy file
`dir/name.f90`, module NAME_MOD in `dir/name_mod.f90` now holds its top-level
procedures, ENTRY points and internal procedures, and the legacy file holds one
external wrapper per procedure or ENTRY. Every internal caller imports the names
it uses and has lost its own `external` or type declarations of them.

The check compares every changed Fortran source with the frozen commit
(--frozen, default PRE_MOD10, the commit before MOD10) and accepts only:

* in a module file, the frozen units indented by two columns, with a bare
  `end` completed as `end subroutine NAME` or `end function NAME`;
* in any source, an inserted `use X_MOD, only: ...` line naming migrated
  procedures of X_MOD, and a declaration line that lost only migrated names
  (or disappeared because it named nothing else);
* in a legacy file, wrappers whose names, dummy arguments and dummy
  declarations equal the frozen procedure's and whose only executable
  statement forwards every dummy, in order, to `<NAME>_CHECKED`;
* the reviewed edits listed in REVIEWED (API boundary declarations).

DEFERRED names the callers that keep a legacy external because the checked
interface rejects their call; the inventory test requires that they are the
only callers of a moved name without an import.

So no executable statement, FORMAT, DATA, COMMON or SAVE line can change
unnoticed, whether or not a test deck reaches it.

The changed sources are those of the commit that completed MOD10 and MOD11
(--candidate, default MOD11_DONE). Later work, such as MOD12 + SP10's
dispatchers and imports, is checked against that commit by its own checker
(check_equation_dispatch.py).

Compiler controls then use the .mod files of a built tree: for every migrated
procedure, a call with one argument too many and a call of the right length
whose every argument has the wrong type must be rejected through the module,
while both still compile against the legacy external. --build-tree reuses a
tree built with `make FVSxx.setup`; otherwise the needed variants are built in a
temporary copy of the working tree. --batch limits the check to named batches.
--root reads the changed sources from a directory instead (for example a
worktree of the candidate with a planted change), which is how planted changes
are shown to be reported.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor
import difflib
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from prepare_builds import copy_working_tree, source_entries  # noqa: E402

# Last commit before MOD10; its sources are the oracle for every batch below.
PRE_MOD10 = "d61b24000a043ef98345a4fbe5db7952621e3e06"
# The commit that completed MOD10 and MOD11; its sources are what is checked.
MOD11_DONE = "a30adfc43070934f043e0110d075628b4fdcf1eb"

# Legacy files moved by each batch. Each `dir/name.f90` gained `dir/name_mod.f90`.
BATCHES = {
    "MOD10a": ("base/istlnb.f90", "base/upcase.f90", "base/upkey.f90", "base/unblnk.f90",
               "base/ch2num.f90", "base/lb1mem.f90", "base/fndkey.f90", "base/grdtim.f90",
               "base/myopen.f90", "vbase/revise.f90"),
    "MOD10b": ("base/algslp.f90", "base/pctile.f90", "base/meansd.f90", "base/cmrang.f90",
               "base/covolp.f90", "base/rdpsrt.f90", "base/iapsrt.f90", "base/iqrsrt.f90",
               "base/opsort.f90", "base/opbisr.f90", "base/ch4srt.f90", "base/ch4bsr.f90"),
    "MOD11a": ("base/algexp.f90", "base/algptg.f90", "base/algspp.f90", "base/algkey.f90",
               "base/algcmp.f90", "base/algevl.f90"),
    "MOD11b": ("base/evkey.f90", "base/evmkv.f90", "base/evldx.f90", "base/evage.f90",
               "base/evalnk.f90", "base/evpost.f90", "vbase/evpred.f90", "base/evcomp.f90",
               "base/evif.f90", "base/evusrv.f90", "vbase/evtstv.f90", "base/evmon.f90"),
    "MOD11c": ("base/keydmp.f90", "base/keyrdr.f90", "base/keyopn.f90", "base/intree.f90",
               "base/stats.f90", "vbase/sumhed.f90"),
    "MOD11d": ("dbsqlite/dbsclose.f90", "dbsqlite/dbsopen.f90", "dbsqlite/uuidgen.f90",
               "dbsqlite/dbscase.f90", "dbsqlite/dbsprs.f90", "dbsqlite/dbsprssql.f90",
               "dbsqlite/dbsexecsql.f90", "dbsqlite/dbserror.f90", "dbsqlite/dbsinit.f90",
               "dbsqlite/dbsin.f90", "dbsqlite/dbsevm.f90", "vdbsqlite/dbsreference.f90",
               "dbsqlite/dbsppget.f90", "dbsqlite/dbsppput.f90"),
    "MOD11e": ("dbsqlite/dbsfmburn.f90", "dbsqlite/dbsfmcanpr.f90", "dbsqlite/dbsfmcrpt.f90",
               "dbsqlite/dbsfmdsnag.f90", "dbsqlite/dbsfmdwcov.f90", "dbsqlite/dbsfmdwvol.f90",
               "dbsqlite/dbsfmfuel.f90", "dbsqlite/dbsfmhrpt.f90", "dbsqlite/dbsfmlink.f90",
               "dbsqlite/dbsfmmort.f90", "dbsqlite/dbsfmssnag.f90", "dbsqlite/dbsfuels.f90",
               "vdbsqlite/dbsfmpfc.f90"),
    "MOD11f": ("dbsqlite/dbs_fiavbc_bindtree.f90", "dbsqlite/dbs_fiavbc_atrtls.f90",
               "dbsqlite/dbs_fiavbc_cutlst.f90", "dbsqlite/dbs_fiavbc_trls.f90", "dbsqlite/dbsatrtls.f90",
               "dbsqlite/dbscuts.f90", "dbsqlite/dbstrls.f90", "dbsqlite/dbscalib.f90",
               "dbsqlite/dbsstats.f90", "dbsqlite/dbsstrclass.f90", "dbsqlite/dbscmpu.f90",
               "vdbsqlite/dbscarbbiosumry.f90"),
    "MOD11g": ("dbsqlite/dbsclsum.f90", "dbsqlite/dbsecharv.f90", "dbsqlite/dbsecsum.f90",
               "dbsqlite/dbsmis.f90", "dbsqlite/dbsrd.f90", "dbsqlite/dbssprt.f90", "dbsqlite/dbstally.f90",
               "dbsqlite/dbssiteprep.f90", "dbsqlite/dbsplothab.f90", "dbsqlite/dbsingrow.f90",
               "dbsqlite/dbstreesin.f90"),
}

# Callers left on the legacy external because the checked interface rejects
# their call (FOUND_BUGS.md); each stays deferred until its bug is fixed.
DEFERRED = {
    ("estb/esuckr.f90", "DBSSPRT"): "bug 77: CHARACTER*2 label passed to CSP*3",
    ("strp/esuckr.f90", "DBSSPRT"): "bug 77: CHARACTER*2 label passed to CSP*3",
}

# Edits outside the moved files that are not use/declaration edits, reviewed by
# hand: (path, frozen line, new line); None stands for an inserted or deleted line.
REVIEWED = {
    # MOD09's boundary interfaces are replaced by the modules' own interfaces.
    "base/fvs_api_links_mod.f90": [
        ("  public :: UPCASE, CWCALC, MISPUTZ, SPESRT, RDPSRT, OPADD, OPINCR, DBSCLOSE",
         "  public :: CWCALC, MISPUTZ, SPESRT, OPADD, OPINCR"),
        ("    subroutine UPCASE(C)", None), ("      character(len=1) :: C", None),
        ("    end subroutine UPCASE", None), ("", None),
        ("    subroutine RDPSRT(N,A,INDEX,LSEQ)", None), ("      integer :: N,INDEX(N)", None),
        ("      real    :: A(*)", None), ("      logical :: LSEQ", None),
        ("    end subroutine RDPSRT", None), ("", None),
        ("", None), ("    subroutine DBSCLOSE(LCOUT,LCIN)", None), ("      logical :: LCOUT,LCIN", None),
        ("    end subroutine DBSCLOSE", None),
    ],
    "dbsqlite/dbstables.f90": [("  use FVS_API_LINKS_MOD, only: DBSCLOSE", None)],
    "base/apisubs_mod.f90": [("    use FVS_API_LINKS_MOD, only: UPCASE", None)],
    "base/apisubs.f90": [("  use FVS_API_LINKS_MOD, only: CWCALC, MISPUTZ, SPESRT, RDPSRT",
                          "  use FVS_API_LINKS_MOD, only: CWCALC, MISPUTZ, SPESRT")],
}

UNIT_START = re.compile(
    r"^\s*(?:(?:recursive|pure|elemental|integer|real|logical|complex|double\s+precision|"
    r"character(?:\s*\([^)]*\)|\*\d+)?)\s+)*(subroutine|function)\s+([A-Za-z]\w*)\s*(?:\(([^)]*)\))?", re.I)
END_UNIT = re.compile(r"^\s*end\s*(subroutine|function|program|module|block\s*data)?\s*(\w+)?\s*$", re.I)
NOT_UNIT_END = re.compile(r"^\s*end\s*(do|if|select|where|type|associate|block\b|forall|interface)", re.I)
ENTRY = re.compile(r"^\s*entry\s+([A-Za-z]\w*)\s*(?:\(([^)]*)\))?", re.I)
DECL = re.compile(r"^\s*(integer|real|logical|complex|double\s+precision|character|external)\b", re.I)


def git(*args: str) -> str:
    return subprocess.check_output(["git", "-C", str(ROOT), *args], text=True, encoding="latin1")


def code_part(line: str, quote: str = "") -> tuple[str, str]:
    """The line without its comment, and the quote still open at its end."""
    out, i = [], 0
    while i < len(line):
        ch = line[i]
        if quote:
            out.append(ch)
            if ch == quote:
                if line[i + 1:i + 2] == quote:
                    out.append(ch)
                    i += 2
                    continue
                quote = ""
        elif ch in "'\"":
            quote = ch
            out.append(ch)
        elif ch == "!":
            break
        else:
            out.append(ch)
        i += 1
    return "".join(out), quote


def statements(lines: list[str]):
    """(first line, last line, joined code) for each statement; cpp lines are empty."""
    i = 0
    while i < len(lines):
        if lines[i].lstrip().startswith("#"):
            yield i, i, ""
            i += 1
            continue
        code, quote = code_part(lines[i])
        start, joined = i, code.rstrip()
        while joined.endswith("&"):
            joined = joined[:-1]
            i += 1
            while i < len(lines) and (not lines[i].strip() or lines[i].lstrip().startswith("!")):
                i += 1
            if i >= len(lines):
                break
            nxt, quote = code_part(lines[i], quote)
            nxt = nxt.lstrip()
            joined += (nxt[1:] if nxt.startswith("&") else nxt).rstrip()
        yield start, i, joined.strip()
        i += 1


def units(lines: list[str]) -> list[dict]:
    """Top-level procedures with their dummies, ENTRY points and line span."""
    found, depth, current, interface = [], 0, None, 0
    for first, last, code in statements(lines):
        low = code.lower()
        if not code:
            continue
        if re.match(r"^(abstract\s+)?interface\b", low):
            interface += 1
            continue
        if re.match(r"^end\s*interface\b", low):
            interface -= 1
            continue
        match = UNIT_START.match(code)
        if match and not low.startswith("end"):
            if depth == 0 and not interface:
                current = {"name": match[2].upper(), "kind": match[1].lower(), "start": first,
                           "header_end": last, "args": split_args(match[3]), "entries": [],
                           "contains": None, "header": code}
            depth += 1
            continue
        if re.match(r"^(module|program|block\s*data)\b", low) and not low.startswith("module procedure"):
            depth += 1
            continue
        if low == "contains" and depth == 1 and current:
            current["contains"] = first
            continue
        entry = ENTRY.match(code)
        if entry and depth == 1 and current:
            current["entries"].append({"name": entry[1].upper(), "args": split_args(entry[2])})
            continue
        if END_UNIT.match(code) and not NOT_UNIT_END.match(code):
            depth -= 1
            if depth == 0 and current:
                current["end"] = first
                found.append(current)
                current = None
    return found


def split_args(text: str | None) -> list[str]:
    return [a.strip().upper() for a in (text or "").split(",") if a.strip()]


def split_top(text: str) -> list[str]:
    out, depth, cur, quote = [], 0, [], ""
    for ch in text:
        if quote:
            quote = "" if ch == quote else quote
        elif ch in "'\"":
            quote = ch
        elif ch == "(":
            depth += 1
        elif ch == ")":
            depth -= 1
        elif ch == "," and depth == 0:
            out.append("".join(cur).strip())
            cur = []
            continue
        cur.append(ch)
    if "".join(cur).strip():
        out.append("".join(cur).strip())
    return out


TYPE_DECL = re.compile(
    r"^(integer|real|logical|complex|double\s+precision|character|type\s*\(\s*\w+\s*\))"
    r"(\s*\((?:[^()]|\([^()]*\))*\)|\s*\*\s*\d+)?\s*((?:,\s*[^:]+?)*)?\s*::\s*(.*)$", re.I)


def dummy_types(lines: list[str], unit: dict) -> dict[str, str]:
    """Normalized `type :: name(dims)` of each declared name in a unit's own scope."""
    stop = unit["contains"] if unit["contains"] is not None else unit["end"]
    types, dims = {}, {}
    for _, _, code in statements(lines[unit["header_end"] + 1:stop]):
        if code.lower().startswith("dimension"):
            for ent in split_top(code[9:].lstrip(" :")):
                m = re.match(r"([A-Za-z]\w*)\s*(\(.*\))", ent)
                dims[m[1].upper()] = m[2]
            continue
        if code.lower().startswith("external"):
            for name in (code.split("::", 1)[1] if "::" in code else code[8:]).split(","):
                types.setdefault(name.strip().upper(), "external")
            continue
        m = TYPE_DECL.match(code)
        if not m:
            continue
        attrs = [a.strip().lower() for a in split_top((m[3] or "").lstrip(","))]
        if "parameter" in attrs:
            continue
        # A DIMENSION attribute shapes every entity without its own bounds
        # (econ's `integer,intent(in),dimension(NCYC) :: IY`, SP08).
        shape = next((re.match(r"dimension\s*(\(.*\))", a)[1] for a in attrs if a.startswith("dimension")), None)
        for ent in split_top(m[4]):
            em = re.match(r"([A-Za-z]\w*)\s*(\((?:[^()]|\([^()]*\))*\))?", ent)
            types[em[1].upper()] = (m[1] + (m[2] or "")).lower().replace(" ", "")
            if em[2] or shape:
                dims[em[1].upper()] = em[2] or shape
    return {name: t + (dims.get(name, "") or "").replace(" ", "").upper() for name, t in types.items()}


def migrated(batches: list[str]) -> dict[str, dict]:
    """Module name -> legacy path and public names, from the frozen legacy files."""
    result = {}
    for batch in batches:
        for path in BATCHES[batch]:
            frozen = git("show", f"{ARGS.frozen}:{path}").splitlines()
            names = []
            for unit in units(frozen):
                names += [unit["name"]] + [e["name"] for e in unit["entries"]]
            result[Path(path).stem.upper() + "_MOD"] = {"legacy": path, "names": names, "batch": batch,
                                                        "module_file": path[:-4] + "_mod.f90"}
    return result


def strip_names(line: str, names: set[str]) -> str:
    code, _ = code_part(line)
    for name in names:
        code = re.sub(r",\s*\b" + name + r"\b(?=\s*(,|$))", "", code, flags=re.I)
        code = re.sub(r"(::\s*|^\s*external\s+)" + name + r"\b\s*,\s*", r"\1", code, flags=re.I)
    return code.rstrip()


def only_names(line: str, names: set[str]) -> bool:
    """A declaration naming nothing but migrated procedures."""
    code, _ = code_part(line)
    if not DECL.match(code) or "(" in code.split("::")[-1]:
        return False
    body = code.split("::", 1)[1] if "::" in code else re.sub(r"^\s*external\s+", "", code, flags=re.I)
    return bool(body.strip()) and all(n.strip().upper() in names for n in body.split(","))


def candidate(path: str) -> list[str]:
    """A changed source as the candidate commit (or the --root directory) has it."""
    if ARGS.root is not None:
        return (ARGS.root / path).read_text(encoding="latin1").splitlines()
    return git("show", f"{ARGS.candidate}:{path}").splitlines()


def check_edits(path: str, old: list[str], new: list[str], modules: dict[str, dict],
                ends: set[tuple[str, str]] = frozenset()) -> list[str]:
    """Differences other than imports, removed declarations and completed ENDs."""
    names = {n for info in modules.values() for n in info["names"]}
    reviewed = list(REVIEWED.get(path, []))
    problems = []
    matcher = difflib.SequenceMatcher(None, old, new, autojunk=False)
    for op, i1, i2, j1, j2 in matcher.get_opcodes():
        if op == "equal":
            continue
        olds, news = old[i1:i2], new[j1:j2]
        rest_new = []
        for line in news:
            m = re.match(r"^\s*use (\w+), only: ([\w, ]+)$", line)
            if m and m[1].upper() in modules and \
                    set(n.strip().upper() for n in m[2].split(",")) <= set(modules[m[1].upper()]["names"]):
                continue
            rest_new.append(line)
        rest_old = []
        for line in olds:
            if only_names(line, names):
                continue
            if (line, None) in reviewed:
                reviewed.remove((line, None))
                continue
            rest_old.append(line)
        for k, line in enumerate(rest_old):
            if k >= len(rest_new):
                problems.append(f"{path}: removed {line.strip()!r}")
                continue
            other = rest_new[k]
            if (line, other) in reviewed:
                reviewed.remove((line, other))
                continue
            if DECL.match(line) and strip_names(line, names) == code_part(other)[0].rstrip() \
                    and strip_names(other, names) == code_part(other)[0].rstrip():
                continue
            if (line.strip().lower(), other.strip().lower()) in ends:
                continue
            problems.append(f"{path}: {line.strip()!r} became {other.strip()!r}")
        for line in rest_new[len(rest_old):]:
            if (None, line) in reviewed:
                reviewed.remove((None, line))
                continue
            problems.append(f"{path}: added {line.strip()!r}")
    return problems


def check_module_file(info: dict, modules: dict[str, dict]) -> list[str]:
    """The module holds the frozen units, indented, under the expected header."""
    path, legacy = info["module_file"], info["legacy"]
    module = Path(legacy).stem.upper() + "_MOD"
    text = candidate(path)
    frozen = git("show", f"{ARGS.frozen}:{legacy}").splitlines()
    first = units(frozen)[0]["start"]
    try:
        start = text.index(f"module {module}")
        body_start = text.index("contains", start) + 2
        end = text.index(f"end module {module}")
    except ValueError:
        return [f"{path}: missing module {module} structure"]
    header = text[start:body_start]
    public = " ".join(line for line in header if line.strip().startswith("public ::"))
    public = {n.strip().upper() for n in public.replace("public ::", ",").split(",") if n.strip()}
    problems = []
    if header[:3] != [f"module {module}", "  implicit none", "  private"] or public != set(info["names"]):
        problems.append(f"{path}: header is not implicit none/private with public {sorted(info['names'])}")
    body = text[body_start:end]
    while body and not body[-1].strip():
        body.pop()
    dedented = []
    for line in body:
        if line.strip() and not line.startswith("#"):
            if not line.startswith("  "):
                problems.append(f"{path}: unindented line {line!r}")
            line = line[2:]
        dedented.append(line)
    original = frozen[first:]
    while original and not original[-1].strip():
        original.pop()
    ends = set()
    for unit in units(frozen):
        if END_UNIT.match(frozen[unit["end"]]) and not END_UNIT.match(frozen[unit["end"]])[1]:
            ends.add((frozen[unit["end"]].strip().lower(), f"end {unit['kind']} {unit['name']}".lower()))
    return problems + check_edits(path, original, dedented, modules, ends)


def check_wrappers(info: dict) -> list[str]:
    """One forwarding wrapper per frozen procedure and ENTRY, same contract."""
    legacy = info["legacy"]
    module = Path(legacy).stem.upper() + "_MOD"
    frozen = git("show", f"{ARGS.frozen}:{legacy}").splitlines()
    new = candidate(legacy)
    expected = {}
    for unit in units(frozen):
        types = dummy_types(frozen, unit)
        expected[unit["name"]] = (unit["kind"], unit["args"], types)
        for entry in unit["entries"]:
            expected[entry["name"]] = ("subroutine", entry["args"], types)
    problems, seen = [], set()
    for unit in units(new):
        name = unit["name"]
        seen.add(name)
        if name not in expected:
            problems.append(f"{legacy}: unexpected wrapper {name}")
            continue
        kind, args, types = expected[name]
        if unit["kind"] != kind or unit["args"] != args:
            problems.append(f"{legacy}: {name} is {unit['kind']}({','.join(unit['args'])}), "
                            f"was {kind}({','.join(args)})")
        mine = dummy_types(new, unit)
        for arg in args + ([name] if kind == "function" else []):
            if mine.get(arg) != types.get(arg):
                problems.append(f"{legacy}: {name} declares {arg} as {mine.get(arg)}, was {types.get(arg)}")
        body = [code for _, _, code in statements(new[unit["header_end"] + 1:unit["end"]]) if code]
        call = f"call {name}_CHECKED" + (f"({','.join(args)})" if args else "")
        if kind == "function":
            call = f"{name} = {name}_CHECKED({','.join(args)})"
        executable = [c for c in body if not (c.lower().startswith(("use ", "implicit none", "include",
                                                                     "parameter"))
                                               or TYPE_DECL.match(c) or c.lower().startswith("external"))]
        if body[0] != f"use {module}, only: {name}_CHECKED => {name}" or executable != [call, "return"]:
            problems.append(f"{legacy}: {name} does not only forward to {name}_CHECKED")
    problems += [f"{legacy}: no wrapper for {name}" for name in sorted(set(expected) - seen)]
    return problems


def interface_args(info: dict) -> dict[str, tuple[str, list[str], dict[str, str]]]:
    frozen = git("show", f"{ARGS.frozen}:{info['legacy']}").splitlines()
    result = {}
    for unit in units(frozen):
        types = dummy_types(frozen, unit)
        result[unit["name"]] = (unit["kind"], unit["args"], types)
        for entry in unit["entries"]:
            result[entry["name"]] = ("subroutine", entry["args"], types)
    return result


def wrong_literal(declared: str | None) -> str:
    """A literal whose type or rank differs from the dummy's."""
    if declared is None or declared.startswith("logical"):
        return "1"
    if "(" in declared.split(")")[-1] or declared.count("(") > (1 if declared.startswith(("character(", "real(", "integer(")) else 0):
        return "1"   # array dummy: a scalar has the wrong rank
    return ".true."


def compile_ok(directory: Path, source: str, include: Path) -> tuple[bool, str]:
    directory.mkdir(parents=True, exist_ok=True)
    (directory / "probe.f90").write_text(source)
    run = subprocess.run(["gfortran", "-c", "-cpp", "-fsyntax-only", f"-I{include}", "probe.f90"],
                         cwd=directory, capture_output=True, text=True)
    return run.returncode == 0, run.stderr


def controls(modules: dict[str, dict], tree: Path, work: Path) -> list[str]:
    views = {}
    for manifest in sorted((tree / "bin").glob("FVS??_sourceList.txt")):
        views[manifest.name[3:5]] = source_entries(manifest)
    jobs = []
    for module, info in sorted(modules.items()):
        selecting = [v for v, files in views.items() if f"../{info['module_file']}" in files]
        variant = "ie" if "ie" in selecting else selecting[0]
        include = tree / "bin" / f"FVS{variant}_buildDir"
        for name, (kind, args, types) in interface_args(info).items():
            extra = ",".join(["1"] * (len(args) + 1))
            wrong = ",".join(wrong_literal(types.get(a)) for a in args)
            for label, actual in (("one argument too many", extra), ("wrong argument types", wrong)):
                if label == "wrong argument types" and not args:
                    continue
                result = "integer :: R\n" if kind == "function" else ""
                stmt = f"R = {name}({actual})" if kind == "function" else f"call {name}({actual})"
                checked = f"program P\n  use {module}, only: {name}\n  implicit none\n  {result}  {stmt}\nend program P\n"
                legacy = (f"program P\n  implicit none\n  {result}  "
                          + (f"integer, external :: {name}\n" if kind == "function" else f"external :: {name}\n")
                          + f"  {stmt}\nend program P\n")
                jobs.append((module, name, label, checked, legacy, include))

    def run(job):
        module, name, label, checked, legacy, include = job
        base = work / f"{name}-{label.replace(' ', '_')}"
        ok, message = compile_ok(base / "checked", checked, include)
        accepted, error = compile_ok(base / "legacy", legacy, include)
        expected = ("More actual than formal arguments" if label == "one argument too many"
                    else ("Type mismatch in argument", "Rank mismatch in argument"))
        if ok:
            return f"{module}: {name} with {label} was accepted through the module"
        if "Fatal Error" in message or not any(e in message for e in (
                (expected,) if isinstance(expected, str) else expected)):
            return f"{module}: {name} with {label} failed for another reason: {message.strip()[:300]}"
        if not accepted:
            return f"{module}: {name} with {label} was rejected as a legacy external: {error.strip()[:200]}"
        return None

    with ThreadPoolExecutor(max_workers=8) as pool:
        results = list(pool.map(run, jobs))
    print(f"compiler controls: {len(jobs)} probes, {sum(r is None for r in results)} as expected")
    return [r for r in results if r]


def build(tree: Path, variants: list[str]) -> None:
    for variant in variants:
        run = subprocess.run(["make", f"FVS{variant}.setup", "-j8"], cwd=tree / "bin",
                             capture_output=True, text=True)
        if run.returncode:
            raise SystemExit(f"build of FVS{variant} failed:\n{run.stdout[-2000:]}{run.stderr[-2000:]}")


def main() -> int:
    global ARGS
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--frozen", default=PRE_MOD10, help="Commit before the moves (default PRE_MOD10)")
    parser.add_argument("--batch", nargs="+", choices=sorted(BATCHES), default=sorted(BATCHES))
    parser.add_argument("--build-tree", type=Path, help="Tree already built with make FVSxx.setup")
    parser.add_argument("--static-only", action="store_true", help="Skip the compiler controls")
    parser.add_argument("--candidate", default=MOD11_DONE,
                        help="Commit whose sources are checked (default MOD11_DONE)")
    parser.add_argument("--root", type=Path, default=None,
                        help="Read the working tree's changed sources from this copy")
    ARGS = parser.parse_args()

    # Every batch's modules are known when any batch is checked: a later batch's
    # callers may import an earlier batch's modules and vice versa.
    every = migrated(sorted(BATCHES))
    selected = {m: i for m, i in every.items() if i["batch"] in ARGS.batch}
    problems = []
    moved_paths = {i["legacy"] for i in every.values()} | {i["module_file"] for i in every.values()}
    for info in selected.values():
        problems += check_module_file(info, every)
        problems += check_wrappers(info)
    changed = [line.split("\t") for line in
               git("diff", "--name-status", ARGS.frozen, ARGS.candidate, "--", "*.f90").splitlines()]
    others = 0
    for status, path, *_ in changed:
        if path in moved_paths or path.startswith("tests/"):
            continue
        if status != "M":
            problems.append(f"{path}: {status} is not a moved file")
            continue
        others += 1
        old = git("show", f"{ARGS.frozen}:{path}").splitlines()
        new = candidate(path)
        problems += check_edits(path, old, new, every)
    for path, left in REVIEWED.items():
        old = git("show", f"{ARGS.frozen}:{path}").splitlines()
        new = candidate(path)
        missing = [pair for pair in left if (pair[0] is not None and pair[0] not in old)
                   or (pair[1] is not None and pair[1] not in new)]
        problems += [f"{path}: reviewed edit {pair} not present" for pair in missing]
    print(f"moves: {len(selected)} modules; {others} other changed sources hold only imports, "
          f"removed declarations and reviewed edits")

    if not ARGS.static_only:
        with tempfile.TemporaryDirectory(prefix="mfvs-moves-") as scratch:
            work = Path(scratch)
            tree = ARGS.build_tree
            if tree is None:
                tree = work / "tree"
                copy_working_tree(ROOT, tree)
                copy_working_tree(ROOT / "volume/NVEL", tree / "volume/NVEL")
                views = {m.name[3:5]: source_entries(m) for m in (tree / "bin").glob("FVS??_sourceList.txt")}
                needed = set()
                for info in selected.values():
                    selecting = [v for v, f in views.items() if f"../{info['module_file']}" in f]
                    needed.add("ie" if "ie" in selecting else selecting[0])
                build(tree, sorted(needed))
            problems += controls(selected, tree.resolve(), work / "probes")
    for problem in problems:
        print("FAIL " + problem)
    print("PASS" if not problems else f"FAIL {len(problems)} problems")
    return 1 if problems else 0


ARGS = None

if __name__ == "__main__":
    sys.exit(main())
