"""SP03 poisoned-storage mode: storage dimensions above the active extents.

The single program will size shared arrays for the largest configuration and
use each default's own extents at run time (SP05/SP06). A loop or read left on
the storage dimension would then reach slots the default never fills. This
mode exposes such sites in a disposable build tree:

1. Each variant's PRGPRM storage sizes are raised to the largest values in the
   union (MAXSP 108, MAXTRE 6000, MAXPLT 500).
2. A generated POISON_INACTIVE routine, one per variant, fills the inactive
   tail of every COMMON array declared with one of those sizes: signalling NaNs
   for reals, -HUGE for integers and ACHAR(127) for characters. Logical arrays
   cannot be poisoned and are listed as such.
3. INITRE calls it right after GRINIT, so each stand starts with poisoned
   inactive slots; a real read of one traps under the build's existing
   -ffpe-trap flags, and an integer or character read changes output.

The tail is filled at run time, not with -finit-* flags, which skip locals of
procedures with ENTRY (bug 63) and crash on vbase/morts.f90 (bug 58). Only
COMMON storage declared in include files is covered: module variables, SAVE
locals and COMMON declared inside a procedure are not. Restarted runs read
their storage from the restart file and are not re-poisoned.

SP05 moved the species loops, checks, restart transfers and DATA statements
to the active count (CFG_MAXSP) and the native count (MAXSP_NATIVE), so real
variants run with MAXSP alone raised (`check_suite.py --poison-storage
MAXSP`); only MAXSP's PRGPRM parameter is rewritten, never MAXSP_NATIVE.
SP06 did the same for tree records and plots (CFG_MAXTRE, CFG_MAXTP1 and
CFG_MAXPLT, defaulting to MAXTRE_NATIVE and MAXPLT_NATIVE), so the default,
all three sizes raised, now runs on real variants too. SP14a supports
explicit NSPSPE and MXFRCDS checks on the padded establishment tables. MAXTP1 follows the
raised MAXTRE; the *_NATIVE parameters are never rewritten.

The single program (SP17) already has the union capacities. Generate only
one POISON_INACTIVE and use the selected default's CFG_* bounds for the
inactive sections at each call.
`check_poison_storage.py` proves the mechanism on a planted fixture.
"""

from __future__ import annotations

from pathlib import Path
import re

from module_inventory import ROOT, build_index, common_blocks, declarations, manifest_views, split_fields, statements
from prepare_builds import source_entries

STORAGE = {"MAXSP": 108, "MAXTRE": 6000, "MAXPLT": 500}
ESTABLISHMENT_STORAGE = {"NSPSPE": 87, "MXFRCDS": 23}
POISONABLE_STORAGE = STORAGE | ESTABLISHMENT_STORAGE
HOOK = re.compile(r"^(\s*)call\s+GRINIT\s*$", re.I | re.M)
INITRE_SOURCES = ("vbase/initre_vbase_mod.f90", "metric/vbase/initre_on_mod.f90", "canada/bc/initre_bc_mod.f90")


def native_values(prgprm: Path) -> dict[str, int]:
    """The default's own sizes, read from its PRGPRM before any rewrite."""
    values = {}
    for _, code in statements(str(prgprm)):
        legacy = re.fullmatch(r"parameter\s*\((.*)\)", code, re.I)
        declaration = re.match(r"^integer\s*,\s*parameter\s*::\s*(.*)", code, re.I)
        bounds = legacy or declaration
        if bounds:
            for item in split_fields(bounds[1]):
                name, _, value = item.partition("=")
                if value.strip().isdigit():
                    values[name.strip().upper()] = int(value)
    # Earlier fixtures only declare the storage parameters. Current builds
    # keep the selected default's active sizes separately.
    return {size: values.get(size + "_NATIVE", values[size])
            for size in POISONABLE_STORAGE if size in values}


def raise_storage(prgprm: Path, storage: dict[str, int]) -> None:
    text = prgprm.read_text(encoding="latin1")
    for name, value in storage.items():
        text, count = re.subn(r"(^\s*parameter\s*\([^!\n)]*\b" + name + r"\s*=\s*)\d+",
                              rf"\g<1>{value}", text, flags=re.I | re.M)
        if count != 1:
            raise ValueError(f"{prgprm}: expected one {name} parameter, found {count}")
    prgprm.write_text(text, encoding="latin1")


def array_shapes(include: Path) -> list[tuple[str, str, list[str]]]:
    """(name, declared type, dimension texts) for every COMMON array in an include."""
    members, declared = [], {}
    dimensions = {}
    for _, code in statements(str(include)):
        declared.update(declarations(code))
        blocks = common_blocks(code)
        for _, names in blocks:
            members.extend(names)
        if blocks:
            fields = re.sub(r"/\s*\w*\s*/", ",", code[6:])
        elif re.match(r"dimension\b", code, re.I):
            fields = code[9:].strip().removeprefix("::")
        else:
            continue
        for field in split_fields(fields):
            if match := re.fullmatch(r"(\w+)\s*\((.*)\)", field):
                dimensions[match[1].upper()] = split_fields(match[2])
    shapes = []
    for name in members:
        declaration = declared.get(name)
        if not declaration:
            continue
        head, body = declaration.split("::", 1) if "::" in declaration else (declaration, declaration)
        item = next((f for f in split_fields(body) if re.match(name + r"\b", f, re.I)), "")
        dims = re.match(name + r"\s*\((.*)\)\s*$", item, re.I)
        attribute = re.search(r"dimension\s*\(([^)]*)\)", head, re.I)
        if dims or attribute:
            shapes.append((name, head.strip().lower(), split_fields((dims or attribute)[1])))
        elif name in dimensions:
            shapes.append((name, head.strip().lower(), dimensions[name]))
    return shapes


def poison_statements(shapes: list[tuple[str, str, list[str]]], native: dict[str, int] | None,
                      storage: dict[str, int]) -> tuple[list[str], list[str]]:
    """Assignments filling each array's inactive tail, and arrays left unpoisoned."""
    lines, skipped = [], []
    for name, kind, dims in shapes:
        positions = [i for i, d in enumerate(dims) if d.replace(" ", "").upper() in
                     set(storage) | {f"1:{s}" for s in storage}]
        if not positions:
            if any(re.search(r"\b(" + "|".join(storage) + r")\b", d, re.I) for d in dims):
                skipped.append(f"{name}({','.join(dims)}): derived storage extent")
            continue
        if kind.startswith("logical"):
            skipped.append(f"{name}: logical")
            continue
        if kind.startswith(("real*8", "double")) or re.match(r"real\s*\(\s*(kind\s*=\s*)?8\s*\)", kind):
            value = "ieee_value(1.0d0, ieee_signaling_nan)"
        elif kind.startswith("real"):
            value = "ieee_value(1.0, ieee_signaling_nan)"
        elif kind.startswith("integer"):
            value = f"-huge({name}(" + ",".join(f"lbound({name},{i + 1})" for i in range(len(dims))) + "))"
        elif kind.startswith("character"):
            value = f"repeat(achar(127), len({name}))"
        else:
            skipped.append(f"{name}: {kind}")
            continue
        for position in positions:
            size = dims[position].replace(" ", "").upper().split(":")[-1]
            if native is not None and native[size] >= storage[size]:
                continue
            section = ",".join(f"NATIVE_{size}+1:{size}" if i == position else ":" for i in range(len(dims)))
            lines.append(f"    {name}({section}) = {value}")
    return lines, skipped


def poison_routine(includes: list[tuple[str, list[str]]], native: dict[str, int] | None,
                   storage: dict[str, int] = STORAGE) -> tuple[str, list[str]]:
    """Fortran for POISON_INACTIVE. Each include gets its own contained routine
    that repeats a real consumer's include order, so names resolve as they do
    in compiled code and no two includes are forced into one scope. With no
    compile-time native sizes, use the selected configuration's bounds. A
    section with an active bound equal to capacity has zero elements."""
    # Share the runtime bounds with each contained routine through its host.
    uses = [f"  use VARCFG_MOD, only: NATIVE_{s} => CFG_{s}" for s in storage] if native is None else []
    parts, calls, skipped = [], [], []
    for number, (path, prefix) in enumerate(includes, 1):
        lines, missed = poison_statements(array_shapes(Path(path)), native, storage)
        skipped.extend(f"{Path(path).name}: {item}" for item in missed)
        if not lines:
            continue
        calls.append(f"  call POISON_{number}")
        bounds = [f"    integer, parameter :: NATIVE_{s} = {native[s]}" for s in storage] if native is not None else []
        parts.append("\n".join([f"  subroutine POISON_{number}",
                                "    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_signaling_nan",
                                "    implicit none",
                                *(f"    include '{name}'" for name in prefix),
                                *bounds,
                                *lines,
                                f"  end subroutine POISON_{number}"]))
    source = "\n".join(["! Generated by tests/parity/poison_storage.py for a disposable build tree.",
                        "subroutine POISON_INACTIVE", *uses, "  implicit none", *calls, "contains", *parts,
                        "end subroutine POISON_INACTIVE", ""])
    return source, skipped


def variant_includes(index: dict, view: dict[str, str], variant: str | None = None) -> list[tuple[str, list[str]]]:
    """Each selected COMMON include, with the include prefix of a selected consumer."""
    result = []
    selected = set(view.values())
    sources = sorted({b["source"] for b in index["common_layouts"] if b["scope"] is None} & selected)
    consumers = [u for u in index["units"]
                 if u["source"] in selected and (variant is None or variant in u["variants"])]
    for source in sources:
        name = Path(source).name.upper()
        for unit in consumers:
            direct = [n.upper() for n in unit["includes"]]
            if name in direct:
                prefix = unit["includes"][:direct.index(name) + 1]
                result.append((source, prefix))
                break
    return result


def write_poison(tree: Path, target: str, source: str) -> None:
    directory = target.removeprefix("FVS") or target
    relative = f"tests/poison/{directory}/poison_inactive.f90"
    path = tree / relative
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(source)
    manifest = tree / "bin" / f"{target}_sourceList.txt"
    manifest.write_text(manifest.read_text().rstrip("\n") + f"\n../{relative}\n")


def hook_initialization(tree: Path) -> None:
    for relative in INITRE_SOURCES:
        path = tree / relative
        text = path.read_text(encoding="latin1")
        text, count = HOOK.subn(r"\g<0>\n\g<1>call POISON_INACTIVE", text)
        if count != 1:
            raise ValueError(f"{relative}: expected one GRINIT call, found {count}")
        path.write_text(text, encoding="latin1")


def apply_combined(tree: Path, storage: dict[str, int]) -> list[str]:
    """Use the single program's capacities and runtime bounds in one build."""
    manifest = ROOT / "bin" / "FVS_sourceList.txt"
    paths = [(manifest.parent / name).resolve().relative_to(ROOT) for name in source_entries(manifest)]
    view = {path.name.upper(): path.as_posix() for path in paths}
    includes = [(str(tree / source), prefix) for source, prefix in variant_includes(build_index(), view)]
    source, skipped = poison_routine(includes, None, storage)
    write_poison(tree, "FVS", source)
    hook_initialization(tree)
    return skipped


def apply(tree: Path, variants: list[str], storage: dict[str, int] = STORAGE) -> dict[str, list[str]]:
    """Poison a candidate snapshot in place; return the unpoisoned arrays per variant."""
    index, views = build_index(), manifest_views()
    report = {}
    for variant in variants:
        view = views[variant]
        prgprm = tree / view["PRGPRM.F90"]
        native = native_values(prgprm)
        includes = [(str(tree / source), prefix) for source, prefix in variant_includes(index, view, variant)]
        source, skipped = poison_routine(includes, native, storage)
        write_poison(tree, f"FVS{variant}", source)
        report[variant] = skipped
    # PRGPRM files and INITRE hooks are shared by name across variants; rewrite once.
    for prgprm in {tree / views[v]["PRGPRM.F90"] for v in variants}:
        raise_storage(prgprm, storage)
    hook_initialization(tree)
    return report
