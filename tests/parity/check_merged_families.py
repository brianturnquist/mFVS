"""Check merged variant families against the implementations they replaced.

MRG02 onwards (MODERNIZATION_PLAN.md, MRG01 "Bit-identity checks"). Each
family module begins with an upstream provenance header that lists its
tables, the upstream file each came from and the variants each serves. The
original of a table is <directory of that upstream file>/<family>_<table>_mod.f90
at the family's pre-merge revision, read from git. The checks are:

1. Transcription. Each table holds the original's values, in order, with the
   same literal text (blanks outside character literals ignored) and the
   same type. The variants of each table are the variants that bound or
   called that original at the pre-merge revision and that bind or call
   the family now.
2. Conversion. A probe compiled from the original declarations and DATA
   compares the bits of every table element, including values the routine
   never returns (ECOCLS's SCIEN column).
3. Folding. The family routine's executable statements equal the original's
   after the documented table mapping, so no literal of the logic became a
   table reference.
4. Direct. One program holds the originals and the family module. For each
   variant it calls both from the same state and compares every result,
   argument and touched state element bit for bit. It runs at the build's
   -O2 -ffp-contract=off, at -O0 with bounds checking, and with gcov, which
   must show every executable line of the family module run.

Program-level parity (all 24 defaults) is check_suite.py's. Nothing is
written to the checkout; the probes are built in a temporary directory.
"""

from __future__ import annotations

import argparse
from pathlib import Path
import re
import subprocess
import sys
import tempfile

from module_inventory import ROOT, split_fields, statements
from variant_similarity import normalize

sys.dont_write_bytecode = True
# Family -> (module source, pre-merge revision).
FAMILIES = {
    "ECOCLS": ("vbase/ecocls_family_mod.f90", "6f96cfb4db7cd34abfcbb980a25a2d0fe53c2db2"),
    "CUBRDS": ("vbase/cubrds_family_mod.f90", "6f96cfb4db7cd34abfcbb980a25a2d0fe53c2db2"),
}
CUBRDS_ARRAYS = ["CFVEQS", "CFVEQL", "ICTRAN", "CTRAN", "BFVEQS", "BFVEQL", "IBTRAN", "BTRAN"]
FLAGS = {
    "O2": ["-O2", "-ffp-contract=off", "-ffpe-trap=invalid,zero,underflow,overflow,denormal"],
    "O0": ["-O0", "-fcheck=bounds", "-ffpe-trap=invalid,zero,underflow,overflow,denormal"],
    "gcov": ["-O0", "--coverage"],
}


def git_show(revision: str, path: str) -> str:
    return subprocess.check_output(["git", "-C", str(ROOT), "show", f"{revision}:{path}"], text=True)


def squeeze(text: str) -> str:
    """Remove blanks outside character literals."""
    return "".join(part if part[:1] in "'\"" else re.sub(r"\s+", "", part)
                   for part in re.split(r"('(?:[^']|'')*'|\"(?:[^\"]|\"\")*\")", text))


def provenance(family: str, source: str) -> list[tuple[str, str, list[str]]]:
    """(table, original path, variants) from the module's provenance header."""
    rows = []
    for line in (ROOT / source).read_text().splitlines():
        if line.startswith("module "):
            break
        if match := re.match(rf"!\s+{family}_(?:\*_)?(\w\w)\s+(\S+)\s+([A-Z, ]+)$", line):
            table, upstream, served = match[1], match[2], match[3].split(", ")
            original = f"{Path(upstream).parent.as_posix()}/{family.lower()}_{table.lower()}_mod.f90"
            rows.append((table, original, served))
    if not rows:
        raise SystemExit(f"{source}: no provenance header")
    return rows


def file_statements(directory: Path, name: str, text: str) -> list[str]:
    path = directory / name
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text)
    return [code for _, code in statements(str(path))]


def default_rows(text: str, directory: Path, name: str) -> dict[str, dict[str, str]]:
    """Variant -> SP15 table row, from one revision of variant_defaults_mod.f90."""
    rows, code = {}, ""
    for statement in file_statements(directory, name, text):
        if match := re.fullmatch(r"case \('([A-Z]{2})'\)", statement):
            code = match[1]
        if match := re.fullmatch(r"DEFAULT = VARIANT_DEFAULT\((.*)\)", statement):
            rows[code] = {k.strip(): v.strip() for k, _, v in (f.partition("=") for f in split_fields(match[1]))}
    return rows


def initializer_calls(revision: str | None, family: str) -> dict[str, str]:
    """Variant -> the <family>_* routine its BLKINIT calls, at a revision or in the tree."""
    listing = (subprocess.check_output(["git", "-C", str(ROOT), "ls-tree", "-r", "--name-only", revision],
                                       text=True).split() if revision else
               [p.relative_to(ROOT).as_posix() for p in ROOT.rglob("blkdat_*.f90")])
    calls = {}
    for path in listing:
        if not re.search(r"(^|/)blkdat_\w\w\.f90$", path) or "/FVS_buildDir/" in path:
            continue
        text = git_show(revision, path) if revision else (ROOT / path).read_text()
        variant = re.search(r"subroutine BLKINIT_(\w\w)\b", text)
        found = re.findall(rf"^\s*call ({family}_\w+)\s*$", text, re.M)
        if variant and found:
            assert len(found) == 1, path
            calls[variant[1]] = found[0]
    return calls


def check_callers(family: str, tables, revision: str, work: Path) -> list[str]:
    """The variants of each table are the original's callers before and the family's now."""
    errors = []
    served = {v: t for t, _, variants in tables for v in variants}
    if family == "ECOCLS":
        before = default_rows(git_show(revision, "base/variant_defaults_mod.f90"), work, "old_defaults.f90")
        after = default_rows((ROOT / "base/variant_defaults_mod.f90").read_text(), work, "new_defaults.f90")
        old = {v: row["ECOCLS"] for v, row in before.items() if "ECOCLS" in row}
        new = {v: row["ECOCLS"] for v, row in after.items() if "ECOCLS" in row}
    else:
        old, new = initializer_calls(revision, family), initializer_calls(None, family)
    if old != {v: f"{family}_{t}" for v, t in served.items()}:
        errors.append(f"{family}: header variants differ from the pre-merge callers {old}")
    if new != {v: f"{family}_FAMILY" for v in served}:
        errors.append(f"{family}: current callers {new} differ from the header variants")
    return errors


def ecocls_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "ecocls_family_mod.f90", (ROOT / FAMILIES["ECOCLS"][0]).read_text())
    declared = {}
    for statement in module:
        if match := re.fullmatch(r"type\(ECOCLS_ROW\), parameter :: ECOCLS_(\w\w)\((\d+)\) = \[(.*)\]", statement):
            rows = [split_fields(re.fullmatch(r"ECOCLS_ROW\((.*)\)", item)[1]) for item in split_fields(match[3])]
            declared[match[1]] = (int(match[2]), [[squeeze(v) for v in row] for row in rows])
    lookup = module[module.index("subroutine ECOCLS_LOOKUP(TABLE)"):module.index("end subroutine ECOCLS_LOOKUP")]
    start = next(i for i, s in enumerate(lookup) if s.startswith("if (INDEX"))
    merged = [normalize(re.sub(r"TABLE\((\w+)\)%(\w+)", r"\2(\1)", s)) for s in lookup[start:]]
    dispatch = re.findall(r"case \(([^)]*)\)\s+call ECOCLS_LOOKUP\(ECOCLS_(\w\w)\)",
                          "\n".join(module))
    if sorted((t, sorted(v.strip("'") for v in c.split(","))) for c, t in dispatch) != \
            sorted((t, sorted(variants)) for t, _, variants in tables):
        errors.append("ECOCLS: the select case does not match the provenance header")
    for table, original, _ in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        rows = []
        for statement in source:
            if match := re.fullmatch(r"data \(PA\(I\),SCIEN\(I\),SDIMX\(I\),SPC\(I\),SITE\(I\),NUMBR\(I\),"
                                     r"IFLAG\(I\),\s*FVSSEQ\(I\),I = (\d+),(\d+)\) /(.*)/", statement):
                values = [squeeze(v) for v in split_fields(match[3])]
                first, last = int(match[1]), int(match[2])
                if first != len(rows) + 1 or len(values) != 8 * (last - first + 1):
                    errors.append(f"ECOCLS_{table}: unexpected DATA layout at row {first}")
                rows.extend(values[i:i + 8] for i in range(0, len(values), 8))
            elif statement.lower().startswith("data"):
                errors.append(f"ECOCLS_{table}: unrecognized DATA statement")
        nentry = int(next(re.search(r"NENTRY = (\d+)", s)[1] for s in source if "NENTRY = " in s))
        size, values = declared.get(table, (None, None))
        if not (len(rows) == nentry == size and values == rows):
            errors.append(f"ECOCLS_{table}: table differs from the original DATA (check 1)")
        body = source[next(i for i, s in enumerate(source) if s.startswith("if (INDEX")):
                      source.index(f"end subroutine ECOCLS_{table}")]
        if [normalize(s) for s in body] != merged:
            errors.append(f"ECOCLS_{table}: lookup statements differ from the original (check 3)")
    return errors


def cubrds_original(statements_: list[str], table: str) -> tuple[str, dict[str, tuple[str, list[str]]]]:
    """(native extent, array -> (type, values in column order)) from one CUBRDS_XX."""
    extent = next(re.search(r"MAXSP_TABLE => (MAXSP_\w\w)", s)[1] for s in statements_ if "MAXSP_TABLE =>" in s)
    arrays, columns = {}, {}
    body = statements_[statements_.index(f"subroutine CUBRDS_{table}"):
                       statements_.index(f"end subroutine CUBRDS_{table}")]
    for statement in body:
        match = re.fullmatch(r"(\w+)\((.*?)\) = (.*)", statement)
        if not match or match[1] not in CUBRDS_ARRAYS:
            continue
        name, section, value = match[1], match[2], match[3]
        column = section.split(",")[-1]
        expected = columns.get(name, "1")
        assert column.split(":")[0] == expected and section.split(",")[0] in (column, ":", "1:7"), \
            (table, name, section)
        columns[name] = "" if column.endswith("MAXSP_TABLE") else str(int(column.split(":")[1]) + 1)
        if m := re.fullmatch(r"reshape\(\[(real|integer) ::(.*)\], shape\((\w+)\((.*)\)\)\)", value):
            assert (m[3], m[4]) == (name, section)
            kind, items = m[1], m[2]
        elif m := re.fullmatch(r"\[(real|integer) ::(.*)\]", value):
            kind, items = m[1], m[2]
        else:
            kind, items = "scalar", value
        values = [squeeze(v) for v in split_fields(items)]
        previous = arrays.get(name, (kind, []))
        assert previous[0] == kind, (table, name)
        arrays[name] = (kind, previous[1] + values)
    assert list(arrays) == CUBRDS_ARRAYS and all(c == "" for c in columns.values()), (table, columns)
    executable = [s for s in body[1:] if not re.match(r"(use|implicit|include)\b", s)]
    assert all(re.fullmatch(r"(\w+)\((.*?)\) = .*", s)[1] in CUBRDS_ARRAYS for s in executable), table
    return extent, arrays


def cubrds_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "cubrds_family_mod.f90", (ROOT / FAMILIES["CUBRDS"][0]).read_text())
    declared = {}
    for statement in module:
        if match := re.fullmatch(r"(real|integer), parameter :: CUBRDS_(\w+)_(\w\w)\((.*?)\) = (.*)", statement):
            kind, name, table, shape, value = match.groups()
            if m := re.fullmatch(r"reshape\(\[(real|integer) ::(.*)\], \[(.*)\]\)", value):
                parsed = (m[1], [squeeze(v) for v in split_fields(m[2])], squeeze(m[3]))
            elif m := re.fullmatch(r"\[(real|integer) ::(.*)\]", value):
                parsed = (m[1], [squeeze(v) for v in split_fields(m[2])], None)
            else:
                parsed = ("scalar", [squeeze(value)], None)
            declared[(table, name)] = (kind, squeeze(shape), parsed)
    calls = re.findall(r"case \(([^)]*)\)\s+call COPY_TABLES\(([^)]*)\)", "\n".join(module))
    mapping = sorted((sorted(v.strip("'") for v in c.split(",")), [squeeze(a) for a in split_fields(args)])
                     for c, args in calls)
    expected = sorted((sorted(variants), [f"CUBRDS_{n}_{t}" for n in CUBRDS_ARRAYS]) for t, _, variants in tables)
    if mapping != expected:
        errors.append("CUBRDS: the select case does not match the provenance header")
    copy = module[module.index("subroutine COPY_TABLES(CFS,CFL,ICT,CT,BFS,BFL,IBT,BT)"):
                  module.index("end subroutine COPY_TABLES")]
    targets = [re.match(r"(\w+)\(", s)[1] for s in copy if re.match(r"\w+\(.*\) = \w+$", s)]
    # The only literal is the lower bound 1 of each section, as in the
    # originals' (:,1:MAXSP_TABLE).
    if targets != CUBRDS_ARRAYS or any("#" in normalize(s.replace("(:,1:N)", "(:,N)").replace("(1:N)", "(N)"))
                                       for s in copy):
        errors.append("CUBRDS: COPY_TABLES is not the eight literal-free assignments in order (check 3)")
    for table, original, _ in tables:
        extent, arrays = cubrds_original(file_statements(work, f"old/{original}", git_show(revision, original)),
                                         table)
        for name in CUBRDS_ARRAYS:
            kind, values = arrays[name]
            two = name in ("CFVEQS", "CFVEQL", "BFVEQS", "BFVEQL")
            want_kind = "integer" if name in ("ICTRAN", "IBTRAN") else "real"
            got = declared.get((table, name))
            shape = f"7,{extent}" if two else extent
            ok = got is not None and got[0] == want_kind and got[1] == shape
            if ok and kind == "scalar":
                ok = got[2] == ("scalar", values, None)
            elif ok:
                ok = got[2] == (kind, values, f"7,{extent}" if two else None) and kind == want_kind
            if not ok:
                errors.append(f"CUBRDS_{table}: {name} differs from the original (check 1)")
    return errors


FIXTURES = """\
module VARCFG_MOD
  ! Fixture: the probe sets the selected variant directly.
  implicit none
  character(len=2) :: CFG_VARIANTCD = '  '
end module VARCFG_MOD

module DISPATCH_MOD
  ! Fixture: count unbound calls instead of stopping the probe.
  implicit none
  integer :: UNBOUND_CALLS = 0
contains
  subroutine DISPATCH_UNBOUND(NAME)
    character(len=*) :: NAME
    UNBOUND_CALLS = UNBOUND_CALLS + 1
  end subroutine DISPATCH_UNBOUND
end module DISPATCH_MOD
"""


def ecocls_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    """Original modules, DATA-only probes and the driver for ECOCLS."""
    sources, subs, body = [], [], []
    codes = {}
    for table, original, _ in tables:
        text = git_show(revision, original)
        sources.append(text)
        lines = text.splitlines()
        header = next(i for i, l in enumerate(lines) if l.strip().startswith(f"subroutine ECOCLS_{table}("))
        start = next(i for i in range(header, len(lines)) if lines[i].strip() == "implicit none")
        stop = next(i for i, l in enumerate(lines) if "!  IF INDEX IS POSITIVE" in l)
        subs.append("\n".join([
            f"subroutine ORIGINAL_ROWS_{table}(N_O,PA_O,SCIEN_O,SDIMX_O,SPC_O,SITE_O,NUMBR_O,IFLAG_O,FVSSEQ_O)",
            "  integer, intent(out) :: N_O",
            "  character(len=*), intent(out) :: PA_O(:),SCIEN_O(:),SPC_O(:)",
            "  real, intent(out) :: SDIMX_O(:),SITE_O(:)",
            "  integer, intent(out) :: NUMBR_O(:),IFLAG_O(:),FVSSEQ_O(:)",
            *lines[start + 1:stop],
            "  N_O = NENTRY",
            "  PA_O(1:NENTRY) = PA; SCIEN_O(1:NENTRY) = SCIEN; SDIMX_O(1:NENTRY) = SDIMX",
            "  SPC_O(1:NENTRY) = SPC; SITE_O(1:NENTRY) = SITE; NUMBR_O(1:NENTRY) = NUMBR",
            "  IFLAG_O(1:NENTRY) = IFLAG; FVSSEQ_O(1:NENTRY) = FVSSEQ",
            f"end subroutine ORIGINAL_ROWS_{table}", ""]))
        found = re.findall(r"&ECOCLS_ROW\('([^']*)'", (ROOT / FAMILIES["ECOCLS"][0]).read_text().split(
            f"ECOCLS_{table}(")[1].split(")]")[0])
        codes[table] = list(dict.fromkeys(found))
    others = [codes[t][0] for t in codes]
    for table, original, variants in tables:
        trial = codes[table] + [c for c in others if c not in codes[table]] + \
            ["        ", "ZZZZZZZZ", codes[table][0].lower()]
        listing = ", ".join(f"'{c:8}'" for c in trial)
        body.append(f"  call ORIGINAL_ROWS_{table}(N, PA, SCIEN, SDIMX, SPC, SITE, NUMBR, IFLAG, FVSSEQ)")
        body.append(f"  call ROWS(ECOCLS_{table}, '{table}')")
        for variant in variants:
            body.append(f"  call LOOKUPS(ECOCLS_{table}_OLD, '{variant}', [character(len=8) :: {listing}], "
                        f"size(ECOCLS_{table}))")
    uses = "\n".join(f"  use ECOCLS_{t}_MOD, only: ECOCLS_{t}_OLD => ECOCLS_{t}" for t, _, _ in tables)
    driver = f"""\
module ORIGINAL_ROWS_MOD
  ! The original declarations and DATA of each ECOCLS_XX, returned as arrays.
  implicit none
contains
{''.join(subs)}
end module ORIGINAL_ROWS_MOD

program CHECK_ECOCLS
  use ORIGINAL_ROWS_MOD
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use ECOCLS_FAMILY_MOD
{uses}
  implicit none
  integer :: COMPARED = 0, FAILED = 0, ROWS_CHECKED = 0
  character(len=4) :: ASPEC0
  real :: R0, S0
  integer :: F0, N0, I0, Q0
  integer, parameter :: MAXROWS = 1000
  character(len=8) :: PA(MAXROWS)
  character(len=6) :: SCIEN(MAXROWS)
  character(len=4) :: SPC(MAXROWS)
  real :: SDIMX(MAXROWS), SITE(MAXROWS)
  integer :: NUMBR(MAXROWS), IFLAG(MAXROWS), FVSSEQ(MAXROWS), N

{chr(10).join(body)}
  ! Variants without an ECOCLS table reach DISPATCH_UNBOUND and change nothing.
  call RESET(ASPEC0, R0, S0, F0, N0, I0, Q0)
  CFG_VARIANTCD = 'BC'
  call ECOCLS_FAMILY('CDC411  ', ASPEC0, R0, S0, F0, N0, I0, Q0)
  if (UNBOUND_CALLS /= 1 .or. ASPEC0 /= '@@@@' .or. I0 /= 0) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', 'ECOCLS rows ', ROWS_CHECKED, ' calls ', COMPARED, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RESET(ASPEC, RSDI, RSI, ISFLAG, NUM, INDEX, ISEQ)
    character(len=4) :: ASPEC
    real :: RSDI, RSI
    integer :: ISFLAG, NUM, INDEX, ISEQ
    ASPEC = '@@@@'; RSDI = -777.25; RSI = -555.5; ISFLAG = -7; NUM = -8; INDEX = 0; ISEQ = -9
  end subroutine RESET

  subroutine ROWS(TABLE, NAME)
    ! Compare a table with the original rows the caller just read.
    type(ECOCLS_ROW), intent(in) :: TABLE(:)
    character(len=*) :: NAME
    integer :: K
    if (N /= size(TABLE)) then
      print *, 'ECOCLS_', NAME, ': table length differs'
      FAILED = FAILED + 1
      return
    end if
    do K = 1, N
      ROWS_CHECKED = ROWS_CHECKED + 1
      if (TABLE(K)%PA /= PA(K) .or. TABLE(K)%SCIEN /= SCIEN(K) .or. TABLE(K)%SPC /= SPC(K) .or. &
          transfer(TABLE(K)%SDIMX, 0) /= transfer(SDIMX(K), 0) .or. &
          transfer(TABLE(K)%SITE, 0) /= transfer(SITE(K), 0) .or. TABLE(K)%NUMBR /= NUMBR(K) .or. &
          TABLE(K)%IFLAG /= IFLAG(K) .or. TABLE(K)%FVSSEQ /= FVSSEQ(K)) then
        print *, 'ECOCLS_', NAME, ': row ', K, ' differs'
        FAILED = FAILED + 1
      end if
    end do
  end subroutine ROWS

  subroutine LOOKUPS(OLD, VARIANT, CODES, N)
    external :: OLD
    character(len=2) :: VARIANT
    character(len=8) :: CODES(:)
    integer :: N, I, K, START
    do I = 1, size(CODES)
      do START = -1, 0
        call COMPARE(OLD, VARIANT, CODES(I), START)
      end do
    end do
    do K = 1, N
      call COMPARE(OLD, VARIANT, CODES(1), K)
    end do
  end subroutine LOOKUPS

  subroutine COMPARE(OLD, VARIANT, APASS, START)
    external :: OLD
    character(len=2) :: VARIANT
    character(len=8) :: APASS
    integer :: START
    character(len=4) :: A1, A2
    real :: R1, R2, S1, S2
    integer :: F1, F2, N1, N2, I1, I2, Q1, Q2
    call RESET(A1, R1, S1, F1, N1, I1, Q1)
    call RESET(A2, R2, S2, F2, N2, I2, Q2)
    I1 = START; I2 = START
    CFG_VARIANTCD = '  '
    call OLD(APASS, A1, R1, S1, F1, N1, I1, Q1)
    CFG_VARIANTCD = VARIANT
    call ECOCLS_FAMILY(APASS, A2, R2, S2, F2, N2, I2, Q2)
    COMPARED = COMPARED + 1
    if (A1 /= A2 .or. transfer(R1, 0) /= transfer(R2, 0) .or. transfer(S1, 0) /= transfer(S2, 0) .or. &
        F1 /= F2 .or. N1 /= N2 .or. I1 /= I2 .or. Q1 /= Q2) then
      print *, 'ECOCLS ', VARIANT, ' ', APASS, START, ': results differ'
      FAILED = FAILED + 1
    end if
  end subroutine COMPARE

end program CHECK_ECOCLS
"""
    return sources, driver


def cubrds_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [git_show(revision, original) for _, original, _ in tables]
    uses = "\n".join(f"  use CUBRDS_{t}_MOD, only: CUBRDS_{t}_OLD => CUBRDS_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(CUBRDS_{t}_OLD, '{v}')" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_CUBRDS
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use VOLSTD_MOD, only: IBTRAN, ICTRAN, BFVEQL, BFVEQS, BTRAN, CFVEQL, CFVEQS, CTRAN
  use CUBRDS_FAMILY_MOD, only: CUBRDS_FAMILY
{uses}
  implicit none
  integer :: COMPARED = 0, FAILED = 0, ELEMENTS = 0
  integer, allocatable :: BEFORE(:)

{calls}
  ! BC has no CUBRDS: the family reaches DISPATCH_UNBOUND and changes nothing.
  call POISON()
  BEFORE = IMAGE()
  CFG_VARIANTCD = 'BC'
  call CUBRDS_FAMILY()
  if (UNBOUND_CALLS /= 1 .or. any(IMAGE() /= BEFORE)) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', 'CUBRDS variants ', COMPARED, ' elements ', ELEMENTS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine POISON()
    CFVEQS = -999.25; CFVEQL = -999.5; CTRAN = -999.75
    BFVEQS = -998.25; BFVEQL = -998.5; BTRAN = -998.75
    ICTRAN = -77; IBTRAN = -78
  end subroutine POISON

  function IMAGE() result(BITS)
    integer, allocatable :: BITS(:)
    BITS = [transfer(CFVEQS, 0, size(CFVEQS)), transfer(CFVEQL, 0, size(CFVEQL)), ICTRAN, &
            transfer(CTRAN, 0, size(CTRAN)), transfer(BFVEQS, 0, size(BFVEQS)), &
            transfer(BFVEQL, 0, size(BFVEQL)), IBTRAN, transfer(BTRAN, 0, size(BTRAN))]
  end function IMAGE

  subroutine COMPARE(OLD, VARIANT)
    external :: OLD
    character(len=2) :: VARIANT
    integer, allocatable :: OLD_IMAGE(:), NEW_IMAGE(:)
    call POISON()
    CFG_VARIANTCD = '  '
    call OLD()
    OLD_IMAGE = IMAGE()
    call POISON()
    CFG_VARIANTCD = VARIANT
    call CUBRDS_FAMILY()
    NEW_IMAGE = IMAGE()
    COMPARED = COMPARED + 1
    ELEMENTS = ELEMENTS + size(NEW_IMAGE)
    if (any(OLD_IMAGE /= NEW_IMAGE)) then
      print *, 'CUBRDS ', VARIANT, ': ', count(OLD_IMAGE /= NEW_IMAGE), ' elements differ'
      FAILED = FAILED + 1
    end if
  end subroutine COMPARE

end program CHECK_CUBRDS
"""
    return sources, driver


def gcov_command() -> str:
    """The gcov of the GCC that gfortran belongs to (macOS's gcov is LLVM's)."""
    major = subprocess.check_output(["gfortran", "-dumpversion"], text=True).strip().split(".")[0]
    versioned = f"gcov-{major}"
    return versioned if subprocess.run(["which", versioned], capture_output=True).returncode == 0 else "gcov"


def run_probe(family: str, tables, revision: str, work: Path) -> list[str]:
    errors = []
    probe = work / family.lower()
    probe.mkdir()
    (probe / "PRGPRM.f90").write_text((ROOT / "common/PRGPRM.f90").read_text())
    originals, driver = (ecocls_probe if family == "ECOCLS" else cubrds_probe)(tables, revision, work)
    (probe / "fixtures.f90").write_text(FIXTURES)
    order = ["fixtures.f90"]
    if family == "CUBRDS":
        for name in ("base/native_extents_mod.f90", "base/volstd_mod.f90"):
            (probe / Path(name).name).write_text((ROOT / name).read_text())
            order.append(Path(name).name)
    for index, text in enumerate(originals):
        (probe / f"original_{index}.f90").write_text(text)
        order.append(f"original_{index}.f90")
    family_text = (ROOT / FAMILIES[family][0]).read_text()
    if family == "ECOCLS":
        # The probe reads the private tables: export them in the probe's copy
        # only. The line count is unchanged, so gcov lines match the source.
        family_text = family_text.replace("\n  private\n", "\n  public\n", 1)
    family_name = Path(FAMILIES[family][0]).name
    (probe / family_name).write_text(family_text)
    (probe / "driver.f90").write_text(driver)
    order += [family_name, "driver.f90"]
    for setting, flags in FLAGS.items():
        build = probe / setting
        build.mkdir()
        command = ["gfortran", "-g", "-fbacktrace", "-cpp", f"-I{probe}", f"-J{build}", *flags]
        objects = []
        for name in order:
            obj = build / (Path(name).stem + ".o")
            compiled = subprocess.run([*command, "-c", str(probe / name), "-o", str(obj)], cwd=build,
                                      capture_output=True, text=True)
            if compiled.returncode != 0:
                raise SystemExit(f"{family}: {name} did not compile at {setting}:\n{compiled.stderr}")
            objects.append(str(obj))
        subprocess.run([*command, *objects, "-o", str(build / "check")], check=True, cwd=build)
        result = subprocess.run([str(build / "check")], cwd=build, capture_output=True, text=True)
        summary = [l for l in result.stdout.splitlines() if l.startswith(family)]
        print(f"  {family} direct ({setting}): {summary[-1] if summary else 'no summary'}")
        if result.returncode != 0 or not summary:
            errors.append(f"{family}: direct check failed at {setting}\n{result.stdout}{result.stderr}")
        if setting == "gcov":
            subprocess.run([gcov_command(), "-o", str(build), str(probe / family_name)], cwd=build,
                           capture_output=True, check=True)
            report = (build / f"{family_name}.gcov").read_text().splitlines()
            # gfortran attributes the generated copy helper of a derived type
            # (ECOCLS_ROW) to the END MODULE line; no model code runs there.
            missed = [l for l in report if l.split(":", 1)[0].strip() == "#####"
                      and not re.fullmatch(r"end module \w+", l.split(":", 2)[2].strip())]
            executed = [l for l in report if l.split(":", 1)[0].strip().rstrip("*").isdigit()]
            print(f"  {family} coverage: {len(executed)} executable lines run, {len(missed)} not run")
            if missed:
                errors.append(f"{family}: lines not run under the direct check:\n" + "\n".join(missed))
    return errors


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n", 1)[0])
    parser.add_argument("--family", choices=sorted(FAMILIES), nargs="+", default=sorted(FAMILIES))
    parser.add_argument("--static-only", action="store_true", help="skip the compiled probes (checks 2 and 4)")
    args = parser.parse_args()
    errors = []
    with tempfile.TemporaryDirectory(prefix="mfvs-merged-") as temporary:
        work = Path(temporary)
        for family in args.family:
            source, revision = FAMILIES[family]
            tables = provenance(family, source)
            found = check_callers(family, tables, revision, work)
            found += (ecocls_static if family == "ECOCLS" else cubrds_static)(tables, revision, work)
            print(f"{family}: {len(tables)} tables for {sum(len(t[2]) for t in tables)} variants; "
                  f"transcription and folding {'PASS' if not found else 'FAIL'}")
            if not args.static_only:
                found += run_probe(family, tables, revision, work)
            errors += found
    for error in errors:
        print("ERROR:", error)
    print("PASS" if not errors else f"FAIL ({len(errors)})")
    sys.exit(1 if errors else 0)


if __name__ == "__main__":
    main()
