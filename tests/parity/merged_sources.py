"""What the remaining checks share about the merged routines (MRG02 to MRG04).

check_initre.py and check_reader_families.py compare merged keyword readers
with the routines they replaced, read from git at the revision before the merge.
Those revisions still have the `_mod.f90` file names that NAM04 removed.
After a model fix in one of these readers, add the same fix for its frozen original
to REPAIRS, so that the check still compares everything else.

check_merged_families.py compared the other routines merged up to MRG04e. MRG04r
retired it (COMPLETION_PLAN.md, D13). Its last version is at 835840bd.
"""

from __future__ import annotations

from pathlib import Path
import re
import subprocess

from module_inventory import ROOT

# Merged reader -> (module source, revision before the merge).
READERS = {
    "INITRE": ("vbase/initre.f90", "69c50936f48dbe64faeda3656771cd30dff0aaa6"),
    "FMIN": ("vbase/fmin.f90", "7c60599e7c607895cae561a2c232b5b8f559f6dd"),
    "DBSSTANDIN": ("vbase/dbsstandin.f90", "7c60599e7c607895cae561a2c232b5b8f559f6dd"),
    "MISIN": ("vbase/misin_shared.f90", "df5f76d6abe37a2ee4461f01d0da17aa3bf06f38"),
    "MISIN0": ("vbase/misin0_shared.f90", "df5f76d6abe37a2ee4461f01d0da17aa3bf06f38"),
}
FLAGS = {
    "O2": ["-O2", "-ffp-contract=off", "-ffpe-trap=invalid,zero,underflow,overflow,denormal"],
    "O0": ["-O0", "-fcheck=bounds", "-ffpe-trap=invalid,zero,underflow,overflow,denormal"],
    "gcov": ["-O0", "--coverage"],
}


def replace_once(text: str, old: str, new: str) -> str:
    assert text.count(old) == 1, (text.count(old), old)
    return text.replace(old, new)


def repair_initre(text: str) -> str:
    """Bug 107: VOLUME and BFVOLUME apply at once and are never scheduled.
    Bug 106: SETPTHIN's point group and format. Bug 108: no group inside a group.
    Bug 169: range-check the habitat fields in STDINFO and SETSITE."""
    text = replace_once(text, "use HABTYP_MOD, only: HABTYP", "use HABTYP_MOD, only: HABTYP\n"
                        "    use HBDECD_MOD, only: HABITAT_NUMBER")
    text, count = re.subn(r"KODTYP = IFIX\(ARRAY\(2\)\)", "KODTYP = HABITAT_NUMBER(ARRAY(2))", text)
    assert count == 2
    text = replace_once(text, "IPTGRP(ITHNPN,52)", "IPTGRP(-ITHNPN,52)")
    text = text.replace("I3' TARGETED FOR THIS CUT", "I3,' TARGETED FOR THIS CUT")
    failed = ("          if (IS.eq.-999) then ! species decode failed, don't keep the species\n"
              "             INUM = INUM-1\n             cycle\n          end if\n")
    text = replace_once(text, failed, failed + "          if (IS.lt.0) then\n"
                        "             call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)\n             call ERRGRO (.true.,29)\n"
                        "             INUM = INUM-1\n             cycle\n          end if\n")
    text = replace_once(text, "use OPNEW_MOD, only: OPNEW\n", "use OPNEW_MOD, only: OPNEW, OPMODE\n")
    text = replace_once(text, "    logical :: RRGO,RRT\n", "    logical :: RRGO,RRT,LMODE\n")
    for label, option in (("4540", "44: BFVOLUME"), ("4640", "45: REGDMULT")):
        text = replace_once(text, f"if (LNOTBK(1) .and. ARRAY(1).gt.0.) goto {label}\n", "call OPMODE (LMODE)\n"
                            "    if ((LNOTBK(1) .and. ARRAY(1).ne.0.) .or. LMODE) call ERRGRO (.true.,55)\n")
        start, end = text.index(f"    {label} continue\n"), text.index(f"    !  ==========  OPTION NUMBER {option}")
        text = f"{text[:start]}    goto 10\n\n{text[end:]}"
    return text


def repair_fmin(text: str) -> str:
    """FMORTMLT. Bug 157: print the whole name of a species group. Bug 158: the multiplier is 1.0 by default."""
    text = replace_once(text, "IRECNT, JOSTND\n", "IRECNT, JOSTND, ISPGRP\n")
    text = replace_once(text, "    ARRAY(3) = JSP\n", "    ARRAY(3) = JSP\n    if (.not.LNOTBK(2)) ARRAY(2) = 1.0\n")
    echo = "       if (LKECHO)write(JOSTND,5410)"
    text = replace_once(text, echo, "       ILEN = 3\n       if (JSP.lt.0) ILEN = ISPGRP(-JSP,92)\n" + echo)
    return replace_once(text, "&KARD(3)(1:3),JSP,ARRAY(4)", "&KARD(3)(1:ILEN),JSP,ARRAY(4)")


def repair_fmin_metric(text: str) -> str:
    """Bug 153: FMORTMLT uses its multiplier and limits, and its echo format has the missing comma."""
    text = replace_once(repair_fmin(text), "F10.2'; SPECIES= '", "F10.2,'; SPECIES= '")
    start = text.index("    NPARMS = 4\n    PRMS(1) = 1.0\n    PRMS(2) = JSP\n")
    stop = text.index("    if (ARRAY(4).ge.ARRAY(5)) then\n", start)
    text = text[:start] + """\
    if (.not.LNOTBK(4)) ARRAY(4) = 0.0
    if (.not.LNOTBK(5)) ARRAY(5) = 999.0
    PRMS(1) = ARRAY(2)
    PRMS(2) = JSP
    PRMS(3) = ARRAY(4) * CMtoIN
    PRMS(4) = ARRAY(5) * CMtoIN
""" + text[stop:]
    return replace_once(text, "JSP,ARRAY(4)*INtoCM,ARRAY(5)*INtoCM", "JSP,ARRAY(4),ARRAY(5)")


def repair_misin(text: str) -> str:
    """Every variant now starts this debug line with a blank, as BC did."""
    return replace_once(text, "format('End MISIN", "format(' End MISIN")


def repair_misin0_bc(text: str) -> str:
    """Bug 162: BC resets the minimum diameter before each stand."""
    text = replace_once(text, "IMIST, DMMMLT,", "IMIST, DMRMIN, DMMMLT,")
    return replace_once(text, "    PRTMIS = .false.", "    DMRMIN = 1.0\n    PRTMIS = .false.")


REPAIRS = {
    "vbase/initre_vbase_mod.f90": repair_initre,
    "canada/bc/initre_bc_mod.f90": repair_initre,
    "metric/vbase/initre_on_mod.f90": repair_initre,
    "fire/base/fmin_base_mod.f90": repair_fmin,
    "metric/fire/base/fmin_metric_mod.f90": repair_fmin_metric,
    "mistoe/misin_mistoe_mod.f90": repair_misin,
    "canada/newmist/misin0_bc_mod.f90": repair_misin0_bc,
}


def git_show(revision: str, path: str) -> str:
    text = subprocess.check_output(["git", "-C", str(ROOT), "show", f"{revision}:{path}"], text=True)
    return REPAIRS[path](text) if path in REPAIRS else text


def provenance(family: str, source: str) -> list[tuple[str, str, list[str]]]:
    """(table, original path, variants) from the module's provenance header, if it has one."""
    rows = []
    for line in (ROOT / source).read_text().splitlines():
        if line.startswith("module "):
            break
        if match := re.fullmatch(rf"!\s+{family}_(?:\*_)?(\w+)\s+(\S+)\s+([A-Z, ]+?)(?: \| (\S+))?", line):
            table, upstream, variants, original = match.groups()
            served = variants.split(", ")
            if original is None:
                original = f"{Path(upstream).parent.as_posix()}/{family.lower()}_{table.lower()}_mod.f90"
            rows.append((table, original, served))
    return rows


def merged_modules() -> dict[str, tuple[str, bool]]:
    """Source of each merged module -> (its name, whether it is called directly).

    NAME_SHARED_MOD holds a routine that has other implementations too. NAME_MOD holds
    the only one, and its header gives the provenance of the routines it replaced.
    """
    found = {}
    for path in sorted((ROOT / "vbase").glob("*.f90")):
        header, name = [], ""
        for line in path.read_text().splitlines():
            if match := re.fullmatch(r"module (\w+)_MOD", line):
                name = match[1]
                break
            header.append(line)
        if name.endswith("_SHARED") or name and "provenance" in "\n".join(header).lower():
            found[path.relative_to(ROOT).as_posix()] = (name.removesuffix("_SHARED"), not name.endswith("_SHARED"))
    return found


def gcov_command() -> str:
    """The gcov of the GCC that gfortran belongs to (macOS's gcov is LLVM's)."""
    major = subprocess.check_output(["gfortran", "-dumpversion"], text=True).strip().split(".")[0]
    versioned = f"gcov-{major}"
    return versioned if subprocess.run(["which", versioned], capture_output=True).returncode == 0 else "gcov"
