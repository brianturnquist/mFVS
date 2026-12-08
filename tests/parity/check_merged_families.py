"""Check merged variant families against the implementations they replaced.

MRG02 onwards (48de2325:MODERNIZATION_PLAN.md, MRG01 "Bit-identity checks"). Each
family module begins with an upstream provenance header that lists its
tables, the upstream file each came from and the variants each serves. The
original of a table is <directory of that upstream file>/<family>_<table>_mod.f90
at the family's pre-merge revision, read from git. If that path differs,
the header lists it after a vertical bar. The checks are:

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
# The individually verified MRG03 batches replace disjoint originals
# from the committed tree at the start of MRG03.
MRG03_REFERENCE = "69c50936f48dbe64faeda3656771cd30dff0aaa6"
# The merges that waited for bug fixes (COMPLETION_PLAN.md, phase 2) start here.
PHASE2_REFERENCE = "476be7a3229799111ab2e69074a5a3a04816e7c2"
# MRG03v and MRG03x start after FIX10.
MRG03V_REFERENCE = "7c60599e7c607895cae561a2c232b5b8f559f6dd"
# MRG04 starts after FIX12.
MRG04_REFERENCE = "98060fe40782a4c00c537e56f24cb900f40912d3"
# MRG04c and later start after FIX13.
MRG04C_REFERENCE = "df5f76d6abe37a2ee4461f01d0da17aa3bf06f38"
# Family -> (module source, pre-merge revision).
FAMILIES = {
    "FORKOD": ("vbase/forkod_family_mod.f90", MRG04C_REFERENCE),
    "HABTYP": ("vbase/habtyp_family_mod.f90", MRG04C_REFERENCE),
    "SICHG": ("vbase/sichg_family_mod.f90", MRG04C_REFERENCE),
    "CFVOL": ("vbase/cfvol_family_mod.f90", MRG04C_REFERENCE),
    "VOLS": ("vbase/vols_family_mod.f90", MRG04C_REFERENCE),
    "LOGS": ("vbase/logs_family_mod.f90", MRG04C_REFERENCE),
    "FORMCL": ("vbase/formcl_family_mod.f90", MRG04C_REFERENCE),
    "MISIN": ("vbase/misin_family_mod.f90", MRG04C_REFERENCE),
    "MISIN0": ("vbase/misin0_family_mod.f90", MRG04C_REFERENCE),
    "DISPLY": ("vbase/disply_family_mod.f90", MRG04_REFERENCE),
    "FMSOUT": ("vbase/fmsout_family_mod.f90", MRG04_REFERENCE),
    "FMIN": ("vbase/fmin_family_mod.f90", MRG03V_REFERENCE),
    "DBSSTANDIN": ("vbase/dbsstandin_family_mod.f90", MRG03V_REFERENCE),
    "ESNUTR": ("vbase/esnutr_family_mod.f90", PHASE2_REFERENCE),
    "FMPOFL": ("vbase/fmpofl_family_mod.f90", PHASE2_REFERENCE),
    "FVSSTD": ("vbase/fvsstd_family_mod.f90", PHASE2_REFERENCE),
    "CUTSTK": ("vbase/cutstk_family_mod.f90", PHASE2_REFERENCE),
    "ESUCKR": ("vbase/esuckr_family_mod.f90", PHASE2_REFERENCE),
    "FMCBA": ("vbase/fmcba_family_mod.f90", MRG03_REFERENCE),
    "CROWN": ("vbase/crown_family_mod.f90", MRG03_REFERENCE),
    "INITRE": ("vbase/initre_family_mod.f90", MRG03_REFERENCE),
    "FMVINIT": ("vbase/fmvinit_family_mod.f90", MRG03_REFERENCE),
    "ESIN": ("vbase/esin_family_mod.f90", MRG03_REFERENCE),
    "MISPRT": ("vbase/misprt_family_mod.f90", MRG03_REFERENCE),
    "BLKDAT": ("vbase/blkdat_family_mod.f90", MRG03_REFERENCE),
    "GRINIT": ("vbase/grinit_family_mod.f90", MRG03_REFERENCE),
    "ESSUBH": ("vbase/essubh_family_mod.f90", MRG03_REFERENCE),
    "FMFOUT": ("vbase/fmfout_family_mod.f90", MRG03_REFERENCE),
    "VARMRT": ("vbase/varmrt_family_mod.f90", MRG03_REFERENCE),
    "DBSFMPF": ("vbase/dbsfmpf_family_mod.f90", MRG03_REFERENCE),
    "ECOCLS": ("vbase/ecocls_family_mod.f90", "6f96cfb4db7cd34abfcbb980a25a2d0fe53c2db2"),
    "CUBRDS": ("vbase/cubrds_family_mod.f90", "6f96cfb4db7cd34abfcbb980a25a2d0fe53c2db2"),
    "FMBIOGRP": ("vbase/fmbiogrp_family_mod.f90", MRG03_REFERENCE),
    "FMCBLK": ("vbase/fmcblk_family_mod.f90", MRG03_REFERENCE),
    "ESBLKD": ("vbase/esblkd_family_mod.f90", MRG03_REFERENCE),
    "ESMSGS": ("vbase/esmsgs_family_mod.f90", MRG03_REFERENCE),
    "ESFIXH": ("vbase/esfixh_family_mod.f90", MRG03_REFERENCE),
    "ESGENT": ("vbase/esgent_family_mod.f90", MRG03_REFERENCE),
    "ESOUT": ("vbase/esout_family_mod.f90", MRG03_REFERENCE),
    "ESINIT": ("vbase/esinit_family_mod.f90", MRG03_REFERENCE),
    "CFTOPK": ("vbase/cftopk_family_mod.f90", MRG03_REFERENCE),
    "PVREF1": ("vbase/pvref1_family_mod.f90", MRG03_REFERENCE),
    "MISINT": ("vbase/misint_family_mod.f90", MRG03_REFERENCE),
    "FMCROWW": ("vbase/fmcroww_family_mod.f90", MRG03_REFERENCE),
    "MISTOE": ("vbase/mistoe_family_mod.f90", MRG03_REFERENCE),
    "SUMOUT": ("vbase/sumout_family_mod.f90", MRG03_REFERENCE),
    "MAICAL": ("vbase/maical_family_mod.f90", MRG03_REFERENCE),
    "ESPADV": ("vbase/espadv_family_mod.f90", MRG03_REFERENCE),
    "NBOLT": ("vbase/nbolt_family_mod.f90", MRG03_REFERENCE),
    "FMSFALL": ("vbase/fmsfall_family_mod.f90", MRG03_REFERENCE),
    "BFVOL": ("vbase/bfvol_family_mod.f90", MRG03_REFERENCE),
    "FMCROW": ("vbase/fmcrow_family_mod.f90", MRG03_REFERENCE),
}
CUBRDS_ARRAYS = ["CFVEQS", "CFVEQL", "ICTRAN", "CTRAN", "BFVEQS", "BFVEQL", "IBTRAN", "BTRAN"]
# ESINIT and its former ENTRY point share one family module but two SP15 fields.
DISPATCH_FIELDS = {
    "FORKOD": ("FORKOD",),
    "HABTYP": ("HABTYP_LEN10",),
    "SICHG": ("SICHG_ARGS3",),
    "CFVOL": ("CFVOL",),
    "VOLS": ("VOLS",),
    "LOGS": ("LOGS_ARGS7",),
    "FORMCL": ("FORMCL",),
    "MISIN": ("MISIN", "MISKEY"),
    "MISIN0": ("MISIN0",),
    "DISPLY": ("DISPLY",),
    "FMSOUT": ("FMSOUT",),
    "FMIN": ("FMIN", "FMKEY", "FMKEYDMP", "FMKEYRDR"),
    "DBSSTANDIN": ("DBSSTANDIN",),
    "ESNUTR": ("ESNUTR",),
    "FMPOFL": ("FMPOFL", "FMPOFL_FMPTRH", "FMPOFL_NPROB"),
    "FVSSTD": ("FVSSTD",),
    "CUTSTK": ("AUTSTK", "CLSSTK"),
    "ESUCKR": ("ESUCKR",),
    "FMCBA": ("FMCBA", "SNGCOE", "PNFGS", "PNWET"),
    "CROWN": ("CROWN", "CRCONS"),
    "INITRE": ("INITRE",),
    "FMVINIT": ("FMVINIT",),
    "ESIN": ("ESIN", "ESKEY", "ESNOAU"),
    "MISPRT": ("MISPRT",),
    "GRINIT": ("GRINIT",),
    "ESSUBH": ("ESSUBH_ARGS9", "ESSUBH_ARGS11"),
    "FMFOUT": ("FMFOUT",),
    "VARMRT": ("VARMRT_ARGS3",),
    "DBSFMPF": ("DBSFMPF",),
    "ECOCLS": ("ECOCLS",),
    "ESMSGS": ("ESMSGS",),
    "ESFIXH": ("ESFIXH",),
    "ESGENT": ("ESGENT",),
    "ESOUT": ("ESOUT",),
    "ESINIT": ("ESINIT", "ESEZCR"),
    "CFTOPK": ("CFTOPK",),
    "PVREF1": ("PVREF1_ARGS3",),
    "MISINT": ("MISINT",),
    "FMCROWW": ("FMCROWW",),
    "MISTOE": ("MISTOE",),
    "SUMOUT": ("SUMOUT",),
    "MAICAL": ("MAICAL",),
    "ESPADV": ("ESPADV_ARGS0",),
    "NBOLT": ("NBOLT",),
    "FMSFALL": ("FMSFALL",),
    "BFVOL": ("BFVOL",),
    "FMCROW": ("FMCROW",),
}
FLAGS = {
    "O2": ["-O2", "-ffp-contract=off", "-ffpe-trap=invalid,zero,underflow,overflow,denormal"],
    "O0": ["-O0", "-fcheck=bounds", "-ffpe-trap=invalid,zero,underflow,overflow,denormal"],
    "gcov": ["-O0", "--coverage"],
}


def replace_once(text: str, old: str, new: str) -> str:
    assert text.count(old) == 1, (text.count(old), old)
    return text.replace(old, new)


def repair_misint(text: str) -> str:
    """Bug 4: name AHGP in the four height-growth blocks labelled ADGP."""
    head, mark, tail = text.partition("data ((AHGP(I,J),J = 1,7),I = 1,10)")
    assert mark and tail.count("data ((ADGP(") == 4
    return head + mark + tail.replace("data ((ADGP(", "data ((AHGP(")


def repair_fmfout(text: str) -> str:
    """Bugs 24 and 25: no report years; a printed report needs an ID."""
    text = replace_once(text, "IFMFLE, IFMMRB, IFMMRE, IDBRN", "IDBRN")
    text = replace_once(text, "IFMBRB, IFMBRE, IFMFLB, LOWDBH", "LOWDBH")
    for years, name, label in (("IFMBRB,IFMBRE", "IDBRN", "IN FMFOUT, "), ("IFMFLB,IFMFLE", "IDFUL", ""),
                               ("IFMMRB,IFMMRE", "IDMRT", "")):
        text = replace_once(text, f"{years},{name},JROUT", f"{name},JROUT")
        text = replace_once(text, f"' {label}{years.replace(',', ' ')} {name} JROUT: ',4I5", f"' {label}{name} JROUT: ',2I5")
    tests = (("if (IFMFLB .lt.0.and. IFIRE .ge.0) then", "if (IFMMRB .lt.0.and. IFIRE .ge.0) then") if "(IFMFLB .lt." in text else
             ("if (IYR.ge.IFMFLB.and.IYR.le.IFMFLE.and.IFIRE.ge.0) then",
              "if (IYR .ge. IFMMRB .and. IYR .le. IFMMRE .and.&\n         &IFIRE .ge.0) then"))
    for old, new in zip(tests, ("if (IFIRE.ge.0) then", "if (IFIRE .ge.0) then")):
        text = replace_once(text, old, new)
    text = replace_once(text, "if (DBSKODEF.eq.0) goto 252", "if (DBSKODEF.eq.0 .or. IDFUL.eq.0) goto 252")
    return replace_once(text, "if (DBSKODEM.eq.0) return", "if (DBSKODEM.eq.0 .or. IDMRT.eq.0) return")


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


def repair_crown(text: str) -> str:
    """Bug 110: NORMHT is an integer."""
    return replace_once(text, "2I5,3F10.3,I5,F10.3", "3I5,2F10.3,I5,F10.3")


def repair_nbolt(text: str) -> str:
    """Bug 96: the poor-site red spruce coefficients apply to one call."""
    text = re.sub(r"\bB([1-6])\(ISPC\)", r"C(\1)", text)
    text = replace_once(text, "    real    :: ESTSHT,SAWBOL", "    real    :: C(6),ESTSHT,SAWBOL")
    text = replace_once(text, "10 format(' ENTERING NBOLT ')\n", "10 format(' ENTERING NBOLT ')\n"
                        "    C = [B1(ISPC),B2(ISPC),B3(ISPC),B4(ISPC),B5(ISPC),B6(ISPC)]\n")
    poor = r"B1\(4\) = (\S+)\s+B2\(4\) = (\S+)\s+B3\(4\) = (\S+)\s+B4\(4\) = (\S+)\s+B5\(4\) = (\S+)\s+B6\(4\) = (\S+)"
    return re.sub(poor, r"C = [\1,\2,\3,\4,\5,\6]", text)


def repair_fmcrow(text: str) -> str:
    """Bug 82: FMCROWW also receives the tree's species."""
    return replace_once(text, "call FMCROWW(SPIE,D,", "call FMCROWW(SPIE,SPIW,D,")


def repair_fmcrow_cr(text: str) -> str:
    """Bug 98: the Black Hills crown equations apply to this stand only."""
    text = replace_once(text, "    if ((KODFOR .eq.203) .or. (KODFOR .eq.207)) ISPMAP(13) = 25\n", "")
    text = replace_once(text, "SPIE = ISPMAP(SPIW)\n", "SPIE = ISPMAP(SPIW)\n"
                        "       if (SPIW .eq.13.and. (KODFOR .eq.203.or. KODFOR .eq.207)) SPIE = 25\n")
    return repair_fmcrow(text)


def repair_fmcroww(text: str) -> str:
    """Bug 82: aspen stem volume uses the tree's own species."""
    text, count = re.subn(r"(subroutine FMCROWW_\w+ *\(SPI,)", r"\1ISPC,", text, count=1)
    assert count == 1
    text, count = re.subn(r"(integer :: )(SPI,)", r"\1ISPC,\2", text, count=1)
    assert count == 1
    text, count = re.subn(r"(call CFVOL \(|call NATCRS \(V,VM,SCFDUM,BFDUM,)SPI,", r"\1ISPC,", text)
    assert count == 1
    return text


def repair_sumout(text: str) -> str:
    """Bug 135: a resumed run adds to the summary file."""
    text, count = re.subn(r"STATUS = 'replace'", "POSITION = 'append'", text)
    assert count == 1
    return text


def repair_crown_ut(text: str) -> str:
    """Bug 109: the debug line for dead woodland trees prints H."""
    return replace_once(text, "&I,HF,BA,CL,ICRI", "&I,H,BA,CL,ICRI")


def repair_maical(text: str) -> str:
    """Bug 117: choose the default site species before the debug line."""
    default = "    if (ISISP .eq.0) ISISP = 3\n"
    call = "    call DBCHK (DEBUG,'MAICAL',6,ICYC)\n"
    return replace_once(replace_once(text, default, ""), call, call + default)


def repair_grinit(text: str) -> str:
    """Bug 128: clear ORGANON's results for each stand."""
    text, count = re.subn(r"( +)(TWARNING\(I\) *= *0)\n", r"\1\2\n\1DGRO(I) = 0.0\n\1HGRO(I) = 0.0\n\1MORTEXP(I) = 0.0\n\1CR2(I) = 0.0\n", text)
    assert count == 1
    return replace_once(text, "use ORGANON_MOD, only: ", "use ORGANON_MOD, only: CR2, DGRO, HGRO, MORTEXP, ")


def repair_bfvol_em(text: str) -> str:
    """Bug 97: methods 2 and 7 have no top wood. Not a fix: EM binds FORMCL_BASE,
    which returns FRMCLS(ISPC), so the merged routine's FORMCL call replaces the
    assignment. bfvol_static checks the binding."""
    allen = "    if (METHB(ISPC).eq.2.or. METHB(ISPC).eq.7) go to 15\n"
    text = replace_once(text, allen, "    VT = 0.0\n" + allen)
    text = replace_once(text, "    FC = FRMCLS(ISPC)\n", "    call FORMCL(ISPC,IFOR,D,FC)\n")
    return replace_once(text, "    use CONTRL_MOD, only: JOSTND, METHB, FRMCLS\n",
                        "    use FORMCL_MOD, only: FORMCL\n    use PLOT_MOD, only: IFOR\n"
                        "    use CONTRL_MOD, only: JOSTND, METHB\n")


def repair_fvsstd(text: str) -> str:
    """Bug 145: a dense live record has three volumes, not four."""
    return replace_once(text, "IPTBAL,CFV(I),MCFV(I),SCFV(I),BFV(I),", "IPTBAL,RTCUFV,RMCUFV,BFV(I),")


def repair_fvsstd_metric(text: str) -> str:
    """Bug 146: the format depends on the trees per hectare that it prints.

    Not a fix: BC and ON's message had a leading blank that the merged routine leaves out.
    """
    limit = "if (P.lt.9999.9995.and. DP.lt.9999.9995)"
    assert text.count(limit) == 2
    text = text.replace(limit, "if (P/ACRtoHA.lt.9999.9995.and. DP/ACRtoHA.lt.9999.9995)")
    return replace_once(text, "' FVSSTAND FILE DID NOT OPEN'", "'FVSSTAND FILE DID NOT OPEN'")


def repair_fmpofl(text: str) -> str:
    """Bug 152: a fire without intensity scorches nothing, with or without wind."""
    scorch = "       SCH = (63.0 / (140.0 - POTEMP(IDPL))) * (BYRAM"
    return replace_once(text, scorch, "       SCH = 0.0\n" + scorch.replace("SCH =", "if (BYRAM .gt.0.0) SCH ="))


def repair_fmpofl_metric(text: str) -> str:
    """Bugs 147 and 149: one top-height limit, and no build-up index (BUI) without duff moisture code."""
    text = replace_once(repair_fmpofl(text), "P = 40.57-SSUM", "P = 40.47-SSUM")
    return replace_once(text, "          if (DMC .le.0.4*CFIM_DC) then\n",
                        "          if (DMC .le.0.0) then\n             BUI = 0.0\n          else if (DMC .le.0.4*CFIM_DC) then\n")


def repair_dbsfmpf(text: str) -> str:
    """Bug 66: the stand ID may hold an apostrophe."""
    text, count = re.subn(r"TRIM\(NPLT\)", "SQL_TEXT(NPLT)", text)
    assert count
    return re.sub(r"(?m)^(module \w+)$", r"\1\n  use DB_TEXT_MOD, only: SQL_TEXT", text, count=1)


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


def repair_crown_tt(text: str) -> str:
    """Bug 104: load the dead tree's point first. Bug 109: the debug line prints H."""
    text = replace_once(text, "          TPCCF = PCCF(IITRE)\n          IITRE = ITRE(I)\n",
                        "          IITRE = ITRE(I)\n          TPCCF = PCCF(IITRE)\n")
    return replace_once(text, "&I,HF,BA,CL,ICRI", "&I,H,BA,CL,ICRI")


def repair_fmcba_ne(text: str) -> str:
    """Bug 111: size class 5 is nonstocked."""
    return replace_once(text, "if (IFFEFT .eq.11) FTDEADFU", "if (IFFEFT .eq.11.or. ISZCL .eq.5) FTDEADFU")


def repair_disply_metric(text: str) -> str:
    """After a thinning. Bug 160: label merchantable volume with its own species. Bug 161: ON's net volume."""
    text = replace_once(text, "IONSP, IOSPAC, IOSPBV,", "IONSP, IOSPAC, IOSPBR, IOSPMR, OSPBR, IOSPBV,")
    own, total = "(OSPMR(I),IOSPTV(I),I = 1,4)", "&OMCREM(7)*FT3pACRtoM3pHA"
    assert text.count(own) == 2 and text.count(total) == 3
    text = text.replace(own, "(OSPMR(I),IOSPMR(I),I = 1,4)")
    return replace_once(text, total + "\n    end select", "&OBFREM(7)*FT3pACRtoM3pHA,&\n"
                        "            &(OSPBR(I),IOSPBR(I),I = 1,4)\n    end select")


# Forest-code messages that now have the wording and spacing of the others.
FORKOD_MESSAGES = {
    "bm/forkod_bm_mod.f90": (("PROCESSING!", "PROCESSING."),),
    "ca/forkod_ca_mod.f90": (("MAPPEDTO", "MAPPED TO"), ("FURTHER ',&\n            &' PROCESSING.'", "FURTHER ',&\n            &'PROCESSING.'")),
    "cr/forkod_cr_mod.f90": (("(7113) BEING '", "(7113) BEING'"),),
    "cs/forkod_cs_mod.f90": (("KAW OTSA (7210) BEING MAPPED'", "KAW OTSA (7210) BEING MAPPED '"),),
    "ec/forkod_ec_mod.f90": (("(699)',", "(699) ',"),),
    "ls/forkod_ls_mod.f90": (("PORTAGE RESERVATION (7513) '", "PORTAGE RESERVATION (7513)'"),
                             ("COMMUNITY (7525) '", "COMMUNITY (7525) BEING '")),
    "nc/forkod_nc_mod.f90": (("(715) IS BEING", "(715) BEING"),),
    "so/forkod_so_mod.f90": (("(702) IS BEING", "(702) BEING"),),
}


def repair_nbolt_sn(text: str) -> str:
    """The debug lines name the coefficients B1 to B6, as in the other variants."""
    for number in range(1, 7):
        assert f"' C{number}='" in text
        text = text.replace(f"' C{number}='", f"' B{number}='")
    return text


def repair_misin(text: str) -> str:
    """Every variant now starts this debug line with a blank, as BC did."""
    return replace_once(text, "format('End MISIN", "format(' End MISIN")


def repair_misin0_bc(text: str) -> str:
    """Bug 162: BC resets the minimum diameter before each stand."""
    text = replace_once(text, "IMIST, DMMMLT,", "IMIST, DMRMIN, DMMMLT,")
    return replace_once(text, "    PRTMIS = .false.", "    DMRMIN = 1.0\n    PRTMIS = .false.")


def repair_vols_organon(text: str) -> str:
    """Bugs 163 and 168: pass the tree index and match western FIAVBC defect rules."""
    text = replace_once(text, "if ( LORGVOLS ) then\n", "if ( LORGVOLS ) then\n          IT = I\n")
    text = replace_once(text, "if (.not.LFIANVB) MCFV(I) =", "MCFV(I) =")
    text = replace_once(text, "          SCFV(I) = SCFV(I)*", "          if (.not.LFIANVB) SCFV(I) = SCFV(I)*")
    return replace_once(text, "          BFV(I) = 0.\n          SCFV(I) = 0.\n",
                        "          BFV(I) = 0.\n          if (.not.LFIANVB) SCFV(I) = 0.\n")


def repair_forkod_ci(text: str) -> str:
    """Bug 164: map the two reservations to the forests named in the listing."""
    for message, forest in (("BOISE NF (402)", 2), ("SAWTOOTH NF (414)", 6)):
        line = f"BEING MAPPED TO {message} FOR FURTHER PROCESSING.')\n"
        text = replace_once(text, line + "       IFOR = 3\n", line + f"       IFOR = {forest}\n")
    return text


def repair_habtyp(text: str) -> str:
    """Bugs 165, 166 and 169: repair the second-pass check and habitat index bounds."""
    text = text.replace("PCOM.ne.'2NDPASS '", "PCOMX.ne.'2NDPASS '")
    if "use HBDECD_MOD, only: HBDECD" in text:
        text = replace_once(text, "use HBDECD_MOD, only: HBDECD", "use HBDECD_MOD, only: HBDECD, HABITAT_NUMBER")
    else:
        text = replace_once(text, "use CRDECD_MOD, only: CRDECD", "use CRDECD_MOD, only: CRDECD\n"
                            "    use HBDECD_MOD, only: HABITAT_NUMBER")
    text, count = re.subn(r"IHB = (?:IFIX|INT)\(ARRAY2\)", "IHB = HABITAT_NUMBER(ARRAY2)", text)
    assert count == 1
    return re.sub(r"if \(IHB\.le\.(NR[45])", r"if (IHB.gt.0.and. IHB.le.\1", text)


# Model fixes made after the merges (FIX02 onward). The frozen originals get
# the same fix, so that the checks still compare everything else.
REPAIRS = {
    "canada/newmist/misin0_bc_mod.f90": repair_misin0_bc,
    "organon/vols_organon_mod.f90": repair_vols_organon,
    "ci/forkod_ci_mod.f90": repair_forkod_ci,
    **{f"{v}/habtyp_{v}_mod.f90": repair_habtyp for v in ("bm", "ca", "ec", "ls", "nc", "pn", "so", "ut", "wc", "ws")},
    "sn/nbolt_sn_mod.f90": repair_nbolt_sn,
    "mistoe/misin_mistoe_mod.f90": repair_misin,
    "metric/vbase/disply_metric_mod.f90": repair_disply_metric,
    "fire/base/fmin_base_mod.f90": repair_fmin,
    "metric/fire/base/fmin_metric_mod.f90": repair_fmin_metric,
    "tt/crown_tt_mod.f90": repair_crown_tt,
    "fire/ne/fmcba_ne_mod.f90": repair_fmcba_ne,
    "mistoe/misint_ca_mod.f90": repair_misint,
    "mistoe/misint_ws_mod.f90": repair_misint,
    "fire/vbase/fmfout_vbase_mod.f90": repair_fmfout,
    "metric/fire/vbase/fmfout_metric_mod.f90": repair_fmfout,
    "vbase/initre_vbase_mod.f90": repair_initre,
    "canada/bc/initre_bc_mod.f90": repair_initre,
    "metric/vbase/initre_on_mod.f90": repair_initre,
    "canada/on/crown_on_mod.f90": repair_crown,
    **{f"{path}/nbolt_{path[-2:]}_mod.f90": repair_nbolt for path in ("cs", "ls", "ne", "canada/on")},
    "fire/cr/fmcrow_cr_mod.f90": repair_fmcrow_cr,
    "canada/fire/bc/fmcrow_bc_mod.f90": repair_fmcrow,
    **{f"fire/{v}/fmcrow_{v}_mod.f90": repair_fmcrow
       for v in ("ak", "bm", "ca", "ci", "ec", "em", "ie", "op", "pn", "so", "tt", "ut", "ws")},
    "canada/fire/bc/fmcroww_bc_mod.f90": repair_fmcroww,
    "fire/base/fmcroww_base_mod.f90": repair_fmcroww,
    "ut/crown_ut_mod.f90": repair_crown_ut,
    "em/bfvol_em_mod.f90": repair_bfvol_em,
    "vbase/fvsstd_vbase_mod.f90": repair_fvsstd,
    "metric/vbase/fvsstd_metric_mod.f90": repair_fvsstd_metric,
    "fire/vbase/fmpofl_vbase_mod.f90": repair_fmpofl,
    "metric/fire/vbase/fmpofl_metric_mod.f90": repair_fmpofl_metric,
    "oc/grinit_oc_mod.f90": repair_grinit,
    "op/grinit_op_mod.f90": repair_grinit,
    **{f"{v}/maical_{v}_mod.f90": repair_maical for v in ("em", "ie", "so", "ut")},
    "metric/vdbsqlite/dbsfmpf_metric_mod.f90": repair_dbsfmpf,
    "vdbsqlite/dbsfmpf_vdbsqlite_mod.f90": repair_dbsfmpf,
    "vbase/sumout_vbase_mod.f90": repair_sumout,
    "metric/vbase/sumout_metric_mod.f90": repair_sumout,
}


def git_show(revision: str, path: str) -> str:
    text = subprocess.check_output(["git", "-C", str(ROOT), "show", f"{revision}:{path}"], text=True)
    for old, new in FORKOD_MESSAGES.get(path, ()):
        text = replace_once(text, old, new)
    return REPAIRS[path](text) if path in REPAIRS else text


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
        if match := re.fullmatch(rf"!\s+{family}_(?:\*_)?(\w+)\s+(\S+)\s+([A-Z, ]+?)(?: \| (\S+))?", line):
            table, upstream, variants, original = match.groups()
            served = variants.split(", ")
            if original is None:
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
               [p.relative_to(ROOT).as_posix() for p in ROOT.rglob("blkdat_*.f90")]
               + ["base/variant_initializers.f90"])
    calls = {}
    for path in listing:
        if not (path == "base/variant_initializers.f90" or re.search(r"(^|/)blkdat_\w\w\.f90$", path)):
            continue
        if "/FVS_buildDir/" in path or (not revision and not (ROOT / path).is_file()):
            continue
        text = git_show(revision, path) if revision else (ROOT / path).read_text()
        for variant, body in re.findall(r"(?ms)^subroutine BLKINIT_(\w\w)\b(.*?)^end subroutine BLKINIT_\1\b", text):
            found = re.findall(rf"^\s*call ({family}_\w+)\s*$", body, re.M)
            if found:
                assert len(found) == 1 and variant not in calls, (path, variant)
                calls[variant] = found[0]
    return calls


def merged_symbol(routine: str, table: str) -> str:
    if routine == "ESSUBH" and table in ("CS", "LS", "NE"):
        return "ESSUBH_SITE_FAMILY"
    return f"{routine}_FAMILY"


def check_callers(family: str, tables, revision: str, work: Path) -> list[str]:
    """The variants of each table are the original's callers before and the family's now."""
    errors = []
    served = {v: t for t, _, variants in tables for v in variants}
    errors.extend(f"{family}: replaced implementation remains in the checkout: {path}"
                  for _, path, _ in tables if (ROOT / path).exists())
    if family in DISPATCH_FIELDS:
        # statements() caches parsing by path. Use a separate file for
        # each revision so the pilot and later batches see their own tables.
        before = default_rows(git_show(revision, "base/variant_defaults_mod.f90"), work, f"defaults-{revision}.f90")
        after = default_rows((ROOT / "base/variant_defaults_mod.f90").read_text(), work, "new_defaults.f90")
        pairs = [(field, {v: row[field] for v, row in before.items() if field in row},
                  {v: row[field] for v, row in after.items() if field in row}) for field in DISPATCH_FIELDS[family]]
    else:
        pairs = [(family, initializer_calls(revision, family), initializer_calls(None, family))]
    covered = set()
    for field, old, new in pairs:
        # A variant with an overloaded routine binds its own arity only.
        routine = re.split("_ARGS|_LEN", field)[0]
        replaced = {f"{routine}_{t}" for t, _, _ in tables}
        active = {v: t for v, t in served.items() if v in old}
        expected = {v: merged_symbol(routine, t) for v, t in active.items()}
        merged = {merged_symbol(routine, t) for t, _, _ in tables}
        covered.update(active)
        if {v: b for v, b in old.items() if b in replaced} != {v: f"{routine}_{t}" for v, t in active.items()}:
            errors.append(f"{field}: header variants differ from the pre-merge callers {old}")
        if {v: b for v, b in new.items() if b in merged} != expected:
            errors.append(f"{field}: current callers {new} differ from the header variants")
        kept_old = {v: b for v, b in old.items() if v not in active}
        kept_new = {v: b for v, b in new.items() if v not in active}
        if kept_old != kept_new:
            errors.append(f"{field}: bindings of variants outside the family changed: {kept_old} -> {kept_new}")
    if covered != set(served):
        errors.append(f"{family}: provenance variants without an original binding: {sorted(set(served) - covered)}")
    return errors


def resolve_flags(statements_: list[str], flags: dict[str, bool]) -> list[str]:
    """Project squeezed statements for fixed values of logical selector flags.

    An IF construct, or one-line IF, whose condition is a flag or its
    negation is replaced by the branch that runs. Other statements are kept.
    """
    def condition(text: str) -> bool | None:
        for name, value in flags.items():
            if text == name:
                return value
            if text == f".not.{name}":
                return not value
        return None

    result, index = [], 0
    while index < len(statements_):
        text = statements_[index]
        block = re.fullmatch(r"if\((.*)\)then", text)
        single = re.fullmatch(r"if\(([.\w]+)\)(.+)", text) if not block else None
        value = condition(block[1]) if block else condition(single[1]) if single else None
        if value is None:
            result.append(text)
            index += 1
            continue
        if single:
            if value:
                result.append(single[2])
            index += 1
            continue
        depth, middle, end = 0, None, None
        for scan in range(index + 1, len(statements_)):
            item = statements_[scan]
            if re.fullmatch(r"if\(.*\)then", item):
                depth += 1
            elif item == "endif":
                if depth == 0:
                    end = scan
                    break
                depth -= 1
            elif depth == 0 and (item == "else" or item.startswith("elseif(")):
                if item != "else":
                    raise ValueError(f"ELSE IF in a selector construct: {text}")
                middle = scan
        if end is None:
            raise ValueError(f"no END IF for {text}")
        chosen = (statements_[index + 1:middle if middle is not None else end] if value
                  else statements_[middle + 1:end] if middle is not None else [])
        result.extend(resolve_flags(chosen, flags))
        index = end + 1
    return result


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


def fmbiogrp_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "fmbiogrp_family_mod.f90", (ROOT / FAMILIES["FMBIOGRP"][0]).read_text())
    declared = {}
    for statement in module:
        if match := re.fullmatch(r"integer, parameter :: FMBIOGRP_(\w\w)\((MAXSP_\w\w)\) = (.*)", statement):
            declared[match[1]] = (match[2], squeeze(match[3]))
    for table, original, _ in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        extent = f"MAXSP_{table}"
        body = source[source.index(f"subroutine FMBIOGRP_{table}") + 1:
                      source.index(f"end subroutine FMBIOGRP_{table}")]
        if f"use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => {extent}" not in source or body[:3] != [
            "use FMPROP_MOD, only: BIOGRP", "implicit none", "include 'PRGPRM.f90'"
        ] or len(body) != 4:
            errors.append(f"FMBIOGRP_{table}: unexpected original initializer")
            continue
        match = re.fullmatch(r"BIOGRP\(1:MAXSP_TABLE\) = (\[integer ::.*\])", body[3])
        if match is None or declared.get(table) != (extent, squeeze(match[1])):
            errors.append(f"FMBIOGRP_{table}: native table differs from the original assignment (check 1)")

    # Verify the only executable assignment, including the bounds, and
    # every route to it. No original expression is evaluated at run time.
    expected = ["select case (CFG_VARIANTCD)"]
    for table, _, variants in tables:
        case = ",".join(f"'{variant}'" for variant in variants)
        expected += [f"case ({case})", f"call COPY_GROUPS(FMBIOGRP_{table})"]
    expected += ["case default", "call DISPATCH_UNBOUND('FMBIOGRP_FAMILY')", "end select"]
    start, end = module.index("subroutine FMBIOGRP_FAMILY"), module.index("end subroutine FMBIOGRP_FAMILY")
    expected = ["use VARCFG_MOD, only: CFG_VARIANTCD", "use DISPATCH_MOD, only: DISPATCH_UNBOUND",
                "implicit none", *expected, "contains", "subroutine COPY_GROUPS(TABLE)",
                "use FMPROP_MOD, only: BIOGRP", "implicit none", "integer, intent(in) :: TABLE(:)",
                "BIOGRP(1:size(TABLE)) = TABLE", "end subroutine COPY_GROUPS"]
    if list(map(squeeze, module[start + 1:end])) != list(map(squeeze, expected)):
        errors.append("FMBIOGRP: dispatch or copy statements differ from the original mapping (check 3)")
    return errors


def fmcblk_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "fmcblk_family_mod.f90", (ROOT / FAMILIES["FMCBLK"][0]).read_text())
    declared = {squeeze(s) for s in module if re.match(r"(integer|real), parameter ::", s)}
    expected = set()
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        body = source[source.index(f"subroutine FMCBLK_{table}") + 1:
                      source.index(f"end subroutine FMCBLK_{table}")]
        assignments = [squeeze(s) for s in body if not re.match(r"(use|implicit|include)\b", s)]
        group_name = f"FMCBLK_BIOGRP_{table}"
        if table != "BASE":
            extent = f"MAXSP_{table}"
            prefix = "BIOGRP(1:MAXSP_TABLE)="
            groups = assignments.pop(0)
            if f"use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => {extent}" not in source or not groups.startswith(prefix):
                errors.append(f"FMCBLK_{table}: unexpected BIOGRP extent or assignment")
            expected.add(f"integer,parameter::{group_name}({extent})={groups.removeprefix(prefix)}")

        # The year vector is the fastest dimension. Check each source
        # section's destination and reproduce the full region constructor.
        if len(assignments) not in (12, 24):
            errors.append(f"FMCBLK_{table}: unexpected number of carbon sections")
            continue
        args = [f"FMCBLK_FAPROP_R1_{table}"]
        for region in range(1, len(assignments) // 12 + 1):
            columns = []
            for index, statement in enumerate(assignments[12 * (region - 1):12 * region]):
                category, product, wood = (index % 3 + 1, (index // 3) % 2 + 1, index // 6 + 1)
                prefix = f"FAPROP({region},1:101,{category},{product},{wood})=[real::"
                if not statement.startswith(prefix) or not statement.endswith("]"):
                    errors.append(f"FMCBLK_{table}: unexpected carbon section {statement[:45]}")
                    continue
                values = statement[len(prefix):-1]
                if len(split_fields(values)) != 101:
                    errors.append(f"FMCBLK_{table}: expected 101 years in {prefix}")
                columns.append(values)
            name = f"FMCBLK_FAPROP_R{region}_{table}"
            expected.add(f"real,parameter::{name}(101,3,2,2)=reshape([real::{','.join(columns)}],[101,3,2,2])")
            if region == 2:
                args.append(f"REGION_2={name}")
        if table != "BASE":
            args.append(f"GROUPS={group_name}")
        cases.append("case (" + ",".join(f"'{v}'" for v in variants) + ")")
        cases.append("call COPY_FIRE_TABLES(" + ",".join(args) + ")")

    if declared != expected:
        names = sorted({s.split("(", 1)[0].split("::")[-1] for s in expected ^ declared})
        errors.append(f"FMCBLK: tables differ from the original literal text (check 1): {', '.join(names)}")
    start, end = module.index("subroutine FMCBLK_FAMILY"), module.index("end subroutine FMCBLK_FAMILY")
    body = ["use VARCFG_MOD, only: CFG_VARIANTCD", "use DISPATCH_MOD, only: DISPATCH_UNBOUND",
            "implicit none", *cases, "case default", "call DISPATCH_UNBOUND('FMCBLK_FAMILY')", "end select",
            "contains", "subroutine COPY_FIRE_TABLES(REGION_1, REGION_2, GROUPS)", "use FMPROP_MOD, only: FAPROP, BIOGRP",
            "implicit none", "real, intent(in) :: REGION_1(101,3,2,2)",
            "real, optional, intent(in) :: REGION_2(101,3,2,2)", "integer, optional, intent(in) :: GROUPS(:)",
            "if (present(GROUPS)) BIOGRP(1:size(GROUPS)) = GROUPS", "FAPROP(1,:,:,:,:) = REGION_1",
            "if (present(REGION_2)) FAPROP(2,:,:,:,:) = REGION_2", "end subroutine COPY_FIRE_TABLES"]
    if list(map(squeeze, module[start + 1:end])) != list(map(squeeze, body)):
        errors.append("FMCBLK: dispatch or copy statements differ from the original mapping (check 3)")
    return errors


def esblkd_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "esblkd_family_mod.f90", (ROOT / FAMILIES["ESBLKD"][0]).read_text())
    shared = {
        "JOREGT": ("ESBLKD_REPORT_UNIT", "integer"),
        "ESS0": ("ESBLKD_SEED", "double precision"),
        "ESSS": ("ESBLKD_RESET_SEED", "real"),
    }
    shapes = {"XPREP": "4,5", "CPRE": "4,10", "DPRE": "4,10", "FPRE": "4,10", "SPEHAB": "5,4",
              "CHAB": "16,10", "DHAB": "16,10", "FHAB": "16,10"}
    declared = {}
    for statement in module:
        if match := re.fullmatch(r"(integer|double precision|real), parameter :: (\w+)(?:\(([^)]+)\))? = (.*)",
                                 statement):
            declared[match[2]] = (match[1], match[3], squeeze(match[4]))
    body = module[module.index("subroutine SET_DEFAULTS(FULL_ESTABLISHMENT)") + 1:
                  module.index("end subroutine SET_DEFAULTS")]
    executable = [s for s in body if not re.match(r"(use|implicit|logical)\b", s)]
    cutoff = executable.index("if (.not. FULL_ESTABLISHMENT) return")
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        original_body = source[source.index(f"subroutine ESBLKD_{table}") + 1:
                               source.index(f"end subroutine ESBLKD_{table}")]
        original_logic = [squeeze(s) for s in original_body if not re.match(r"(use|implicit|include)\b", s)]
        group = ",".join(f"'{v}'" for v in variants)
        full = table == "ESTB"
        cases += [f"case ({group})", f"call SET_DEFAULTS({'.true.' if full else '.false.'})"]
        values = {}
        next_column = {}
        expected = []
        for statement in original_logic:
            target, value = statement.split("=", 1)
            if target in shared:
                name, kind = shared[target]
                if declared.get(name) != (kind, None, value):
                    errors.append(f"ESBLKD_{table}: changed scalar value or kind for {target}")
                expected.append(f"{target} = {name}")
                continue
            # Rebuild whole habitat tables from consecutive two-column
            # slices. The source's SPREAD expressions keep their spelling.
            name = target.split("(", 1)[0]
            prefix, suffix = "reshape([real::", f"],shape({target}))"
            assert value.startswith(prefix) and value.endswith(suffix), statement
            if name != target:
                columns = re.fullmatch(r"[CDF]HAB\(1:16,(\d+):(\d+)\)", target)
                first, last = map(int, columns.groups())
                assert first == next_column.get(name, 1) and last == first + 1, statement
                next_column[name] = last + 1
            if name not in values:
                expected.append(f"{name} = ESBLKD_{name}_ESTB")
                values[name] = []
            values[name].append(value[len(prefix):-len(suffix)])
        assert all(column == 11 for column in next_column.values())
        for name, sections in values.items():
            shape = shapes[name]
            value = f"reshape([real::{','.join(sections)}],[{shape}])"
            if declared.get(f"ESBLKD_{name}_ESTB") != ("real", shape, value):
                errors.append(f"ESBLKD_{table}: wrong literal text, kind or shape for {name} (check 1)")
        assignments = executable[:cutoff] + (executable[cutoff + 1:] if full else [])
        if expected != assignments:
            errors.append(f"ESBLKD_{table}: assignment order or destination differs from the original (check 3)")
    cases += ["case default", "call DISPATCH_UNBOUND('ESBLKD_FAMILY')", "end select"]
    begin, end = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:end + 1])) != list(map(squeeze, cases)):
        errors.append("ESBLKD: the select case does not match the original callers (check 3)")
    return errors



def esmsgs_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "esmsgs_family_mod.f90", (ROOT / FAMILIES["ESMSGS"][0]).read_text())
    formats = {}
    for statement in module:
        if match := re.fullmatch(r"character\(len=\*\), parameter :: (ESMSGS_\w+) = (.*)", statement):
            # The format's slashes may be inside a string. Split the
            # concatenation only outside the quoted format pieces.
            parts = re.split(r'("[^"]*")', match[2])
            pieces = []
            for part in parts:
                if part.startswith('"'):
                    pieces.append(part[1:-1])
                elif part.strip().startswith("ESMSGS_HEADING"):
                    assert squeeze(part) == "ESMSGS_HEADING//", statement
                    pieces.append(formats["ESMSGS_HEADING"])
                else:
                    assert squeeze(part) in ("", "//"), statement
            formats[match[1]] = "".join(pieces)
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        original_format, = [squeeze(s).removeprefix("format") for s in source if s.startswith("format(")]
        begin = next(i for i, s in enumerate(source) if s.startswith(f"subroutine ESMSGS_{table}"))
        end = source.index(f"end subroutine ESMSGS_{table}")
        actual = [squeeze(s) for s in source[begin + 1:end] if not s.startswith("format(")]
        if actual != ["implicitnone", "integer::JOREGT", "write(JOREGT,100)", "return"]:
            errors.append(f"ESMSGS_{table}: unexpected original report logic")
        if formats.get(f"ESMSGS_{table}") != original_format:
            errors.append(f"ESMSGS_{table}: format descriptors or literal text changed (check 1)")
        group = ",".join(f"'{v}'" for v in variants)
        cases += [f"case ({group})", f"call WRITE_HABITAT_GROUPS(ESMSGS_{table})"]
    cases += ["case default", "call DISPATCH_UNBOUND('ESMSGS_FAMILY')", "end select"]
    start = module.index("subroutine ESMSGS_FAMILY(JOREGT)") + 1
    end = module.index("end subroutine ESMSGS_FAMILY")
    body = ["use VARCFG_MOD, only: CFG_VARIANTCD", "use DISPATCH_MOD, only: DISPATCH_UNBOUND",
            "implicit none", "integer :: JOREGT", *cases, "contains",
            "subroutine WRITE_HABITAT_GROUPS(REPORT_FORMAT)", "implicit none",
            "character(len=*), intent(in) :: REPORT_FORMAT", "write(JOREGT,REPORT_FORMAT)",
            "end subroutine WRITE_HABITAT_GROUPS"]
    if list(map(squeeze, module[start:end])) != list(map(squeeze, body)):
        errors.append("ESMSGS: dispatch or report logic differs from the original (check 3)")
    return errors


def esmsgs_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [git_show(revision, original) for _, original, _ in tables]
    imports = "\n".join(f"  use ESMSGS_{table}_MOD, only: ESMSGS_{table}" for table, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(ESMSGS_{table}, '{variant}')"
                      for table, _, variants in tables for variant in variants)
    driver = f"""\
program CHECK_ESMSGS
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use ESMSGS_FAMILY_MOD, only: ESMSGS_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0
  character(len=:), allocatable :: UNBOUND_OUTPUT

{calls}
  CFG_VARIANTCD = '??'
  UNBOUND_OUTPUT = REPORT(ESMSGS_FAMILY, .true.)
  if (len(UNBOUND_OUTPUT) /= 0 .or. UNBOUND_CALLS /= 1) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'ESMSGS report calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine COMPARE(OLD, VARIANT)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    character(len=:), allocatable :: BEFORE, AFTER
    logical :: FIXED
    integer :: TEST

    CFG_VARIANTCD = VARIANT
    do TEST = 1, 2
      FIXED = TEST == 1
      BEFORE = REPORT(OLD, FIXED)
      AFTER = REPORT(ESMSGS_FAMILY, FIXED)
      CALLS = CALLS + 1
      if (len(BEFORE) /= len(AFTER) .or. BEFORE /= AFTER) then
        print *, 'ESMSGS ', VARIANT, ': report bytes differ'
        FAILED = FAILED + 1
      end if
    end do
  end subroutine COMPARE

  function REPORT(WRITER, FIXED) result(BYTES)
    external :: WRITER
    logical, intent(in) :: FIXED
    character(len=:), allocatable :: BYTES
    integer :: UNIT, ORIGINAL, LENGTH

    ! Check the ordinary report unit and a NEWUNIT connection, then
    ! compare the stream bytes so blank lines and spaces are counted.
    if (FIXED) then
      UNIT = 17
      open(unit=UNIT, file='report.txt', status='replace', form='formatted')
    else
      open(newunit=UNIT, file='report.txt', status='replace', form='formatted')
    end if
    ORIGINAL = UNIT
    call WRITER(UNIT)
    if (UNIT /= ORIGINAL) FAILED = FAILED + 1
    close(ORIGINAL)
    open(newunit=UNIT, file='report.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: BYTES)
    if (LENGTH > 0) read(UNIT) BYTES
    close(UNIT, status='delete')
  end function REPORT

end program CHECK_ESMSGS
"""
    return sources, driver



def esfixh_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "esfixh_family_mod.f90", (ROOT / FAMILIES["ESFIXH"][0]).read_text())
    values = {"LOW_HEIGHT": "0.5", "HIGH_HEIGHT": "5.0"}
    declaration = "real,parameter::" + ",".join(f"{name}={value}" for name, value in values.items())
    if declaration not in map(squeeze, module):
        errors.append("ESFIXH: changed fixed height literal or kind (check 1)")
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        start = next(i for i, s in enumerate(source) if s.startswith(f"subroutine ESFIXH_{table}"))
        end = source.index(f"end subroutine ESFIXH_{table}")
        body = list(map(squeeze, source[start + 1:end]))
        if (body[:5] != ["implicitnone", "integer::I", "real::PN,HHT", "PN=0.0", "selectcase(I)"]
                or len(body) != 11 or body[-2:] != ["endselect", "return"]):
            errors.append(f"ESFIXH_{table}: changed original control flow")
            continue
        case = ",".join(f"'{v}'" for v in variants)
        cases += [f"case ({case})", "select case (I)"]
        for name, (species, height) in zip(values, (body[5:7], body[7:9]), strict=True):
            if not re.fullmatch(r"case\(\d+(?:,\d+)*\)", species) or height != f"HHT={values[name]}":
                errors.append(f"ESFIXH_{table}: unexpected original case {species} or {height}")
            cases += [species, f"HEIGHT = {name}"]
        cases.append("end select")
    cases += ["case default", "call DISPATCH_UNBOUND('ESFIXH_FAMILY')", "return", "end select"]
    first = next(i for i, s in enumerate(module) if s.startswith("subroutine ESFIXH_FAMILY"))
    end = module.index("end subroutine ESFIXH_FAMILY")
    expected = ["use VARCFG_MOD, only: CFG_VARIANTCD", "use DISPATCH_MOD, only: DISPATCH_UNBOUND",
                "implicit none", "integer :: I", "real :: PN,HHT,HEIGHT", "HEIGHT = 0.0", *cases,
                "PN = 0.0", "if (HEIGHT.gt.0.0) HHT = HEIGHT"]
    if list(map(squeeze, module[first + 1:end])) != list(map(squeeze, expected)):
        errors.append("ESFIXH: changed species cases or fixed-height assignments (check 3)")
    return errors


def esfixh_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [git_show(revision, original) for _, original, _ in tables]
    imports = "\n".join(f"  use ESFIXH_{table}_MOD, only: ESFIXH_{table}" for table, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(ESFIXH_{table}, '{variant}', MAXSP_{variant})"
                      for table, _, variants in tables for variant in variants)
    driver = f"""\
program CHECK_ESFIXH
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use ESFIXH_FAMILY_MOD, only: ESFIXH_FAMILY
  use NATIVE_EXTENTS_MOD, only: MAXSP_CI, MAXSP_IE
{imports}
  implicit none
  integer :: SPECIES, CALLS = 0, FAILED = 0
  real :: PN, HHT

{calls}
  CFG_VARIANTCD = '??'
  SPECIES = 13
  PN = -3.5
  HHT = -2.25
  call ESFIXH_FAMILY(SPECIES,PN,HHT)
  if (UNBOUND_CALLS /= 1 .or. SPECIES /= 13 .or. PN /= -3.5 .or. HHT /= -2.25) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'ESFIXH species calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    integer :: I, I_OLD, I_NEW
    real :: P_OLD, P_NEW, H_OLD, H_NEW

    CFG_VARIANTCD = VARIANT
    ! Include every native index, plus unknown indices on either end.
    ! For an unmatched species, PN must be reset and HHT kept verbatim.
    do I = -1, NATIVE_SPECIES + 1
      I_OLD = I
      I_NEW = I
      P_OLD = -3.5
      P_NEW = P_OLD
      H_OLD = -2.25
      H_NEW = H_OLD
      call OLD(I_OLD,P_OLD,H_OLD)
      call ESFIXH_FAMILY(I_NEW,P_NEW,H_NEW)
      CALLS = CALLS + 1
      if (I_OLD /= I_NEW .or. transfer(P_OLD, 0) /= transfer(P_NEW, 0) .or. &
          transfer(H_OLD, 0) /= transfer(H_NEW, 0)) then
        print *, 'ESFIXH ', VARIANT, I, ': returned arguments differ'
        FAILED = FAILED + 1
      end if
    end do
  end subroutine COMPARE

end program CHECK_ESFIXH
"""
    return sources, driver



def esgent_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "esgent_family_mod.f90", (ROOT / FAMILIES["ESGENT"][0]).read_text())
    worker = module[module.index("subroutine GROW_REGENERATED_TREES(DG_FROM_DIAMETER, RESET_DIAMETER)") + 1:
                    module.index("end subroutine GROW_REGENERATED_TREES")]
    worker = list(map(squeeze, worker))
    worker.remove("logical,intent(in)::DG_FROM_DIAMETER,RESET_DIAMETER")
    worker[worker.index("integer::I,N")] = "integer::ITRNIN,I,N"
    choose_dg = worker.index("if(DG_FROM_DIAMETER)then")
    dbh_dg = "DG(I)=DBH(I)*(HT(I)/HTEMP)"
    scale_dg = "DG(I)=DG(I)*(HT(I)/HTEMP)"
    assert worker[choose_dg:choose_dg + 5] == ["if(DG_FROM_DIAMETER)then", dbh_dg, "else", scale_dg, "endif"]
    cap = worker.index("if(RESET_DIAMETER)DBH(I)=2.95")
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        begin = next(i for i, s in enumerate(source) if s.startswith(f"subroutine ESGENT_{table}"))
        end = source.index(f"end subroutine ESGENT_{table}")
        expected = list(map(squeeze, source[begin + 1:end]))
        diameter_dg, reset = table == "STRP", table == "ESTB"
        projected = (worker[:choose_dg] + [dbh_dg if diameter_dg else scale_dg] + worker[choose_dg + 5:cap]
                     + (["DBH(I)=2.95"] if reset else []) + worker[cap + 1:])
        if projected != expected:
            errors.append(f"ESGENT_{table}: projected statements differ from the original (checks 1 and 3)")
        group = ",".join(f"'{v}'" for v in variants)
        dg_arg = ".true." if diameter_dg else ".false."
        dbh_arg = ".true." if reset else ".false."
        cases += [f"case ({group})",
                  f"call GROW_REGENERATED_TREES(DG_FROM_DIAMETER={dg_arg}, RESET_DIAMETER={dbh_arg})"]
    cases += ["case default", "call DISPATCH_UNBOUND('ESGENT_FAMILY')", "end select"]
    start, end = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[start:end + 1])) != list(map(squeeze, cases)):
        errors.append("ESGENT: changed variant dispatch (check 3)")
    return errors


ESGENT_FIXTURES = """\
module CALL_ORDER_MOD
  implicit none
  logical :: DEBUG_ON
  integer :: CALL_ORDER
end module CALL_ORDER_MOD

module DBCHK_MOD
  use CALL_ORDER_MOD, only: DEBUG_ON, CALL_ORDER
  implicit none
contains
  subroutine DBCHK(DEBUG, NAME, NUMBER, CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: NUMBER, CYCLE
    if (NAME /= 'ESGENT' .or. NUMBER /= 6 .or. CYCLE /= 1) error stop 2
    CALL_ORDER = CALL_ORDER * 10 + 1
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module SPESRT_MOD
  use CALL_ORDER_MOD, only: CALL_ORDER
  use CONTRL_MOD, only: IREC1, ITRN
  implicit none
contains
  subroutine SPESRT
    if (IREC1 /= ITRN) error stop 3
    CALL_ORDER = CALL_ORDER * 10 + 2
  end subroutine SPESRT
end module SPESRT_MOD

module REGENT_MOD
  use CALL_ORDER_MOD, only: CALL_ORDER
  implicit none
contains
  subroutine REGENT(ESTABLISHMENT, START)
    logical :: ESTABLISHMENT
    integer :: START
    if (.not. ESTABLISHMENT .or. START /= 2) error stop 4
    CALL_ORDER = CALL_ORDER * 10 + 3
  end subroutine REGENT
end module REGENT_MOD
"""


def esgent_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [ESGENT_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use ESGENT_{table}_MOD, only: ESGENT_{table}" for table, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(ESGENT_{table}, '{v}', MAXSP_{v})"
                      for table, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_ESGENT
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use ESGENT_FAMILY_MOD, only: ESGENT_FAMILY
  use NATIVE_EXTENTS_MOD
  use ARRAYS_MOD, only: DBH, DG, HT, HTG, IMC, ISP, PROB, WK4
  use ESCOMN_MOD, only: HHTMAX, SUMPI, SUMPX
  use CONTRL_MOD, only: ICYC, IREC1, ITRN, JOSTND
  use CALL_ORDER_MOD, only: DEBUG_ON, CALL_ORDER
{imports}
  implicit none
  integer :: CALLS = 0, TREES = 0, FAILED = 0, START

{calls}
  CFG_VARIANTCD = '??'
  CALL_ORDER = 0
  START = 2
  call ESGENT_FAMILY(START)
  if (UNBOUND_CALLS /= 1 .or. CALL_ORDER /= 0 .or. START /= 2) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', 'ESGENT calls ', CALLS, ' trees ', TREES, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RESET_TREE_LIST(NATIVE_SPECIES)
    integer, intent(in) :: NATIVE_SPECIES
    integer :: FIRST, SPECIES

    ! The input deck to the worker is set after the collaborators would
    ! provide the sort and height increments. The fixtures check their
    ! call order and arguments. Program parity uses the actual routines.
    ICYC = 1
    IREC1 = -1
    ITRN = 1 + 4 * NATIVE_SPECIES
    CALL_ORDER = 0
    DBH = 1.875; DG = 0.075; HT = -3.5; HTG = -3.25; WK4 = -1.0
    IMC = -1; ISP = 0; PROB = 0.125
    HHTMAX = 9.0; SUMPI = 0.125; SUMPX = 0.25
    do SPECIES = 1, NATIVE_SPECIES
      FIRST = 2 + 4 * (SPECIES - 1)
      ISP(FIRST:FIRST+3) = SPECIES
      ! Seedlings below and above breast height, a full cycle, and a
      ! capped tree with partial-cycle DG. Every species gets all four.
      HT(FIRST:FIRST+3) = [2.0, 5.0, 7.0, 8.875]
      HTG(FIRST:FIRST+3) = [0.25, 1.0, 0.5, 1.25]
      WK4(FIRST:FIRST+3) = [0.5, 0.75, 1.0, 0.5]
      IMC(FIRST:FIRST+3) = [1, 1, 0, 1]
    end do
  end subroutine RESET_TREE_LIST

  subroutine RUN(GROW, NATIVE_SPECIES, BITS, REPORT)
    external :: GROW
    integer, intent(in) :: NATIVE_SPECIES
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT
    integer :: FIRST, LENGTH, UNIT

    call RESET_TREE_LIST(NATIVE_SPECIES)
    FIRST = 2
    open(newunit=JOSTND, file='report.txt', status='replace', form='formatted')
    UNIT = JOSTND
    call GROW(FIRST)
    BITS = [FIRST, IREC1, ITRN, ICYC, merge(1, 0, JOSTND == UNIT), CALL_ORDER, &
            ISP, IMC, transfer(DBH, [0]), transfer(DG, [0]), transfer(HT, [0]), transfer(HTG, [0]), &
            transfer(PROB, [0]), transfer(WK4, [0]), transfer(HHTMAX, [0]), &
            transfer(SUMPI, [0]), transfer(SUMPX, [0])]
    if (CALL_ORDER /= 123) FAILED = FAILED + 1
    close(UNIT)
    open(newunit=UNIT, file='report.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: REPORT)
    if (LENGTH > 0) read(UNIT) REPORT
    close(UNIT, status='delete')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    integer :: TEST

    CFG_VARIANTCD = VARIANT
    do TEST = 1, 2
      DEBUG_ON = TEST == 2
      call RUN(OLD,NATIVE_SPECIES,OLD_BITS,OLD_REPORT)
      call RUN(ESGENT_FAMILY,NATIVE_SPECIES,NEW_BITS,NEW_REPORT)
      CALLS = CALLS + 1
      TREES = TREES + ITRN - 1
      if (any(OLD_BITS /= NEW_BITS) .or. len(OLD_REPORT) /= len(NEW_REPORT) .or. OLD_REPORT /= NEW_REPORT) then
        print *, 'ESGENT ', VARIANT, ': state or diagnostic report differs'
        FAILED = FAILED + 1
      end if
    end do
  end subroutine COMPARE

end program CHECK_ESGENT
"""
    return sources, driver



def esout_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "esout_family_mod.f90", (ROOT / FAMILIES["ESOUT"][0]).read_text())
    delays = {"ESTB": "100", "STRP": "1"}
    declaration = "integer,parameter::" + ",".join(f"ESOUT_RETRY_DELAY_{t}={n}" for t, n in delays.items())
    if declaration not in map(squeeze, module):
        errors.append("ESOUT: changed retry delay literal or kind (check 1)")
    start, end = (module.index("subroutine COPY_ESTABLISHMENT_REPORT(OMIT_BLANK_ITEM, RETRY_DELAY)") + 1,
                  module.index("end subroutine COPY_ESTABLISHMENT_REPORT"))
    worker = list(map(squeeze, module[start:end]))
    worker.remove("logical,intent(in)::OMIT_BLANK_ITEM")
    worker.remove("integer,intent(in)::RETRY_DELAY")
    worker[worker.index("logical::LL")] = "logical::LFG,LL"
    blank = worker.index("if(RECORD.ne.' '.or..not.OMIT_BLANK_ITEM)then")
    assert worker[blank + 2:blank + 5] == ["else", "write(JOSTND,20)", "endif"]
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        begin = next(i for i, s in enumerate(source) if s.startswith(f"subroutine ESOUT_{table}"))
        end = source.index(f"end subroutine ESOUT_{table}")
        expected = list(map(squeeze, source[begin + 1:end]))
        projected = worker.copy()
        projected[projected.index("callSLEEP(RETRY_DELAY)")] = f"callSLEEP({delays[table]})"
        if table == "ESTB":
            projected[blank] = "if(RECORD.ne.' ')then"
        else:
            projected[blank:blank + 5] = [worker[blank + 1]]
        if projected != expected:
            errors.append(f"ESOUT_{table}: projected statements differ from the original (checks 1 and 3)")
        group = ",".join(f"'{v}'" for v in variants)
        omit = ".true." if table == "ESTB" else ".false."
        cases += [f"case ({group})",
                  f"call COPY_ESTABLISHMENT_REPORT(OMIT_BLANK_ITEM={omit}, RETRY_DELAY=ESOUT_RETRY_DELAY_{table})"]
    cases += ["case default", "call DISPATCH_UNBOUND('ESOUT_FAMILY')", "end select"]
    start, end = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[start:end + 1])) != list(map(squeeze, cases)):
        errors.append("ESOUT: changed variant dispatch (check 3)")
    return errors


ESOUT_FIXTURES = """\
module ESOUT_CLOSE_FIXTURE
  implicit none
  integer :: FORCED_FAILURES, ATTEMPTS, DELAY_SECONDS
contains
  subroutine TRY_DELETE(UNIT, ISTAT)
    integer, intent(in) :: UNIT
    integer, intent(out) :: ISTAT
    ATTEMPTS = ATTEMPTS + 1
    if (ATTEMPTS <= FORCED_FAILURES) then
      ISTAT = 1
    else
      close(UNIT, status='delete', iostat=ISTAT)
    end if
  end subroutine TRY_DELETE

  subroutine SLEEP(SECONDS)
    integer, intent(in) :: SECONDS
    DELAY_SECONDS = DELAY_SECONDS + SECONDS
  end subroutine SLEEP
end module ESOUT_CLOSE_FIXTURE
"""


def esout_test_io(source: str) -> str:
    """Control CLOSE errors and record delays without sleeping in the probe."""
    original_use = "use ISTLNB_MOD, only: ISTLNB"
    assert source.count(original_use) == 1
    # Keep line numbers aligned with the family source for the gcov report.
    source = source.replace(original_use, f"{original_use}; use ESOUT_CLOSE_FIXTURE, only: TRY_DELETE, SLEEP")
    source, count = re.subn(r'close \(JOREGT, STATUS = "DELETE",IOSTAT = ISTAT\)',
                            'call TRY_DELETE(JOREGT,ISTAT)', source)
    assert count == 2
    return source


def esout_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [ESOUT_FIXTURES, *(esout_test_io(git_show(revision, original)) for _, original, _ in tables)]
    imports = "\n".join(f"  use ESOUT_{table}_MOD, only: ESOUT_{table}" for table, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(ESOUT_{table}, '{v}')" for table, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_ESOUT
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use ESOUT_FAMILY_MOD, only: ESOUT_FAMILY
  use ESHAP_MOD, only: IPRINT, JOREGT
  use CONTRL_MOD, only: JOSTND
  use ESOUT_CLOSE_FIXTURE, only: FORCED_FAILURES, ATTEMPTS, DELAY_SECONDS
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0
  logical :: LFG

{calls}
  CFG_VARIANTCD = '??'
  ATTEMPTS = 0
  LFG = .false.
  call ESOUT_FAMILY(LFG)
  if (UNBOUND_CALLS /= 1 .or. ATTEMPTS /= 0 .or. LFG) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'ESOUT calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(COPY_REPORT, TEST, IMAGE, REPORT)
    external :: COPY_REPORT
    integer, intent(in) :: TEST
    integer, intent(out) :: IMAGE(7)
    character(len=:), allocatable, intent(out) :: REPORT
    integer :: ORIGINAL_IN, ORIGINAL_OUT, UNIT, LENGTH
    logical :: PRINTED, STILL_OPEN, FILE_EXISTS

    ! Exercise each guard, an empty report, full and blank records, a
    ! prior heading, a successful retry and the five-retry limit.
    IPRINT = 1
    if (TEST == 1) IPRINT = 0
    JOSTND = 18
    JOREGT = 17
    if (TEST == 2) JOREGT = JOSTND
    ORIGINAL_IN = JOREGT
    ORIGINAL_OUT = JOSTND
    open(unit=JOSTND, file='report.txt', status='replace', form='formatted')
    if (TEST /= 2 .and. TEST /= 3) then
      open(unit=JOREGT, file='regen.txt', status='replace', form='formatted')
      if (TEST /= 4) then
        write(JOREGT,'(a)') 'first  ', ' ', '  trailing blanks  ', repeat('x',132)
      end if
    end if
    PRINTED = TEST == 6
    FORCED_FAILURES = 0
    if (TEST == 7) FORCED_FAILURES = 2
    if (TEST == 8) FORCED_FAILURES = 99
    ATTEMPTS = 0
    DELAY_SECONDS = 0
    call COPY_REPORT(PRINTED)
    inquire(unit=ORIGINAL_IN, opened=STILL_OPEN)
    inquire(file='regen.txt', exist=FILE_EXISTS)
    IMAGE = [merge(1,0,PRINTED), merge(1,0,STILL_OPEN), merge(1,0,FILE_EXISTS), &
             ATTEMPTS, DELAY_SECONDS, JOREGT, JOSTND]
    if (STILL_OPEN .and. ORIGINAL_IN /= ORIGINAL_OUT) close(ORIGINAL_IN, status='delete')
    close(ORIGINAL_OUT)
    open(newunit=UNIT, file='report.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: REPORT)
    if (LENGTH > 0) read(UNIT) REPORT
    close(UNIT, status='delete')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer :: TEST, OLD_STATE(7), NEW_STATE(7)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT

    CFG_VARIANTCD = VARIANT
    do TEST = 1, 8
      call RUN(OLD,TEST,OLD_STATE,OLD_REPORT)
      call RUN(ESOUT_FAMILY,TEST,NEW_STATE,NEW_REPORT)
      CALLS = CALLS + 1
      if (any(OLD_STATE /= NEW_STATE) .or. len(OLD_REPORT) /= len(NEW_REPORT) .or. OLD_REPORT /= NEW_REPORT) then
        print *, 'ESOUT ', VARIANT, TEST, ': file state, retries or report bytes differ'
        FAILED = FAILED + 1
      end if
    end do
  end subroutine COMPARE

end program CHECK_ESOUT
"""
    return sources, driver



def esinit_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "esinit_family_mod.f90", (ROOT / FAMILIES["ESINIT"][0]).read_text())
    declarations = list(map(squeeze, module))
    fixed = ["real,parameter::ESINIT_STOADJ_ESTB=1.0,ESINIT_STOADJ_CI=0.0,ESINIT_STOADJ_STRP=0.0",
             "integer,parameter::ESINIT_DELAY_USFS=100,ESINIT_DELAY_STRP=1",
             "useESHAP2_MOD,only:NSTK=>SUMPRB_INT", "character(len=256)::FULL_NAME",
             "character(len=255)::STRP_NAME", "integer::STRP_NSTK", "real::STRP_SUMPRB",
             "equivalence(STRP_NSTK,STRP_SUMPRB)"]
    if not all(statement in declarations for statement in fixed):
        errors.append("ESINIT: initial values, buffer lengths or stocking word changed (check 1)")
    begin = module.index("do I = 1,CFG_MAXSP")
    end = module.index("end subroutine INIT_ESTABLISHMENT")
    worker = list(map(squeeze, module[begin:end]))
    begin = next(i for i, s in enumerate(module) if s.startswith("subroutine ESEZCR_FAMILY"))
    end = module.index("end subroutine ESEZCR_FAMILY")
    entry = list(map(squeeze, module[begin + 1:end]))
    prefix = ["useESHAP_MOD,only:INADV", "implicitnone", "integer::JSTND", "logical::LKECHO"]
    if entry[:4] != prefix:
        errors.append("ESINIT: the ESEZCR interface or imported state changed")
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        begin = source.index("do I = 1,CFG_MAXSP")
        entry_start = next(i for i, s in enumerate(source) if s.startswith(f"entry ESEZCR_{table}"))
        end = source.index(f"end subroutine ESINIT_{table}")
        if list(map(squeeze, source[entry_start + 1:end])) != entry[4:]:
            errors.append(f"ESEZCR_{table}: entry statements changed (check 3)")
        full, strp = table == "ESTB", table == "STRP"
        flag = ".true." if full else ".false."
        buffer = "STRP_NSTK,STRP_NAME" if strp else "NSTK,FULL_NAME"
        delay = "STRP" if strp else "USFS"
        case = ",".join(f"'{v}'" for v in variants)
        cases += [f"case ({case})",
                  f"call INIT_ESTABLISHMENT({buffer},ESINIT_STOADJ_{table},{flag},{flag},ESINIT_DELAY_{delay})"]
        projected = [s.replace("INITIAL_STOADJ", "1.0" if full else "0.0")
                     .replace("FULL_ESTABLISHMENT", flag).replace("RETRY_DELAY", "1" if strp else "100")
                     for s in worker]
        open_guard = projected.index("if(REOPEN_REPORT.or..not.LTEMP)then")
        if full:
            del projected[open_guard]
            assert projected.pop() == "endif"
        else:
            projected[open_guard] = "if(.not.LTEMP)then"
        projected.append("return")
        if list(map(squeeze, source[begin:entry_start])) != projected:
            errors.append(f"ESINIT_{table}: projected statements differ from the original (checks 1 and 3)")
    cases += ["case default", "call DISPATCH_UNBOUND('ESINIT_FAMILY')", "end select"]
    start, end = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[start:end + 1])) != list(map(squeeze, cases)):
        errors.append("ESINIT: changed variant dispatch (check 3)")
    return errors


ESINIT_FIXTURES = """\
module MYOPEN_MOD
  implicit none
  integer :: FORCED_FAILURES, ATTEMPTS, DELAY_SECONDS, PATH_LENGTH
  character(len=256) :: REPORT_PATH
contains
  subroutine MYOPEN(UNIT, NAME, A, B, C, D, E, F, KODE)
    integer, intent(in) :: UNIT, A, B, C, D, E, F
    character(len=*), intent(in) :: NAME
    integer, intent(out) :: KODE
    if (UNIT /= 17 .or. any([A,B,C,D,E,F] /= [1,133,0,1,1,0])) error stop 2
    PATH_LENGTH = len(NAME)
    REPORT_PATH = NAME
    ATTEMPTS = ATTEMPTS + 1
    KODE = merge(1, 0, ATTEMPTS <= FORCED_FAILURES)
  end subroutine MYOPEN

  subroutine SLEEP(SECONDS)
    integer, intent(in) :: SECONDS
    DELAY_SECONDS = DELAY_SECONDS + SECONDS
  end subroutine SLEEP
end module MYOPEN_MOD
"""


def esinit_test_io(source: str) -> str:
    """Record the requested retry delay without making the probe sleep."""
    assert source.count("use MYOPEN_MOD, only: MYOPEN") == 1
    return source.replace("use MYOPEN_MOD, only: MYOPEN", "use MYOPEN_MOD, only: MYOPEN, SLEEP")


def esinit_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [ESINIT_FIXTURES, *(esinit_test_io(git_show(revision, original)) for _, original, _ in tables)]
    imports = "\n".join(f"  use ESINIT_{t}_MOD, only: ESINIT_{t}, ESEZCR_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(ESINIT_{t}, ESEZCR_{t}, '{v}', MAXSP_{v})"
                      for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_ESINIT
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use ESINIT_FAMILY_MOD, only: ESINIT_FAMILY, ESEZCR_FAMILY
  use NATIVE_EXTENTS_MOD
  use ESRANN_MOD, only: ESS0, ESSS
  use ESHAP_MOD, only: LAUTAL, LINGRW, LSPRUT, IBLK, IDSDAT, INADV, IPINFO, IPRINT, ITRNRM, &
       &IYRLRM, JOREGT, KDTOLD, LOAD, MINREP, NPTIDS, NTALLY, CONFID, STOADJ, THRES1, THRES2, &
       &XTES, HTADJ, XESMLT
  use ESHAP2_MOD, only: NSTK => SUMPRB_INT
  use ESWSBW_MOD, only: NBWHST
  use CONTRL_MOD, only: KWDFIL
  use MYOPEN_MOD, only: FORCED_FAILURES, ATTEMPTS, DELAY_SECONDS, PATH_LENGTH, REPORT_PATH
{imports}
  implicit none
  integer :: CALLS = 0, ENTRY_CALLS = 0, FAILED = 0

{calls}
  CFG_VARIANTCD = '??'
  ATTEMPTS = 0
  call ESINIT_FAMILY()
  if (UNBOUND_CALLS /= 1 .or. ATTEMPTS /= 0) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', 'ESINIT calls ', CALLS, ' ESEZCR calls ', ENTRY_CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(INIT, TEST, BITS, NAME)
    external :: INIT
    integer, intent(in) :: TEST
    integer, allocatable, intent(out) :: BITS(:)
    character(len=256), intent(out) :: NAME
    logical :: CONNECTED

    ! Use sentinels in the inactive species slots and shared stocking
    ! word, and choose a path long enough to distinguish the two buffers.
    HTADJ = -0.25; XESMLT = -1.25
    ITRNRM = -77; NSTK = -77; NBWHST = -77; STOADJ = -0.25; CONFID = -0.25
    LINGRW = .false.; LAUTAL = .true.; LSPRUT = .false.
    IPRINT = -77; INADV = -77; LOAD = -77; IBLK = -77; MINREP = -77
    KDTOLD = -77; IPINFO = -77; NTALLY = -77; IDSDAT = -77; IYRLRM = -77
    XTES = -0.25; THRES1 = -0.25; THRES2 = -0.25; NPTIDS = -77
    ESS0 = -7.0D0; ESSS = 98791.0
    JOREGT = 17
    KWDFIL = repeat('x',len(KWDFIL))
    if (TEST == 2) open(unit=JOREGT, status='scratch', form='formatted')
    FORCED_FAILURES = 0
    if (TEST == 3) FORCED_FAILURES = 2
    if (TEST == 4) FORCED_FAILURES = 99
    ATTEMPTS = 0; DELAY_SECONDS = 0; PATH_LENGTH = 0; REPORT_PATH = ' '
    call INIT()
    NAME = REPORT_PATH
    inquire(unit=17, opened=CONNECTED)
    BITS = [ITRNRM, NSTK, NBWHST, merge(1,0,LINGRW), merge(1,0,LAUTAL), merge(1,0,LSPRUT), &
            IPRINT, INADV, LOAD, IBLK, MINREP, KDTOLD, IPINFO, NTALLY, IDSDAT, IYRLRM, NPTIDS, &
            transfer(STOADJ,0), transfer(CONFID,0), transfer(XTES,0), transfer(THRES1,0), transfer(THRES2,0), &
            transfer(ESS0,[0]), transfer(ESSS,0), transfer(HTADJ,[0]), transfer(XESMLT,[0]), &
            JOREGT, ATTEMPTS, DELAY_SECONDS, PATH_LENGTH, merge(1,0,CONNECTED)]
    if (CONNECTED) close(17)
  end subroutine RUN

  function EZ_REPORT(EZ, ECHO) result(REPORT)
    external :: EZ
    logical, intent(in) :: ECHO
    character(len=:), allocatable :: REPORT
    integer :: UNIT, ORIGINAL, LENGTH
    logical :: PRINT_ECHO

    INADV = -77
    PRINT_ECHO = ECHO
    open(newunit=UNIT, file='ez.txt', status='replace', form='formatted')
    ORIGINAL = UNIT
    call EZ(UNIT,PRINT_ECHO)
    if (INADV /= 1 .or. UNIT /= ORIGINAL .or. (PRINT_ECHO .neqv. ECHO)) FAILED = FAILED + 1
    close(ORIGINAL)
    open(newunit=UNIT, file='ez.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: REPORT)
    if (LENGTH > 0) read(UNIT) REPORT
    close(UNIT, status='delete')
  end function EZ_REPORT

  subroutine COMPARE(OLD, OLD_ENTRY, VARIANT, NATIVE_SPECIES)
    external :: OLD, OLD_ENTRY
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    integer, allocatable :: OLD_STATE(:), NEW_STATE(:)
    character(len=256) :: OLD_NAME, NEW_NAME
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    integer :: TEST

    CFG_VARIANTCD = VARIANT
    CFG_MAXSP = NATIVE_SPECIES
    do TEST = 1, 4
      call RUN(OLD,TEST,OLD_STATE,OLD_NAME)
      call RUN(ESINIT_FAMILY,TEST,NEW_STATE,NEW_NAME)
      CALLS = CALLS + 1
      if (any(OLD_STATE /= NEW_STATE) .or. OLD_NAME /= NEW_NAME) then
        print *, 'ESINIT ', VARIANT, TEST, ': initialized state or open attempts differ'
        FAILED = FAILED + 1
      end if
    end do
    do TEST = 1, 2
      OLD_REPORT = EZ_REPORT(OLD_ENTRY,TEST == 2)
      NEW_REPORT = EZ_REPORT(ESEZCR_FAMILY,TEST == 2)
      ENTRY_CALLS = ENTRY_CALLS + 1
      if (len(OLD_REPORT) /= len(NEW_REPORT) .or. OLD_REPORT /= NEW_REPORT) FAILED = FAILED + 1
    end do
  end subroutine COMPARE

end program CHECK_ESINIT
"""
    return sources, driver



def cftopk_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "cftopk_family_mod.f90", (ROOT / FAMILIES["CFTOPK"][0]).read_text())
    begin = module.index("subroutine CORRECT_TOPKILL_VOLUME(USE_KT_FACTOR)") + 1
    end = module.index("end subroutine CORRECT_TOPKILL_VOLUME")
    worker = list(map(squeeze, module[begin:end]))
    worker[worker.index("logical,intent(in)::USE_KT_FACTOR")] = "logical::LCONE"
    index = worker.index("logical::LCONE") + 1
    worker.insert(index, "integer::ITHT,ISPC")
    worker[index + 1] = "real::BARK,VMAX,MCF,TCF,SCF,H,D,VOLT,HTRUNC,VOLTK,STUMP"
    special = worker.index("if(USE_KT_FACTOR)then")
    assert worker[special + 1:special + 8] == [
        "RCF=0.", "callKTFCTR(ISPC,TOPD(ISPC),D,RCF)", "if(RCF.gt.0.)then", "MCF=RCF*TCF", "SCF=MCF", "return", "endif"
    ] and worker[special + 8] == "endif"
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        start = next(i for i, s in enumerate(source) if s.startswith(f"subroutine CFTOPK_{table}"))
        end = source.index(f"end subroutine CFTOPK_{table}")
        expected = list(map(squeeze, source[start + 1:end]))
        kt = table == "KT"
        projected = worker[:special] + (worker[special + 1:special + 8] if kt else []) + worker[special + 9:]
        if not kt:
            projected.remove("useKTFCTR_MOD,only:KTFCTR")
            pos = projected.index("real::DMRCH,S3,VOLM,HTMRCH,DTRUNC,PHT,RCF")
            projected[pos] = projected[pos].removesuffix(",RCF")
        for component, maximum in [("MCF", "TCF"), ("SCF", "MCF")]:
            clamp = [f"if({component}.gt.{maximum}){component}={maximum}", f"if({component}.lt.0.){component}=0"]
            pos = projected.index(clamp[0]) - 1
            assert projected[pos:pos + 4] == ["if(.not.USE_KT_FACTOR)then", *clamp, "endif"]
            projected[pos:pos + 4] = [] if kt else clamp
        if projected != expected:
            errors.append(f"CFTOPK_{table}: projected statements differ from the original (checks 1 and 3)")
        group = ",".join(f"'{v}'" for v in variants)
        cases += [f"case ({group})", f"call CORRECT_TOPKILL_VOLUME({'.true.' if kt else '.false.'})"]
    cases += ["case default", "call DISPATCH_UNBOUND('CFTOPK_FAMILY')", "end select"]
    begin, end = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:end + 1])) != list(map(squeeze, cases)):
        errors.append("CFTOPK: changed variant dispatch (check 3)")
    return errors


def cftopk_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [git_show(revision, original) for _, original, _ in tables]
    imports = "\n".join(f"  use CFTOPK_{t}_MOD, only: CFTOPK_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(CFTOPK_{t}, '{v}', MAXSP_{v})"
                      for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_CFTOPK
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use CFTOPK_FAMILY_MOD, only: CFTOPK_FAMILY
  use NATIVE_EXTENTS_MOD
  use CONTRL_MOD, only: STMP, TOPD, SCFSTMP, SCFTOPD
  use COEFFS_MOD, only: AHAT, BHAT
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0, IGNORED(12)

  STMP = 1.0
  TOPD = 4.0
  SCFSTMP = 1.5
  SCFTOPD = 6.0
{calls}
  CFG_VARIANTCD = '??'
  call RUN(CFTOPK_FAMILY,1,12.0,50.0,0.33,500,1,IGNORED)
  if (UNBOUND_CALLS /= 1 .or. any(IGNORED(11:12) /= transfer([-5.0,-6.0], [0]))) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'CFTOPK calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(ADJUST, SPECIES, DBH, HEIGHT, FORM_FACTOR, TRUNCATION, VOLUME_CASE, BITS)
    external :: ADJUST
    integer, intent(in) :: SPECIES, TRUNCATION, VOLUME_CASE
    real, intent(in) :: DBH, HEIGHT, FORM_FACTOR
    integer, intent(out) :: BITS(12)
    real, parameter :: VOLUMES(3,5) = reshape([0.0,0.0,0.0, 10.0,0.0,0.0, &
                                              3.0,15.0,25.0, 10.0,5.0,0.0, 10.0,5.0,2.5], [3,5])
    real :: D,H,TCF,MCF,SCF,VMAX,BARK
    integer :: ISPC, ITHT
    logical :: LCONE

    D = DBH
    H = HEIGHT
    BARK = 0.9
    VMAX = FORM_FACTOR * (.00545415*D*D*BARK*BARK*H)
    TCF = VOLUMES(1,VOLUME_CASE)
    MCF = VOLUMES(2,VOLUME_CASE)
    SCF = VOLUMES(3,VOLUME_CASE)
    ISPC = SPECIES
    ITHT = TRUNCATION
    LCONE = .false.
    AHAT = -5.0
    BHAT = -6.0
    call ADJUST(ISPC,D,H,TCF,MCF,SCF,VMAX,LCONE,BARK,ITHT)
    BITS = [ISPC, ITHT, merge(1,0,LCONE), transfer([D,H,TCF,MCF,SCF,VMAX,BARK,AHAT,BHAT], [0])]
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    real, parameter :: FORMS(3) = [0.25,0.33,0.55]
    real, parameter :: DIAMETERS(2) = [12.0,22.0], HEIGHTS(2) = [40.0,85.0]
    integer :: SPECIES, DIAMETER, HEIGHT, FORM, POINT, VOLUME_CASE, TRUNCATIONS(6)
    integer :: OLD_BITS(12), NEW_BITS(12)

    CFG_VARIANTCD = VARIANT
    do SPECIES = 1, NATIVE_SPECIES
      do HEIGHT = 1, size(HEIGHTS)
        ! Below both stumps, between the stumps, within merchantable
        ! volume, at the measured top, and beyond the top.
        TRUNCATIONS = [0,25,125,nint(HEIGHTS(HEIGHT) * 55.0), &
             &nint(HEIGHTS(HEIGHT) * 100.0),nint(HEIGHTS(HEIGHT) * 100.0) + 50]
        do DIAMETER = 1, size(DIAMETERS)
          do FORM = 1, size(FORMS)
            do POINT = 1, size(TRUNCATIONS)
              do VOLUME_CASE = 1, 5
                call RUN(OLD,SPECIES,DIAMETERS(DIAMETER),HEIGHTS(HEIGHT),FORMS(FORM), &
                     &TRUNCATIONS(POINT),VOLUME_CASE,OLD_BITS)
                call RUN(CFTOPK_FAMILY,SPECIES,DIAMETERS(DIAMETER),HEIGHTS(HEIGHT),FORMS(FORM), &
                     &TRUNCATIONS(POINT),VOLUME_CASE,NEW_BITS)
                CALLS = CALLS + 1
                if (any(OLD_BITS /= NEW_BITS)) then
                  print *, 'CFTOPK ', VARIANT, SPECIES, DIAMETER, HEIGHT, FORM, POINT, VOLUME_CASE, ': bits differ'
                  FAILED = FAILED + 1
                end if
              end do
            end do
          end do
        end do
      end do
    end do
  end subroutine COMPARE

end program CHECK_CFTOPK
"""
    return sources, driver



def pvref1_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "pvref1_family_mod.f90", (ROOT / FAMILIES["PVREF1"][0]).read_text())
    arrays = ("HABPVR", "PVCODE", "PVREF")
    declared = {}
    for stmt in module:
        pattern = r"character\(len=10\), parameter :: PVREF1_(\w+)_(\w\w)\(NCODES_\2\) = \[character\(len=10\) ::(.*)\]"
        if match := re.fullmatch(pattern, stmt):
            array, table, values = match.groups()
            declared[table, array] = split_fields(values)
    first = next(i for i, s in enumerate(module) if s.startswith("do I = 10,"))
    end = module.index("end subroutine LOOK_UP_HABITAT")
    lookup = list(map(squeeze, module[first:end]))
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        extent, = [int(m[1]) for s in source if (m := re.fullmatch(r"parameter\s*\(NCODES = (\d+)\)", s))]
        if f"integer, parameter :: NCODES_{table} = {extent}" not in module:
            errors.append(f"PVREF1_{table}: declared extent differs from original")
        for array in arrays:
            rows = []
            for stmt in source:
                match = re.fullmatch(rf"data \({array}\(I\),I = (\d+),\s*(\d+|NCODES)\)\s*/(.*)/", stmt)
                if match is None:
                    continue
                first, last, values = match.groups()
                end = extent if last == "NCODES" else int(last)
                section = split_fields(values)
                assert len(rows) + 1 == int(first) and len(section) == end - int(first) + 1, stmt[:60]
                rows.extend(section)
            if len(rows) != extent or declared.get((table, array)) != rows:
                errors.append(f"PVREF1_{table}: {array} rows differ from the original DATA (check 1)")
        first = next(i for i, s in enumerate(source) if s.startswith("do I = 10,"))
        end = source.index(f"end subroutine PVREF1_{table}")
        if list(map(squeeze, source[first:end])) != lookup:
            errors.append(f"PVREF1_{table}: lookup statements differ from the original (check 3)")
        group = ",".join(f"'{v}'" for v in variants)
        args = ",".join([f"NCODES_{table}", *(f"PVREF1_{name}_{table}" for name in arrays)])
        cases += [f"case ({group})", f"call LOOK_UP_HABITAT({args})"]
    cases += ["case default", "call DISPATCH_UNBOUND('PVREF1_FAMILY')", "end select"]
    first, end = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[first:end + 1])) != list(map(squeeze, cases)):
        errors.append("PVREF1: changed variant dispatch (check 3)")
    return errors


def pvref1_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [git_show(revision, original) for _, original, _ in tables]
    imports = "\n".join(f"  use PVREF1_{t}_MOD, only: PVREF1_{t}" for t, _, _ in tables)
    uses = "\n".join(f"  use PVREF1_FAMILY_MOD, only: PVREF1_{array}_{t}"
                    for t, _, _ in tables for array in ("PVCODE", "PVREF", "HABPVR"))
    calls = "\n".join(f"  call COMPARE_{t}('{v}')" for t, _, variants in tables for v in variants)
    comparisons = []
    for (table, _, _), original in zip(tables, sources, strict=True):
        extent = re.search(r"parameter\s*\(NCODES = (\d+)\)", original)[1]
        # The reference arrays use the original DATA statements and
        # declarations, including hidden rows behind duplicate keys.
        start = original.index("    data ")
        end = original.index("    !  MAP PV/REFERENCE", start)
        data = original[start:end].rstrip()
        comparisons.append(f"""\
  subroutine COMPARE_{table}(VARIANT)
    character(len=2), intent(in) :: VARIANT
    integer, parameter :: NCODES = {extent}
    integer :: I, J
    character(len=10) :: HABPVR(NCODES), PVCODE(NCODES), PVREF(NCODES)
{data}

    CFG_VARIANTCD = VARIANT
    ROWS = ROWS + NCODES
    if (any(HABPVR /= PVREF1_HABPVR_{table}) .or. any(PVCODE /= PVREF1_PVCODE_{table}) .or. &
        any(PVREF /= PVREF1_PVREF_{table})) FAILED = FAILED + 1
    do J = 0, 3
      do I = 1, NCODES
        call COMPARE(PVREF1_{table},PVCODE(I),PVREF(I),J)
        call COMPARE(PVREF1_{table},PVCODE(I),'??',J)
        call COMPARE(PVREF1_{table},'??',PVREF(I),J)
      end do
      call COMPARE(PVREF1_{table},' '//trim(PVCODE(1))//'.1',' '//trim(PVREF(1)),J)
      call COMPARE(PVREF1_{table},' ', ' ',J)
    end do
  end subroutine COMPARE_{table}
""")
    driver = f"""\
program CHECK_PVREF1
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use PLOT_MOD, only: CPVREF, KODTYP
  use PVREF1_FAMILY_MOD, only: PVREF1_FAMILY
{imports}
{uses}
  implicit none
  integer :: ROWS = 0, CALLS = 0, FAILED = 0
  character(len=10) :: CODE
  logical :: FOUND_CODE, FOUND_REF

{calls}
  ! IE has its own implementation and no table in this family.
  CFG_VARIANTCD = 'IE'
  CODE = '??'; FOUND_CODE = .false.; FOUND_REF = .false.; KODTYP = -77
  call PVREF1_FAMILY(CODE,FOUND_CODE,FOUND_REF)
  if (UNBOUND_CALLS /= 1 .or. CODE /= '??' .or. FOUND_CODE .or. FOUND_REF .or. KODTYP /= -77) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', 'PVREF1 rows ', ROWS, ' calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

{chr(10).join(comparisons)}
  subroutine COMPARE(OLD, INPUT_CODE, REFERENCE, FLAGS)
    external :: OLD
    character(len=*), intent(in) :: INPUT_CODE, REFERENCE
    integer, intent(in) :: FLAGS
    character(len=10) :: C1, C2, R1
    logical :: P1, P2, R_FLAG1, R_FLAG2
    integer :: INDEX1

    C1 = INPUT_CODE; C2 = C1
    P1 = btest(FLAGS,0); P2 = P1
    R_FLAG1 = btest(FLAGS,1); R_FLAG2 = R_FLAG1
    CPVREF = REFERENCE; KODTYP = -77
    call OLD(C1,P1,R_FLAG1)
    INDEX1 = KODTYP; R1 = CPVREF
    CPVREF = REFERENCE; KODTYP = -77
    call PVREF1_FAMILY(C2,P2,R_FLAG2)
    CALLS = CALLS + 1
    if (C1 /= C2 .or. R1 /= CPVREF .or. INDEX1 /= KODTYP .or. (P1 .neqv. P2) .or. (R_FLAG1 .neqv. R_FLAG2)) then
      print *, 'PVREF1 ', CFG_VARIANTCD, INPUT_CODE, REFERENCE, ': lookup differs'
      FAILED = FAILED + 1
    end if
  end subroutine COMPARE

end program CHECK_PVREF1
"""
    return sources, driver



MISINT_ARRAYS = {"ACSP": ("character(len=2)", 1), "AFIT": ("integer", 1),
                 "ADGP": ("real", 7), "AHGP": ("real", 7), "APMC": ("real", 3)}


def misint_data(source: list[str], extent: int, table: str) -> dict[str, list[str]]:
    """Read the native DATA rows."""
    rows: dict[str, list[str | None]] = {}
    for statement in source:
        if not statement.startswith("data "):
            continue
        target, values, _ = squeeze(statement).split("/")
        split = re.fullmatch(r"data\(([A-Z]+)\(I\),I=(\d+),(\d+|MAXSP_TABLE)\)", target)
        matrix = re.fullmatch(r"data\(\(([A-Z]+)\(I,J\),J=1,(\d+)\),I=(\d+),(\d+|MAXSP_TABLE)\)", target)
        if split:
            array, start, stop = split.groups()
            width = 1
        elif matrix:
            array, width, start, stop = matrix.groups()
            width = int(width)
        else:
            raise ValueError(f"MISINT_{table}: unrecognized DATA target {target}")
        assert width == MISINT_ARRAYS[array][1]
        first = (int(start) - 1) * width
        last = (extent if stop == "MAXSP_TABLE" else int(stop)) * width
        cells = split_fields(values)
        values_for_array = rows.setdefault(array, [None] * (extent * width))
        assert first >= 0 and last <= len(values_for_array) and len(cells) == last - first, (table, target)
        assert all(value is None for value in values_for_array[first:last]), (table, target)
        values_for_array[first:last] = cells
    assert rows.keys() == set(MISINT_ARRAYS) - ({"AHGP"} if table == "BC" else set())
    assert all(None not in row for row in rows.values()), (table, "missing DATA cells")
    return rows


def misint_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "misint_family_mod.f90", (ROOT / FAMILIES["MISINT"][0]).read_text())
    declarations = list(map(squeeze, module))
    native_extents = (ROOT / "base/native_extents_mod.f90").read_text()
    first, end = module.index("call DBCHK(DEBUG,'MISINT',6,ICYC)"), module.index("end subroutine COPY_MISTLETOE_DEFAULTS")
    body = list(map(squeeze, module[first:end]))
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        size = f"MAXSP_{table}"
        extent = int(re.search(rf"\b{size} = (\d+)", native_extents)[1])
        arrays = misint_data(source, extent, table)
        for array, values in arrays.items():
            kind, width = MISINT_ARRAYS[array]
            declaration = f"{kind},parameter::MISINT_{array}_{table}"
            items = f"[{kind}::{','.join(values)}]"
            declaration += (f"({size})={items}" if width == 1 else
                            f"({size},{width})=transpose(reshape({items},[{width},{size}]))")
            if declaration not in declarations:
                errors.append(f"MISINT_{table}: {array} literal text, kind or extent differs (check 1)")
        format_stmt, = [s.removeprefix("format") for s in source if s.startswith("format(")]
        if f'character(len=*),parameter::MISINT_FORMAT_{table}="{format_stmt}"' not in declarations:
            errors.append(f"MISINT_{table}: changed the diagnostic format (check 1)")
        first = source.index("call DBCHK(DEBUG,'MISINT',6,ICYC)")
        end = source.index(f"end subroutine MISINT_{table}")
        expected = [squeeze(s) for s in source[first:end] if s != "continue" and not s.startswith("format(")]
        projected = body.copy()
        line = projected.index("if(present(AHGP))HGPDMR(I,J)=AHGP(I,J)")
        projected[line:line + 1] = [] if table == "BC" else ["HGPDMR(I,J)=AHGP(I,J)"]
        projected[1] = projected[1].replace("DEBUG_FORMAT", "10")
        alias = []
        if table == "CA":
            alias = ["if (VARACD.eq.'OC') CSPARR(4) = 'GF'"]
        elif table == "PN":
            alias = ["if (VARACD.eq.'OP') then", "CSPARR(23) = 'MA'", "CSPARR(24) = 'TO'", "end if"]
        if projected + list(map(squeeze, alias)) + ["return"] != expected:
            errors.append(f"MISINT_{table}: projected executable statements differ (check 3)")
        group = ",".join(f"'{v}'" for v in variants)
        args = [f"MISINT_FORMAT_{table}", *(f"MISINT_{a}_{table}" for a in ("ACSP","AFIT","ADGP","APMC"))]
        if table != "BC":
            args.append(f"MISINT_AHGP_{table}")
        cases += [f"case ({group})", f"call COPY_MISTLETOE_DEFAULTS({','.join(args)})", *alias]
    cases += ["case default", "call DISPATCH_UNBOUND('MISINT_FAMILY')", "end select"]
    first, end = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[first:end + 1])) != list(map(squeeze, cases)):
        errors.append("MISINT: changed variant dispatch or species aliases (check 3)")
    return errors


def misint_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    dbchk = """\
module DBCHK_MOD
  implicit none
  logical :: DEBUG_ON
contains
  subroutine DBCHK(DEBUG, NAME, NUMBER, CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: NUMBER, CYCLE
    if (NAME /= 'MISINT' .or. NUMBER /= 6 .or. CYCLE /= 17) error stop 2
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD
"""
    sources = [dbchk, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use MISINT_{t}_MOD, only: MISINT_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(MISINT_{t}, '{v}', MAXSP_{v})"
                      for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_MISINT
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use DBCHK_MOD, only: DEBUG_ON
  use MISINT_FAMILY_MOD, only: MISINT_FAMILY
  use NATIVE_EXTENTS_MOD
  use MISCOM_MOD, only: CSPARR, MISFIT, DGPDMR, HGPDMR, PMCSP
  use CONTRL_MOD, only: VARACD, ICYC, JOSTND
{imports}
  implicit none
  integer :: CALLS = 0, WORDS = 0, FAILED = 0

{calls}
  CFG_VARIANTCD = 'CR'
  MISFIT = -77
  call MISINT_FAMILY()
  if (UNBOUND_CALLS /= 1 .or. any(MISFIT /= -77)) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', 'MISINT calls ', CALLS, ' words ', WORDS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(PROC, BITS, SPECIES, REPORT)
    external :: PROC
    integer, allocatable, intent(out) :: BITS(:)
    character(len=2), intent(out) :: SPECIES(:)
    character(len=:), allocatable, intent(out) :: REPORT
    integer :: LENGTH, UNIT

    CSPARR = '??'; MISFIT = -77
    DGPDMR = -1.25; HGPDMR = -2.25; PMCSP = -3.25
    ICYC = 17
    open(newunit=JOSTND, file='report.txt', status='replace', form='formatted')
    UNIT = JOSTND
    call PROC()
    BITS = [MISFIT, transfer(DGPDMR,[0]), transfer(HGPDMR,[0]), transfer(PMCSP,[0])]
    SPECIES = CSPARR
    close(UNIT)
    open(newunit=UNIT, file='report.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: REPORT)
    if (LENGTH > 0) read(UNIT) REPORT
    close(UNIT, status='delete')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=2) :: OLD_SPECIES(size(CSPARR)), NEW_SPECIES(size(CSPARR))
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    integer :: TEST

    CFG_VARIANTCD = VARIANT
    VARACD = VARIANT
    CFG_MAXSP = NATIVE_SPECIES
    do TEST = 1, 2
      DEBUG_ON = TEST == 2
      call RUN(OLD,OLD_BITS,OLD_SPECIES,OLD_REPORT)
      call RUN(MISINT_FAMILY,NEW_BITS,NEW_SPECIES,NEW_REPORT)
      CALLS = CALLS + 1
      WORDS = WORDS + size(NEW_BITS)
      if (any(OLD_BITS /= NEW_BITS) .or. any(OLD_SPECIES /= NEW_SPECIES) .or. &
          len(OLD_REPORT) /= len(NEW_REPORT) .or. OLD_REPORT /= NEW_REPORT) then
        print *, 'MISINT ', VARIANT, ': initialized state or diagnostic output differs'
        FAILED = FAILED + 1
      end if
    end do
  end subroutine COMPARE

end program CHECK_MISINT
"""
    return sources, driver

def fmcroww_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "fmcroww_family_mod.f90", (ROOT / FAMILIES["FMCROWW"][0]).read_text())
    first = module.index("data DOMPCT /60.0/")
    end = module.index("end subroutine CROWN_WEIGHTS")
    worker = list(map(squeeze, module[first:end]))
    guard = worker.index("if(USE_CFVOL)then")
    other = worker.index("else", guard)
    close = worker.index("endif", other)
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        start = source.index("data DOMPCT /60.0/")
        stop = source.index(f"end subroutine FMCROWW_{table}")
        branch = worker[guard + 1:other] if table == "BC" else worker[other + 1:close]
        projected = worker[:guard] + branch + worker[close + 1:]
        if list(map(squeeze, source[start:stop])) != projected:
            errors.append(f"FMCROWW_{table}: projected statements differ from the original (check 3)")
        case = ",".join(f"'{v}'" for v in variants)
        cases += [f"case ({case})", f"call CROWN_WEIGHTS({'.true.' if table == 'BC' else '.false.'})"]
    cases += ["case default", "call DISPATCH_UNBOUND('FMCROWW_FAMILY')", "end select"]
    start, stop = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[start:stop + 1])) != list(map(squeeze, cases)):
        errors.append("FMCROWW: changed variant dispatch (check 3)")
    return errors


FMCROWW_FIXTURES = """\
module PROBE_LOG_MOD
  ! Fixture: every collaborator call appends its arguments' bits.
  implicit none
  integer :: NLOG = 0
  integer :: CALL_LOG(4096)
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    CALL_LOG(NLOG + 1:NLOG + size(WORDS)) = WORDS
    NLOG = NLOG + size(WORDS)
  end subroutine RECORD
end module PROBE_LOG_MOD

module CFVOL_MOD
  implicit none
contains
  subroutine CFVOL(ISPC,D,H,D2H,VN,VM,VMAX,TKILL,LCONE,BARK,ITHT,CTKFLG)
    use PROBE_LOG_MOD, only: RECORD
    integer :: ISPC, ITHT
    real :: D, H, D2H, VN, VM, VMAX, BARK
    logical :: TKILL, LCONE, CTKFLG
    call RECORD([1, ISPC, transfer(D,0), transfer(H,0), transfer(D2H,0), merge(1,0,TKILL), &
                 merge(1,0,LCONE), ITHT])
    VN = 0.002*D2H + 0.01*ISPC
    VM = 0.75*VN
    VMAX = 0.5*VN
    BARK = 0.9
    CTKFLG = .true.
  end subroutine CFVOL
end module CFVOL_MOD

module NATCRS_MOD
  implicit none
contains
  subroutine NATCRS(TCF,MCF,SCF,BBFV,ISPC,D,H,TKILL,CRATIO,BARK,ITRNC,VMAX,BFMAX,RCULL,DECAY, &
                    WDSTMS,BIODRYIN,LIVEDEAD,CTKFLG,BTKFLG,IT)
    use PROBE_LOG_MOD, only: RECORD
    real :: TCF, MCF, SCF, BBFV, D, H, BARK, VMAX, BFMAX, RCULL, BIODRYIN(15)
    integer :: ISPC, CRATIO, ITRNC, DECAY, WDSTMS, IT
    logical :: TKILL, CTKFLG, BTKFLG
    character(len=1) :: LIVEDEAD
    call RECORD([2, ISPC, transfer(D,0), transfer(H,0), merge(1,0,TKILL), CRATIO, transfer(BARK,0), &
                 ITRNC, transfer(VMAX,0), transfer(BFMAX,0), transfer(RCULL,0), DECAY, WDSTMS, &
                 transfer(BIODRYIN,[0]), ichar(LIVEDEAD), merge(1,0,CTKFLG), merge(1,0,BTKFLG), IT, &
                 transfer(SCF,0), transfer(BBFV,0)])
    TCF = 0.002*D*D*H + 0.01*ISPC
    MCF = 0.75*TCF
    SCF = 0.5*TCF
    BBFV = 4.0*TCF
    VMAX = 0.25*TCF
    BFMAX = 2.0*TCF
    BIODRYIN = 1.5
    CTKFLG = .true.
    BTKFLG = .true.
  end subroutine NATCRS
end module NATCRS_MOD
"""


def fmcroww_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [FMCROWW_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use FMCROWW_{t}_MOD, only: FMCROWW_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE_VARIANT(FMCROWW_{t}, '{v}')" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_FMCROWW
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use PROBE_LOG_MOD, only: NLOG, CALL_LOG
  use FMCROWW_FAMILY_MOD, only: FMCROWW_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0
  real :: D, H, HP, SG, XV(0:5)
  integer :: SPI, IC, ITRNC

{calls}
  CFG_VARIANTCD = 'CS'
  XV = -9.0; D = 5.0; NLOG = 0
  call FMCROWW_FAMILY(3,4,D,30.0,0,40,50.0,0.4,XV)
  if (UNBOUND_CALLS /= 1 .or. any(XV /= -9.0) .or. D /= 5.0 .or. NLOG /= 0) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'FMCROWW calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine COMPARE_VARIANT(OLD, VARIANT)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    real, parameter :: DS(*) = [0.0, 0.05, 0.5, 0.9, 1.0, 1.4, 1.5, 1.8, 1.9, 2.4, 2.5, 2.9, 3.0, 3.5, &
         3.9, 4.0, 4.2, 4.8, 5.0, 6.5, 7.0, 7.5, 7.6, 8.0, 9.0, 9.9, 10.0, 10.5, 11.0, 12.0, 14.0, &
         16.0, 16.1, 17.0, 18.0, 19.0, 20.0, 20.5, 24.0, 27.0, 28.0, 30.0, 31.0, 36.0, 37.0, 40.0, &
         45.0, 60.0]
    real, parameter :: HS(*) = [0.0, 1.0, 2.5, 4.5, 15.0, 40.0, 90.0, 160.0]
    integer, parameter :: ICS(*) = [0, 5, 35, 70, 100]
    real, parameter :: HPS(*) = [0.0, 59.9, 60.0, 95.0]
    real, parameter :: SGS(*) = [0.35, 0.6]
    integer :: I, J, K, L, M, N
    CFG_VARIANTCD = VARIANT
    do SPI = 1, 25
      do I = 1, size(DS)
        do J = 1, size(HS)
          do K = 1, size(ICS)
            do L = 1, size(HPS)
              do M = 1, size(SGS)
                do N = 0, 1
                  call COMPARE(OLD, SPI, DS(I), HS(J), N*37, ICS(K), HPS(L), SGS(M))
                end do
              end do
            end do
          end do
        end do
      end do
    end do
  end subroutine COMPARE_VARIANT

  subroutine COMPARE(OLD, SPECIES, DBH, HEIGHT, TRUNCATION, CROWN, PERCENTILE, GRAVITY)
    external :: OLD
    integer, intent(in) :: SPECIES, TRUNCATION, CROWN
    real, intent(in) :: DBH, HEIGHT, PERCENTILE, GRAVITY
    real :: D1, H1, HP1, SG1, XV1(0:5), D2, H2, HP2, SG2, XV2(0:5)
    integer :: SPI1, IC1, IT1, SPI2, IC2, IT2, LOG1(4096), N1

    SPI1 = SPECIES; D1 = DBH; H1 = HEIGHT; IT1 = TRUNCATION; IC1 = CROWN; HP1 = PERCENTILE; SG1 = GRAVITY
    SPI2 = SPI1; D2 = D1; H2 = H1; IT2 = IT1; IC2 = IC1; HP2 = HP1; SG2 = SG1
    XV1 = -9.0; XV2 = -9.0
    NLOG = 0
    call OLD(SPI1,SPECIES + 1,D1,H1,IT1,IC1,HP1,SG1,XV1)
    N1 = NLOG; LOG1(:N1) = CALL_LOG(:N1)
    NLOG = 0
    call FMCROWW_FAMILY(SPI2,SPECIES + 1,D2,H2,IT2,IC2,HP2,SG2,XV2)
    CALLS = CALLS + 1
    if (any(transfer(XV1,[0]) /= transfer(XV2,[0])) .or. transfer(D1,0) /= transfer(D2,0) .or. &
        transfer(H1,0) /= transfer(H2,0) .or. transfer(HP1,0) /= transfer(HP2,0) .or. &
        transfer(SG1,0) /= transfer(SG2,0) .or. SPI1 /= SPI2 .or. IC1 /= IC2 .or. IT1 /= IT2 .or. &
        N1 /= NLOG) then
      FAILED = FAILED + 1
      print *, 'FMCROWW ', CFG_VARIANTCD, SPECIES, DBH, HEIGHT, CROWN, PERCENTILE, ': results differ'
    else if (any(LOG1(:N1) /= CALL_LOG(:N1))) then
      FAILED = FAILED + 1
      print *, 'FMCROWW ', CFG_VARIANTCD, SPECIES, DBH, HEIGHT, ': collaborator calls differ'
    end if
  end subroutine COMPARE

end program CHECK_FMCROWW
"""
    return sources, driver

def if_block(statements_: list[str], header: str, keep: str) -> list[str]:
    """Replace the IF construct that starts with header by its THEN or ELSE part (or nothing)."""
    start = statements_.index(header)
    depth, middle = 0, None
    for index in range(start + 1, len(statements_)):
        text = statements_[index]
        if text.startswith("if(") and text.endswith("then"):
            depth += 1
        elif text == "endif":
            if depth == 0:
                break
            depth -= 1
        elif text == "else" and depth == 0:
            middle = index
    else:
        raise ValueError(f"no END IF for {header}")
    then_part = statements_[start + 1:middle if middle is not None else index]
    else_part = statements_[middle + 1:index] if middle is not None else []
    chosen = {"then": then_part, "else": else_part, "none": []}[keep]
    return statements_[:start] + chosen + statements_[index + 1:]


def mistoe_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "mistoe_family_mod.f90", (ROOT / FAMILIES["MISTOE"][0]).read_text())
    first = module.index("call DBCHK(DEBUG,'MISTOE',6,ICYC)")
    end = module.index("end subroutine SPREAD_MISTLETOE")
    worker = list(map(squeeze, module[first:end]))
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        start = source.index("call DBCHK(DEBUG,'MISTOE',6,ICYC)")
        stop = source.index(f"end subroutine MISTOE_{table}")
        if "if(NEW_SI_MODEL.and.NEWMOD.and.MISFLG)NEWSI=.true." not in worker:
            return ["MISTOE: the NISI selection changed (check 3)"]
        gate = worker.index("if(NEW_SI_MODEL.and.NEWMOD.and.MISFLG)NEWSI=.true.")
        if table == "BC":
            projected = worker.copy()
            projected[gate] = "if(NEWMOD.and.MISFLG)NEWSI=.true."
        else:
            # Without the NISI model NEWSI is always false.
            projected = worker[:gate - 1] + worker[gate + 1:]
            projected = if_block(projected, "if(.not.NEWSI)then", "then")
            projected = if_block(projected, "if(NEWSI)then", "else")
        if list(map(squeeze, source[start:stop])) != projected:
            errors.append(f"MISTOE_{table}: projected statements differ from the original (check 3)")
        case = ",".join(f"'{v}'" for v in variants)
        cases += [f"case ({case})", f"call SPREAD_MISTLETOE({'.true.' if table == 'BC' else '.false.'})"]
    cases += ["case default", "call DISPATCH_UNBOUND('MISTOE_FAMILY')", "end select"]
    start, stop = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[start:stop + 1])) != list(map(squeeze, cases)):
        errors.append("MISTOE: changed variant dispatch (check 3)")
    return errors


MISTOE_FIXTURES = """\
module PROBE_LOG_MOD
  ! Fixture: collaborator calls append codes; RANN replays one sequence.
  implicit none
  integer :: NLOG = 0, CALL_LOG(4096), NTODO_SET = 0, DRAWS = 0
  logical :: DEBUG_ON = .false.
  real :: PRM_SET(4,4)
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    CALL_LOG(NLOG + 1:NLOG + size(WORDS)) = WORDS
    NLOG = NLOG + size(WORDS)
  end subroutine RECORD
end module PROBE_LOG_MOD

module DBCHK_MOD
  use PROBE_LOG_MOD, only: DEBUG_ON
  implicit none
contains
  subroutine DBCHK(DEBUG, NAME, NUMBER, CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: NUMBER, CYCLE
    if (NAME /= 'MISTOE' .or. NUMBER /= 6) error stop 2
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module RANN_MOD
  use PROBE_LOG_MOD, only: DRAWS
  implicit none
contains
  subroutine RANN(SEL)
    real :: SEL
    ! A reproducible uniform sequence; each case starts at its own draw.
    integer(8) :: STATE
    DRAWS = DRAWS + 1
    STATE = mod(1103515245_8 * DRAWS + 12345_8, 2147483648_8)
    STATE = mod(1103515245_8 * STATE + 12345_8, 2147483648_8)
    SEL = real(STATE / 128_8) / 16777216.0
  end subroutine RANN
end module RANN_MOD

module OPFIND_MOD
  use PROBE_LOG_MOD, only: RECORD, NTODO_SET, PRM_SET
  implicit none
contains
  subroutine OPFIND(NMYA, MYACTS, NTODO)
    integer :: NMYA, MYACTS(*), NTODO
    call RECORD([11, NMYA, MYACTS(1)])
    NTODO = NTODO_SET
  end subroutine OPFIND
  subroutine OPGET(I, NPARMS, IDATE, IACTK, NP, PRM)
    integer :: I, NPARMS, IDATE, IACTK, NP
    real :: PRM(*)
    call RECORD([12, I, NPARMS])
    IDATE = 2000 + I; IACTK = 2001; NP = 3
    PRM(1:4) = PRM_SET(:,I)
  end subroutine OPGET
  subroutine OPDONE(I, IDATE)
    integer :: I, IDATE
    call RECORD([13, I, IDATE])
  end subroutine OPDONE
end module OPFIND_MOD

module EXMIST_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine MISINF
    call RECORD([21])
  end subroutine MISINF
  subroutine MISMRT(MFLAG)
    logical :: MFLAG
    call RECORD([22, merge(1, 0, MFLAG)])
  end subroutine MISMRT
end module EXMIST_MOD

module DMTREG_MOD
  use PROBE_LOG_MOD, only: RECORD
  use DMCOM_MOD, only: DMRATE
  use CONTRL_MOD, only: ITRN
  implicit none
contains
  subroutine DMTREG
    integer :: I
    call RECORD([31])
    do I = 1, ITRN
      DMRATE(I) = mod(3 * I, 7)
    end do
  end subroutine DMTREG
end module DMTREG_MOD
"""


def mistoe_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [MISTOE_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use MISTOE_{t}_MOD, only: MISTOE_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(MISTOE_{t}, '{v}', MAXSP_{v})" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_MISTOE
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP, CFG_MAXPLT
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use PROBE_LOG_MOD, only: NLOG, CALL_LOG, NTODO_SET, PRM_SET, DRAWS, DEBUG_ON
  use MISCOM_MOD, only: DMFLAG, MISFLG, USEMRT, IMIST, MISFIT, DMTALL, SPPDMI, SPPTPA, YNGMLT, YPLMLT
  use DMCOM_MOD, only: NEWMOD, DMRATE
  use ARRAYS_MOD, only: HT, HTG, IMC, IND1, ITRE, PROB
  use PLOT_MOD, only: FINT
  use CONTRL_MOD, only: ICYC, ITRN, JOSTND, ISCT, IY
  use MISTOE_FAMILY_MOD, only: MISTOE_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, TREES = 0, FAILED = 0

{calls}
  CFG_VARIANTCD = 'CS'
  NLOG = 0
  call MISTOE_FAMILY()
  if (UNBOUND_CALLS /= 1 .or. NLOG /= 0) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', 'MISTOE calls ', CALLS, ' trees ', TREES, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine SET_STAND(NATIVE_SPECIES, CASE)
    integer, intent(in) :: NATIVE_SPECIES, CASE
    integer :: I, S, K, N
    CFG_MAXSP = NATIVE_SPECIES
    CFG_MAXPLT = 4
    ICYC = 3; IY = 1990 + 10 * [(I, I = 0, size(IY) - 1)]
    FINT = merge(10.0, 5.0, mod(CASE, 2) == 0)
    NEWMOD = btest(CASE, 1); MISFLG = btest(CASE, 2); USEMRT = btest(CASE, 3)
    NTODO_SET = merge(2, 0, btest(CASE, 4))
    PRM_SET = 0.0
    ! MISTMULT for one species, then for all; the strong multipliers
    ! make both 10-year probabilities reach 1.
    PRM_SET(:,1) = [2.0, 1.5, 0.5, 0.0]
    PRM_SET(:,2) = merge([0.0, 9.0, 9.0, 0.0], [0.0, 0.75, 1.25, 0.0], btest(CASE, 5))
    DRAWS = 1000 * CASE
    DMFLAG = .false.; DMTALL = -1.0; SPPDMI = -1.0; SPPTPA = -1.0
    YPLMLT = 1.0; YNGMLT = 1.0
    MISFIT = 0
    MISFIT(1:NATIVE_SPECIES:2) = 1
    MISFIT(2) = 1
    IMIST = -9; IMC = -9; HT = 0.0; HTG = 0.0; PROB = 0.0; ITRE = 0; IND1 = 0; DMRATE = -9
    ISCT = 0
    N = 0
    ! Twelve trees in each of the first species and none in the last
    ! three; every rating 0-6 at several heights on four points.
    do S = 1, NATIVE_SPECIES - 3
      ISCT(S,1) = N + 1
      do K = 1, 12
        N = N + 1
        IND1(N) = N
        IMIST(N) = mod(K + S + CASE, 7)
        if (S == 3) IMIST(N) = 0
        HT(N) = 10.0 + 9.0 * mod(K * 5 + S, 11)
        HTG(N) = 0.3 * mod(K + 2 * S, 5)
        ! A tall-growth tree makes the decrease probability reach 1 too.
        if (K == 12) HTG(N) = 160.0
        PROB(N) = 2.0 + mod(K * S, 6)
        ITRE(N) = mod(K + S, 4) + 1
      end do
      ISCT(S,2) = N
    end do
    ITRN = merge(0, N, CASE == 63)
  end subroutine SET_STAND

  subroutine RUN(SPREAD, NATIVE_SPECIES, CASE, BITS, REPORT)
    external :: SPREAD
    integer, intent(in) :: NATIVE_SPECIES, CASE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT
    integer :: LENGTH, UNIT
    call SET_STAND(NATIVE_SPECIES, CASE)
    NLOG = 0
    open(newunit=JOSTND, file='report.txt', status='replace', form='formatted')
    UNIT = JOSTND
    call SPREAD()
    BITS = [NLOG, CALL_LOG(:NLOG), DRAWS, merge(1, 0, DMFLAG), IMIST, IMC, DMRATE, &
            transfer(DMTALL, [0]), transfer(SPPDMI, [0]), transfer(SPPTPA, [0]), &
            transfer(YPLMLT, [0]), transfer(YNGMLT, [0])]
    close(UNIT)
    open(newunit=UNIT, file='report.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: REPORT)
    if (LENGTH > 0) read(UNIT) REPORT
    close(UNIT, status='delete')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    integer :: CASE

    CFG_VARIANTCD = VARIANT
    do CASE = 0, 63
      DEBUG_ON = btest(CASE, 0)
      call RUN(OLD, NATIVE_SPECIES, CASE, OLD_BITS, OLD_REPORT)
      call RUN(MISTOE_FAMILY, NATIVE_SPECIES, CASE, NEW_BITS, NEW_REPORT)
      CALLS = CALLS + 1
      TREES = TREES + ITRN
      if (size(OLD_BITS) /= size(NEW_BITS) .or. len(OLD_REPORT) /= len(NEW_REPORT) .or. &
          OLD_REPORT /= NEW_REPORT) then
        print *, 'MISTOE ', VARIANT, CASE, ': state or report differs'
        FAILED = FAILED + 1
      else if (any(OLD_BITS /= NEW_BITS)) then
        print *, 'MISTOE ', VARIANT, CASE, ': state differs'
        FAILED = FAILED + 1
      end if
    end do
  end subroutine COMPARE

end program CHECK_MISTOE
"""
    return sources, driver

def selector_static(family: str, worker: str, first: str, flag: str, tables, revision: str, work: Path,
                    selected: dict[str, bool], renames: dict[str, dict[str, str]] | None = None,
                    original_name: str | None = None) -> list[str]:
    """Static checks for a worker whose variant differences are IF constructs on one flag.

    The worker's statements from first to its end, with the flag fixed for a
    table and that table's label renames undone, must equal the original's.
    The dispatch must call the worker with that table's flag value.
    """
    errors = []
    module = file_statements(work, f"{family.lower()}_family_mod.f90", (ROOT / FAMILIES[family][0]).read_text())
    start = module.index(first)
    end = module.index(f"end subroutine {worker}")
    body = list(map(squeeze, module[start:end]))
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        name = (original_name or f"{family}_{{}}").format(table)
        begin, stop = source.index(first), source.index(f"end subroutine {name}")
        projected = resolve_flags(body, {flag: selected[table]})
        for new, old in (renames or {}).get(table, {}).items():
            projected = [old if s == new else s for s in projected]
        if list(map(squeeze, source[begin:stop])) != projected:
            errors.append(f"{family}_{table}: projected statements differ from the original (check 3)")
        group = ",".join(f"'{v}'" for v in variants)
        cases += [f"case ({group})", f"call {worker}({'.true.' if selected[table] else '.false.'})"]
    cases += ["case default", f"call DISPATCH_UNBOUND('{family}_FAMILY')", "end select"]
    begin, stop = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:stop + 1])) != list(map(squeeze, cases)):
        errors.append(f"{family}: changed variant dispatch (check 3)")
    return errors


def sumout_static(tables, revision: str, work: Path) -> list[str]:
    return selector_static("SUMOUT", "WRITE_SUMMARY", "LPRT = JSTND2.gt.0", "METRIC_UNITS", tables, revision,
                           work, {"METRIC": True, "VBASE": False},
                           {"METRIC": {"write(JSTND2,24)": "write(JSTND2,14)"}})


SUMOUT_FIXTURES = """\
module PROBE_LOG_MOD
  ! Fixture: collaborator calls append their arguments' bits.
  implicit none
  integer :: NLOG = 0, CALL_LOG(20000)
  character(len=250) :: KEYWORD_FILE = ' '
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    CALL_LOG(NLOG + 1:NLOG + size(WORDS)) = WORDS
    NLOG = NLOG + size(WORDS)
  end subroutine RECORD
end module PROBE_LOG_MOD

module CMDLINE_MOD
  use PROBE_LOG_MOD, only: KEYWORD_FILE
  implicit none
contains
  subroutine fvsGetKeywordFileName(FN, MXCH, NCH)
    character(len=*) :: FN
    integer :: MXCH, NCH
    FN = KEYWORD_FILE
    NCH = len_trim(KEYWORD_FILE)
    if (MXCH /= len(FN)) error stop 3
  end subroutine fvsGetKeywordFileName
end module CMDLINE_MOD

module GRDTIM_MOD
  implicit none
contains
  subroutine GRDTIM(DAT, TIM)
    character(len=10) :: DAT
    character(len=8) :: TIM
    DAT = '12-05-2026'; TIM = '10:11:12'
  end subroutine GRDTIM
end module GRDTIM_MOD

module REVISE_MOD
  implicit none
contains
  subroutine REVISE(VAR, REV)
    character(len=*) :: VAR
    character(len=10) :: REV
    REV = 'RV:' // VAR // '#probe'
  end subroutine REVISE
end module REVISE_MOD

module SUMOUTREC_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine SUMOUTREC(JOUT, IOSUM, I20, LENG, I)
    integer :: JOUT, I20, LENG, I
    integer*4 :: IOSUM(I20,LENG)
    call RECORD([41, I20, LENG, I])
    write (JOUT,'(a,i0,a,30i7)') 'ROW ', I, ':', IOSUM(:,I)
  end subroutine SUMOUTREC
end module SUMOUTREC_MOD

module DBSSUMRY_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
  interface DBSSUMRY
    module procedure DBSSUMRY_ARGS28, DBSSUMRY_ARGS30
  end interface DBSSUMRY
contains
  subroutine DBSSUMRY_ARGS28(IYEAR,IAGE,NPLT,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMD,ITCUFT,IMCUFT,IBDFT,IRTPA, &
       IRTCUFT,IRMCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT,FATQMD,IPRDLEN,IACC,IMORT,YMAI,IFORTP,ISZCL,ISTCL)
    integer :: IYEAR,IAGE,ITPA,IBA,ISDI,ICCF,ITOPHT,ITCUFT,IMCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT,IRBDFT, &
         IATBA,IATSDI,IATCCF,IATTOPHT,IPRDLEN,IACC,IMORT,IFORTP,ISZCL,ISTCL
    character(len=*) :: NPLT
    real :: FQMD,FATQMD,YMAI
    call RECORD([28,IYEAR,IAGE,len(NPLT),ichar(NPLT(1:1)),ITPA,IBA,ISDI,ICCF,ITOPHT,transfer(FQMD,0), &
         ITCUFT,IMCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT, &
         transfer(FATQMD,0),IPRDLEN,IACC,IMORT,transfer(YMAI,0),IFORTP,ISZCL,ISTCL])
  end subroutine DBSSUMRY_ARGS28
  subroutine DBSSUMRY_ARGS30(IYEAR,IAGE,NPLT,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMD,ITCUFT,IMCUFT,ISCUFT,IBDFT, &
       IRTPA,IRTCUFT,IRMCUFT,IRSCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT,FATQMD,IPRDLEN,IACC,IMORT,YMAI, &
       IFORTP,ISZCL,ISTCL)
    integer :: IYEAR,IAGE,ITPA,IBA,ISDI,ICCF,ITOPHT,ITCUFT,IMCUFT,ISCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT, &
         IRSCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT,IPRDLEN,IACC,IMORT,IFORTP,ISZCL,ISTCL
    character(len=*) :: NPLT
    real :: FQMD,FATQMD,YMAI
    call RECORD([30,IYEAR,IAGE,len(NPLT),ichar(NPLT(1:1)),ITPA,IBA,ISDI,ICCF,ITOPHT,transfer(FQMD,0), &
         ITCUFT,IMCUFT,ISCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT,IRSCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT, &
         transfer(FATQMD,0),IPRDLEN,IACC,IMORT,transfer(YMAI,0),IFORTP,ISZCL,ISTCL])
  end subroutine DBSSUMRY_ARGS30
end module DBSSUMRY_MOD
"""


def read_back_source() -> str:
    """A Fortran helper that returns a file's bytes and deletes it."""
    return """\
  function READ_BACK(NAME) result(TEXT)
    character(len=*), intent(in) :: NAME
    character(len=:), allocatable :: TEXT
    integer :: UNIT, LENGTH
    logical :: THERE
    inquire(file=NAME, exist=THERE)
    if (.not. THERE) then
      TEXT = '<absent>'
      return
    end if
    open(newunit=UNIT, file=NAME, status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: TEXT)
    if (LENGTH > 0) read(UNIT) TEXT
    close(UNIT, status='delete')
  end function READ_BACK
"""


def sumout_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [SUMOUT_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use SUMOUT_{t}_MOD, only: SUMOUT_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE_VARIANT(SUMOUT_{t}, '{v}')" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_SUMOUT
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use PROBE_LOG_MOD, only: NLOG, CALL_LOG, KEYWORD_FILE
  use SUMTAB_MOD, only: IBTAVH, IBTCCF, IOLDBA, ISDI, ISDIAT, BCYMAI, QDBHAT, QSDBT
  use CONTRL_MOD, only: VARACD
  use SUMOUT_FAMILY_MOD, only: SUMOUT_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0
  integer*4 :: IOSUM(22,4)

{calls}
  CFG_VARIANTCD = '??'
  NLOG = 0
  call SUMOUT_FAMILY(IOSUM,22,0,61,62,63,4,'MGMT',repeat('P',26),1.0,repeat('T',72),3)
  if (UNBOUND_CALLS /= 1 .or. NLOG /= 0) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'SUMOUT calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

{read_back_source()}
  subroutine SET_STATE()
    integer :: I, J
    do I = 1, 4
      do J = 1, 22
        IOSUM(J,I) = 1000 * J + 37 * I + 3
      end do
    end do
    IBTAVH = [(60 + I, I = 1, size(IBTAVH))]
    IBTCCF = [(100 + 2 * I, I = 1, size(IBTCCF))]
    IOLDBA = [(140 + 3 * I, I = 1, size(IOLDBA))]
    ISDI = [(250 + 5 * I, I = 1, size(ISDI))]
    ISDIAT = [(200 + 7 * I, I = 1, size(ISDIAT))]
    BCYMAI = [(33.25 + 0.5 * I, I = 1, size(BCYMAI))]
    QDBHAT = [(9.125 + 0.25 * I, I = 1, size(QDBHAT))]
    QSDBT = [(8.375 + 0.25 * I, I = 1, size(QSDBT))]
  end subroutine SET_STATE

  subroutine RUN(WRITE_SUMMARY, PRINTED, DISK, CALL_FLAG, OPEN_FIRST, BITS, TEXT)
    external :: WRITE_SUMMARY
    integer, intent(in) :: PRINTED, DISK, CALL_FLAG
    logical, intent(in) :: OPEN_FIRST
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: TEXT
    character(len=72) :: TITLE
    call SET_STATE()
    NLOG = 0
    open(61, file='message.txt', status='replace')
    if (PRINTED > 0) open(PRINTED, file='printed.txt', status='replace')
    if (DISK > 0 .and. OPEN_FIRST) open(DISK, file='disk.txt', status='replace')
    TITLE = 'A STAND TITLE FOR THE PROBE'
    call WRITE_SUMMARY(IOSUM,22,CALL_FLAG,61,PRINTED,DISK,4,'MGMT','PLOT-ID-WITH-26-CHARACTERS',2.5, &
         TITLE,7)
    close(61)
    if (PRINTED > 0) close(PRINTED)
    if (DISK > 0) close(DISK)
    BITS = [NLOG, CALL_LOG(:NLOG), IOSUM]
    TEXT = READ_BACK('message.txt') // '|' // READ_BACK('printed.txt') // '|' // READ_BACK('disk.txt') // &
           '|' // READ_BACK('probe.sum') // '|' // READ_BACK('prob.sum') // '|' // READ_BACK('fort.63')
  end subroutine RUN

  subroutine COMPARE_VARIANT(OLD, VARIANT)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    character(len=2), parameter :: HEADINGS(*) = ['CS', 'LS', 'NE', 'SN', 'ON', 'BC', 'IE', '??']
    character(len=10), parameter :: KEYWORD_FILES(3) = [character(len=10) :: ' ', 'probe.key', 'probe']
    integer :: H, PRINTED, DISK, CALL_FLAG, OPENED, KEYWORD
    CFG_VARIANTCD = VARIANT
    ! Every heading of either table, with each output switch and both
    ! ways the disk copy is connected.
    do H = 1, size(HEADINGS)
      VARACD = HEADINGS(H)
      do PRINTED = 0, 62, 62
        do DISK = 0, 63, 63
          do CALL_FLAG = 0, 1
            do OPENED = 0, 1
              do KEYWORD = 0, 2
                KEYWORD_FILE = KEYWORD_FILES(KEYWORD + 1)
                call COMPARE(OLD, PRINTED, DISK, CALL_FLAG, OPENED == 1)
              end do
            end do
          end do
        end do
      end do
    end do
  end subroutine COMPARE_VARIANT

  subroutine COMPARE(OLD, PRINTED, DISK, CALL_FLAG, OPEN_FIRST)
    external :: OLD
    integer, intent(in) :: PRINTED, DISK, CALL_FLAG
    logical, intent(in) :: OPEN_FIRST
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_TEXT, NEW_TEXT
    call RUN(OLD, PRINTED, DISK, CALL_FLAG, OPEN_FIRST, OLD_BITS, OLD_TEXT)
    call RUN(SUMOUT_FAMILY, PRINTED, DISK, CALL_FLAG, OPEN_FIRST, NEW_BITS, NEW_TEXT)
    CALLS = CALLS + 1
    if (size(OLD_BITS) /= size(NEW_BITS) .or. len(OLD_TEXT) /= len(NEW_TEXT)) then
      FAILED = FAILED + 1
      print *, 'SUMOUT ', CFG_VARIANTCD, VARACD, PRINTED, DISK, CALL_FLAG, ': output length differs'
    else if (any(OLD_BITS /= NEW_BITS) .or. OLD_TEXT /= NEW_TEXT) then
      FAILED = FAILED + 1
      print *, 'SUMOUT ', CFG_VARIANTCD, VARACD, PRINTED, DISK, CALL_FLAG, ': output differs'
    end if
  end subroutine COMPARE

end program CHECK_SUMOUT
"""
    return sources, driver

MAICAL_FLAGS = {"EM": (False, False), "IE": (True, False), "SO": (False, True), "UT": (False, False)}


def maical_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "maical_family_mod.f90", (ROOT / FAMILIES["MAICAL"][0]).read_text())
    declarations = list(map(squeeze, module))
    start = module.index("call DBCHK (DEBUG,'MAICAL',6,ICYC)")
    worker = list(map(squeeze, module[start:module.index("end subroutine ADJUST_MAI")]))
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        group = ",".join(f"'{v}'" for v in variants)
        cases.append(f"case ({group})")
        if table == "KT":
            # The dummy has no statements but RETURN.
            begin = source.index("implicit none", source.index("subroutine MAICAL_KT"))
            if source[begin + 1:source.index("end subroutine MAICAL_KT")] != ["return"]:
                errors.append("MAICAL_KT: the original is not the documented dummy")
            continue
        data, = [s for s in source if s.startswith("data ISPNUM(1:MAXSP_TABLE)")]
        values = split_fields(squeeze(data).split("/")[1])
        constant = f"integer,parameter::MAICAL_ISPNUM_{table}(MAXSP_{table})=[{','.join(values)}]"
        if constant not in declarations:
            errors.append(f"MAICAL_{table}: ISPNUM values differ from the original DATA (check 1)")
        report, convert = MAICAL_FLAGS[table]
        projected = resolve_flags(worker, {"REPORT_SITE": report, "CONVERT_SITE": convert})
        if table == "IE":
            renames = {"if(DEBUG)write(JOSTND,4)ICYC,ISISP,SITEAR(ISISP)": "if(DEBUG)write(JOSTND,3)ICYC,ISISP,SITEAR(ISISP)",
                       "if(SSSI.eq.0.)SSSI=140.0": "if(SSSI.eq.0.)SSSI=140."}
            projected = [renames.get(s, s) for s in projected]
        begin = source.index("call DBCHK (DEBUG,'MAICAL',6,ICYC)")
        original_body = [squeeze(s) for s in source[begin:source.index(f"end subroutine MAICAL_{table}")]]
        if original_body != projected:
            errors.append(f"MAICAL_{table}: projected statements differ from the original (check 3)")
        flags = ",".join(".true." if f else ".false." for f in MAICAL_FLAGS[table])
        cases.append(f"call ADJUST_MAI(MAICAL_ISPNUM_{table},{flags})")
    cases += ["case default", "call DISPATCH_UNBOUND('MAICAL_FAMILY')", "end select"]
    begin, stop = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:stop + 1])) != list(map(squeeze, cases)):
        errors.append("MAICAL: changed variant dispatch (check 3)")
    return errors


MAICAL_FIXTURES = """\
module PROBE_LOG_MOD
  implicit none
  integer :: NLOG = 0, CALL_LOG(64)
  logical :: DEBUG_ON = .false.
end module PROBE_LOG_MOD

module DBCHK_MOD
  use PROBE_LOG_MOD, only: DEBUG_ON
  implicit none
contains
  subroutine DBCHK(DEBUG, NAME, NUMBER, CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: NUMBER, CYCLE
    if (NAME /= 'MAICAL' .or. NUMBER /= 6) error stop 2
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module ADJMAI_MOD
  use PROBE_LOG_MOD, only: NLOG, CALL_LOG
  implicit none
contains
  real function ADJMAI(ISPC, SI, PERIOD, IERR)
    integer :: ISPC, IERR
    real :: SI, PERIOD
    CALL_LOG(NLOG + 1:NLOG + 3) = [ISPC, transfer(SI, 0), transfer(PERIOD, 0)]
    NLOG = NLOG + 3
    ! Some proxies exceed the 128 cap, others do not.
    ADJMAI = 0.75 * SI + 0.125 * ISPC
    IERR = 0
  end function ADJMAI
end module ADJMAI_MOD
"""


def maical_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [MAICAL_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use MAICAL_{t}_MOD, only: MAICAL_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(MAICAL_{t}, '{v}', MAXSP_{v})" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_MAICAL
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use PROBE_LOG_MOD, only: NLOG, CALL_LOG, DEBUG_ON
  use PLOT_MOD, only: ISISP, RMAI, SITEAR
  use CONTRL_MOD, only: ICYC, JOSTND
  use MAICAL_FAMILY_MOD, only: MAICAL_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0

{calls}
  CFG_VARIANTCD = 'BM'
  RMAI = -1.0; NLOG = 0
  call MAICAL_FAMILY()
  if (UNBOUND_CALLS /= 1 .or. NLOG /= 0 .or. RMAI /= -1.0) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'MAICAL calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(ADJUST, SPECIES, SITE, BITS, REPORT)
    external :: ADJUST
    integer, intent(in) :: SPECIES
    real, intent(in) :: SITE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT
    integer :: LENGTH, UNIT, I
    ICYC = 4; ISISP = SPECIES; RMAI = -1.0; NLOG = 0
    SITEAR = [(SITE + I, I = 1, size(SITEAR))]
    if (SITE == 0.0) SITEAR = 0.0
    open(newunit=JOSTND, file='report.txt', status='replace', form='formatted')
    UNIT = JOSTND
    call ADJUST()
    BITS = [ISISP, transfer(RMAI, 0), NLOG, CALL_LOG(:NLOG)]
    close(UNIT)
    open(newunit=UNIT, file='report.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: REPORT)
    if (LENGTH > 0) read(UNIT) REPORT
    close(UNIT, status='delete')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    real, parameter :: SITES(*) = [0.0, 45.5, 120.0, 190.0]
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    integer :: SPECIES, SITE, DEBUG
    CFG_VARIANTCD = VARIANT
    do DEBUG = 0, 1
      DEBUG_ON = DEBUG == 1
      do SPECIES = 0, NATIVE_SPECIES
        do SITE = 1, size(SITES)
          call RUN(OLD, SPECIES, SITES(SITE), OLD_BITS, OLD_REPORT)
          call RUN(MAICAL_FAMILY, SPECIES, SITES(SITE), NEW_BITS, NEW_REPORT)
          CALLS = CALLS + 1
          if (size(OLD_BITS) /= size(NEW_BITS) .or. OLD_REPORT /= NEW_REPORT .or. &
              len(OLD_REPORT) /= len(NEW_REPORT)) then
            FAILED = FAILED + 1
            print *, 'MAICAL ', VARIANT, SPECIES, SITES(SITE), ': results differ'
          else if (any(OLD_BITS /= NEW_BITS)) then
            FAILED = FAILED + 1
            print *, 'MAICAL ', VARIANT, SPECIES, SITES(SITE), ': results differ'
          end if
        end do
      end do
    end do
  end subroutine COMPARE

end program CHECK_MAICAL
"""
    return sources, driver

ESPADV_FLAGS = {"EM": (True, True, False), "IE": (False, True, True), "KT": (False, False, False)}


def espadv_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "espadv_family_mod.f90", (ROOT / FAMILIES["ESPADV"][0]).read_text())
    first = "if (IPREP.gt.3) go to 20"
    worker = list(map(squeeze, module[module.index(first):module.index("end subroutine PREDICT_ADVANCE")]))
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        flags = dict(zip(("EM_PROXIES", "CLEAR_12_TO_19", "CLEAR_20_TO_23"), ESPADV_FLAGS[table]))
        projected = resolve_flags(worker, flags)
        body = [squeeze(s) for s in source[source.index(first):source.index(f"end subroutine ESPADV_{table}")]]
        if body != projected:
            errors.append(f"ESPADV_{table}: projected statements differ from the original (check 3)")
        group = ",".join(f"'{v}'" for v in variants)
        values = ",".join(".true." if f else ".false." for f in ESPADV_FLAGS[table])
        cases += [f"case ({group})", f"call PREDICT_ADVANCE({values})"]
    cases += ["case default", "call DISPATCH_UNBOUND('ESPADV_FAMILY')", "end select"]
    begin, stop = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:stop + 1])) != list(map(squeeze, cases)):
        errors.append("ESPADV: changed variant dispatch (check 3)")
    return errors


def espadv_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [git_show(revision, original) for _, original, _ in tables]
    imports = "\n".join(f"  use ESPADV_{t}_MOD, only: ESPADV_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(ESPADV_{t}, '{v}')" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_ESPADV
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use ESCOMN_MOD, only: IHAB, IPHY, IPREP, NNID, BAA, BAALN, BAASQ, BWAF, BWB4, ELEVSQ, REGT, &
       SLO, TIME, XCOS, XSIN, OCURHT, OCURNF
  use ESCOM2_MOD, only: CHAB, CPRE, PADV
  use ESHAP_MOD, only: IFO, XESMLT
  use PDEN_MOD, only: OVER
  use PLOT_MOD, only: ELEV
  use ESPADV_FAMILY_MOD, only: ESPADV_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0

{calls}
  CFG_VARIANTCD = 'CI'
  PADV = -7.0
  call ESPADV_FAMILY()
  if (UNBOUND_CALLS /= 1 .or. any(PADV /= -7.0)) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'ESPADV calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine SET_SITE(CASE, FOREST, PREP)
    integer, intent(in) :: CASE, FOREST, PREP
    integer :: I, J
    IHAB = mod(CASE, 16) + 1; IPHY = mod(CASE, 2) + 1; IPREP = PREP; NNID = 2
    BAA = 40.0 + 7.5 * mod(CASE, 9); BAALN = log(BAA); BAASQ = BAA * BAA
    BWAF = 0.25 * mod(CASE, 5); BWB4 = 0.5 * mod(CASE, 3)
    ELEV = 25.0 + 4.0 * mod(CASE, 11); ELEVSQ = ELEV * ELEV
    REGT = 1.0 + mod(CASE, 4); SLO = 0.05 * mod(CASE, 8); TIME = 2.0 + mod(CASE, 6)
    XCOS = cos(0.4 * CASE) * SLO; XSIN = sin(0.4 * CASE) * SLO
    do J = 1, size(OCURHT, 2)
      do I = 1, size(OCURHT, 1)
        OCURHT(I,J) = 0.5 + 0.03125 * mod(I + J, 16)
      end do
      do I = 1, size(OCURNF, 1)
        OCURNF(I,J) = 0.25 + 0.0625 * mod(I * J, 12)
      end do
    end do
    do J = 1, 10
      CHAB(:,J) = [(0.125 * mod(I + J, 7) - 0.375, I = 1, 16)]
      CPRE(:,J) = [(0.25 * mod(I * J, 5) - 0.5, I = 1, 4)]
    end do
    IFO = FOREST
    XESMLT = [(1.0 + 0.015625 * I, I = 1, size(XESMLT))]
    OVER = 5.0
    if (btest(CASE, 2)) OVER(:, NNID) = 12.0
    PADV = -7.0
  end subroutine SET_SITE

  subroutine COMPARE(OLD, VARIANT)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, parameter :: FORESTS(*) = [1, 4, 5, 7, 14, 16, 19, 20]
    real :: OLD_PADV(size(PADV))
    integer :: CASE, F, PREP
    CFG_VARIANTCD = VARIANT
    do CASE = 0, 47
      do F = 1, size(FORESTS)
        do PREP = 1, 4
          call SET_SITE(CASE, FORESTS(F), PREP)
          call OLD()
          OLD_PADV = PADV
          call SET_SITE(CASE, FORESTS(F), PREP)
          call ESPADV_FAMILY()
          CALLS = CALLS + 1
          if (any(transfer(OLD_PADV, [0]) /= transfer(PADV, [0]))) then
            FAILED = FAILED + 1
            print *, 'ESPADV ', VARIANT, CASE, FORESTS(F), PREP, ': probabilities differ'
          end if
        end do
      end do
    end do
  end subroutine COMPARE

end program CHECK_ESPADV
"""
    return sources, driver

def nbolt_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "nbolt_family_mod.f90", (ROOT / FAMILIES["NBOLT"][0]).read_text())
    declarations = list(map(squeeze, module))
    first = "if (DEBUG) write(JOSTND,10)"
    worker = list(map(squeeze, module[module.index(first):module.index("end subroutine COUNT_BOLTS")]))
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        if table == "SN":
            # Two sets of tables, which the probe compares for every species.
            arrays = [",".join(f"NBOLT_B{n}_SN_{region}" for n in range(1, 7)) for region in ("R8", "R9")]
            cases += ["case ('SN')", "if (KODFOR .lt.900) then", f"call COUNT_BOLTS({arrays[0]},.false.)", "else",
                      f"call COUNT_BOLTS({arrays[1]},.false.)", "end if"]
            continue
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        body = [squeeze(s) for s in source[source.index(first):source.index(f"end subroutine NBOLT_{table}")]]
        # The six DATA statements moved to the module with the table names.
        for name in ("B1", "B2", "B3", "B4", "B5", "B6"):
            data, = [s for s in body if s.startswith(f"data{name}(1:MAXSP_TABLE)/")]
            moved = data.replace(f"data{name}(1:MAXSP_TABLE)/", f"dataNBOLT_{name}_{table}(1:MAXSP_{table})/")
            if moved not in declarations:
                errors.append(f"NBOLT_{table}: {name} DATA differs from the original (check 1)")
            body.remove(data)
        projected = resolve_flags(worker, {"RED_SPRUCE_SITE": table == "NE"})
        if body != projected:
            errors.append(f"NBOLT_{table}: projected statements differ from the original (check 3)")
        group = ",".join(f"'{v}'" for v in variants)
        arrays = ",".join(f"NBOLT_{n}_{table}" for n in ("B1", "B2", "B3", "B4", "B5", "B6"))
        cases += [f"case ({group})", f"call COUNT_BOLTS({arrays},{'.true.' if table == 'NE' else '.false.'})"]
    cases += ["case default", "call DISPATCH_UNBOUND('NBOLT_FAMILY')", "end select"]
    begin, stop = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:stop + 1])) != list(map(squeeze, cases)):
        errors.append("NBOLT: changed variant dispatch (check 3)")
    return errors


def nbolt_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [git_show(revision, original) for _, original, _ in tables]
    imports = "\n".join(f"  use NBOLT_{t}_MOD, only: NBOLT_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(NBOLT_{t}, '{v}', MAXSP_{v})" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_NBOLT
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use PLOT_MOD, only: BA, KODFOR
  use NBOLT_FAMILY_MOD, only: NBOLT_FAMILY
{imports}
  implicit none
  include 'PRGPRM.f90'
  integer :: CALLS = 0, FAILED = 0, IHT1, IHT2
  real :: DBHMIN(MAXSP), BFMIND(MAXSP)

{calls}
  CFG_VARIANTCD = 'IE'
  IHT1 = -5; IHT2 = -5
  call NBOLT_FAMILY(1,50.0,10.0,DBHMIN,BFMIND,60.0,4.0,8.0,6,.false.,IHT1,IHT2)
  if (UNBOUND_CALLS /= 1 .or. IHT1 /= -5 .or. IHT2 /= -5) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'NBOLT calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(COUNT, ISPC, H, D, SINDX, TOPDOB, BFTDOB, DEBUG, BITS, REPORT)
    external :: COUNT
    integer, intent(in) :: ISPC
    real, intent(in) :: H, D, SINDX, TOPDOB, BFTDOB
    logical, intent(in) :: DEBUG
    integer, intent(out) :: BITS(2)
    character(len=:), allocatable, intent(out) :: REPORT
    integer :: UNIT, LENGTH
    integer :: IHT1, IHT2
    IHT1 = -5; IHT2 = -5
    open(newunit=UNIT, file='report.txt', status='replace', form='formatted')
    call COUNT(ISPC,H,D,DBHMIN,BFMIND,SINDX,TOPDOB,BFTDOB,UNIT,DEBUG,IHT1,IHT2)
    close(UNIT)
    BITS = [IHT1, IHT2]
    open(newunit=UNIT, file='report.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: REPORT)
    if (LENGTH > 0) read(UNIT) REPORT
    close(UNIT, status='delete')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    real, parameter :: DS(*) = [3.0, 4.99, 5.0, 7.5, 9.0, 9.5, 12.0, 20.0, 34.0]
    real, parameter :: SITES(*) = [20.0, 34.9, 35.0, 65.0]
    real, parameter :: TOPS(*) = [4.0, 10.0]
    integer :: OLD_BITS(2), NEW_BITS(2), ISPC, I, J, K, ORDER
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    CFG_VARIANTCD = VARIANT
    DBHMIN = 5.0; BFMIND = 9.0
    BA = 110.0
    ! Both orders of site index for species 4 run in sequence, so the NE
    ! poor-site coefficients (bug 96) cannot persist between calls unseen.
    do ORDER = 1, 2
      KODFOR = merge(801, 908, ORDER == 1)
      do ISPC = 1, NATIVE_SPECIES
        do I = 1, size(DS)
          do J = 1, size(SITES)
            do K = 1, size(TOPS)
              call RUN(OLD, ISPC, 30.0 + 4.0 * DS(I), DS(I), SITES(merge(J, size(SITES) + 1 - J, ORDER == 1)), &
                       TOPS(K), 2.0 * TOPS(K), mod(I + J, 2) == 0, OLD_BITS, OLD_REPORT)
              call RUN(NBOLT_FAMILY, ISPC, 30.0 + 4.0 * DS(I), DS(I), SITES(merge(J, size(SITES) + 1 - J, ORDER == 1)), &
                       TOPS(K), 2.0 * TOPS(K), mod(I + J, 2) == 0, NEW_BITS, NEW_REPORT)
              CALLS = CALLS + 1
              if (any(OLD_BITS /= NEW_BITS) .or. OLD_REPORT /= NEW_REPORT .or. &
                  len(OLD_REPORT) /= len(NEW_REPORT)) then
                FAILED = FAILED + 1
                print *, 'NBOLT ', VARIANT, ISPC, DS(I), SITES(J), ': bolts or report differ'
              end if
            end do
          end do
        end do
      end do
    end do
  end subroutine COMPARE

end program CHECK_NBOLT
"""
    return sources, driver

def resolve_select(statements_: list[str], selector: str, value: str) -> list[str]:
    """Replace each SELECT CASE (selector) construct by the body of the case listing value."""
    result, index = [], 0
    while index < len(statements_):
        if statements_[index] != f"selectcase({selector})":
            result.append(statements_[index])
            index += 1
            continue
        depth, chosen, taking = 0, [], False
        for scan in range(index + 1, len(statements_)):
            item = statements_[scan]
            if item.startswith("selectcase("):
                depth += 1
            elif item == "endselect":
                if depth == 0:
                    break
                depth -= 1
            elif depth == 0 and (item.startswith("case(") or item == "casedefault"):
                labels = item[5:-1].split(",") if item.startswith("case(") else []
                taking = value in labels
                continue
            if taking:
                chosen.append(item)
        else:
            raise ValueError(f"no END SELECT for {selector}")
        result.extend(chosen)
        index = scan + 1
    return result


FMSFALL_FORMS = {"BASE": "FALL_BASE", "EM": "FALL_EM", "LS": "FALL_LS", "NE": "FALL_NE", "PN": "FALL_R6"}


def fmsfall_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "fmsfall_family_mod.f90", (ROOT / FAMILIES["FMSFALL"][0]).read_text())
    first = "IDANUW = ISWTCH"
    worker = list(map(squeeze, module[module.index(first):module.index("end subroutine SNAG_FALL")]))
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        form = FMSFALL_FORMS[table]
        projected = resolve_flags(worker, {"FORM.eq.FALL_R6": form == "FALL_R6"})
        projected = resolve_select(projected, "FORM", form)
        body = [squeeze(s) for s in source[source.index(first):source.index(f"end subroutine FMSFALL_{table}")]]
        if body != projected:
            errors.append(f"FMSFALL_{table}: projected statements differ from the original (check 3)")
        group = ",".join(f"'{v}'" for v in variants)
        cases += [f"case ({group})", f"call SNAG_FALL({form})"]
    cases += ["case default", "call DISPATCH_UNBOUND('FMSFALL_FAMILY')", "end select"]
    begin, stop = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:stop + 1])) != list(map(squeeze, cases)):
        errors.append("FMSFALL: changed variant dispatch (check 3)")
    return errors


FMSFALL_FIXTURES = """\
module PROBE_LOG_MOD
  implicit none
  integer :: NLOG = 0, CALL_LOG(64)
  logical :: DEBUG_ON = .false.
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    CALL_LOG(NLOG + 1:NLOG + size(WORDS)) = WORDS
    NLOG = NLOG + size(WORDS)
  end subroutine RECORD
end module PROBE_LOG_MOD

module DBCHK_MOD
  use PROBE_LOG_MOD, only: DEBUG_ON
  implicit none
contains
  subroutine DBCHK(DEBUG, NAME, NUMBER, CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: NUMBER, CYCLE
    if (NAME /= 'FMSFALL' .or. NUMBER /= 7) error stop 2
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module FMR6SDCY_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine FMR6SDCY(KSP, D, JYRSOFT, JADJ, JSML)
    integer :: KSP, JYRSOFT, JADJ, JSML
    real :: D
    call RECORD([61, KSP, transfer(D, 0)])
    JYRSOFT = 3 + KSP; JADJ = mod(KSP, 3); JSML = merge(1, 2, D < 15.0)
  end subroutine FMR6SDCY
end module FMR6SDCY_MOD

module FMR6FALL_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine FMR6FALL(KSP, JSML, JADJ, BASE)
    integer :: KSP, JSML, JADJ
    real :: BASE
    call RECORD([62, KSP, JSML, JADJ])
    BASE = 0.015625 * (KSP + JSML + JADJ)
  end subroutine FMR6FALL
end module FMR6FALL_MOD
"""


def fmsfall_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [FMSFALL_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use FMSFALL_{t}_MOD, only: FMSFALL_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(FMSFALL_{t}, '{v}', MAXSP_{v})" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_FMSFALL
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use PROBE_LOG_MOD, only: NLOG, CALL_LOG, DEBUG_ON
  use FMCOM_MOD, only: ALLDWN, BURNYR, FALLX, NZERO, PBSOFT, PBSMAL, PBTIME
  use CONTRL_MOD, only: ICYC, JOSTND
  use FMSFALL_FAMILY_MOD, only: FMSFALL_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0
  real :: RSOFT, RSMAL, DFALLN

{calls}
  CFG_VARIANTCD = 'SO'
  DFALLN = -1.0; NLOG = 0
  call FMSFALL_FAMILY(2000,1,10.0,100.0,50.0,1,RSOFT,RSMAL,DFALLN)
  if (UNBOUND_CALLS /= 1 .or. NLOG /= 0 .or. DFALLN /= -1.0) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'FMSFALL calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(FALL, IYR, KSP, D, DENTTL, SWITCH, BITS, REPORT)
    external :: FALL
    integer, intent(in) :: IYR, KSP, SWITCH
    real, intent(in) :: D, DENTTL
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT
    real :: RSOFT, RSMAL, DFALLN, DD, ORIG, TOTAL
    integer :: UNIT, LENGTH, Y, K, S
    RSOFT = -1.0; RSMAL = -1.0; DFALLN = -1.0; NLOG = 0
    DD = D; ORIG = 100.0; TOTAL = DENTTL; Y = IYR; K = KSP; S = SWITCH
    open(newunit=JOSTND, file='report.txt', status='replace', form='formatted')
    UNIT = JOSTND
    call FALL(Y,K,DD,ORIG,TOTAL,S,RSOFT,RSMAL,DFALLN)
    close(UNIT)
    BITS = [transfer([RSOFT, RSMAL, DFALLN, DD, ORIG, TOTAL], [0]), Y, K, S, NLOG, CALL_LOG(:NLOG)]
    open(newunit=UNIT, file='report.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: REPORT)
    if (LENGTH > 0) read(UNIT) REPORT
    close(UNIT, status='delete')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    real, parameter :: DS(*) = [0.5, 1.0, 3.0, 5.0, 8.0, 11.9, 12.0, 17.9, 18.0, 19.9, 20.0, 30.0, 45.0, 60.0]
    real, parameter :: TOTALS(*) = [0.0, 2.0, 4.0, 5.0, 6.0, 8.0, 50.0, 100.0]
    real, parameter :: SOFT(*) = [0.0, 0.5, 1.0]
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    ! Species named by the CS, SN and CI rules, and the last native one.
    integer, parameter :: TESTED(*) = [1, 2, 3, 8, 14]
    integer :: KSP, I, J, P, YEAR, DEBUG, FAST, S
    CFG_VARIANTCD = VARIANT
    ICYC = 2; BURNYR = 2000; PBTIME = 7; NZERO = 3
    do FAST = 0, 1
      do S = 1, size(TESTED) + 1
        KSP = merge(NATIVE_SPECIES, min(TESTED(min(S, size(TESTED))), NATIVE_SPECIES), S > size(TESTED))
        FALLX = merge(25.0, 1.0 + 0.0625 * mod(KSP, 5), FAST == 1)
        ALLDWN = [(merge(5.0, 60.0 + I, mod(I, 3) == 0), I = 1, size(ALLDWN))]
        do I = 1, size(DS)
          do J = 1, size(TOTALS)
            do P = 1, size(SOFT)
              PBSOFT = SOFT(P); PBSMAL = SOFT(4 - P)
              do YEAR = 2003, 2010, 7
                do DEBUG = 0, 1
                  DEBUG_ON = DEBUG == 1
                  call RUN(OLD, YEAR, KSP, DS(I), TOTALS(J), 1 + DEBUG, OLD_BITS, OLD_REPORT)
                  call RUN(FMSFALL_FAMILY, YEAR, KSP, DS(I), TOTALS(J), 1 + DEBUG, NEW_BITS, NEW_REPORT)
                  CALLS = CALLS + 1
                  if (size(OLD_BITS) /= size(NEW_BITS) .or. len(OLD_REPORT) /= len(NEW_REPORT)) then
                    FAILED = FAILED + 1
                    print *, 'FMSFALL ', VARIANT, KSP, DS(I), TOTALS(J), ': results differ'
                  else if (any(OLD_BITS /= NEW_BITS) .or. OLD_REPORT /= NEW_REPORT) then
                    FAILED = FAILED + 1
                    print *, 'FMSFALL ', VARIANT, KSP, DS(I), TOTALS(J), ': results differ'
                  end if
                end do
              end do
            end do
          end do
        end do
      end do
    end do
  end subroutine COMPARE

end program CHECK_FMSFALL
"""
    return sources, driver

BFVOL_FLAGS = {  # TOP_WOOD, NC_LOGS, KEEP_ZERO
    "BM": (True, False, False), "EM": (True, False, False), "IE": (True, False, False), "NC": (True, True, False),
    "SO": (True, False, False), "UT": (False, False, False), "WC": (False, False, True)}


def bfvol_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "bfvol_family_mod.f90", (ROOT / FAMILIES["BFVOL"][0]).read_text())
    declarations = list(map(squeeze, module))
    first = "RDANUW = VMAX"
    worker = list(map(squeeze, module[module.index(first):module.index("end subroutine BOARD_FEET")]))
    names = ("TOP_WOOD", "NC_LOGS", "KEEP_ZERO")
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        flags = BFVOL_FLAGS[table]
        if flags[0]:
            for name in ("D2HBRK", "COFBVS"):
                data, = [squeeze(s) for s in source if s.startswith(f"data {name}(1:MAXSP_TABLE)/")]
                if data.replace(f"data{name}(1:MAXSP_TABLE)/", f"dataBFVOL_{name}_{table}(1:MAXSP_{table})/") \
                        not in declarations:
                    errors.append(f"BFVOL_{table}: {name} DATA differs from the original (check 1)")
            data, = [squeeze(s) for s in source if s.startswith("data HDRATM/")]
            if data.replace("dataHDRATM/", "dataBFVOL_HDRATM/") not in declarations:
                errors.append(f"BFVOL_{table}: HDRATM DATA differs from the shared table (check 1)")
        projected = resolve_flags(worker, dict(zip(names, flags)))
        if table == "BM":
            # BM alone omits this unused-argument assignment to a local
            # that is never read.
            projected.remove("LDANUW=LCONE")
        body = [squeeze(s) for s in source[source.index(first):source.index(f"end subroutine BFVOL_{table}")]]
        if body != projected:
            errors.append(f"BFVOL_{table}: projected statements differ from the original (check 3)")
        group = ",".join(f"'{v}'" for v in variants)
        tabs = f"BFVOL_D2HBRK_{table},BFVOL_COFBVS_{table},BFVOL_HDRATM" if flags[0] else \
            "NO_TABLE,NO_TABLE,BFVOL_HDRATM"
        cases += [f"case ({group})", f"call BOARD_FEET({tabs},{','.join('.true.' if f else '.false.' for f in flags)})"]
    cases += ["case default", "call DISPATCH_UNBOUND('BFVOL_FAMILY')", "end select"]
    begin, stop = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:stop + 1])) != list(map(squeeze, cases)):
        errors.append("BFVOL: changed variant dispatch (check 3)")
    rows = default_rows((ROOT / "base/variant_defaults_mod.f90").read_text(), work, "new_defaults.f90")
    form = list(map(squeeze, file_statements(work, "formcl_base_mod.f90", (ROOT / "base/formcl_base_mod.f90").read_text())))
    body = form[form.index("RDANUW=D"):form.index("return")]
    if rows["EM"]["FORMCL"] != "FORMCL_BASE" or body != ["RDANUW=D", "IDANUW=IFOR", "FC=FRMCLS(ISPC)"]:
        errors.append("BFVOL_EM: FORMCL no longer returns FRMCLS(ISPC) (check 3)")
    return errors


BFVOL_FIXTURES = """\
module PROBE_LOG_MOD
  implicit none
  integer :: NLOG = 0, CALL_LOG(4096)
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    CALL_LOG(NLOG + 1:NLOG + size(WORDS)) = WORDS
    NLOG = NLOG + size(WORDS)
  end subroutine RECORD
end module PROBE_LOG_MOD

module FORMCL_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine FORMCL(ISPC, IFOR, D, FC)
    integer :: ISPC, IFOR
    real :: D, FC
    call RECORD([71, ISPC, IFOR, transfer(D, 0)])
    FC = 70.0 + ISPC
  end subroutine FORMCL
end module FORMCL_MOD

module RXDIBS_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine RXDIBS(D, FC, H, TD, SMDIA, GLOGLN, NUMLOG, JOSTND)
    real :: D, FC, H, TD, SMDIA(20), GLOGLN(20)
    integer :: NUMLOG, JOSTND, I
    call RECORD([72, transfer(D, 0), transfer(FC, 0), transfer(H, 0), transfer(TD, 0), JOSTND])
    NUMLOG = min(20, max(1, int(H / 16.0)))
    do I = 1, 20
      GLOGLN(I) = 16.0 + mod(I, 2)
      SMDIA(I) = D * (1.0 - 0.6 * I / (NUMLOG + 1.0))
    end do
  end subroutine RXDIBS
end module RXDIBS_MOD

module SCALEF_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine SCALEF(SMD, XLOG, FACTOR, JOSTND)
    real :: SMD, XLOG, FACTOR
    integer :: JOSTND
    call RECORD([73, transfer(SMD, 0), transfer(XLOG, 0), JOSTND])
    FACTOR = 0.5 * SMD * SMD / 16.0
  end subroutine SCALEF
end module SCALEF_MOD

module LOGS_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
  interface LOGS
    module procedure LOGS_ARGS7, LOGS_ARGS10
  end interface LOGS
contains
  subroutine LOGS_ARGS7(DBH, HT, IBCD, BDMIN, ISP, STMP, BV)
    real :: DBH, HT, BDMIN, STMP, BV
    integer :: IBCD, ISP
    call RECORD([77, transfer(DBH, 0), transfer(HT, 0), IBCD, transfer(BDMIN, 0), ISP, transfer(STMP, 0)])
    BV = DBH * HT * 0.25
  end subroutine LOGS_ARGS7
  subroutine LOGS_ARGS10(DBH, HT, ICCD, IBCD, CUMIN, BDMIN, ISP, CSTMP, BV, JOSTND)
    real :: DBH, HT, CUMIN, BDMIN, CSTMP, BV
    integer :: ICCD, IBCD, ISP, JOSTND
    call RECORD([710, transfer(DBH, 0), transfer(HT, 0), ICCD, IBCD, transfer(CUMIN, 0), &
                 transfer(BDMIN, 0), ISP, transfer(CSTMP, 0), JOSTND])
    BV = DBH * HT * 0.375
  end subroutine LOGS_ARGS10
end module LOGS_MOD
"""


def bfvol_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [BFVOL_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use BFVOL_{t}_MOD, only: BFVOL_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(BFVOL_{t}, '{v}', MAXSP_{v})" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_BFVOL
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use PROBE_LOG_MOD, only: NLOG, CALL_LOG
  use VOLSTD_MOD, only: IBTRAN, BFMIND, BFSTMP, BFTOPD, BFVEQL, BFVEQS, BTRAN
  use PLOT_MOD, only: IFOR
  use CONTRL_MOD, only: JOSTND, METHB, FRMCLS, DBHMIN
  use BFVOL_FAMILY_MOD, only: BFVOL_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0
  real :: BBFV
  logical :: FLAG

{calls}
  CFG_VARIANTCD = 'LS'
  BBFV = -1.0; NLOG = 0
  call BFVOL_FAMILY(1,10.0,60.0,6000.0,BBFV,.false.,.false.,0.9,0.0,0,FLAG)
  if (UNBOUND_CALLS /= 1 .or. NLOG /= 0 .or. BBFV /= -1.0) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'BFVOL calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(VOLUME, ISPC, D, H, TKILL, ITHT, BITS)
    external :: VOLUME
    integer, intent(in) :: ISPC, ITHT
    real, intent(in) :: D, H
    logical, intent(in) :: TKILL
    integer, allocatable, intent(out) :: BITS(:)
    real :: BBFV, DD, HH, D2H, BARK, VMAX
    logical :: TK, CONE, BTK
    integer :: SP, IT
    BBFV = -1.0; DD = D; HH = H; D2H = D * D * H; BARK = 0.9; VMAX = 12.0
    TK = TKILL; CONE = .false.; BTK = .false.; SP = ISPC; IT = ITHT; NLOG = 0
    call VOLUME(SP,DD,HH,D2H,BBFV,TK,CONE,BARK,VMAX,IT,BTK)
    BITS = [transfer([BBFV, DD, HH, D2H, BARK, VMAX], [0]), merge(1, 0, TK), merge(1, 0, BTK), SP, IT, &
            NLOG, CALL_LOG(:NLOG)]
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    ! Diameters from 1.5 inches: smaller ones index HDRATM(0) in the originals.
    real, parameter :: DS(*) = [1.5, 3.0, 6.0, 8.9, 9.0, 12.0, 20.0, 30.0, 60.0]
    real, parameter :: HS(*) = [10.0, 45.0, 90.0, 150.0]
    real, parameter :: TOPSET(3) = [6.0, 7.6, 150.0]
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    integer :: ISPC, M, I, J, K, T, TOPS
    CFG_VARIANTCD = VARIANT
    JOSTND = 6; IFOR = 3
    do ISPC = 1, NATIVE_SPECIES
      BFVEQS(:,ISPC) = [-12.0 - ISPC, 0.5, 0.01, 0.002, 0.0003, 1.5, 0.75]
      BFVEQL(:,ISPC) = [-20.0, 1.5, 0.02, 0.003, 0.0004, 1.25, 0.9]
      BFMIND(ISPC) = 9.0; BFSTMP(ISPC) = 1.0; FRMCLS(ISPC) = 80.0 + ISPC; DBHMIN(ISPC) = 5.0
      do M = 1, 7
        METHB(ISPC) = M
        do T = 0, 1
          IBTRAN(ISPC) = T
          BTRAN(ISPC) = merge(20000.0, 21.0, T == 1)
          do TOPS = 1, 3
            BFTOPD(ISPC) = TOPSET(TOPS)
            do I = 1, size(DS)
              do J = 1, size(HS)
                do K = 0, 2
                  call RUN(OLD, ISPC, DS(I), HS(J), K > 0, 1500 + 1500 * K, OLD_BITS)
                  call RUN(BFVOL_FAMILY, ISPC, DS(I), HS(J), K > 0, 1500 + 1500 * K, NEW_BITS)
                  CALLS = CALLS + 1
                  if (size(OLD_BITS) /= size(NEW_BITS)) then
                    FAILED = FAILED + 1
                    print *, 'BFVOL ', VARIANT, ISPC, M, DS(I), HS(J), ': call records differ'
                  else if (any(OLD_BITS /= NEW_BITS)) then
                    FAILED = FAILED + 1
                    print *, 'BFVOL ', VARIANT, ISPC, M, DS(I), HS(J), ': results differ'
                  end if
                end do
              end do
            end do
          end do
        end do
      end do
    end do
  end subroutine COMPARE

end program CHECK_BFVOL
"""
    return sources, driver

FMCROW_FLAGS = ("PERCENTILES", "CR_FOREST_MAP", "WC_JUNIPER", "REPORT_TOTAL")


def fmcrow_east(source: list[str], table: str, extent: int) -> list[int]:
    """Species of an original's eastern-equation CASE, expanded."""
    if table == "SN":
        return list(range(1, extent + 1))
    select = next(i for i, s in enumerate(source) if squeeze(s) in ("selectcase(SPIW)", "selectcase(ISP(I))"))
    labels = squeeze(source[select + 1])
    species = set()
    for item in labels[5:-1].split(","):
        low, colon, high = item.partition(":")
        species.update(range(int(low), (int(high) if high else extent) + 1) if colon else [int(item)])
    return sorted(species)


def fmcrow_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "fmcrow_family_mod.f90", (ROOT / FAMILIES["FMCROW"][0]).read_text())
    declarations = list(map(squeeze, module))
    native = (ROOT / "base/native_extents_mod.f90").read_text()
    start = module.index("call DBCHK (DEBUG,'FMCROW',6,ICYC)")
    worker = list(map(squeeze, module[start:module.index("end subroutine COMPUTE_CROWN_WEIGHTS")]))
    east_test = ["if(any(EAST==SPIW))then", "callFMCROWE(SPIE,SPIW,D,H,IC,SG,XV)", "else",
                 "callFMCROWW(SPIE,SPIW,D,H,ITR,IC,HP,SG,XV)", "endif"]
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        extent = int(re.search(rf"\bMAXSP_{table} = (\d+)", native)[1])
        data, = [squeeze(s) for s in source if s.startswith("data ISPMAP(1:MAXSP_TABLE)")]
        if data.replace("dataISPMAP(1:MAXSP_TABLE)", f"dataFMCROW_ISPMAP_{table}(1:MAXSP_{table})") not in declarations:
            errors.append(f"FMCROW_{table}: ISPMAP DATA differs from the original (check 1)")
        east = fmcrow_east(source, table, extent)
        constant = f"integer,parameter::FMCROW_EAST_{table}({len(east)})=[{','.join(map(str, east))}]"
        if constant not in declarations:
            errors.append(f"FMCROW_{table}: eastern species differ from the original CASE (check 1)")
        flags = dict(zip(FMCROW_FLAGS, (table != "SN", table == "CR", table == "PN", table == "SO")))
        projected = resolve_flags(worker, flags)
        at = projected.index(east_test[0])
        projected[at:at + len(east_test)] = ["callFMCROWE(SPIE,SPIW,D,H,IC,SG,XV)"] if table == "SN" else ["<EAST>"]
        first = source.index("call DBCHK (DEBUG,'FMCROW',6,ICYC)")
        body = [squeeze(s) for s in source[first:source.index(f"end subroutine FMCROW_{table}")]]
        # SPIW was just set to ISP(I); SN computes the same map index in one step.
        body = ["SG=V2T(SPIW)" if s == "SG=V2T(ISP(I))" else s for s in body]
        if table == "SN":
            at = body.index("SPI=ISPMAP(ISP(I))")
            body[at:at + 1] = ["SPIW=ISP(I)", "SPIE=ISPMAP(SPIW)"]
            body = ["callFMCROWE(SPIE,SPIW,D,H,IC,SG,XV)" if s == "callFMCROWE(SPI,ISP(I),D,H,IC,SG,XV)" else s
                    for s in body]
        else:
            at = next(i for i, s in enumerate(body) if s in ("selectcase(SPIW)", "selectcase(ISP(I))"))
            expected = ["callFMCROWE(SPIE,SPIW,D,H,IC,SG,XV)", "casedefault",
                        "callFMCROWW(SPIE,SPIW,D,H,ITR,IC,HP,SG,XV)", "endselect"]
            if body[at + 2:at + 6] != expected:
                errors.append(f"FMCROW_{table}: the crown equation calls differ (check 3)")
            body[at:at + 6] = ["<EAST>"]
        if body != projected:
            errors.append(f"FMCROW_{table}: projected statements differ from the original (check 3)")
        group = ",".join(f"'{v}'" for v in variants)
        values = ",".join(".true." if flags[n] else ".false." for n in FMCROW_FLAGS)
        cases += [f"case ({group})", f"call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_{table},FMCROW_EAST_{table},{values})"]
    cases += ["case default", "call DISPATCH_UNBOUND('FMCROW_FAMILY')", "end select"]
    begin, stop = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:stop + 1])) != list(map(squeeze, cases)):
        errors.append("FMCROW: changed variant dispatch (check 3)")
    return errors


FMCROW_FIXTURES = """\
module PROBE_LOG_MOD
  implicit none
  integer :: NLOG = 0, CALL_LOG(200000)
  logical :: DEBUG_ON = .false.
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    CALL_LOG(NLOG + 1:NLOG + size(WORDS)) = WORDS
    NLOG = NLOG + size(WORDS)
  end subroutine RECORD
end module PROBE_LOG_MOD

module DBCHK_MOD
  use PROBE_LOG_MOD, only: DEBUG_ON
  implicit none
contains
  subroutine DBCHK(DEBUG, NAME, NUMBER, CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: NUMBER, CYCLE
    if (NAME /= 'FMCROW' .or. NUMBER /= 6) error stop 2
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module RDPSRT_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine RDPSRT(N, A, INDEX, LSEQ)
    integer :: N, INDEX(*), I
    real :: A(*)
    logical :: LSEQ
    call RECORD([81, N, merge(1, 0, LSEQ)])
    INDEX(1:N) = [(N + 1 - I, I = 1, N)]
  end subroutine RDPSRT
end module RDPSRT_MOD

module PCTILE_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine PCTILE(N, INDEX, DENS, PCT, TOTAL)
    integer :: N, INDEX(*), I
    real :: DENS(*), PCT(*), TOTAL
    call RECORD([82, N, INDEX(1), INDEX(N)])
    PCT(1:N) = [(100.0 * I / N, I = 1, N)]
    TOTAL = sum(DENS(1:N))
  end subroutine PCTILE
end module PCTILE_MOD

module FMCROWW_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine FMCROWW(SPI, ISPC, D, H, ITRNC, IC, HP, SG, XV)
    integer :: SPI, ISPC, ITRNC, IC, J
    real :: D, H, HP, SG, XV(0:5)
    call RECORD([83, SPI, ISPC, transfer(D, 0), transfer(H, 0), ITRNC, IC, transfer(HP, 0), transfer(SG, 0)])
    XV = [(0.125 * J + 0.01 * SPI + 0.001 * D, J = 0, 5)]
  end subroutine FMCROWW
end module FMCROWW_MOD

module FMCROWE_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine FMCROWE(SPI, SPIW, D, H, IC, SG, XV)
    integer :: SPI, SPIW, IC, J
    real :: D, H, SG, XV(0:5)
    call RECORD([84, SPI, SPIW, transfer(D, 0), transfer(H, 0), IC, transfer(SG, 0)])
    XV = [(0.25 * J + 0.02 * SPI + 0.002 * H, J = 0, 5)]
  end subroutine FMCROWE
end module FMCROWE_MOD
"""


def fmcrow_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [FMCROW_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use FMCROW_{t}_MOD, only: FMCROW_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(FMCROW_{t}, '{v}', MAXSP_{v})" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_FMCROW
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use PROBE_LOG_MOD, only: NLOG, CALL_LOG, DEBUG_ON
  use FMCOM_MOD, only: CROWNW, GROW, V2T
  use ARRAYS_MOD, only: DBH, HT, ICR, ISP, ITRUNC, PROB
  use PLOT_MOD, only: KODFOR
  use CONTRL_MOD, only: VARACD, ICYC, ITRN, JOSTND
  use FMCROW_FAMILY_MOD, only: FMCROW_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0

{calls}
  CFG_VARIANTCD = 'LS'
  NLOG = 0
  call FMCROW_FAMILY()
  if (UNBOUND_CALLS /= 1 .or. NLOG /= 0) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'FMCROW calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine SET_STAND(NATIVE_SPECIES, TREES, FOREST)
    integer, intent(in) :: NATIVE_SPECIES, TREES, FOREST
    integer :: I
    ICYC = 2; ITRN = TREES; KODFOR = FOREST
    CROWNW = -1.0
    do I = 1, max(TREES, 1)
      ISP(I) = mod(I - 1, NATIVE_SPECIES) + 1
      DBH(I) = 1.0 + 0.5 * mod(I * 7, 60)
      HT(I) = 5.0 + 2.0 * mod(I * 11, 70)
      ICR(I) = 10 + mod(I * 13, 85)
      ITRUNC(I) = mod(I, 4) * 1500
      PROB(I) = 1.0 + mod(I, 9)
      GROW(I) = mod(I, 3) - 1
    end do
    V2T = [(0.3 + 0.002 * I, I = 1, size(V2T))]
  end subroutine SET_STAND

  subroutine RUN(WEIGH, NATIVE_SPECIES, TREES, FOREST, BITS, REPORT)
    external :: WEIGH
    integer, intent(in) :: NATIVE_SPECIES, TREES, FOREST
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT
    integer :: UNIT, LENGTH, N
    call SET_STAND(NATIVE_SPECIES, TREES, FOREST)
    NLOG = 0
    open(newunit=JOSTND, file='report.txt', status='replace', form='formatted')
    UNIT = JOSTND
    call WEIGH()
    close(UNIT)
    N = max(TREES, 1)
    BITS = [NLOG, CALL_LOG(:NLOG), transfer(CROWNW(:N,:), [0]), transfer(GROW(:N), [0])]
    open(newunit=UNIT, file='report.txt', status='old', access='stream', form='unformatted')
    inquire(unit=UNIT, size=LENGTH)
    allocate(character(len=LENGTH) :: REPORT)
    if (LENGTH > 0) read(UNIT) REPORT
    close(UNIT, status='delete')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    ! Forests in order: CR's species-13 map changes in 203 and stays (bug 98).
    integer, parameter :: FORESTS(*) = [110, 203, 110, 207, 102]
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    integer :: F, DEBUG, TREES
    CFG_VARIANTCD = VARIANT
    VARACD = VARIANT
    do F = 1, size(FORESTS)
      do DEBUG = 0, 1
        DEBUG_ON = DEBUG == 1
        do TREES = 0, 3 * NATIVE_SPECIES, 3 * NATIVE_SPECIES
          call RUN(OLD, NATIVE_SPECIES, TREES, FORESTS(F), OLD_BITS, OLD_REPORT)
          call RUN(FMCROW_FAMILY, NATIVE_SPECIES, TREES, FORESTS(F), NEW_BITS, NEW_REPORT)
          CALLS = CALLS + 1
          if (size(OLD_BITS) /= size(NEW_BITS) .or. len(OLD_REPORT) /= len(NEW_REPORT)) then
            FAILED = FAILED + 1
            print *, 'FMCROW ', VARIANT, FORESTS(F), TREES, ': results differ'
          else if (any(OLD_BITS /= NEW_BITS) .or. OLD_REPORT /= NEW_REPORT) then
            FAILED = FAILED + 1
            print *, 'FMCROW ', VARIANT, FORESTS(F), TREES, ': results differ'
          end if
        end do
      end do
    end do
  end subroutine COMPARE

end program CHECK_FMCROW
"""
    return sources, driver

def dbsfmpf_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "dbsfmpf_family_mod.f90", (ROOT / FAMILIES["DBSFMPF"][0]).read_text())
    first = "if (IPOTFIRE.eq.0) return"
    begin, end = module.index(first), module.index("end subroutine WRITE_POTENTIAL_FIRE")
    body = list(map(squeeze, module[begin:end]))
    body.remove("EASTERN=VARACD.eq.'SN'.or.VARACD.eq.'CS'.or.(METRIC_UNITS.and.VARACD.eq.'ON')")
    cases = ["select case (CFG_VARIANTCD)"]
    for table, original, variants in tables:
        metric = table == "METRIC"
        units = "METRIC" if metric else "IMPERIAL"
        suffix, paren = ("_Metric", "(") if metric else ("", " (")
        east, west = f"FVS_PotFire_East{suffix}", f"FVS_PotFire{suffix}"
        names = f"character(len=*),parameter::EAST_{units}='{east}',WEST_{units}='{west}'"
        if names not in map(squeeze, module):
            errors.append(f"DBSFMPF_{table}: table names changed")
        positive = "(VARACD.eq.'SN').or.(VARACD.eq.'CS')" + (".or.(VARACD.eq.'ON')" if metric else "")
        negative = "(VARACD.ne.'SN').and.(VARACD.ne.'CS')" + (".and.(VARACD.ne.'ON')" if metric else "")
        replacements = {
            ".not.EASTERN": negative,
            "EASTERN": positive,
            "EAST_TABLE//CHAR(0)": f'"{east}"//CHAR(0)',
            "OTHER_TABLE//CHAR(0)": f'"{west}"//CHAR(0)',
            "'CREATE TABLE '//EAST_TABLE//'('//": f"'CREATE TABLE {east}('//",
            "'CREATE TABLE '//OTHER_TABLE//OTHER_PAREN//": f"'CREATE TABLE {west}{paren}'//",
            "'INSERT INTO '//OTHER_TABLE//' (CaseID,'": f"'INSERT INTO {west} (CaseID,'",
            'EAST_TABLE//" exec direct east error:"': f'"{east} exec direct east error:"',
            'OTHER_TABLE//" west exec direct error:"': f'"{west} west exec direct error:"',
            'OTHER_TABLE//" prepare error:"': f'"{west} prepare error:"',
        }
        projected = resolve_flags(body, {"METRIC_UNITS": metric})
        for new, old in replacements.items():
            projected = [s.replace(new, old) for s in projected]
        source = file_statements(work, f"old/{original}", git_show(revision, original))
        expected = list(map(squeeze, source[source.index(first):source.index(f"end subroutine DBSFMPF_{table}")]))
        if projected != expected:
            difference = next(((a[:65], b[:65]) for a, b in zip(projected, expected) if a != b), ())
            errors.append(f"DBSFMPF_{table}: projected SQL or bind sequence differs (check 3): {difference}")
        group = ",".join(f"'{v}'" for v in variants)
        flag = ".true." if metric else ".false."
        cases += [f"case ({group})", f"call WRITE_POTENTIAL_FIRE({flag},EAST_{units},WEST_{units},'{paren}')"]
    cases += ["case default", "call DISPATCH_UNBOUND('DBSFMPF_FAMILY')", "end select"]
    begin, end = module.index("select case (CFG_VARIANTCD)"), module.index("end select")
    if list(map(squeeze, module[begin:end + 1])) != list(map(squeeze, cases)):
        errors.append("DBSFMPF: changed variant dispatch (check 3)")
    return errors


def dbsfmpf_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    # The real fuel-binding helper runs against a fixture recording every
    # SQLite call and preserving its integer or double precision payload.
    trace = """\
module SQL_TRACE_MOD
  use iso_fortran_env, only: int64
  implicit none
  integer :: MODE, N
  integer(int64) :: LOG_ENTRIES(4,80)
  character(len=2000) :: TEXT(3)
contains
  subroutine RECORD_SQL(OP,HANDLE,COLUMN,VALUE)
    integer, intent(in) :: OP,HANDLE,COLUMN
    integer(int64), intent(in) :: VALUE
    N = N + 1
    LOG_ENTRIES(:,N) = [int(OP,int64),int(HANDLE,int64),int(COLUMN,int64),VALUE]
  end subroutine RECORD_SQL
end module SQL_TRACE_MOD

module DBSCASE_MOD
  use DB_STATE_MOD, only: CASEID
  use SQL_TRACE_MOD
  implicit none
contains
  subroutine DBSCASE(FLAG)
    integer, intent(in) :: FLAG
    CASEID = '00000000-d111-0000-0000-000000000001'
    call RECORD_SQL(8,0,FLAG,0_int64)
  end subroutine DBSCASE
end module DBSCASE_MOD

integer function fsql3_errmsg(HANDLE,MSG,LENGTH)
  use SQL_TRACE_MOD
  implicit none
  integer :: HANDLE,LENGTH
  character(len=*) :: MSG
  call RECORD_SQL(9,HANDLE,LENGTH,0_int64)
  MSG = 'probe failure'
  fsql3_errmsg = 13
end function fsql3_errmsg
"""
    for index, (name, failure) in enumerate((("tableexists", "merge(1,0,MODE == 0)"),
                                             ("exec", "merge(1,0,MODE == 2)"),
                                             ("prepare", "merge(1,0,MODE == 3)")), start=1):
        trace += f"""\
integer function fsql3_{name}(HANDLE,SQL)
  use SQL_TRACE_MOD
  implicit none
  integer :: HANDLE
  character(len=*) :: SQL
  call RECORD_SQL({index},HANDLE,len(SQL),0_int64)
  TEXT({index}) = SQL
  fsql3_{name} = {failure}
end function fsql3_{name}
"""
    for index, (name, kind, bits) in enumerate((("int", "integer", "int(VALUE,int64)"),
                                               ("double", "double precision", "transfer(VALUE,0_int64)")), start=4):
        trace += f"""\
integer function fsql3_bind_{name}(HANDLE,COLUMN,VALUE)
  use SQL_TRACE_MOD
  implicit none
  integer :: HANDLE,COLUMN
  {kind} :: VALUE
  call RECORD_SQL({index},HANDLE,COLUMN,{bits})
  fsql3_bind_{name} = 0
end function fsql3_bind_{name}
"""
    for index, name in enumerate(("step", "finalize"), start=6):
        trace += f"""\
integer function fsql3_{name}(HANDLE)
  use SQL_TRACE_MOD
  implicit none
  integer :: HANDLE
  call RECORD_SQL({index},HANDLE,0,0_int64)
  fsql3_{name} = merge(1,0,MODE == {index - 2})
end function fsql3_{name}
"""
    sources = [trace, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use DBSFMPF_{t}_MOD, only: DBSFMPF_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(DBSFMPF_{t}, '{v}')" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_DBSFMPF
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use DBSFMPF_FAMILY_MOD, only: DBSFMPF_FAMILY
  use SQL_TRACE_MOD
  use DB_STATE_MOD, only: IPOTFIRE, IOUTDBREF, IINDBREF, CASEID
  use CONTRL_MOD, only: VARACD
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0, RESULT(4)

{calls}
  CFG_VARIANTCD = '??'
  call RUN(DBSFMPF_FAMILY,1,RESULT)
  if (UNBOUND_CALLS /= 1 .or. any(RESULT /= [1,77,0,0])) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'DBSFMPF calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(WRITER, SWITCH, RESULT)
    external :: WRITER
    integer, intent(in) :: SWITCH
    integer, intent(out) :: RESULT(4)
    integer :: KODE
    IPOTFIRE = SWITCH
    IOUTDBREF = 7
    IINDBREF = 8
    CASEID = ' '
    KODE = 77
    N = 0
    LOG_ENTRIES = 0
    TEXT = ' '
    call WRITER(2026,' stand name               ',1.25,2.5,4.0,6.5,'first   ','second  ', &
         &0.125,0.25,18.5,21.75,12,0.625,12,13,17,20,1.125,2.375, &
         &[1,2,3,4],[0.105,0.205,0.345,0.345],[5,6,7,8],[0.155,0.255,0.295,0.295],KODE)
    RESULT = [IPOTFIRE,KODE,N,len_trim(CASEID)]
  end subroutine RUN

  subroutine COMPARE(OLD,VARIANT)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    character(len=2), parameter :: REGIONS(4) = ['IE','SN','CS','ON']
    integer :: REGION, SWITCH, TEST, ORIGINAL(4), MERGED(4)
    integer(int64) :: PREVIOUS(4,80)
    character(len=2000) :: OLD_TEXT(3)
    CFG_VARIANTCD = VARIANT
    do REGION = 1,size(REGIONS)
      VARACD = REGIONS(REGION)
      do SWITCH = 0,2
        do TEST = 0,5
          MODE = TEST
          call RUN(OLD,SWITCH,ORIGINAL)
          PREVIOUS = LOG_ENTRIES
          OLD_TEXT = TEXT
          call RUN(DBSFMPF_FAMILY,SWITCH,MERGED)
          CALLS = CALLS + 1
          if (any(ORIGINAL /= MERGED) .or. any(PREVIOUS /= LOG_ENTRIES) .or. any(OLD_TEXT /= TEXT)) then
            print *, 'DBSFMPF ', VARIANT, VARACD, SWITCH, MODE, ': SQL call or state differs'
            FAILED = FAILED + 1
          end if
        end do
      end do
    end do
  end subroutine COMPARE
end program CHECK_DBSFMPF
"""
    return sources, driver



def varmrt_static(tables, revision: str, work: Path) -> list[str]:
    from module_inventory import labelled_statements

    def labelled(path: str, text: str) -> list[tuple[str, str]]:
        source = work / path
        source.parent.mkdir(parents=True, exist_ok=True)
        source.write_text(text)
        return [(label, squeeze(code)) for _, label, code in labelled_statements(str(source))]

    def section(rows, first, last):
        start = rows.index(("", first))
        return rows[start:rows.index(("", last), start)]

    errors = []
    first = "if(DEBUG)write(JOSTND,20)ICYC,TOKILL"
    passes = "NPASS=IFIX(TOKILL/PASS1)+1"
    allocation = "callMORTALLOC(TOKILL,DEBUG,SUMKIL,PASS1,TEMKIL,JPASS,EFFTR,TEMWK2)"
    alloc_path = "vbase/mortalloc_mod.f90"
    base_rows = labelled("old/" + alloc_path, git_show(revision, alloc_path))
    alloc_rows = labelled("new/" + alloc_path, (ROOT / alloc_path).read_text())
    tail = section(alloc_rows, passes, "endsubroutineMORTALLOC")
    if tail != section(base_rows, passes, "endsubroutineMORTALLOC"):
        errors.append("VARMRT: MORTALLOC allocation passes changed")
    module = labelled("varmrt_family_mod.f90", (ROOT / FAMILIES["VARMRT"][0]).read_text())
    body = section(module, first, "endsubroutineDISTRIBUTE_MORTALITY")
    forms = {"CR": "CROWN_RATIO", "VBASE": "RELATIVE_HEIGHT", "WS": "MIXED_CROWN"}
    statements_ = [s for _, s in module]

    for table, path, variants in tables:
        original = labelled("old/" + path, git_show(revision, path))
        source = [s for _, s in original]
        form = forms.get(table, "PERCENTILE")
        for variant in variants:
            bank = variant if table == "VBASE" else table
            old_name = f"VARADJ{bank}" if table == "VBASE" else "VARADJ(1:MAXSP_TABLE)"
            old_values, = [s.split("/", 1)[1][:-1] for s in source if s.startswith(f"data{old_name}/")]
            new_bank = f"real,parameter::VARADJ_{bank}(MAXSP_{bank})=[{old_values}]"
            if new_bank not in statements_:
                errors.append(f"VARMRT_{variant}: literal bank or native extent changed")
            wrapper = section(module, "selectcase(CFG_VARIANTCD)", "endsubroutineVARMRT_FAMILY")
            if resolve_select([s for _, s in wrapper], "CFG_VARIANTCD", f"'{variant}'") != [
                f"callDISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ_{bank},{form})"
            ]:
                errors.append(f"VARMRT_{variant}: wrong coefficient bank or equation form")

        # Compare the labelled statements after fixing the form. VBASE used
        # a scalar read from its selected native bank, so normalize that read.
        before = section(original, first, f"endsubroutineVARMRT_{table}")
        if table == "VBASE":
            groups = section(before, "selectcase(CFG_VARIANTCD)", "RELHTA=100.")
            assert groups == [("", s) for s in [
                "selectcase(CFG_VARIANTCD)", "case('CS')", "VARADJ=VARADJCS(JSPC)",
                "case('LS')", "VARADJ=VARADJLS(JSPC)", "case('NE')", "VARADJ=VARADJNE(JSPC)", "endselect"
            ]]
            before = [(label, s.replace("(1.0-VARADJ)", "(1.0-VARADJ(JSPC))"))
                      for label, s in before if (label, s) not in groups]
        if ("", allocation) not in before:
            start = before.index(("", passes))
            if before[start:] != tail:
                errors.append(f"VARMRT_{table}: inlined allocation differs from MORTALLOC")
            before = before[:start] + [("", allocation), ("", "return")]
        # The FORM cases have no labels; the original loop and FORMAT
        # labels stay attached to their statements.
        projected = resolve_select([f"{label} {s}" if label else s for label, s in body], "FORM", form)
        expected = [f"{label} {s}" if label else s for label, s in before]
        if projected != expected:
            first_diff = next(((a, b) for a, b in zip(projected, expected) if a != b), ())
            errors.append(f"VARMRT_{table}: executable statements differ: {first_diff}")
    return errors


def varmrt_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [git_show(revision, path) for _, path, _ in tables]
    imports = "\n".join(f"  use VARMRT_{t}_MOD, only: VARMRT_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(VARMRT_{t}, '{v}', MAXSP_{v})" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_VARMRT
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use ARRAYS_MOD, only: HT, ICR, ISP, PCT, PROB, WK2
  use PLOT_MOD, only: AVH
  use CONTRL_MOD, only: ICYC, ITRN, JOSTND
  use VARMRT_FAMILY_MOD, only: VARMRT_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0
  real :: TOKILL, SUMKIL

{calls}
  CFG_VARIANTCD = 'ON'
  TOKILL = 2.0
  SUMKIL = -99.0
  call VARMRT_FAMILY(TOKILL,.false.,SUMKIL)
  if (UNBOUND_CALLS /= 1 .or. TOKILL /= 2.0 .or. SUMKIL /= -99.0) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'VARMRT calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(MORTALITY, NATIVE_SPECIES, PATTERN, DEBUG, KILL_CASE, BITS, REPORT)
    external :: MORTALITY
    integer, intent(in) :: NATIVE_SPECIES, PATTERN, KILL_CASE
    logical, intent(in) :: DEBUG
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT
    real :: TARGET, KILLED
    integer :: I, N
    ! Use every native species with several height, crown and density values.
    ! The percentile sentinel also exercises the preserved upper clamp.
    ICYC = 2
    ITRN = 3 * NATIVE_SPECIES
    AVH = 55.0
    if (PATTERN == 1) AVH = 0.0
    N = ITRN + 1
    do I = 1, N
       ISP(I) = 1 + mod(I - 1, NATIVE_SPECIES)
       HT(I) = 2.0 + mod(13 * I + PATTERN, 120)
       ICR(I) = 18 + mod(17 * I + PATTERN, 70)
       PCT(I) = real(mod(31 * I + PATTERN, 101))
       PROB(I) = 4.0 + 0.25 * mod(I + PATTERN, 29)
       WK2(I) = 0.07 * mod(I, 17)
    end do
    if (PATTERN == 3) PCT(1) = -20.0
    WK2(N) = -99.0

    ! Background, a fraction of one pass, and sustained density mortality.
    TARGET = 0.0
    if (KILL_CASE == 1) TARGET = 0.03125
    if (KILL_CASE == 2) TARGET = 0.25 * sum(PROB(:ITRN))
    if (KILL_CASE == 3) TARGET = 0.55 * sum(PROB(:ITRN))
    KILLED = -99.0
    open(newunit=JOSTND, file='report.txt', status='replace', form='formatted')
    call MORTALITY(TARGET, DEBUG, KILLED)
    close(JOSTND)
    REPORT = READ_BACK('report.txt')
    BITS = [transfer([TARGET,KILLED,AVH], [0]), transfer(WK2(:N), [0]), &
            transfer(PROB(:N), [0]), transfer(HT(:N), [0]), transfer(PCT(:N), [0]), ICR(:N), ISP(:N)]
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    integer :: PATTERN, DEBUG, KILL_CASE
    CFG_VARIANTCD = VARIANT
    do PATTERN = 1, 3
       do DEBUG = 0, 1
          do KILL_CASE = 0, 3
             call RUN(OLD, NATIVE_SPECIES, PATTERN, DEBUG == 1, KILL_CASE, OLD_BITS, OLD_REPORT)
             call RUN(VARMRT_FAMILY, NATIVE_SPECIES, PATTERN, DEBUG == 1, KILL_CASE, NEW_BITS, NEW_REPORT)
             CALLS = CALLS + 1
             if (any(OLD_BITS /= NEW_BITS) .or. len(OLD_REPORT) /= len(NEW_REPORT) .or. OLD_REPORT /= NEW_REPORT) then
                FAILED = FAILED + 1
                print *, VARIANT, PATTERN, DEBUG, KILL_CASE, ' results or diagnostics differ'
             end if
          end do
       end do
    end do
  end subroutine COMPARE

{read_back_source()}
end program CHECK_VARMRT
"""
    return sources, driver


def fmfout_static(tables, revision: str, work: Path) -> list[str]:
    from module_inventory import labelled_statements

    def executable(name: str, text: str, worker: str) -> list[str]:
        path = work / name
        path.write_text(text)
        rows = [f"{label} {squeeze(code)}" if label else squeeze(code)
                for _, label, code in labelled_statements(str(path))]
        begin = next(i for i, s in enumerate(rows) if s.startswith("callDBCHK("))
        return rows[begin:rows.index(f"endsubroutine{worker}", begin)]

    errors = []
    module = (ROOT / FAMILIES["FMFOUT"][0]).read_text()
    statements_ = file_statements(work, "fmfout-family.f90", module)
    if list(map(squeeze, statements_[statements_.index("select case (CFG_VARIANTCD)"):statements_.index("end select")+1])) != [
        "selectcase(CFG_VARIANTCD)", "case('BC','ON')",
        "callWRITE_FIRE_REPORTS(IYR,FLAME,FMD,IFIRE,CFTMP,.true.)", "casedefault",
        "callWRITE_FIRE_REPORTS(IYR,FLAME,FMD,IFIRE,CFTMP,.false.)", "endselect"
    ]:
        errors.append("FMFOUT: variant unit selection changed")
    body = executable("fmfout-new.f90", module, "WRITE_FIRE_REPORTS")
    metric_labels = {203, 205, 207, 208, 320, 321, 420}
    for table, path, _ in tables:
        metric = table == "METRIC"
        flags = resolve_flags(body, {"METRIC_UNITS": metric})
        projected = []
        for stmt in flags:
            if re.match(r"\d+ format", stmt):
                label, _, fmt = stmt.partition(" ")
                if int(label) in metric_labels and metric:
                    continue
                if int(label) - 2000 in metric_labels:
                    if not metric:
                        continue
                    stmt = f"{int(label) - 2000} {fmt}"
            if metric:
                for label in metric_labels:
                    stmt = stmt.replace(f"write(JROUT,{2000 + label})", f"write(JROUT,{label})")
            projected.append(stmt)
        before = executable(f"fmfout-{table.lower()}.f90", git_show(revision, path), f"FMFOUT_{table}")
        if projected != before:
            first = next(((a, b) for a, b in zip(projected, before) if a != b), ())
            errors.append(f"FMFOUT_{table}: projected report or database sequence differs: {first}")
    return errors


def fmfout_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    fixtures = """\
module FMFOUT_FIXTURE_MOD
  implicit none
  integer :: NLOG, LOG_WORDS(30000), REPORT_UNIT
  logical :: DEBUG_ON, SQL_ONLY_FUEL, SQL_ONLY_MORT
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    LOG_WORDS(NLOG+1:NLOG+size(WORDS)) = WORDS
    NLOG = NLOG+size(WORDS)
  end subroutine RECORD
end module FMFOUT_FIXTURE_MOD

module DBCHK_MOD
  use FMFOUT_FIXTURE_MOD, only: DEBUG_ON
contains
  subroutine DBCHK(DEBUG, NAME, WIDTH, CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: WIDTH, CYCLE
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module GENRPT_MOD
  use FMFOUT_FIXTURE_MOD, only: REPORT_UNIT
contains
  subroutine GETLUN(UNIT)
    integer :: UNIT
    UNIT = REPORT_UNIT
  end subroutine GETLUN
end module GENRPT_MOD

module FMBURNREPORT_MOD
  use FMFOUT_FIXTURE_MOD, only: RECORD
contains
  subroutine FMBURNREPORT(YEAR, FLAME, MODEL, FIRE_TYPE, LABEL, UNIT)
    integer :: YEAR, MODEL, FIRE_TYPE, UNIT
    real :: FLAME
    character(len=*) :: LABEL
    call RECORD([1, YEAR, transfer(FLAME, 0), MODEL, FIRE_TYPE, UNIT])
    write(UNIT,'(a)') LABEL
  end subroutine FMBURNREPORT
end module FMBURNREPORT_MOD

module DBSFMFUEL_MOD
  use FMFOUT_FIXTURE_MOD, only: RECORD, SQL_ONLY_FUEL
contains
  subroutine DBSFMFUEL(YEAR,NPLT,MSE,LITTER,DUFF,CLT3,CGT3,C3TO6,C6TO12,CGT12,HERB,CROWN,CTOTAL, &
       &PERCDUFF,PERCGT3,PERTRCR,SM25,SM10,KODE)
    integer :: YEAR, PERTRCR, KODE
    character(len=26) :: NPLT
    real :: MSE,LITTER,DUFF,CLT3,CGT3,C3TO6,C6TO12,CGT12,HERB,CROWN,CTOTAL,PERCDUFF,PERCGT3,SM25,SM10
    call RECORD([2, YEAR, PERTRCR, KODE, transfer([MSE,LITTER,DUFF,CLT3,CGT3,C3TO6,C6TO12,CGT12, &
         &HERB,CROWN,CTOTAL,PERCDUFF,PERCGT3,SM25,SM10], [0])])
    if (SQL_ONLY_FUEL) KODE = 0
  end subroutine DBSFMFUEL
end module DBSFMFUEL_MOD

module DBSFMMORT_MOD
  use FMFOUT_FIXTURE_MOD, only: RECORD, SQL_ONLY_MORT
  implicit none
  include 'PRGPRM.f90'
contains
  subroutine DBSFMMORT(YEAR,KILLED,TOTAL,BAKILL,VOKILL,KODE)
    integer :: YEAR, KODE
    real :: KILLED(MAXSP+1,8), TOTAL(MAXSP+1,8), BAKILL(MAXSP+1), VOKILL(MAXSP+1)
    call RECORD([3, YEAR, KODE, transfer(KILLED, [0]), transfer(TOTAL, [0]), &
         &transfer(BAKILL, [0]), transfer(VOKILL, [0])])
    if (SQL_ONLY_MORT) KODE = 0
  end subroutine DBSFMMORT
end module DBSFMMORT_MOD
"""
    sources = [fixtures, *(git_show(revision, path) for _, path, _ in tables)]
    imports = "\n".join(f"  use FMFOUT_{t}_MOD, only: FMFOUT_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(FMFOUT_{t}, '{v}', MAXSP_{v})" for t, _, vs in tables for v in vs)
    driver = f"""\
program CHECK_FMFOUT
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP
  use NATIVE_EXTENTS_MOD
  use FMFOUT_FIXTURE_MOD
  use FMCOM_MOD, only: CRBURN, CURKIL, CWD, FMPROB
  use FMFCOM_MOD, only: BURNED, BURNLV, BURNCR, EXPOSR, IDBRN, IDFUL, IDMRT, IFLPAS, IMRPAS, LOWDBH, SMOKE
  use ARRAYS_MOD, only: CFV, DBH, ISP, MCFV
  use PLOT_MOD, only: MGMID, NPLT, JSP
  use CONTRL_MOD, only: VARACD, ICYC, ITRN, JOSTND
  use FMFOUT_FAMILY_MOD, only: FMFOUT_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0

{calls}
  print '(a,i0,a,i0)', 'FMFOUT calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(REPORT_FIRE, FIRE_TYPE, REPORT_CASE, STAND_CASE, BITS, REPORT, DIAGNOSTICS)
    interface
       subroutine REPORT_FIRE(IYR, FLAME, FMD, IFIRE, CFTMP)
         integer :: IYR,FMD,IFIRE
         real :: FLAME
         character(len=*) :: CFTMP
       end subroutine REPORT_FIRE
    end interface
    integer, intent(in) :: FIRE_TYPE, REPORT_CASE, STAND_CASE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT, DIAGNOSTICS
    integer :: I, N, YEAR, MODEL, KIND_OF_FIRE
    real :: FLAME

    YEAR = 2020
    MODEL = 10
    KIND_OF_FIRE = FIRE_TYPE
    FLAME = 24.25
    ICYC = 4
    ITRN = CFG_MAXSP + 2
    N = ITRN + 1
    if (STAND_CASE == 2) ITRN = 0
    NPLT = 'MRG03 Fire Reporting Stand'
    MGMID = 'TEST'
    do I = 1, N
       ISP(I) = 1 + mod(I - 1, CFG_MAXSP)
       write(JSP(ISP(I)),'(i3.3)') ISP(I)
       CFV(I) = I * 13.25
       MCFV(I) = I * 6.5
       CURKIL(I) = 0.5 * mod(I, 13)
       FMPROB(I) = 0.25 * mod(I, 63)
       DBH(I) = 0.5 + real(mod(I * 3, 26))
    end do
    ISP(N-1) = 0
    DBH(N-2) = 0.25
    LOWDBH = [1.,3.,5.,7.,9.,11.,13.]
    BURNED = 2.5
    BURNLV = [0.75, 1.25]
    BURNCR = 0.125
    CRBURN = 0.125
    EXPOSR = 23.25
    SMOKE = [1.5, 2.75]
    CWD = 0.375
    if (STAND_CASE == 2) then
       BURNED = 0.0
       CWD = 0.0
       CRBURN = -0.75
    end if
    IDBRN = 43
    IDFUL = 44
    IDMRT = 45
    if (REPORT_CASE == 4) then
       IDFUL = 0
       IDMRT = 0
    end if
    IFLPAS = 0
    IMRPAS = 0
    if (REPORT_CASE == 5) then
       IFLPAS = 1
       IMRPAS = 1
    end if
    SQL_ONLY_FUEL = REPORT_CASE == 2
    SQL_ONLY_MORT = REPORT_CASE == 3
    DEBUG_ON = STAND_CASE /= 2
    NLOG = 0
    open(newunit=REPORT_UNIT, file='fire-report.txt', status='replace', form='formatted')
    open(newunit=JOSTND, file='fire-debug.txt', status='replace', form='formatted')
    call REPORT_FIRE(YEAR,FLAME,MODEL,KIND_OF_FIRE,'TEST FIRE')
    close(REPORT_UNIT)
    close(JOSTND)
    REPORT = READ_BACK('fire-report.txt')
    DIAGNOSTICS = READ_BACK('fire-debug.txt')
    BITS = [NLOG, LOG_WORDS(:NLOG), IFLPAS, IMRPAS, transfer(SMOKE, [0]), transfer(CWD, [0]), &
         &YEAR, transfer(FLAME, 0), MODEL, KIND_OF_FIRE]
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT, OLD_DEBUG, NEW_DEBUG
    integer :: FIRE_TYPE, REPORT_CASE, STAND_CASE
    CFG_VARIANTCD = VARIANT
    VARACD = VARIANT
    CFG_MAXSP = NATIVE_SPECIES
    do STAND_CASE = 1, 2
       do FIRE_TYPE = -1, 2
          do REPORT_CASE = 1, 5
             call RUN(OLD, FIRE_TYPE, REPORT_CASE, STAND_CASE, OLD_BITS, OLD_REPORT, OLD_DEBUG)
             call RUN(FMFOUT_FAMILY, FIRE_TYPE, REPORT_CASE, STAND_CASE, NEW_BITS, NEW_REPORT, NEW_DEBUG)
             CALLS = CALLS + 1
             if (size(OLD_BITS) /= size(NEW_BITS)) then
                FAILED = FAILED + 1
             else if (any(OLD_BITS /= NEW_BITS) .or. OLD_REPORT /= NEW_REPORT .or. OLD_DEBUG /= NEW_DEBUG .or. &
                  &len(OLD_REPORT) /= len(NEW_REPORT) .or. len(OLD_DEBUG) /= len(NEW_DEBUG)) then
                FAILED = FAILED + 1
                print *, VARIANT, FIRE_TYPE, REPORT_CASE, STAND_CASE, ' report, database or state differs'
             end if
          end do
       end do
    end do
  end subroutine COMPARE

{read_back_source()}
end program CHECK_FMFOUT
"""
    return sources, driver


def essubh_static(tables, revision: str, work: Path) -> list[str]:
    from module_inventory import labelled_statements

    module = file_statements(work, "essubh_family_mod.f90", (ROOT / FAMILIES["ESSUBH"][0]).read_text())
    rows = list(map(squeeze, module))
    errors = []
    prepare = ["N=INT(DELAY+0.5)", "if(N.lt.-3)N=-3", "DELAY=FLOAT(N)",
               "ITIME=INT(TIME+0.5)", "if(N.gt.ITIME)DELAY=TIME"]
    model_start = rows.index("selectcase(MODEL)")
    model_stop = rows.index("endselect", model_start) + 1
    model = rows[model_start:model_stop]
    cases = {str(i): tuple(resolve_select(model, "MODEL", str(i))) for i in range(1, 13)}
    site_start = rows.index("if(INIT_HTMAX)HTMAX=0.0")
    site_stop = rows.index("endsubroutineHEIGHT_FROM_SITE")
    form_names = {"BM": "DIAMETER_GROWTH", "EC": "SITE_GROWTH", "IE": "HABITAT_HEIGHT", "KT": "HABITAT_HEIGHT",
                  "TT": "PONDEROSA_HEIGHT", "STRP": "ONE_FOOT", "CR": "FIXED_HEIGHT", "NC": "FIXED_HEIGHT",
                  "UT": "FIXED_HEIGHT"}
    for table, path, variants in tables:
        raw = work / (table + "_original.f90")
        raw.write_text(git_show(revision, path))
        original = [(label, squeeze(stmt)) for _, label, stmt in labelled_statements(str(raw))]
        body = [s for _, s in original]
        if table in ("CS", "LS", "NE"):
            ref = next(s.split("/")[1] for s in body if s.startswith(f"dataMAP{table}/"))
            new_ref = f"integer,parameter::REFERENCE_AGE_{table}(MAXSP_{table})=[{ref}]"
            if new_ref not in rows:
                errors.append(f"ESSUBH_{table}: reference ages changed")
            ivar, = [s.partition("=")[2] for s in body if s.startswith("IVAR=")]
            projected = resolve_flags(rows[site_start:site_stop], {"INIT_HTMAX": table == "CS"})
            projected = [s.replace("REFERENCE_AGE(I)", f"MAP{table}(I)").replace("IVAR=FORM", f"IVAR={ivar}")
                         for s in projected]
            if table == "CS":
                projected = [s.replace("INT(DELAY+0.5)", "INT(DELAY+0.50)") for s in projected]
            before = [s for s in body if s.startswith(("HTMAX=", "callDBCHK")) or
                      body.index("callDBCHK(DEBUG,'ESSUBH',6,ICYC)") < body.index(s) < body.index(f"endsubroutineESSUBH_{table}")]
            if projected != before:
                errors.append(f"ESSUBH_{table}: site-height sequence changed")
            if f"callHEIGHT_FROM_SITE(I,HHT,DELAY,GENTIM,TRAGE,SI,LOSTND,REFERENCE_AGE_{table},{ivar},"                f"{'.true.' if table == 'CS' else '.false.'})" not in rows:
                errors.append(f"ESSUBH_{table}: site dispatch changed")
            continue

        start = body.index(prepare[0])
        expected = [s.replace("real(N)", "FLOAT(N)") for s in body[start:start+5]]
        if expected != prepare or any(s not in rows for s in prepare):
            errors.append(f"ESSUBH_{table}: delay arithmetic changed")
        code = "BC" if table == "STRP" else table
        wrapper_start = rows.index("selectcase(CFG_VARIANTCD)")
        wrapper_stop = rows.index("endsubroutineESSUBH_FAMILY")
        wrapper = resolve_select(rows[wrapper_start:wrapper_stop], "CFG_VARIANTCD", f"'{code}'")
        if len(wrapper) != 1 or f",{form_names[table]}," not in wrapper[0]:
            errors.append(f"ESSUBH_{table}: wrong equation form")

        if table in ("IE", "KT"):
            for name, dim in (("UHAB", 5), ("UPRE", 4), ("UPHY", 5)):
                data, = [s.split("/")[1] for s in body if s.startswith(f"data{name}(:,1:MAXSP_TABLE)/")]
                data = re.sub(r"(\d+)\*(0\.0)", r"spread(\2,1,\1)", data)
                if f"real,parameter::{name}_{table}({dim},MAXSP_{table})=reshape([real::{data}],[{dim},MAXSP_{table}])"                         not in rows:
                    errors.append(f"ESSUBH_{table}: {name} changed")
            goto, = [s for s in body if s.startswith("goto(")]
            labels = goto[5:goto.index(")")].split(",")
            old_equations = {}
            for ordinal, (label, stmt) in enumerate(original):
                if label in labels and stmt == "continue":
                    eq = []
                    for _, next_stmt in original[ordinal+1:]:
                        if not next_stmt.startswith(("PN=", "HHT=", "callESFIXH")):
                            break
                        eq.append(next_stmt)
                    old_equations[label] = tuple(eq)
            prefix = f"integer,parameter::EQUATION_{table}(MAXSP_{table})=["
            bank, = [s.removeprefix(prefix)[:-1].split(",") for s in rows if s.startswith(prefix)]
            if [cases.get(eq) for eq in bank] != [old_equations[label] for label in labels]:
                errors.append(f"ESSUBH_{table}: species-to-equation mapping or arithmetic changed")
        if table in ("CR", "NC", "TT", "UT"):
            heights = {}
            for item, stmt in enumerate(body):
                if match := re.fullmatch(r"case\(([0-9,:]+)\)", stmt):
                    rhs = body[item+1].removeprefix("HHT=") if body[item+1].startswith("HHT=") else "0.0"
                    for group in match[1].split(","):
                        a, _, b = group.partition(":")
                        heights.update({i: rhs for i in range(int(a), int(b or a)+1)})
            bank = ",".join(heights[i] for i in range(1, len(heights)+1))
            if f"real,parameter::HEIGHT_{table}(MAXSP_{table})=[{bank}]" not in rows:
                errors.append(f"ESSUBH_{table}: fixed heights changed")
        if table == "TT":
            data, = [s.split("/")[1] for s in body if s.startswith("dataUPRE/")]
            pp = [s.replace("UPRE(IPREP)", "UPRE_TT(IPREP)") for s in body if s.startswith(("PN=", "HHT=EXP"))]
            if f"real,parameter::UPRE_TT(4)=[{data}]" not in rows or any(s not in rows for s in pp):
                errors.append("ESSUBH_TT: ponderosa equation changed")
        if table in ("BM", "EC") and any(s not in rows for s in body if s.startswith("callSMHTGF(")):
            errors.append(f"ESSUBH_{table}: small-tree height call changed")
    return errors


def essubh_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    fixtures = """\
module HEIGHT_PROBE_MOD
  implicit none
  logical :: DEBUG_ON
  integer :: INPUTS(10)
end module HEIGHT_PROBE_MOD

module DBCHK_MOD
  use HEIGHT_PROBE_MOD, only: DEBUG_ON
contains
  subroutine DBCHK(DEBUG,NAME,WIDTH,CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: WIDTH,CYCLE
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module HTCALC_MOD
  use HEIGHT_PROBE_MOD, only: INPUTS
contains
  subroutine HTCALC(MODE,FORM,I,SI,YRS,H,AGET,HTMAX,HTG1,UNIT,DEBUG)
    integer :: MODE,FORM,I,UNIT
    real :: SI,YRS,H,AGET,HTMAX,HTG1
    logical :: DEBUG
    INPUTS = [MODE,FORM,I,transfer(SI,0),transfer(YRS,0),transfer(H,0),transfer(AGET,0),UNIT,merge(1,0,DEBUG),0]
    H = (SI / 5.0 + real(FORM)) * AGET
    HTMAX = 100.0
    HTG1 = 1.0
  end subroutine HTCALC
end module HTCALC_MOD

module SMHTGF_MOD
  use HEIGHT_PROBE_MOD, only: INPUTS
  implicit none
  interface SMHTGF
     module procedure SMHTGF_BM, SMHTGF_EC
  end interface SMHTGF
contains
  subroutine SMHTGF_BM(I,HHT,H,MODE,AGE,CYCLE,UNIT,DEBUG)
    integer :: I,MODE,CYCLE,UNIT
    real :: HHT,H,AGE
    logical :: DEBUG
    INPUTS(1:7) = [1,I,MODE,transfer(AGE,0),CYCLE,UNIT,merge(1,0,DEBUG)]
    H = 0.5 * AGE
    HHT = H + 0.25 * I
  end subroutine SMHTGF_BM

  subroutine SMHTGF_EC(MODE_EC,CYCLE_EC,I_EC,H_EC,AGE_EC,HHT_EC,UNIT_EC,DEBUG_EC)
    integer :: MODE_EC,CYCLE_EC,I_EC,UNIT_EC
    real :: H_EC,AGE_EC,HHT_EC
    logical :: DEBUG_EC
    INPUTS(1:7) = [2,I_EC,MODE_EC,transfer(AGE_EC,0),CYCLE_EC,UNIT_EC,merge(1,0,DEBUG_EC)]
    H_EC = 0.75 * AGE_EC
    HHT_EC = H_EC + 0.125 * I_EC
  end subroutine SMHTGF_EC
end module SMHTGF_MOD

module ESFIXH_MOD
  use HEIGHT_PROBE_MOD, only: INPUTS
contains
  subroutine ESFIXH(I,PN,HHT)
    integer :: I
    real :: PN,HHT
    INPUTS(:2) = [3,I]
    PN = 0.0
    HHT = 1.0 + 0.125 * I
  end subroutine ESFIXH
end module ESFIXH_MOD
"""
    sources = [fixtures, *(git_show(revision, path) for _, path, _ in tables)]
    imports = "\n".join(f"  use ESSUBH_{t}_MOD, only: ESSUBH_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE('{v}', MAXSP_{v}, {'.true.' if t in ('CS','LS','NE') else '.false.'})"
                      for t, _, variants in tables for v in variants)
    original_calls = "\n".join(
        f"       case ({','.join(repr(v) for v in vs)})\n          call ESSUBH_{t}(I,HHT,EMSQR,DILATE,DELAY,ELEV,"
        f"IHTSER,GENTIM,TRAGE{',SI,JOSTND' if t in ('CS','LS','NE') else ''})"
        for t, _, vs in tables
    )
    driver = f"""\
program CHECK_ESSUBH
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use ESCOMN_MOD, only: IPHY, IPREP, BAA, BWAF, BWB4, SLO, TIME, XCOS, XSIN, BNORML
  use CONTRL_MOD, only: ICYC, JOSTND
  use HEIGHT_PROBE_MOD
  use ESSUBH_FAMILY_MOD, only: ESSUBH_FAMILY, ESSUBH_SITE_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0, BITS(22)
  character(len=:), allocatable :: REPORT

{calls}
  CFG_VARIANTCD = 'AK'
  call RUN(.false., 1, .false., 1, BITS, REPORT)
  call RUN(.false., 1, .true., 1, BITS, REPORT)
  if (UNBOUND_CALLS /= 2) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'ESSUBH calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(ORIGINAL, SPECIES, SITE_FORM, PATTERN, BITS, REPORT)
    logical, intent(in) :: ORIGINAL,SITE_FORM
    integer, intent(in) :: SPECIES,PATTERN
    integer, intent(out) :: BITS(22)
    character(len=:), allocatable, intent(out) :: REPORT
    real, parameter :: DELAYS(6) = [-6.5, -3.1, 0.30, 0.75, 5.5, 12.5]
    integer :: I,IHTSER,J
    real :: HHT,EMSQR,DILATE,DELAY,ELEV,GENTIM,TRAGE,SI
    I = SPECIES
    HHT = -1.0
    EMSQR = -0.1 + 0.07 * PATTERN
    DILATE = 0.8 + 0.15 * PATTERN
    DELAY = DELAYS(PATTERN)
    ELEV = 1.25 + PATTERN / 2.0
    GENTIM = 0.25 * PATTERN
    TRAGE = -3.0 + PATTERN
    IHTSER = 1 + mod(PATTERN,5)
    SI = 35.0 + PATTERN * 3.0
    IPHY = 1 + mod(PATTERN,5)
    IPREP = 1 + mod(PATTERN,4)
    BAA = 3.0 * PATTERN
    BWAF = 2.1 * PATTERN
    BWB4 = 4.3 * PATTERN
    SLO = 0.2 * PATTERN
    TIME = 10.0
    XCOS = 0.3
    XSIN = -0.4
    BNORML = [(1.0 + 0.015 * J, J = 1, size(BNORML))]
    ICYC = PATTERN
    DEBUG_ON = mod(PATTERN, 2) == 0
    INPUTS = -99
    open(newunit=JOSTND, file='height-debug.txt', status='replace', form='formatted')
    if (ORIGINAL) then
       select case (CFG_VARIANTCD)
{original_calls}
       end select
    else if (SITE_FORM) then
       call ESSUBH_SITE_FAMILY(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,SI,JOSTND)
    else
       call ESSUBH_FAMILY(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE)
    end if
    close(JOSTND)
    REPORT = READ_BACK('height-debug.txt')
    BITS = [I, IHTSER, IPHY, IPREP, transfer([HHT,EMSQR,DILATE,DELAY,ELEV,GENTIM,TRAGE,SI], [0]), INPUTS]
  end subroutine RUN

  subroutine COMPARE(VARIANT,NATIVE_SPECIES,SITE_FORM)
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    logical, intent(in) :: SITE_FORM
    integer :: I,PATTERN,OLD(22),NEW(22)
    character(len=:), allocatable :: BEFORE,AFTER
    CFG_VARIANTCD = VARIANT
    do I = 1, NATIVE_SPECIES
       do PATTERN = 1, 6
          call RUN(.true.,I,SITE_FORM,PATTERN,OLD,BEFORE)
          call RUN(.false.,I,SITE_FORM,PATTERN,NEW,AFTER)
          CALLS = CALLS + 1
          if (any(OLD /= NEW) .or. len(BEFORE) /= len(AFTER) .or. BEFORE /= AFTER) then
             FAILED = FAILED + 1
             print *, VARIANT, I, PATTERN, ' height, state, argument or diagnostics differ'
          end if
       end do
    end do
  end subroutine COMPARE

{read_back_source()}
end program CHECK_ESSUBH
"""
    return sources, driver


def grinit_static(tables, revision: str, work: Path) -> list[str]:
    from module_inventory import labelled_statements

    def executable(text: str, name: str) -> list[str]:
        source = work / name
        source.write_text(text)
        return [f"{label} {squeeze(code)}" if label else squeeze(code)
                for _, label, code in labelled_statements(str(source))]

    errors = []
    module = (ROOT / FAMILIES["GRINIT"][0]).read_text()
    rows = executable(module, "grinit-family.f90")
    begin, end = rows.index("type::GROWTH_DEFAULTS"), rows.index("endtypeGROWTH_DEFAULTS")
    defaults = dict(s.split("::", 1)[1].split("=", 1) for s in rows[begin+1:end])
    maps = {}
    for s in rows:
        if match := re.fullmatch(r"type\(GROWTH_DEFAULTS\),parameter::DEFAULTS_(\w+)=GROWTH_DEFAULTS\((.*)\)", s):
            maps[match[1]] = defaults | dict(item.split("=", 1) for item in split_fields(match[2]))
    assert "real,parameter::ONMTD(MAXSP_ON)=0.0" in rows
    body = rows[rows.index("selectcase(SETTINGS%LINKAGE_DEFAULTS)"):rows.index("endsubroutineINITIALIZE_GROWTH")]
    wrapper = rows[rows.index("selectcase(CFG_VARIANTCD)"):rows.index("endsubroutineGRINIT_FAMILY")]
    for table, path, variants in tables:
        old = executable(git_show(revision, path), f"grinit-{table.lower()}.f90")
        first = old.index("callLNKINT")
        data = max(i for i in range(first) if old[i].startswith("data"))
        original = [s for s in old[data+1:old.index(f"endsubroutineGRINIT_{table}")] if not s.startswith("integer::")]
        for variant in variants:
            if resolve_select(wrapper, "CFG_VARIANTCD", f"'{variant}'") != [f"callINITIALIZE_GROWTH(DEFAULTS_{variant})"]:
                errors.append(f"GRINIT_{variant}: default-table selection changed")
            old_body = original
            if table == "LS":
                old_body = resolve_flags(old_body, {"CFG_VARIANTCD.eq.'NE'": variant == "NE"})
                # LS is the original default of the three-way SELECT.
                old_body = [s.replace("casedefault", "case('LS')") if s == "casedefault" else s for s in old_body]
                old_body = resolve_select(old_body, "CFG_VARIANTCD", f"'{variant}'")
            if table == "VBASE":
                old_body = resolve_flags(old_body, {"CFG_VARIANTCD.eq.'WC'": variant == "WC"})
            values = maps[variant]
            projected = body
            for field, value in values.items():
                projected = resolve_select(projected, f"SETTINGS%{field}", value)
            projected = resolve_flags(projected, {f"SETTINGS%{field}": value == ".true."
                                                   for field, value in values.items()
                                                   if value in (".true.", ".false.")})
            projected = [re.sub(r"SETTINGS%(\w+)", lambda m: values[m[1]], s) for s in projected]
            if projected != old_body:
                first = next(((a, b) for a, b in zip(projected, old_body) if a != b), ())
                errors.append(f"GRINIT_{variant}: initialized state or statement order differs: {first}")
    return errors


def grinit_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    from check_variant_defaults import active_limits

    # Derive the state to snapshot from the original assignments, not from
    # the family, so omitted writes and writes to inactive slots are visible.
    sources = [git_show(revision, path) for _, path, _ in tables]
    available = {Path(p).stem.upper(): p for p in PROBE_DEPENDENCIES["GRINIT"]}
    owners = {}
    assigned = set()
    for (table, _, _), text in zip(tables, sources):
        rows = file_statements(work, f"grinit-original-{table}.f90", text)
        body = rows[rows.index("call LNKINT"):]
        assigned.update(m[1] for s in body
                        if (m := re.match(r"(?:if \(.*?\)\s*)?([A-Z][A-Z0-9_]*)\s*(?:\([^=]*?\))?\s*=", s))
                        and not s.startswith("do "))
        assigned.update(("ECOREG", "CFCTYPE", "BFCTYPE"))
        # The BC linkage fields are written before the LNKINT call.
        if table == "BC":
            assigned.update(("LV2ATV", "LV2HDR"))
        for s in rows:
            if m := re.fullmatch(r"use (\w+), only: (.+)", s):
                for name in split_fields(m[2]):
                    name = name.strip()
                    owners[name] = m[1]
    assigned.difference_update(("I", "J", "K", "ANINDEX"))
    sentinel_by_kind = {"integer": "-1000 * SEED", "logical": "mod(SEED, 2) == 1",
                        "real": "-123.5 * SEED", "character": "'untouched'"}
    owned = {}
    for owner in sorted(set(owners[var] for var in assigned)):
        relpath = available[owner]
        for s in file_statements(work, f"declarations-{owner}.f90", (ROOT / relpath).read_text()):
            decl = re.match(r"(?i)(integer|real|logical|character)(?:\([^)]*\)|\*\d+)?\s*::\s*(.*)", s)
            if decl:
                for item in split_fields(decl[2]):
                    var = re.match(r"\s*(\w+)", item)[1]
                    if var in assigned:
                        owned[var] = (owner, sentinel_by_kind[decl[1].lower()])
    assert set(owned) == assigned, sorted(assigned - owned.keys())

    fields = sorted(owned)
    imports = [f"  use {owner}, only: {var}" for var, (owner, _) in sorted(owned.items())]
    imports += [f"  use GRINIT_{t}_MOD, only: GRINIT_{t}" for t, _, _ in tables]
    calls = [f"  call COMPARE(GRINIT_{t}, '{v}', MAXSP_{v}, {active_limits(v)['MAXTRE']}, {active_limits(v)['MAXPLT']})"
             for t, _, vs in tables for v in vs]
    initial = [f"    {v} = {value}" for v, (_, value) in sorted(owned.items())]
    bec = ["REGION", "ZONE", "SUBZONE", "SERIES", "FULLNAME", "PRETTYNAME"]
    initial += [f"    BEC%{v} = 'blank'" for v in bec]
    writes = [f"    write(UNIT) {v}" for v in [*fields, *(f"BEC%{x}" for x in bec)]]
    fixtures = """\
module GRINIT_LOG_MOD
  implicit none
  integer :: NLOG,CALL_ORDER(2)
end module GRINIT_LOG_MOD

module LNKINT_MOD
  use GRINIT_LOG_MOD
contains
  subroutine LNKINT
    NLOG = NLOG+1
    CALL_ORDER(NLOG) = 1
  end subroutine LNKINT
end module LNKINT_MOD

module DBINIT_MOD
  use GRINIT_LOG_MOD
contains
  subroutine DBINIT
    NLOG = NLOG+1
    CALL_ORDER(NLOG) = 2
  end subroutine DBINIT
end module DBINIT_MOD
"""
    driver = f"""\
program CHECK_GRINIT
  use iso_fortran_env, only: int8
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP, CFG_MAXPLT, CFG_MAXTP1
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use GRINIT_LOG_MOD
  use BCPLOT_MOD, only: BEC
  use GRINIT_FAMILY_MOD, only: GRINIT_FAMILY
{chr(10).join(imports)}
  implicit none
  integer :: CALLS = 0, FAILED = 0, BYTES = 0

{chr(10).join(calls)}
  CFG_VARIANTCD = '  '
  call GRINIT_FAMILY
  if (UNBOUND_CALLS /= 1) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', 'GRINIT calls ', CALLS, ' bytes compared ', BYTES, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(INITIALIZE, SEED, STATE)
    external :: INITIALIZE
    integer, intent(in) :: SEED
    integer(int8), allocatable, intent(out) :: STATE(:)
    integer :: UNIT, N
{chr(10).join(initial)}
    NLOG = 0
    CALL_ORDER = 0
    call INITIALIZE
    open(newunit=UNIT, status='scratch', access='stream', form='unformatted')
    write(UNIT) NLOG, CALL_ORDER
{chr(10).join(writes)}
    inquire(unit=UNIT, size=N)
    allocate(STATE(N))
    read(UNIT,pos=1) STATE
    close(UNIT)
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPECIES, NATIVE_TREES, NATIVE_PLOTS)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES, NATIVE_TREES, NATIVE_PLOTS
    integer(int8), allocatable :: BEFORE(:), AFTER(:)
    integer :: SEED
    CFG_VARIANTCD = VARIANT
    CFG_MAXSP = NATIVE_SPECIES
    CFG_MAXTP1 = NATIVE_TREES + 1
    CFG_MAXPLT = NATIVE_PLOTS
    do SEED = 1, 2
       call RUN(OLD, SEED, BEFORE)
       call RUN(GRINIT_FAMILY, SEED, AFTER)
       CALLS = CALLS + 1
       BYTES = BYTES + size(BEFORE)
       if (any(BEFORE /= AFTER)) then
          FAILED = FAILED+1
          print *, VARIANT, SEED, ' initialized state or call order differs'
       end if
    end do
  end subroutine COMPARE
end program CHECK_GRINIT
"""
    return [fixtures,*sources], driver


def blkdat_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = file_statements(work, "blkdat_family_mod.f90", (ROOT / FAMILIES["BLKDAT"][0]).read_text())
    rows = list(map(squeeze, module))
    start, end = rows.index("type::BLKDAT_DEFAULTS"), rows.index("endtypeBLKDAT_DEFAULTS")
    defaults = dict(s.split("::", 1)[1].split("=", 1) for s in rows[start+1:end])
    maps, payloads = {}, {}
    for s in rows:
        if match := re.fullmatch(r"type\(BLKDAT_DEFAULTS\),parameter::DEFAULTS_(\w+)=BLKDAT_DEFAULTS\((.*)\)", s):
            maps[match[1]] = defaults | dict(item.split("=", 1) for item in split_fields(match[2]))
        if match := re.search(r",parameter::(BLKDAT_\w+)\(.*?\)=", s):
            payloads[match[1]] = s[match.end():]
    body = rows[rows.index("selectcase(SETTINGS%INITIAL_DEFAULTS)"):rows.index("endsubroutineLOAD_STAND_DEFAULTS")]
    wrapper = rows[rows.index("selectcase(CFG_VARIANTCD)"):rows.index("endsubroutineBLKDAT_FAMILY")]

    def constructor(text: str) -> list[str]:
        assert "[" in text and "]" in text, text
        fields = text[text.index("[")+1:text.index("]")]
        return [s.strip() for s in split_fields(fields.split("::", 1)[1])]

    for table, path, variants in tables:
        variant, = variants
        source = file_statements(work, f"blkdat-original-{table}.f90", git_show(revision, path))
        source = source[:source.index(f"end subroutine BLKDAT_{table}")]
        original = {}
        for row in map(squeeze, source):
            if match := re.fullmatch(r"([A-Z0-9_]+)(\([^=]*\))?=(.*)", row):
                original.setdefault(match[1], []).append(match[3])
        selected, = resolve_select(wrapper, "CFG_VARIANTCD", f"'{variant}'")
        head = f"callLOAD_STAND_DEFAULTS(DEFAULTS_{variant},"
        if not selected.startswith(head):
            errors.append(f"BLKDAT_{variant}: wrong scalar defaults")
            continue
        passed = dict(s.split("=", 1) for s in split_fields(selected.removeprefix(head)[:-1]))
        values = maps[variant]
        projected = body
        for field, value in values.items():
            projected = resolve_select(projected, f"SETTINGS%{field}", value)
        projected = resolve_flags(projected, {f"SETTINGS%{field}": value == ".true."
                                               for field, value in values.items() if value in (".true.", ".false.")})
        projected = [re.sub(r"SETTINGS%(\w+)", lambda m: values[m[1]], s) for s in projected]
        order = [s.split("=", 1)[0].split("(", 1)[0] for s in projected]
        if order != list(original):
            errors.append(f"BLKDAT_{variant}: initializer write order changed: {order}")
        for stmt in projected:
            target, _, rhs = stmt.partition("=")
            name = target.split("(", 1)[0]
            old = original[name]
            if rhs not in passed:
                if old != [rhs]:
                    errors.append(f"BLKDAT_{variant}: scalar {name} changed")
                continue
            argument = passed[rhs]
            if argument not in payloads:
                if old != [argument]:
                    errors.append(f"BLKDAT_{variant}: native species source for {name} changed")
                continue
            normalized = constructor(payloads[argument])
            # A scalar section is recorded as a SPREAD with the same
            # literal. The bounds probe checks the number of cells.
            index = 0
            for piece in old:
                if "[" in piece:
                    cells = constructor(piece)
                    if normalized[index:index+len(cells)] != cells:
                        errors.append(f"BLKDAT_{variant}: {name} coefficient transcription changed")
                    index += len(cells)
                else:
                    if index >= len(normalized) or not normalized[index].startswith(f"spread({piece},1,"):
                        errors.append(f"BLKDAT_{variant}: {name} section fill changed")
                    index += 1
            if index != len(normalized):
                errors.append(f"BLKDAT_{variant}: extra {name} coefficients")
    return errors


def blkdat_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    # Each original assignment defines the snapshot's members. Write
    # complete arrays so the probe also compares every inactive slot.
    old_sources, fields, modules = [], set(), {}
    dependencies = {Path(p).stem.upper(): p for p in PROBE_DEPENDENCIES["BLKDAT"]}
    for table, path, variants in tables:
        original = git_show(revision, path)
        end = f"end subroutine BLKDAT_{table}"
        old_sources.append(original.split(end, 1)[0]+end+"\n")
        for s in file_statements(work, f"original-{table}.f90", old_sources[-1]):
            if m := re.match(r"([A-Z][A-Z0-9_]*)\s*(?:\([^=]*?\))?\s*=", s):
                fields.add(m[1])
            if m := re.fullmatch(r"use (\w+), only: (.*)", s):
                for name in split_fields(m[2]):
                    modules[name.strip()] = m[1]
    owner_names = {modules[name] for name in fields}
    sentinel = {"integer": "-10000*SEED", "real": "-51.5*SEED", "double precision": "-51.5D0*SEED",
                "logical": "mod(SEED,2) == 1", "character": "'untouched'"}
    initial = {}
    for owner in owner_names:
        for s in file_statements(work, f"state-{owner}.f90", (ROOT / dependencies[owner]).read_text()):
            if match := re.match(r"(?i)(integer|real|double precision|logical|character)(?:\([^)]*\)|\*\d+)?"
                                 r"(?:\s*,[^:]*)?\s*::\s*(.*)", s):
                for field in split_fields(match[2]):
                    name = re.match(r"\s*(\w+)", field)[1]
                    if name in fields:
                        initial[name] = sentinel[match[1].lower()]
    assert fields == initial.keys(), sorted(fields-initial.keys())
    imports = [f"  use {modules[v]}, only: {v}" for v in sorted(fields)]
    originals = [f"  external :: BLKDAT_{table}" for table, _, _ in tables]
    calls = [f"  call COMPARE(BLKDAT_{table}, '{v}')" for table, _, variants in tables for v in variants]
    prime = [f"    {name} = {initial[name]}" for name in sorted(fields)]
    snapshot = [f"    write(UNIT) {name}" for name in sorted(fields)]
    driver = f"""\
program CHECK_BLKDAT
  use iso_fortran_env, only: int8
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use BLKDAT_FAMILY_MOD, only: BLKDAT_FAMILY
{chr(10).join(imports)}
  implicit none
{chr(10).join(originals)}
  integer :: CALLS = 0, FAILED = 0, BYTES = 0

{chr(10).join(calls)}
  CFG_VARIANTCD = 'CR'
  call BLKDAT_FAMILY
  if (UNBOUND_CALLS /= 1) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', 'BLKDAT calls ', CALLS, ' bytes compared ', BYTES, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine RUN(INITIALIZE, SEED, STATE)
    external :: INITIALIZE
    integer, intent(in) :: SEED
    integer(int8), allocatable, intent(out) :: STATE(:)
    integer :: UNIT, N
{chr(10).join(prime)}
    call INITIALIZE
    open(newunit=UNIT, status='scratch', access='stream', form='unformatted')
{chr(10).join(snapshot)}
    inquire(unit=UNIT, size=N)
    allocate(STATE(N))
    read(UNIT,pos=1) STATE
    close(UNIT)
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer(int8), allocatable :: BEFORE(:), AFTER(:)
    integer :: SEED
    CFG_VARIANTCD = VARIANT
    do SEED = 1, 2
       call RUN(OLD, SEED, BEFORE)
       call RUN(BLKDAT_FAMILY, SEED, AFTER)
       CALLS = CALLS + 1
       BYTES = BYTES + size(BEFORE)
       if (any(BEFORE /= AFTER)) then
          FAILED = FAILED+1
          print *, VARIANT, SEED, ' initialized state differs'
       end if
    end do
  end subroutine COMPARE
end program CHECK_BLKDAT
"""
    return old_sources, driver


def misprt_static(tables, revision: str, work: Path) -> list[str]:
    from module_inventory import labelled_statements
    errors = []
    format_labels = (635, 640, 705, 725, 745, 750, 805, 830, 835, 845, 905, 945)

    def extract(filename, text):
        path = work / filename
        path.write_text(text)
        return [f"{label} {squeeze(row)}" if label else squeeze(row)
                for _, label, row in labelled_statements(str(path))]

    module = extract("misprt-family.f90", (ROOT / FAMILIES["MISPRT"][0]).read_text())
    first = "callDBCHK(DEBUG,'MISPRT',6,ICYC)"
    body = module[module.index(first):module.index("endsubroutineWRITE_MISTLETOE_REPORTS")]
    for table, path, _ in tables:
        metric = table == "BC"
        units = "METRIC" if metric else "IMPERIAL"
        old = extract(f"misprt-{table.lower()}.f90", git_show(revision, path))
        values = ",".join(s.split("/")[1] if '"/' not in s else s.rsplit("/", 1)[0].split("/", 1)[1]
                          for s in old if s.startswith("data(CFMT("))
        if f"character(len=42),parameter::CFMT_{units}(20)=[{values}]" not in module:
            errors.append(f"MISPRT_{table}: diameter-class format bank changed")
        old_labels = next(s.split("/")[1] for s in old if s.startswith("dataNLABS/"))
        if f"character(len=3),parameter::NLABS_{units}(5)=[{old_labels}]" not in module:
            errors.append(f"MISPRT_{table}: class labels changed")
        projection = []
        for s in resolve_flags(body, {"METRIC_UNITS": metric}):
            label, sep, row = s.partition(" ")
            if sep and label.isdigit() and row.startswith("format"):
                if int(label) in format_labels and metric:
                    continue
                if int(label) - 2000 in format_labels:
                    if not metric:
                        continue
                    s = f"{int(label) - 2000} {row}"
            if metric:
                s = re.sub(r"(write\(IMOUT[1-4],)2(\d{3})(?=\))", r"\1\2", s)
            projection.append(s)
        expected = old[old.index(first):old.index(f"endsubroutineMISPRT_{table}")]
        if projection != expected:
            first_diff = next(((a,b) for a,b in zip(projection,expected) if a != b), ())
            errors.append(f"MISPRT_{table}: report sequence or conversion changed: {first_diff}")
    return errors


def misprt_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    fixtures = """\
module MISTLETOE_PROBE_MOD
  implicit none
  logical :: DEBUG_ON,SQL_ONLY
  integer :: WORDS(5000), NWORDS, ACTIVITY, NEXT_UNIT, NEXT_ID
contains
  subroutine RECORD(DATA)
    integer, intent(in) :: DATA(:)
    WORDS(NWORDS+1:NWORDS+size(DATA)) = DATA
    NWORDS = NWORDS+size(DATA)
  end subroutine RECORD
end module MISTLETOE_PROBE_MOD

module DBCHK_MOD
  use MISTLETOE_PROBE_MOD, only: DEBUG_ON
contains
  subroutine DBCHK(DEBUG,NAME,WIDTH,ICYC)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: WIDTH,ICYC
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module GENRPT_MOD
  use MISTLETOE_PROBE_MOD, only: NEXT_UNIT, NEXT_ID
contains
  subroutine GETID(ID)
    integer :: ID
    NEXT_ID = NEXT_ID+1
    ID = NEXT_ID
  end subroutine GETID

  subroutine GETLUN(UNIT)
    integer :: UNIT
    character(len=17) :: NAME
    NEXT_UNIT = NEXT_UNIT+1
    UNIT = NEXT_UNIT
    write(NAME,'(a,i2.2,a)') 'mistletoe-', UNIT, '.txt'
    open(unit=UNIT,file=NAME,status='replace',form='formatted')
  end subroutine GETLUN
end module GENRPT_MOD

module OPFIND_MOD
  use MISTLETOE_PROBE_MOD, only: ACTIVITY, RECORD
contains
  subroutine OPFIND(N,KEY,COUNT)
    integer :: N,KEY,COUNT
    call RECORD([6,N,KEY])
    COUNT = merge(1,0,ACTIVITY >= 0)
  end subroutine OPFIND

  subroutine OPGET(ITEM,CAP,YEAR,KEY,NP,PARAMETERS)
    integer :: ITEM,CAP,YEAR,KEY,NP
    real :: PARAMETERS(2)
    YEAR = 2020
    KEY = 2007
    NP = 1
    PARAMETERS = [real(ACTIVITY),0.0]
  end subroutine OPGET

  subroutine OPDONE(ITEM,YEAR)
    integer :: ITEM,YEAR
    call RECORD([7,ITEM,YEAR])
  end subroutine OPDONE
end module OPFIND_MOD

module EXMIST_MOD
  use ARRAYS_MOD, only: PROB
  use CONTRL_MOD, only: ITRN
  use MISCOM_MOD, only: IMIST,DMMTPA
  use MISTLETOE_PROBE_MOD, only: RECORD
contains
  subroutine MISMRT(APPLY)
    logical :: APPLY
    call RECORD([8,merge(1,0,APPLY)])
    DMMTPA(:ITRN) = PROB(:ITRN)*IMIST(:ITRN)*0.01
  end subroutine MISMRT
end module EXMIST_MOD

module DBSMIS_MOD
  use MISTLETOE_PROBE_MOD, only: SQL_ONLY, RECORD
contains
  subroutine DBSMIS1(YEAR,NPLT,CSP,A,B,C,D,E,F,G,KODE)
    integer :: YEAR,KODE,I
    character(len=26) :: NPLT
    character(len=2) :: CSP(4)
    real :: A(4),B(4),C(4),D(4),E(4),F(4),G(4)
    call RECORD([1,YEAR,KODE,[(iachar(NPLT(I:I)),I=1,len(NPLT))], &
         &transfer(CSP,[0]),transfer([A,B,C,D,E,F,G],[0])])
    if (SQL_ONLY) KODE = 0
  end subroutine DBSMIS1

  subroutine DBSMIS2(YEAR,NPLT,AGE,A,B,C,D,E,F,G,H,I,J,K,L,M,DMR,DMI,KODE)
    integer :: YEAR,AGE,A,B,C,D,E,F,G,H,I,J,K,L,M,KODE
    real :: DMR,DMI
    character(len=26) :: NPLT
    call RECORD([2,YEAR,AGE,A,B,C,D,E,F,G,H,I,J,K,L,M,transfer([DMR,DMI],[0]),KODE])
  end subroutine DBSMIS2

  subroutine DBSMIS3(YEAR,NPLT,HEAD,A,B,C,D,E,KODE)
    integer :: YEAR,KODE
    character(len=26) :: NPLT
    character(len=3) :: HEAD(5)
    real :: A(20),B(20),C(20),D(20),E(20)
    integer :: WORDS(15), I, J
    do I = 1,5
       do J = 1,3
          WORDS((I-1)*3+J) = iachar(HEAD(I)(J:J))
       end do
    end do
    call RECORD([3,YEAR,KODE,WORDS,transfer([A(:10),B(:10),C(:10),D(:10),E(:10)],[0])])
  end subroutine DBSMIS3
end module DBSMIS_MOD

module DBSMISDM_MOD
  use MISTLETOE_PROBE_MOD, only: RECORD
contains
  subroutine DBSMIS5(YEAR,KODE)
    integer :: YEAR,KODE
    call RECORD([4,YEAR,KODE])
  end subroutine DBSMIS5
  subroutine DBSMIS6(YEAR,KODE)
    integer :: YEAR,KODE
    call RECORD([5,YEAR,KODE])
  end subroutine DBSMIS6
end module DBSMISDM_MOD
"""
    old_sources = [git_show(revision, path) for _, path, _ in tables]
    imports = "\n".join(f"  use MISPRT_{t}_MOD, only: MISPRT_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(MISPRT_{t},'{v}',MAXSP_{v})" for t, _, vs in tables for v in vs)
    driver = f"""\
program CHECK_MISPRT
  use VARCFG_MOD, only: CFG_VARIANTCD,CFG_MAXSP,CFG_LMETRICVAR
  use NATIVE_EXTENTS_MOD
  use MISTLETOE_PROBE_MOD
  use MISCOM_MOD, only: DMFLAG,FSTMIS,FSTTBL,LSORT4,PRTMIS,PRTTBL,MISTBL,CSPARR, &
       &IMOUT1,IMOUT2,IMOUT3,IMOUT4,IDMSOUT,IMIST,ISVSP4,MISFIT,DMRMIN,DMMTPA
  use DMCOM_MOD, only: NEWMOD
  use ARRAYS_MOD, only: CFV,DBH,IND1,ISP,PROB
  use PLOT_MOD, only: MGMID,NPLT,IAGE,BA
  use CONTRL_MOD, only: LSTART,ICYC,ITRN,JOSTND,ISCT,IY
  use MISPRT_FAMILY_MOD, only: MISPRT_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0

{calls}
  print '(a,i0,a,i0)', 'MISPRT calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1
contains

  subroutine RUN(WRITER, SCENARIO, BITS, REPORT)
    external :: WRITER
    integer, intent(in) :: SCENARIO
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT
    integer :: I,J,K,UNIT
    character(len=17) :: NAME
    logical :: OPENED
    NPLT = 'MRG03 mistletoe probe'
    MGMID = 'TEST'
    IAGE = 60
    BA = 72.5
    IY(:3) = [2020,2025,2030]
    DMRMIN = 4.0
    DMMTPA = -1.0
    IMIST = 0
    ISCT = 0
    CSPARR = 'XX'
    MISFIT = 1
    K = 0
    do I = 1,CFG_MAXSP
       write(CSPARR(I),'(i2.2)') mod(I,100)
       ISCT(I,1) = K+1
       do J = 1,4
          K = K+1
          IND1(K) = K
          ISP(K) = I
          DBH(K) = (0.5 + real(mod(K*7,42))) * 1.75
          CFV(K) = 1.25 * DBH(K)
          PROB(K) = 0.25 + 0.10 * mod(K,17)
          if (SCENARIO /= 1) IMIST(K) = mod(K+SCENARIO,7)
       end do
       ISCT(I,2) = K
    end do
    ITRN = K
    DMFLAG = .false.
    FSTMIS = .true.
    FSTTBL = .true.
    PRTMIS = mod(SCENARIO,2) == 0
    PRTTBL = .false.
    MISTBL = .false.
    LSORT4 = .false.
    IMOUT1=0; IMOUT2=0; IMOUT3=0; IMOUT4=0
    IDMSOUT=0
    NEXT_UNIT = 30
    NEXT_ID = 70
    NWORDS = 0
    DEBUG_ON = SCENARIO /= 3
    SQL_ONLY = SCENARIO == 5
    ACTIVITY = SCENARIO - 3
    NEWMOD = SCENARIO == 6
    open(newunit=JOSTND,file='mistletoe-debug.txt',status='replace',form='formatted')
    do ICYC = 0,1
       LSTART = ICYC == 0
       call WRITER
    end do
    close(JOSTND)
    REPORT = READ_BACK('mistletoe-debug.txt')
    do UNIT = 31,NEXT_UNIT
       inquire(unit=UNIT,opened=OPENED)
       if (OPENED) close(UNIT)
       write(NAME,'(a,i2.2,a)') 'mistletoe-',UNIT,'.txt'
       REPORT = REPORT // achar(0) // READ_BACK(NAME)
    end do
    BITS = [NWORDS, WORDS(:NWORDS),merge(1,0,[DMFLAG,FSTMIS,FSTTBL,PRTMIS,PRTTBL,LSORT4]), &
         &merge(1,0,MISTBL),IDMSOUT,ISVSP4,IMOUT1,IMOUT2,IMOUT3,IMOUT4,transfer(DMMTPA,[0])]
  end subroutine RUN

  subroutine COMPARE(OLD,VARIANT,NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    integer :: CASE_ID
    integer, allocatable :: BEFORE(:),AFTER(:)
    character(len=:), allocatable :: REPORT1,REPORT2
    CFG_VARIANTCD = VARIANT
    CFG_LMETRICVAR = VARIANT == 'BC'
    CFG_MAXSP = NATIVE_SPECIES
    do CASE_ID = 1,6
       call RUN(OLD,CASE_ID,BEFORE,REPORT1)
       call RUN(MISPRT_FAMILY,CASE_ID,AFTER,REPORT2)
       CALLS = CALLS + 1
       if (size(BEFORE) /= size(AFTER)) then
          FAILED = FAILED+1
       else if (any(BEFORE /= AFTER) .or. len(REPORT1) /= len(REPORT2) .or. REPORT1 /= REPORT2) then
          FAILED = FAILED+1
          print *, VARIANT, CASE_ID, ' tables, database arguments or state differ'
       end if
    end do
  end subroutine COMPARE

{read_back_source()}
end program CHECK_MISPRT
"""
    return [fixtures,*old_sources], driver


def esin_static(tables, revision: str, work: Path) -> list[str]:
    from module_inventory import labelled_statements

    def code(name, text):
        source = work / name
        source.write_text(text)
        return [f"{label} {squeeze(line)}" if label else squeeze(line)
                for _, label, line in labelled_statements(str(source))]

    family = code("esin-new.f90", (ROOT / FAMILIES["ESIN"][0]).read_text())
    first = "callDBCHK(DEBUG,'ESIN',4,ICYC)"
    body = family[family.index(first):family.index("endsubroutineREAD_ESTABLISHMENT")]
    errors = []
    for tag, path, _ in tables:
        full = tag == "ESTB"
        flags = {"FULL_MODEL": full}
        if full:
            flags["METRIC_UNITS"] = False
        projected = resolve_flags(body, flags)
        projected = [line.replace("METRIC_UNITS", "CFG_LMETRICVAR") for line in projected
                     if full or not line.startswith("3110 format")]
        if full:
            renames = {str(num+10000):str(num) for num in (1730, 2320, 3510, 3606)}
            projected = [re.sub(r"\b1(?:1730|2320|3510|3606)\b", lambda m: renames[m[0]], line)
                         for line in projected]
        old = code(f"esin-{tag.lower()}.f90", git_show(revision,path))
        start, end = old.index(first), old.index(f"entryESNOAU_{tag}(PASKEY,LKECHO)")
        if projected != old[start:end]:
            from itertools import zip_longest
            pair = next((a,b) for a,b in zip_longest(projected,old[start:end]) if a != b)
            errors.append(f"ESIN_{tag}: ordered keyword statements differ {pair}")
        original = next(s.split("/",2)[1] for s in old if s.startswith("dataTABLE/"))
        table = f"character(len=8),parameter::TABLE(IKYSIZ)=[character(len=8)::{original}]"
        if table not in family:
            errors.append(f"ESIN_{tag}: keyword order changed")
    return errors


def esin_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    fixtures = """\
module ESTABLISHMENT_PROBE_MOD
  implicit none
  character(len=8) :: INPUT_KEY
  logical :: INPUT_FIELDS(12), DEBUG_ON, MODE, FAIL_OPERATION
  real :: INPUT_VALUES(12)
  integer :: INPUT_CODE, INPUT_READS, SPECIES, RETURN_CODE
  integer :: COUNT, LOG(120)
contains
  subroutine NOTE(WORDS)
    integer, intent(in) :: WORDS(:)
    LOG(COUNT+1:COUNT+size(WORDS)) = WORDS
    COUNT = COUNT + size(WORDS)
  end subroutine NOTE
end module ESTABLISHMENT_PROBE_MOD

module CMDLINE_MOD
  use ESTABLISHMENT_PROBE_MOD, only: RETURN_CODE
contains
  subroutine fvsGetRtnCode(KODE)
    integer :: KODE
    KODE = RETURN_CODE
  end subroutine
end module

module DBCHK_MOD
  use ESTABLISHMENT_PROBE_MOD, only: DEBUG_ON
contains
  subroutine DBCHK(DEBUG,NAME,LENGTH,ICYC)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: LENGTH,ICYC
    DEBUG = DEBUG_ON
  end subroutine
end module

module KEYRDR_MOD
  use ESTABLISHMENT_PROBE_MOD
contains
  subroutine KEYRDR(IREAD,JOSTND,DEBUG,KEY,NONBLANK,VALUES,IRECNT,KODE,KARD,LFLAG,LKECHO)
    integer :: IREAD,JOSTND,IRECNT,KODE
    logical :: DEBUG,NONBLANK(12),LFLAG,LKECHO
    character(len=8) :: KEY
    character(len=10) :: KARD(12)
    real :: VALUES(12)
    INPUT_READS = INPUT_READS + 1
    IRECNT = IRECNT+1
    NONBLANK = .false.
    VALUES = 0.
    KARD = ''
    KEY = 'END'
    KODE = 0
    if (INPUT_READS == 1) then
       KEY = INPUT_KEY
       NONBLANK = INPUT_FIELDS
       VALUES = INPUT_VALUES
       KODE = INPUT_CODE
       KARD(2) = 'DF'
    end if
  end subroutine
end module

module KEYDMP_MOD
  use ESTABLISHMENT_PROBE_MOD, only: NOTE
contains
  subroutine KEYDMP(JOSTND,IRECNT,KEY,VALUES,KARD)
    integer :: JOSTND,IRECNT
    character(len=8) :: KEY
    real :: VALUES(12)
    character(len=10) :: KARD(12)
    call NOTE([1,IRECNT])
  end subroutine
end module

module ESRANN_MOD
  use ESTABLISHMENT_PROBE_MOD, only: NOTE
contains
  subroutine ESRNSD(NONBLANK,SEED)
    logical :: NONBLANK
    real :: SEED
    call NOTE([2,merge(1,0,NONBLANK),transfer(SEED,0)])
  end subroutine
end module

module ESPRIN_MOD
  use ESTABLISHMENT_PROBE_MOD, only: NOTE
contains
  subroutine ESPRIN(KEY,DATE,IRECNT,NAME,VALUES,NONBLANK,JOSTND,KARD)
    integer :: KEY,DATE,IRECNT,JOSTND
    character(len=8) :: NAME
    character(len=10) :: KARD(12)
    real :: VALUES(12)
    logical :: NONBLANK(12)
    call NOTE([3,KEY,DATE,IRECNT,transfer(VALUES,[0])])
  end subroutine
end module

module ESMSGS_MOD
  use ESTABLISHMENT_PROBE_MOD, only: NOTE
contains
  subroutine ESMSGS(JOREGT)
    integer :: JOREGT
    call NOTE([4,JOREGT])
  end subroutine
end module

module RCDSET_MOD
  use ESTABLISHMENT_PROBE_MOD, only: NOTE
contains
  subroutine RCDSET(KODE,FLAG)
    integer :: KODE
    logical :: FLAG
    call NOTE([5,KODE,merge(1,0,FLAG)])
  end subroutine
end module

module ERRGRO_MOD
  use ESTABLISHMENT_PROBE_MOD, only: NOTE,RETURN_CODE
contains
  subroutine ERRGRO(RECOVER,KODE)
    logical :: RECOVER
    integer :: KODE
    call NOTE([6,KODE,merge(1,0,RECOVER)])
    if (.not.RECOVER) RETURN_CODE = KODE
  end subroutine
end module

module GETSED_MOD
contains
  subroutine GETSED(SEED)
    real :: SEED
    SEED = 1234.
  end subroutine
end module

module OPNEW_MOD
  use ESTABLISHMENT_PROBE_MOD, only: NOTE,MODE,FAIL_OPERATION
contains
  subroutine OPMODE(IF_BLOCK)
    logical :: IF_BLOCK
    IF_BLOCK = MODE
  end subroutine
  subroutine OPNEW(KODE,DATE,KEY,NP,PARAMETERS)
    integer :: KODE,DATE,KEY,NP
    real :: PARAMETERS(*)
    KODE = merge(1,0,FAIL_OPERATION)
    call NOTE([7,DATE,KEY,NP,transfer(PARAMETERS(:NP),[0])])
  end subroutine
end module

module OPNEWC_MOD
  use ESTABLISHMENT_PROBE_MOD, only: NOTE,FAIL_OPERATION,RETURN_CODE
contains
  subroutine OPNEWC(KODE,JOSTND,IREAD,DATE,KEY,NAME,KARD,NP,IRECNT,ICYC)
    integer :: KODE,JOSTND,IREAD,DATE,KEY,NP,IRECNT,ICYC
    character(len=8) :: NAME
    character(len=10) :: KARD(12)
    KODE = merge(1,0,FAIL_OPERATION)
    RETURN_CODE = KODE
    call NOTE([8,DATE,KEY,NP,IRECNT,ICYC])
  end subroutine
end module

module OPCACT_MOD
  use ESTABLISHMENT_PROBE_MOD, only: NOTE
contains
  subroutine OPCACT(KODE,RECORD)
    integer :: KODE
    character(len=*) :: RECORD
    call NOTE([9,KODE,len_trim(RECORD)])
  end subroutine
end module

module SPDECD_MOD
  use ESTABLISHMENT_PROBE_MOD, only: SPECIES
contains
  subroutine SPDECD(FIELD,IS,CODES,JOSTND,IRECNT,KEY,VALUES,KARD)
    integer :: FIELD,IS,JOSTND,IRECNT
    character(len=4) :: CODES(*)
    character(len=8) :: KEY
    character(len=10) :: KARD(12)
    real :: VALUES(12)
    IS = SPECIES
    VALUES(FIELD) = real(IS)
  end subroutine
end module
"""
    old = [git_show(revision, path) for _, path, _ in tables]
    imports = "\n".join(f"  use ESIN_{t}_MOD, only: ESIN_{t}, ESNOAU_{t}, ESKEY_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(ESIN_{t},ESNOAU_{t},ESKEY_{t},'{v}')"
                      for t, _, variants in tables for v in variants)
    code = """\
program CHECK_ESIN
  use ESTABLISHMENT_PROBE_MOD
  use VARCFG_MOD
  use ESIN_FAMILY_MOD
  use ESHAP_MOD, only: LAUTAL,LINGRW,LSPRUT,IBLK,IDSDAT,INADV,IPINFO,IPRINT,JOREGT, &
       &MINREP,NPTIDS,IPHAB,IPHYS,IPPREP,IPTIDS,CONFID,STOADJ,THRES1,THRES2,PASP,PSLO
  use ESHAP2_MOD, only: PNN_INT
  use ESWSBW_MOD, only: NBWHST,IBWHST
  use ESCOMN_MOD, only: ISPSPE
  use PLOT_MOD, only: NSP,IPVEC
  use CONTRL_MOD, only: LFLAG,ICYC,IREAD,IRECNT,JOSTND,LSTKNT,ISPGRP
$IMPORTS
  implicit none
  integer :: CALLS,FAILURES,CASE,NUM
  character(len=8) :: OLD_KEY,NEW_KEY

  CALLS = 0
  FAILURES = 0
$CALLS
  CFG_VARIANTCD = '??'
  call ESIN_FAMILY(OLD_KEY,INPUT_VALUES,INPUT_FIELDS, [character(len=10) :: ('', CASE=1,12)], .false.)
  if (UNBOUND_CALLS /= 1) error stop 'ESIN did not report its unbound case'
  write(*,'(A,I0,A,I0)') 'ESIN cases ',CALLS,' failures ',FAILURES
  if (FAILURES /= 0) error stop 1

contains

  subroutine COMPARE(OLD,OLD_DISABLE,OLD_KEYWORD,VARIANT)
    external :: OLD,OLD_DISABLE,OLD_KEYWORD
    character(len=2) :: VARIANT
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_LIST, NEW_LIST
    integer :: CASE,NUM

    CFG_VARIANTCD = VARIANT
    CFG_LMETRICVAR = VARIANT == 'BC' .or. VARIANT == 'ON'
    CFG_MAXSP = 10
    CFG_MAXPLT = 2
    CFG_NSPSPE = 2
    do NUM = 0,30
       if (NUM == 0) then
          OLD_KEY = 'INVALID'
       else if (NUM == 30) then
          OLD_KEY = 'END'
       else
          call OLD_KEYWORD(NUM,OLD_KEY)
          call ESKEY_FAMILY(NUM,NEW_KEY)
          if (NEW_KEY /= OLD_KEY) error stop 'ESKEY table differs'
       end if
       do CASE = 0,15
          call RUN(OLD,OLD_DISABLE,NUM,CASE,OLD_BITS,OLD_LIST)
          call RUN(ESIN_FAMILY,ESNOAU_FAMILY,NUM,CASE,NEW_BITS,NEW_LIST)
          CALLS = CALLS + 1
          if (any(OLD_BITS /= NEW_BITS) .or. len(OLD_LIST) /= len(NEW_LIST) .or. OLD_LIST /= NEW_LIST) then
             print *, 'ESIN ',VARIANT,NUM,CASE,': state, scheduling or report differs'
             FAILURES = FAILURES + 1
          end if
       end do
    end do
  end subroutine

  subroutine RUN(PARSER,DISABLE,NUM,CASE,BITS,LISTING)
    external :: PARSER,DISABLE
    integer, intent(in) :: NUM,CASE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: LISTING
    character(len=8) :: PACKET
    character(len=10) :: KARD(12)
    real :: VALUES(12)
    logical :: NONBLANK(12),ECHO
    integer :: UNIT,LENGTH,I,N

    COUNT = 0
    LOG = 0
    RETURN_CODE = 0
    INPUT_READS = 0
    INPUT_KEY = OLD_KEY
    INPUT_CODE = 0
    INPUT_FIELDS = .true.
    INPUT_FIELDS(7:) = .false.
    INPUT_VALUES = [2020.,2.,4.,0.1,10.,20.,1.,0.,0.,0.,0.,0.]
    SPECIES = 1
    DEBUG_ON = btest(CASE,0)
    MODE = CASE == 2
    FAIL_OPERATION = CASE == 5 .or. CASE == 7
    ECHO = CASE /= 1
    if (CASE == 3) INPUT_FIELDS = .false.
    if (CASE == 0 .and. INPUT_KEY == "ESTAB") INPUT_FIELDS(1) = .false.
    if (CASE == 4 .or. CASE == 5) INPUT_CODE = -1
    if (CASE == 6 .or. CASE == 7) INPUT_CODE = -2
    if (CASE == 8) SPECIES = -999
    if (CASE == 9) SPECIES = -1
    if (CASE == 10) SPECIES = 0
    if (CASE == 11) SPECIES = 3
    if (CASE == 4 .and. INPUT_KEY == "SPROUT") then
       SPECIES = -1
       INPUT_CODE = 0
    end if
    if (CASE == 12 .or. CASE == 13) INPUT_VALUES = 0.
    if (CASE == 14) INPUT_VALUES(2) = -9.
    if (CASE == 15) INPUT_VALUES(3) = -9.
    if (CASE == 9) INPUT_FIELDS(7) = .true.
    if (CASE == 13) INPUT_CODE = 1
    if (CASE == 14) INPUT_CODE = 2
    if (INPUT_KEY == 'BUDWORM' .and. CASE /= 14) INPUT_VALUES(2) = 2024.
    if (INPUT_KEY == 'THRSHOLD' .and. CASE == 14) INPUT_VALUES = -9.
    if (INPUT_KEY == 'ADDTREES' .and. CASE /= 15) INPUT_VALUES(3) = 1.
    if (INPUT_KEY == 'PLOTINFO') INPUT_VALUES(1) = 0.

    LFLAG = .false.
    ICYC = 1
    IRECNT = 0
    LSTKNT = 0
    ISPGRP = 0
    ISPGRP(1,1:3) = [2,1,2]
    ISPGRP(1,92) = 2
    ISPSPE(:2) = [1,2]
    NSP = 'DF'
    IPVEC(:2) = [10,20]
    IDSDAT = -1
    IBLK = 0
    INADV = 0
    IPINFO = 0
    IPRINT = 0
    JOREGT = 0
    MINREP = 50
    NPTIDS = merge(2,0,btest(CASE,0))
    IPPREP = 0
    IPPREP(2) = -1
    PNN_INT = -99
    IPTIDS = 0
    IPHAB = 0
    IPHYS = 0
    PASP = 0.0
    PSLO = 0.0
    CONFID = 0.0
    STOADJ = 1.0
    THRES1 = 0.25
    THRES2 = 0.75
    LAUTAL = .true.
    LINGRW = .true.
    LSPRUT = .true.
    NBWHST = merge(20,0,CASE == 2)
    IBWHST = 0

    open(unit=22,status='scratch',form='formatted')
    IREAD = 22
    if (INPUT_KEY == 'PLOTINFO') then
       N = merge(3,2,CASE == 6)
       if (CASE /= 7) then
          do I = 1,N
             write(IREAD,'(I10,I2,2I3,2I1)') 10*I+merge(1,0,CASE == 3),5,6,7,8,1
          end do
          write(IREAD,'(I10)') -1
       end if
    else if (INPUT_KEY == 'ADDTREES' .and. CASE /= 8) then
       if (CASE == 9) then
          write(IREAD,'(A)') ' '
       else
          write(IREAD,'(A)') 'plant-generator'
       end if
    end if
    rewind(IREAD)

    PACKET = 'ESTAB'
    VALUES = 0.0
    VALUES(1) = 2019.
    NONBLANK = .false.
    NONBLANK(1) = CASE /= 0
    KARD = ' '
    open(newunit=JOSTND,file='esin.txt',status='replace',form='formatted')
    UNIT = JOSTND
    if (NUM == 30) then
       call DISABLE(PACKET,ECHO)
    else
       call PARSER(PACKET,VALUES,NONBLANK,KARD,ECHO)
    end if
    close(IREAD)
    close(UNIT)
    BITS = [COUNT,LOG,IRECNT,LSTKNT,RETURN_CODE,INPUT_READS,IBLK,IDSDAT,INADV,IPINFO, &
            &IPRINT,JOREGT,MINREP,NPTIDS,NBWHST,reshape(IBWHST,[size(IBWHST)]), &
            &merge(1,0,[LAUTAL,LINGRW,LSPRUT]),IPPREP(:2),IPTIDS(:2),PNN_INT(:2),IPHAB(:2),IPHYS(:2), &
            &transfer([VALUES,CONFID,STOADJ,THRES1,THRES2,PASP(:2),PSLO(:2)],[0]), &
            &merge(1,0,NONBLANK)]
    open(newunit=UNIT,file='esin.txt',status='old',access='stream',form='unformatted')
    inquire(unit=UNIT,size=LENGTH)
    allocate(character(len=LENGTH) :: LISTING)
    if (LENGTH > 0) read(UNIT) LISTING
    close(UNIT,status='delete')
  end subroutine

end program CHECK_ESIN
"""
    # The legacy routines still have their ENTRY points when the probe builds
    # them. Their sibling modules supply the same owner storage as the worker.
    driver = code.replace("$IMPORTS",imports).replace("$CALLS",calls)
    driver = driver.replace("  use ESIN_FAMILY_MOD","  use ESIN_FAMILY_MOD\n  use DISPATCH_MOD, only: UNBOUND_CALLS")
    return [fixtures,*old], driver


def fmvinit_static(tables, revision: str, work: Path) -> list[str]:
    """Keep density conversion and decay arithmetic out of the tables."""
    actual = [squeeze(row) for row in file_statements(
        work, "fmvinit-family.f90", (ROOT / FAMILIES["FMVINIT"][0]).read_text())]
    arithmetic = ("ROW%TFALL(0)=min(ROW%TFALL(0),ROW%LEAFLF)",
                  "if(ROW%TFALL(2).gt.ROW%TFALL(3))ROW%TFALL(2)=ROW%TFALL(3)",
                  "ROW%V2T=ROW%V2T/2000.0", "DKR(:I,2:4)=DKR(:I,2:4)*0.45", "TODUFF=DKR*PRDUFF")
    errors = [f"FMVINIT: expected one worker expression {row}" for row in arithmetic if actual.count(row) != 1]
    for _, _, variants in tables:
        for variant in variants:
            i = actual.index(f"case('{variant}')")
            match = re.fullmatch(r"callSET_FIRE_DEFAULTS\(STAND_(\w+),SPECIES_(\w\w),\.(true|false)\.\)", actual[i+1])
            if not match:
                errors.append(f"FMVINIT_{variant}: missing native row and stand selector")
    return errors


def fmvinit_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    import re
    old = [git_show(revision,path) for _,path,_ in tables]
    sizes = {v:int(n) for v,n in re.findall(r"MAXSP_(\w\w) = (\d+)", (ROOT/"base/native_extents_mod.f90").read_text())}
    imports, calls = [], []
    for (tag,_,variants),text in zip(tables,old):
        has_donor = f"subroutine FMVINIT_{tag}_SPECIES(" in text
        imports.append(f"  use FMVINIT_{tag}_MOD, only: FMVINIT_{tag}" +
                       (f", OLD_{tag} => FMVINIT_{tag}_SPECIES" if has_donor else ""))
        for variant in variants:
            calls.append(f"  call COMPARE(FMVINIT_{tag},'{variant}',{sizes[variant]})")
            if has_donor:
                calls.append(f"  call COMPARE_DONOR(OLD_{tag},FMVINIT_{tag}_SPECIES,'{variant}',{sizes[variant]})")

    fields = {
        "FMCOM_MOD": {"real": "ALLDWN DECAYX DKR FALLX HTR1 HTR2 HTX HTXSFT LEAFLF LIMBRK NZERO OLDICTWT "
                              "PBSCOR PBSIZE PBSMAL PBSOFT PBTIME PRDUFF PSOFT SNPRCL TFALL TODUFF V2T",
                      "integer": "DKRCLS OLDICT OLDICT2", "logical": "LVWEST"},
        "FMFCOM_MOD": {"real": "CANCLS CCCRIT CFIM_BD CFIM_DC CFIM_INPUT CORFAC LOWDBH POTEMP PREWND SLCRIT",
                       "integer": "IDRYB IDRYE", "logical": "CFIM_ON LSW"},
    }
    seeds, values = [], []
    for mod, types in fields.items():
        names = [name for group in types.values() for name in group.split()]
        imports.extend(f"  use {mod}, only: {', '.join(names[i:i+8])}" for i in range(0,len(names),8))
        for name in types["real"].split():
            seeds.append(f"    {name} = real(SEED)*0.125")
            values.append(f"transfer({name},[0])")
        for name in types["integer"].split():
            seeds.append(f"    {name} = SEED")
            values.append(f"transfer({name},[0])")
        for name in types["logical"].split():
            seeds.append(f"    {name} = mod(SEED,2) == 0")
            values.append(f"transfer({name},[0])")

    driver = """\
program CHECK_FMVINIT
  use FMVINIT_FAMILY_MOD
  use FMSPECIES_MOD, only: FIRE_SPECIES_ROW
  use VARCFG_MOD, only: CFG_MAXSP,CFG_VARIANTCD
  use CONTRL_MOD, only: VARACD
  use DISPATCH_MOD, only: UNBOUND_CALLS
$IMPORTS
  implicit none
  integer :: CALLS,DONOR_CALLS,WORDS,FAILURES

  CALLS = 0
  DONOR_CALLS = 0
  WORDS = 0
  FAILURES = 0
$CALLS
  CFG_VARIANTCD = '??'
  call FMVINIT_FAMILY()
  if (UNBOUND_CALLS /= 1) error stop 'FMVINIT did not report its unbound case'
  write(*,'(3(A,I0),A,I0)') 'FMVINIT initializations ',CALLS,' donor rows ',DONOR_CALLS, &
       &' words ',WORDS,' failures ',FAILURES
  if (FAILURES /= 0) error stop 1

contains

  subroutine COMPARE(OLD,VARIANT,NATIVE_SPECIES)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    integer :: SEED,I
    integer, allocatable :: BEFORE(:),AFTER(:)

    CFG_MAXSP = NATIVE_SPECIES
    CFG_VARIANTCD = VARIANT
    VARACD = VARIANT
    do SEED = 1,2
       call PREPARE(SEED)
       call OLD()
       BEFORE = STATE()
       call PREPARE(SEED)
       call FMVINIT_FAMILY()
       AFTER = STATE()
       CALLS = CALLS+1
       WORDS = WORDS+size(BEFORE)
       do I = 1,size(BEFORE)
          if (BEFORE(I) /= AFTER(I)) then
             if (FAILURES < 20) print *, 'FMVINIT ',VARIANT,SEED,I,BEFORE(I),AFTER(I)
             FAILURES = FAILURES+1
          end if
       end do
    end do
  end subroutine COMPARE

  subroutine COMPARE_DONOR(OLD,NEW,VARIANT,NATIVE_SPECIES)
    interface
       subroutine ROW_INIT(I,ROW)
         import FIRE_SPECIES_ROW
         integer, intent(in) :: I
         type(FIRE_SPECIES_ROW), intent(inout) :: ROW
       end subroutine
    end interface
    procedure(ROW_INIT) :: OLD,NEW
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    type(FIRE_SPECIES_ROW) :: BEFORE, AFTER
    integer :: I

    ! Neither native donor implementation uses the receiving variant
    ! identifier. Exercise every donor index with the same unrelated row.
    CFG_VARIANTCD = '??'
    do I = 1,NATIVE_SPECIES
       BEFORE = FIRE_SPECIES_ROW(8.,7.,[0.,1.,2.,3.,4.,5.],6,.true.,5.,4.,3.,[3.,2.,1.,0.],2.)
       AFTER = BEFORE
       call OLD(I,BEFORE)
       call NEW(I,AFTER)
       DONOR_CALLS = DONOR_CALLS+1
       WORDS = WORDS+18
       if (any(ROW_BITS(BEFORE) /= ROW_BITS(AFTER))) then
          print *, 'FMVINIT ',VARIANT,' donor species ',I
          FAILURES = FAILURES+1
       end if
    end do
  end subroutine COMPARE_DONOR

  function ROW_BITS(ROW) result(BITS)
    type(FIRE_SPECIES_ROW), intent(in) :: ROW
    integer :: BITS(18)
    BITS = [transfer([ROW%V2T,ROW%LEAFLF,ROW%TFALL,ROW%ALLDWN,ROW%DECAYX, &
            &ROW%FALLX,ROW%HTX,ROW%PSOFT],[0]), ROW%DKRCLS, merge(1,0,ROW%LSW)]
  end function ROW_BITS

  subroutine PREPARE(SEED)
    integer, intent(in) :: SEED
$SEEDS
  end subroutine PREPARE

  function STATE() result(BITS)
    integer, allocatable :: BITS(:)
    BITS = [ &
         &$VALUES]
  end function STATE
end program CHECK_FMVINIT
"""
    return old, (driver.replace("$IMPORTS","\n".join(imports)).replace("$CALLS","\n".join(calls))
                 .replace("$SEEDS","\n".join(seeds)).replace("$VALUES",", &\n         &".join(values)))


def initre_static(tables, revision: str, work: Path) -> list[str]:
    """Project each keyword reader and rejoin its original FORMATs."""
    from module_inventory import labelled_statements
    from itertools import zip_longest

    def normalized(code):
        return "".join(part if part[:1] in ("'", '"') else part.lower()
                       for part in re.split(r"('(?:[^']|'')*'|\"(?:[^\"]|\"\")*\")",squeeze(code)))

    def reader(name, source):
        path = work / name
        path.write_text(source)
        rows = [(label,normalized(code)) for _,label,code in labelled_statements(str(path))]
        start = rows.index(("", "lkecho=.true."))
        end = next(i for i,row in enumerate(rows[start:],start) if row[1].startswith(("endsubroutineinitre_",
                                                                         "endsubroutineread_stand_keywords")))
        formats = {label:code for label,code in rows[start:end] if code.startswith("format")}
        body = [(label,code) for label,code in rows[start:end] if label not in formats]
        return body,formats

    def takes_schema(row, schema):
        return f"schema_{schema}==schema" in row

    def project(body,schema):
        # Keep the old blocks and project only the new schema selectors.
        items, stack = [], []
        scopes = {"if":"endif", "selectcase":"endselect"}
        enabled = True
        for label,code in body:
            # The terminal U.S.-only and permafrost labels have no
            # sequential entry from the preceding keyword handlers.
            if label in ("14600","14700") and (schema=="on" or (schema=="bc" and label=="14700")):
                break
            opener = re.match(r"^(if)\(.*\)then$|^(selectcase)\(",code)
            if opener:
                scope = next(group for group in opener.groups() if group)
                selected = code == "selectcase(schema)" or bool(re.match(r"^if\(schema_\w+==schema",code))
                stack.append((scopes[scope],selected,enabled))
                if selected:
                    enabled = enabled and takes_schema(code,schema) if scope == "if" else False
                    continue
            elif code in scopes.values():
                end,selected,prior = stack.pop()
                assert end == code
                if selected:
                    enabled = prior
                    continue
            elif code.startswith("case(") and stack[-1][1]:
                enabled = stack[-1][2] and f"schema_{schema}" in code
                continue
            if enabled:
                items.append((label,code))
        assert not stack
        return items

    def attach_format(row, formats):
        label,code = row
        pattern = r"((?:write|read)\([^,]+,)(\d+)(?=[,)])"
        code = re.sub(pattern,lambda m:m[1]+formats.get(m[2],m[2]),code)
        return label,code

    live,formats = reader("initre-family.f90",(ROOT/FAMILIES["INITRE"][0]).read_text())
    errors = []
    for tag,path,_ in tables:
        old,old_formats = reader(f"initre-{tag.lower()}.f90",git_show(revision,path))
        # DOR10 removed the unlabelled error call between the GO TO that ends
        # option 140 and option 141. Nothing could reach it.
        at = old.index(("14100","continue"))
        assert old[at-3:at] == [("","goto10"),("","callerrgro(.true.,16)"),("","goto10")], tag
        del old[at-2:at]
        schema = "us" if tag == "VBASE" else tag.lower()
        expected = [attach_format(s,old_formats) for s in old]
        projected = [attach_format(s,formats) for s in project(live,schema)]
        if expected != projected:
            a,b = next((a,b) for a,b in zip_longest(expected,projected) if a!=b)
            errors.append(f"INITRE_{tag}: original {a} differs from the family projection {b}")
    return errors


# CROWN's originals are flat routines. The family shares one skeleton and
# helper procedures, so its static check projects the module for one variant:
# it resolves the variant tests, inlines the helpers and compares the result
# with the original, including the FORMAT text of each write and the statement
# that each GO TO reaches.
CROWN_BANKS = {"OC": "CA", "OP": "PN"}
CROWN_TABLES = r"BCR[1-4]|WEIBA|WEIB[BC][01]|C0|C1|IMAP|MCREQN|WEIBUL|PARM|MAPHAB|CRHAB"
# CRNMULT settings. AK's CRCOEF_MOD owns the original names.
CROWN_SETTINGS = {"CRMULT": "CRNMLT", "CRDLOW": "DLOW", "CRDHI": "DHI", "ICRFLG": "ICFLG"}
CROWN_PLOT_DENSITY = ("CA", "NC", "OC", "OP", "PN", "WC")


class FlatCode:
    """Executable statements as [labels, text] rows, with FORMATs folded into the writes."""

    def __init__(self, rows, variant: str, procedures=None):
        self.variant, self.procedures, self.inlined = variant, procedures or {}, 0
        self.rows = self.prepare(rows, "")

    @staticmethod
    def outside(text: str, edit) -> str:
        return "".join(p if p[:1] in "'\"" else edit(p)
                       for p in re.split(r"('(?:[^']|'')*'|\"(?:[^\"]|\"\")*\")", text))

    @staticmethod
    def close(text: str, start: int) -> int:
        """Index of the parenthesis that closes the one at START."""
        depth, quote = 0, ""
        for index in range(start, len(text)):
            char = text[index]
            if quote:
                quote = "" if char == quote else quote
            elif char in "'\"":
                quote = char
            elif char in "()":
                depth += 1 if char == "(" else -1
                if depth == 0:
                    return index
        raise ValueError(text)

    def condition(self, text: str) -> str:
        """Resolve variant tests and logical constants; one canonical set of parentheses."""
        while text.startswith("(") and self.close(text, 0) == len(text) - 1:
            text = text[1:-1]
        for operator, absorbing, neutral in ((".or.", ".true.", ".false."), (".and.", ".false.", ".true.")):
            parts, depth, start = [], 0, 0
            for index, char in enumerate(text):
                depth += (char == "(") - (char == ")")
                if depth == 0 and text.startswith(operator, index):
                    parts.append(text[start:index])
                    start = index + len(operator)
            if parts:
                parts = [self.condition(p) for p in (*parts, text[start:])]
                if absorbing in parts:
                    return absorbing
                parts = [p for p in parts if p != neutral]
                if len(parts) < 2:
                    return parts[0] if parts else neutral
                return operator.join(f"({p})" if ".or." in p or ".and." in p else p for p in parts)
        if text.startswith(".not."):
            value = self.condition(text[5:])
            return {".true.": ".false.", ".false.": ".true."}.get(value, f".not.{value}")
        if match := re.fullmatch(r"CFG_VARIANTCD\.(eq|ne)\.'(\w\w)'", text):
            return ".true." if (match[2].upper() == self.variant) == (match[1] == "eq") else ".false."
        return text

    def prepare(self, rows, prefix: str) -> list:
        """Label the rows uniquely and fold the FORMATs."""
        formats = {label: code[6:] for label, code in rows if code.lower().startswith("format(")}
        result = []
        for label, code in rows:
            if code.lower().startswith("format("):
                continue
            code = re.sub(r"write\(JOSTND,(\d+)\)",
                          lambda m: f"write(JOSTND,{formats[m[1]].replace('1H,', chr(39) + ' ' + chr(39) + ',')})", code)
            code = re.sub(r"^((?:if\(.*\))?goto)(\d+)$", rf"\g<1>{prefix}\2", code)
            if match := re.match(r"goto\(([\d,]+)\)", code):
                code = f"goto({','.join(prefix + t for t in match[1].split(','))})" + code[match.end():]
            result.append([{prefix + label} if label else set(), code])
        return result

    def drop(self, keep) -> None:
        """Remove rows; their labels move to the next row that stays."""
        result, pending = [], set()
        for labels, code in self.rows:
            labels = labels | pending
            pending = set() if keep(code) else labels
            if keep(code):
                result.append([labels, code])
        self.rows = result + ([[pending, "end"]] if pending else [])

    def edit(self, function) -> None:
        self.rows = [[labels, self.outside(code, function)] for labels, code in self.rows]

    def branches(self, start: int) -> tuple[list, int]:
        """[(row of the header, first row, end row)] of the construct at START, and its closing row."""
        depth, heads = 0, [start]
        for index in range(start + 1, len(self.rows)):
            code = self.rows[index][1]
            if re.match(r"if\(.*\)then$|selectcase\(", code):
                depth += 1
            elif code in ("endif", "endselect"):
                if depth == 0:
                    heads.append(index)
                    return [(a, a + 1, b) for a, b in zip(heads, heads[1:])], index
                depth -= 1
            elif depth == 0 and (code in ("else", "casedefault") or re.match(r"elseif\(|case\(", code)):
                heads.append(index)
        raise ValueError(self.rows[start])

    def resolve(self) -> None:
        """Replace each construct selected by the variant or by a constant with the branch that runs."""
        index = 0
        while index < len(self.rows):
            labels, code = self.rows[index]
            if match := re.match(r"(else)?if\(", code):
                end = self.close(code, match.end() - 1)
                value, rest = self.condition(code[match.end():end]), code[end + 1:]
                if rest == "then" and not match[1] and value in (".true.", ".false."):
                    parts, close = self.branches(index)
                    assert len(parts) <= 2 and (len(parts) == 1 or self.rows[parts[1][0]][1] == "else"), code
                    chosen = parts[0] if value == ".true." else parts[1] if len(parts) == 2 else (0, 0, 0)
                    body = self.rows[chosen[1]:chosen[2]]
                    self.rows[index:close + 1] = [[labels, "continue"], *body]
                    continue
                if rest != "then" and value in (".true.", ".false."):
                    self.rows[index] = [labels, rest if value == ".true." else "continue"]
                    continue
                self.rows[index][1] = f"{match[0]}{value}){rest}"
            elif code == "selectcase(CFG_VARIANTCD)":
                parts, close = self.branches(index)
                named = [p for p in parts[1:] if f"'{self.variant}'" in self.rows[p[0]][1]]
                default = [p for p in parts[1:] if self.rows[p[0]][1] == "casedefault"]
                chosen = (named or default or [(0, 0, 0)])[0]
                self.rows[index:close + 1] = [[labels, "continue"], *self.rows[chosen[1]:chosen[2]]]
                continue
            index += 1

    def inline(self) -> None:
        index = 0
        while index < len(self.rows):
            labels, code = self.rows[index]
            match = re.fullmatch(r"call(\w+?)(?:\((.*)\))?", code)
            if not match or match[1] not in self.procedures:
                index += 1
                continue
            dummies, body = self.procedures[match[1]]
            actuals = split_fields(match[2]) if match[2] else []
            absent = dummies[len(actuals):]
            names = {d: a.strip() for d, a in zip(dummies, actuals) if d != a.strip()}
            self.inlined += 1
            rows = self.prepare(body, f"{self.inlined}:")
            assert len(actuals) <= len(dummies) and all(f"present({d})" in str(rows) for d in absent[:1]), code
            for row in rows:
                row[1] = re.sub(r"\bpresent\((\w+)\)", lambda m: ".false." if m[1] in absent else ".true.", row[1])
                if names:
                    pattern = re.compile(r"\b(" + "|".join(names) + r")\b")
                    row[1] = self.outside(row[1], lambda t: pattern.sub(lambda m: names[m[1]], t))
            # Labels on the last row of a helper belong to the row after the call.
            self.rows[index:index + 1] = [[labels, "continue"], *rows]
            self.resolve()

    def fold_formats(self) -> None:
        """Replace format variables with the text last assigned for this variant."""
        values = {name: "".join(p[1:-1] for p in text.split("//"))
                  for _, code in self.rows if (m := re.fullmatch(r"(FMT\d+)=(.*)", code)) for name, text in [m.groups()]}
        self.drop(lambda code: not re.match(r"FMT\d+=", code))
        for row in self.rows:
            row[1] = re.sub(r"write\(JOSTND,(FMT\d+)\)", lambda m: f"write(JOSTND,{squeeze(values[m[1]])})", row[1])

    def simplify(self) -> list[str]:
        """Canonical statements, with each GO TO naming the row it reaches."""
        self.drop(lambda code: code != "continue")
        changed = True
        while changed:
            changed = False
            used = {m[1] for _, code in self.rows if (m := re.search(r"goto([\d:]+)$", code))}
            used |= {t for _, code in self.rows if (m := re.match(r"goto\(([\d:,]+)\)", code)) for t in m[1].split(",")}
            for index, (labels, code) in enumerate(self.rows):
                labels &= used
                following = self.rows[index + 1] if index + 1 < len(self.rows) else [set(), "end"]
                if m := re.fullmatch(r"goto([\d:]+)", code):
                    if m[1] in following[0]:
                        following[0] |= labels
                        del self.rows[index]
                        changed = True
                        break
                    if not following[0] & used and not re.match(r"end|else|case", following[1]):
                        last = self.branches(index + 1)[1] if following[1].endswith("then") else index + 1
                        assert not any(row[0] & used for row in self.rows[index + 1:last + 1]), following
                        del self.rows[index + 1:last + 1]
                        changed = True
                        break
                if code == "if(DEBUG)then" and following[1] == "endif":
                    following_rows = self.rows[index + 2:]
                    following_rows[0][0] |= labels | following[0]
                    self.rows = self.rows[:index] + following_rows
                    changed = True
                    break
                # IF (C) THEN; S; END IF is IF (C) S.
                if code.startswith("if(") and code.endswith("then") and index + 2 < len(self.rows) \
                        and self.rows[index + 2][1] == "endif" and not following[0] \
                        and not re.match(r"if\(|do\w+=|end|else", following[1]):
                    self.rows[index:index + 3] = [[labels, code[:-4] + following[1]]]
                    changed = True
                    break
        where = {label: i for i, (labels, _) in enumerate(self.rows) for label in labels}

        def target(label: str) -> str:
            index = where.get(label, len(self.rows))
            while index < len(self.rows) and (m := re.fullmatch(r"goto([\d:]+)", self.rows[index][1])):
                index = where[m[1]]
            return f"goto@{index}"

        result = [re.sub(r"goto([\d:]+)$", lambda m: target(m[1]), code) for _, code in self.rows]
        return [re.sub(r"^goto\(([\d:,]+)\)", lambda m: ",".join(target(t) for t in m[1].split(",")), code)
                for code in result if code != "end"]


def crown_procedures(path: str) -> dict:
    """Procedure -> (dummies, executable rows), and the module's DATA text by target."""
    from module_inventory import labelled_statements

    procedures, data, stack = {}, {}, []
    for _, label, code in labelled_statements(path):
        text = squeeze(code)
        if match := re.match(r"subroutine(\w+?)(?:\((.*)\))?$", text):
            stack.append(match[1])
            procedures[match[1]] = (match[2].split(",") if match[2] else [], [])
        elif match := re.match(r"entry(\w+)$", text):
            stack[-1] = match[1]
            procedures[match[1]] = ([], [])
        elif text.startswith("endsubroutine"):
            stack.pop()
        elif match := re.fullmatch(r"data(.*?)/(.*)/", text):
            target = re.sub(r"\(1:MAXSP_TABLE\)", "", match[1])
            data[target] = match[2]
        elif stack and not re.match(r"use\w+,|implicitnone|include'|contains$|(real|integer|logical|character)\b.*?::",
                                    text):
            procedures[stack[-1]][1].append((label, text))
    return {"procedures": procedures, "data": data}


def crown_common(text: str) -> str:
    """Spellings of one operation that the originals mix."""
    text = text.replace("FLOAT(", "real(").replace("IFIX(", "INT(").replace("(ITRE(I))", "(IITRE)")
    # Each of these integers meets a real operand, which converts it anyway.
    text = re.sub(r"\breal\((ICR\(I\)|ICRI|NORMHT\(I\)|ITRUNC\(I\))\)", r"\1", text)
    return text.replace("CRNMLT(ISPC).eq.1.0", "CRNMLT(ISPC).eq.1")


def crown_woodland_original(code: FlatCode, table: str) -> None:
    """TT and UT: write the species cases as the tests of WOODLAND_SPECIES."""
    if table == "TT":
        # Ponderosa pine: the basal area maximum replaces the SDI ratio.
        rows = [c for _, c in code.rows]
        at = rows.index("selectcase(ISPC)")
        ratio = ["RELSDI=SDIAC/SDIDEF({0})", "else", "RELSDI=1.0", "endif"]
        assert rows[at + 1:at + 17] == [
            "case(10)", "if(BAMAX.gt.0.)then", "RELSDI=BA/BAMAX", "elseif(SDIDEF(10).gt.0.)then",
            *(r.format("10") for r in ratio), "casedefault", "if(SDIDEF(ISPC).gt.0.)then",
            *(r.format("ISPC") for r in ratio), "endselect", "if(RELSDI.gt.1.5)RELSDI=1.5"], rows[at:at + 18]
        code.rows[at:at + 16] = [*code.rows[at + 10:at + 15],
                                 [set(), "if(ISPC.eq.10.and.BAMAX.gt.0.)RELSDI=BA/BAMAX"]]
        code.edit(lambda s: s.replace("ISPC.eq.15.or.ISPC.eq.18", "any(ISPC.eq.[15,18])"))
        for row in code.rows:
            row[1] = row[1].replace("= ',/,1X,I5,F8.2", "= ',/,' ',I5,F8.2")
    while "selectcase(ISPC)" in (rows := [c for _, c in code.rows]):
        parts, close = code.branches(rows.index("selectcase(ISPC)"))
        assert len(parts) == 3 and rows[parts[2][0]] == "casedefault"
        species = []
        for item in rows[parts[1][0]][5:-1].split(","):
            first, _, last = item.partition(":")
            species += range(int(first), int(last or first) + 1)
        code.rows[parts[2][0]][1], code.rows[close][1] = "else", "endif"
        code.rows[parts[0][0]:parts[0][0] + 2] = [[code.rows[parts[0][0]][0],
                                                  f"if(any(ISPC.eq.[{','.join(map(str, species))}]))then"]]
    code.edit(lambda s: s.replace("ISPC.eq.18.or.ISPC.eq.19.or.ISPC.eq.22", "any(ISPC.eq.[18,19,22])"))


def crown_original(table: str, variant: str, source: dict) -> list[str]:
    code = FlatCode(source["procedures"][f"CROWN_{table}"][1], variant)
    if variant in CROWN_PLOT_DENSITY:
        # The redwood SELECT CASE is the IF that follows it in the original.
        cases = {"CA": ("case(23,50)", "ISPC.eq.23.or.ISPC.eq.50"), "NC": ("case(12)", "ISPC.eq.12"),
                 "PN": ("case(17)", "ISPC.eq.17")}[table]
        start = [c for _, c in code.rows].index("selectcase(ISPC)")
        assert code.rows[start + 1][1] == cases[0]
        parts, close = code.branches(start)
        code.rows[parts[2][0]][1], code.rows[close][1] = "else", "endif"
        code.rows[start:start + 2] = [[set(), f"if({cases[1]})then"]]
    code.resolve()
    if table in ("TT", "UT"):
        crown_woodland_original(code, table)
    if table == "PN":
        # WC's equations were rows 18-33 of the bank: the data check splits it.
        mapped = "IMAPWC(ISPC)+IBANK" if variant == "WC" else "IMAP(ISPC)"
        assert f"JSPC={mapped}" in [c for _, c in code.rows]
        code.drop(lambda c: not c.startswith(("IBANK=merge(17,0,", "JSPC=")))
    if table == "CA":
        code.drop(lambda c: c != "JSPC=IMAP(ISPC)")
    code.edit(lambda t: t.replace("(JSPC)", "(IMAP(ISPC))"))
    if table == "NC":
        code.edit(lambda t: t.replace("doISPC=1,12", "doISPC=1,CFG_MAXSP"))
        code.rows = [[l, re.sub(r"ICYC,CRNMLT$", "ICYC,CRNMLT(1:CFG_MAXSP)", c)] for l, c in code.rows]
    if table == "KT":
        # B7-B14 and PARM(ISPC,:) are the species row PARM of the family.
        code.drop(lambda c: not re.fullmatch(r"B(\d+)=PARM\(ISPC,\1\)|DCRCON=0\.0", c))
        code.edit(lambda t: re.sub(r"\bB(7|8|9|1[0-4])\b", r"PARM(\1)", t.replace("PARM(ISPC,", "PARM(")))
    if table == "EM":
        # CRVAR trees leave for label 53 before the test that reaches label 58.
        code.drop(lambda c: c != "if(CRVAR)goto59")
        code.edit(lambda t: t.replace("elseif(LPIJU)then", "else") if t == "elseif(LPIJU)then" else t)
        rows = [c for _, c in code.rows]
        assert rows.count("LPIJU=.true.") == 2
        for index, text in enumerate(rows):
            if text == "else" and rows[index + 1] == "LPIJU=.true.":
                code.rows[index][1] = "elseif(ISPC.eq.6)then"
    code.edit(crown_common)
    return crown_finish(code)


def crown_finish(code: FlatCode) -> list[str]:
    """Stop at the RETURN that ends the routine."""
    depth = 0
    for index, (labels, text) in enumerate(code.rows):
        depth += bool(re.match(r"if\(.*\)then$|selectcase\(|do\w+=", text)) - (text in ("endif", "endselect", "enddo"))
        if text == "return" and depth == 0:
            code.rows = code.rows[:index] + [[labels, "end"]]
            break
    return code.simplify()


def crown_projection(variant: str, module: dict) -> list[str]:
    helpers = {n: p for n, p in module["procedures"].items() if n not in ("CROWN_FAMILY", "CRCONS_FAMILY")}
    code = FlatCode(module["procedures"]["CROWN_FAMILY"][1], variant, helpers)
    code.resolve()
    code.inline()
    code.fold_formats()
    bank = CROWN_BANKS.get(variant, variant)

    def table(match):
        assert match[2] == bank, (variant, match[0])
        return match[1]

    code.edit(lambda t: re.sub(rf"\b({CROWN_TABLES})_([A-Z][A-Z])\b", table, t))
    code.edit(lambda t: re.sub("|".join(CROWN_SETTINGS), lambda m: CROWN_SETTINGS[m[0]], t))
    # WOODLAND_SPECIES sets three tests that depend only on the species.
    tests = dict(re.fullmatch(r"(WOODLAND|DUBBED|COTTONWOOD)=(.*)", c).groups() for _, c in code.rows
                 if re.match(r"(WOODLAND|DUBBED|COTTONWOOD)=", c))
    if tests:
        code.drop(lambda c: not re.match(r"(WOODLAND|DUBBED|COTTONWOOD)=", c))
        code.edit(lambda t: re.sub(r"if\((WOODLAND|DUBBED|COTTONWOOD)\)", lambda m: f"if({tests[m[1]]})", t))
        code.resolve()
        code.drop(lambda c: c != "continue")
    if variant == "TT":
        # A dubbed TT tree is a cottonwood, so the inner test is always true.
        test = f"if({tests['DUBBED']})then"
        for index in range(len(code.rows) - 2, 0, -1):
            before = [c for _, c in code.rows[max(0, index - 2):index]]
            if code.rows[index][1] == test and test in before:
                parts, close = code.branches(index)
                code.rows[index:close + 1] = code.rows[parts[0][1]:parts[0][2]]
    if variant in CROWN_PLOT_DENSITY:
        test, = {c[8:] for _, c in code.rows if c.startswith("REDWOOD=")}
        code.drop(lambda c: not c.startswith("REDWOOD="))
        code.edit(lambda t: t.replace("if(REDWOOD)", f"if({test})"))
        # An ORGANON tree enters the change block at its label 41.
        entry = next(i for i, (_, c) in enumerate(code.rows) if c.startswith("if(ORGANON_TREE)goto"))
        inner = code.rows[entry][1].removeprefix("if(ORGANON_TREE)goto")
        code.rows = [[l, f"goto{inner}" if re.fullmatch(r"goto\d+:41", c) else c] for l, c in code.rows]
        code.drop(lambda c: not c.startswith(("if(ORGANON_TREE)", "ORGANON_TREE=")))
    # Assignments that these variants never read.
    unused = {"SN": ("IITRE=ITRE(I)", "H=HT(I)"),
              "KT": ("IITRE=ITRE(I)", "X1=0.", "X2=0.", "XCRCON=0.", "DCRCON=0.", "PARM=PARM(ISPC,:)")}
    code.drop(lambda c: c not in unused.get(variant, ()))
    if variant == "KT":
        flags = dict(re.fullmatch(r"(\w+)=(\.\w+\.)", c).groups() for _, c in code.rows
                     if re.fullmatch(r"(EMVAR|NIVAR|CRVAR|UTTVAR|LPIJU)=\.\w+\.", c))
        assert len(flags) == 5
        code.drop(lambda c: not re.match(r"(EMVAR|NIVAR|CRVAR|UTTVAR|LPIJU)=", c))
        code.edit(lambda t: re.sub("|".join(flags), lambda m: flags[m[0]], t))
        code.resolve()
        # KT has no CRNEW or ISORT to clear.
        start = next(i for i, (_, c) in enumerate(code.rows) if c == "if(LSTART)then")
        assert [c for _, c in code.rows[start + 1:start + 6]] == \
            ["doJJ=1,CFG_MAXTRE", "CRNEW(JJ)=0.0", "ISORT(JJ)=0", "enddo", "endif"]
        del code.rows[start:start + 6]
    if variant == "EM":
        code.drop(lambda c: c != "PARM=PARM")
    if variant in ("CS", "LS", "NE", "ON"):
        code.drop(lambda c: c != "ISORT(JJ)=0")
    code.edit(crown_common)
    return crown_finish(code)


def crown_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = crown_procedures(FAMILIES["CROWN"][0])
    data = dict(module["data"])
    for table, path, variants in tables:
        copy = work / "old" / path
        copy.parent.mkdir(parents=True, exist_ok=True)
        copy.write_text(git_show(revision, path))
        source = crown_procedures(str(copy))
        for variant in variants:
            old, new = crown_original(table, variant, source), crown_projection(variant, module)
            if old != new:
                first = next((i for i, pair in enumerate(zip(old, new)) if pair[0] != pair[1]), min(len(old), len(new)))
                errors.append(f"CROWN_{variant}: statements differ at {first}: {old[first:first + 3]} "
                              f"-> {new[first:first + 3]}")
        # CRCONS: the CRNMULT defaults are initial values of the module arrays.
        constants = [FlatCode(p["procedures"][n][1], variants[0]) for p, n in
                     ((source, f"CRCONS_{table}"), (module, "CRCONS_FAMILY"))]
        for code in constants:
            code.resolve()
            code.edit(lambda t: re.sub(rf"\b({CROWN_TABLES})_{table}\b", r"\1", t))
            code.drop(lambda c: c != "return")
        if constants[0].simplify() != constants[1].simplify():
            errors.append(f"CRCONS_{table}: statements differ")
        for target, values in source["data"].items():
            if target in ("CRNMLT", "ICFLG", "DLOW", "DHI"):
                default = {"CRNMLT": "1.0", "ICFLG": "0", "DLOW": "0.0", "DHI": "99.0"}[target]
                if not re.fullmatch(rf"(MAXSP|12)\*{re.escape(default)}", values):
                    errors.append(f"CROWN_{table}: {target} default is {values}")
                continue
            if target in ("MYACTS", "CRSD"):
                if (target, values) not in (("MYACTS", "81"), ("CRSD", "6.35")):
                    errors.append(f"CROWN_{table}: {target} is {values}")
                continue
            name = target
            bank = table
            if match := re.fullmatch(r"\((\w+)\(I\),I=(\d+),(\d+)\)", target):
                assert match.groups()[1:] in (("1", "17"), ("18", "33"))
                name, bank = match[1], "PN" if match[2] == "1" else "WC"
            elif target == "IMAPWC":
                name, bank = "IMAP", "WC"
            elif match := re.fullmatch(r"\(\((\w+)\(I,J\),I=1,\d+\),J=(\d+),(\d+)\)", target):
                name, section = match[1], f"(:,{match[2]}:{match[3]})"
                if data.pop(f"{name}_{bank}{section}", None) != values:
                    errors.append(f"CROWN_{table}: {target} differs from the original (check 1)")
                continue
            else:
                name = re.sub(r"\((1:MAXSP_TABLE,:|:,1:MAXSP_TABLE)\)$", "", name)
            if data.pop(f"{name}_{bank}", None) != values:
                errors.append(f"CROWN_{table}: {target} differs from the original (check 1)")
    if data.keys() != {"MYACTS"} or data["MYACTS"] != "81":
        errors.append(f"CROWN: DATA without an original: {sorted(data)}")
    text = (ROOT / FAMILIES["CROWN"][0]).read_text()
    if "CRMULT(MAXSP) = 1.0, CRDLOW(MAXSP) = 0.0, CRDHI(MAXSP) = 99.0" not in text \
            or "ICRFLG(MAXSP) = 0" not in text:
        errors.append("CROWN: the CRNMULT defaults changed")
    if any(t in ("EM", "KT") for t, _, _ in tables) and "real, parameter :: CRSD = 6.35" not in text:
        errors.append("CROWN: the EM and KT crown ratio deviation changed")
    return errors


CROWN_FIXTURES = """\
module CROWN_FIXTURE_MOD
  ! Fixture: record each call that CROWN makes, with the bits of its arguments.
  implicit none
  integer, parameter :: MXTRACE = 100000
  integer :: TRACE(MXTRACE), NTRACE = 0, SEED = 1, NACTS = 0
  real :: ACTS(5,3) = 0.0
  logical :: DEBUG_ON = .false.
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    if (NTRACE + size(WORDS) > MXTRACE) error stop 'trace'
    TRACE(NTRACE+1:NTRACE+size(WORDS)) = WORDS
    NTRACE = NTRACE + size(WORDS)
  end subroutine RECORD

  function DRAW() result(X)
    ! Uniform values that depend on the number of recorded words.
    real :: X
    X = real(mod(7919*(mod(NTRACE,5000)+3)+SEED,9973))/9973.0
  end function DRAW
end module CROWN_FIXTURE_MOD

module DBCHK_MOD
  use CROWN_FIXTURE_MOD
contains
  subroutine DBCHK(LDEBG,SUBIN,NC,ICYC)
    logical :: LDEBG
    character(len=*) :: SUBIN
    integer :: NC,ICYC
    if (SUBIN /= 'CROWN' .or. NC /= 5) error stop 'debug name'
    LDEBG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module OPFIND_MOD
  use CROWN_FIXTURE_MOD
contains
  subroutine OPFIND(N,MYACTS,NTODO)
    integer :: N,MYACTS(N),NTODO
    call RECORD([1,N,MYACTS])
    NTODO = NACTS
  end subroutine OPFIND
  subroutine OPGET(I,MAXP,IDATE,IACTK,NP,PRM)
    integer :: I,MAXP,IDATE,IACTK,NP
    real :: PRM(MAXP)
    call RECORD([2,I,MAXP])
    IDATE = 2000 + I
    IACTK = 81
    NP = 5
    PRM = ACTS(:,I)
  end subroutine OPGET
  subroutine OPDONE(I,IDT)
    integer :: I,IDT
    call RECORD([3,I,IDT])
  end subroutine OPDONE
end module OPFIND_MOD

module RANN_MOD
  use CROWN_FIXTURE_MOD
contains
  subroutine RANN(SEL)
    real, intent(out) :: SEL
    SEL = DRAW()
    call RECORD([4])
  end subroutine RANN
end module RANN_MOD

module BRATIO_MOD
  use CROWN_FIXTURE_MOD
contains
  function BRATIO(IS,D,H)
    integer :: IS
    real :: D,H,BRATIO
    call RECORD([5,IS,transfer([D,H],[0])])
    BRATIO = 0.95 - 0.01*IS
  end function BRATIO
end module BRATIO_MOD

module DUBSCR_MOD
  use CROWN_FIXTURE_MOD
  interface DUBSCR
    module procedure DUB2, DUB5, DUB6, DUB8
  end interface DUBSCR
contains
  subroutine DUB2(D,CR)
    real :: D,CR
    call RECORD([6,transfer([D],[0])])
    CR = 1.2*DRAW()
  end subroutine DUB2
  subroutine DUB5(ISPC,D,H,BA,CR)
    integer :: ISPC
    real :: D,H,BA,CR
    call RECORD([7,ISPC,transfer([D,H,BA],[0])])
    CR = 1.2*DRAW()
  end subroutine DUB5
  subroutine DUB6(ISPC,D,H,CR,TPCT,TPCCF)
    integer :: ISPC
    real :: D,H,CR,TPCT,TPCCF
    call RECORD([8,ISPC,transfer([D,H,TPCT,TPCCF],[0])])
    CR = 1.2*DRAW()
  end subroutine DUB6
  subroutine DUB8(ISPC,D,H,PRD,QMDPLT,CR,TPCT,TPCCF)
    integer :: ISPC
    real :: D,H,PRD,QMDPLT,CR,TPCT,TPCCF
    call RECORD([9,ISPC,transfer([D,H,PRD,QMDPLT,TPCT,TPCCF],[0])])
    CR = 1.2*DRAW()
  end subroutine DUB8
end module DUBSCR_MOD

module SDICAL_MOD
  use CROWN_FIXTURE_MOD
contains
  subroutine SDICAL(IWHO,XMAX)
    integer :: IWHO
    real :: XMAX
    call RECORD([10,IWHO])
    XMAX = 400.0
  end subroutine SDICAL
  subroutine SDICLS(ISPC,DLO,DHI,IWHO,SDICS,SDICZ,A,B,JPNUM)
    integer :: ISPC,IWHO,JPNUM
    real :: DLO,DHI,SDICS,SDICZ,A,B
    call RECORD([11,ISPC,IWHO,JPNUM,transfer([DLO,DHI],[0])])
    SDICS = 0.0
    SDICZ = 600.0*DRAW()
    A = 0.0
    B = 0.0
  end subroutine SDICLS
end module SDICAL_MOD
"""


def crown_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources, imports, calls = [CROWN_FIXTURES], [], []
    for table, path, variants in tables:
        for variant in variants:
            # The originals keep their own CRNMULT state, so a routine that
            # served several variants is compiled once for each.
            sources.append(git_show(revision, path).replace(f"CROWN_{table}_MOD", f"OLD_{variant}_MOD"))
            imports.append(f"  use OLD_{variant}_MOD, only: CROWN_OLD_{variant} => CROWN_{table}, "
                           f"CRCONS_OLD_{variant} => CRCONS_{table}")
            calls.append(f"  call COMPARE('{variant}', MAXSP_{variant}, CROWN_OLD_{variant}, CRCONS_OLD_{variant})")
    driver = """\
program CHECK_CROWN
  use CROWN_FIXTURE_MOD
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP, CFG_MAXTP1, CFG_MAXTRE
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use ARRAYS_MOD, only: DBH, DG, HT, HTG, ICR, IND, IND1, ISP, ITRE, ITRUNC, NORMHT, OLDPCT, PCT
  use PLOT_MOD, only: BA, FINT, ITYPE, OLDBA, ORMSQD, PI, RELDEN, RELDM1, SDIAC, SDIDEF, TPROB
  use CONTRL_MOD, only: BAMAX, DGSD, ICYC, IREC2, ISCT, ISPGRP, ITRN, JOSTND, LSTART
  use PDEN_MOD, only: PCCF, PTPA
  use VARCOM_MOD, only: PTBAA, XMAXPT
  use OUTCOM_MOD, only: ONTREM
  use CALCOM_MOD, only: ICRHAB
  use COEFFS_MOD, only: CRCON
  use ORGANON_MOD, only: CR2, IORG, LORGANON
  use CROWN_FAMILY_MOD, only: CROWN_FAMILY, CRCONS_FAMILY, CRMULT, CRDLOW, CRDHI, ICRFLG
@IMPORTS@
  implicit none
  integer, parameter :: CASES = 360, POINTS = 5
  integer :: CALLS = 0, FAILED = 0, STATE
  integer :: LIVE(0:1) = 0, DEAD = 0

  CFG_MAXTRE = 1500
  CFG_MAXTP1 = CFG_MAXTRE + 1
@CALLS@
  CFG_VARIANTCD = 'AK'
  ITRN = 1
  TPROB = 1.0
  IREC2 = CFG_MAXTP1
  NACTS = 0
  DEBUG_ON = .false.
  call CROWN_FAMILY()
  if (UNBOUND_CALLS /= 1) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0,a,i0,a,i0)', 'CROWN calls ', CALLS, ' live inventory ', LIVE(1), &
       ' live growth ', LIVE(0), ' dead ', DEAD, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  function U() result(X)
    real :: X
    STATE = mod(STATE*1103 + 12289, 65536)
    X = real(STATE)/65536.0
  end function U

  integer function PICK(N)
    integer, intent(in) :: N
    PICK = 1 + int(U()*N)
  end function PICK

  subroutine SETUP(VARIANT, CASE)
    ! The stand depends only on the variant and case, so both routines get it.
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: CASE
    real, parameter :: SIZES(9) = [-1.0, 0.1, 0.6, 1.0, 2.5, 3.2, 7.0, 24.0, 60.0]
    real, parameter :: MULTS(5) = [-1.0, 0.0, 0.5, 1.0, 1.3]
    integer :: I, J, K, N, NDEAD, SWAP
    logical :: REDWOOD
    STATE = mod(977*CASE + 31*ichar(VARIANT(1:1)) + 7*ichar(VARIANT(2:2)), 65536)
    SEED = CASE
    NTRACE = 0
    ICYC = mod(CASE, 4)
    LSTART = mod(CASE, 3) == 0
    DEBUG_ON = mod(CASE, 5) < 2
    ! Every habitat type follows every other stand state.
    ITYPE = 1 + mod(CASE, 30)
    ICRHAB = -9
    CRCON = -9.0
    ! The diameter limits equal some trees' diameters.
    NACTS = max(0, PICK(8) - 5)
    do I = 1, 3
       ACTS(:,I) = [real(PICK(CFG_MAXSP + 4) - 4), MULTS(PICK(5)), merge(3.2, 0.0, U() < 0.3), &
            merge(24.0, 0.0, U() < 0.3), merge(1.0, 0.0, U() < 0.4)]
       if (ACTS(1,I) < -1.0) ACTS(1,I) = 0.0
       if (ACTS(1,I) == 0.0) ACTS(2,I) = 1.0
    end do
    ! The same group and species can be changed again by a later activity.
    ISPGRP = 0
    ISPGRP(1,1:4) = [3, PICK(CFG_MAXSP), PICK(CFG_MAXSP), CFG_MAXSP]
    PI = real(POINTS)
    BA = 1.0 + 299.0*U()
    OLDBA = 1.0 + 299.0*U()
    if (VARIANT == 'EM' .and. mod(CASE, 7) == 0) OLDBA = 0.0
    RELDEN = 10.0 + 500.0*U()
    RELDM1 = 50.0 + 300.0*U()
    if (VARIANT == 'EM' .and. mod(CASE, 11) == 0) RELDEN = 5.0
    SDIAC = 900.0*U()
    BAMAX = merge(0.0, 100.0 + 200.0*SDIAC/900.0, mod(CASE, 2) == 0)
    ORMSQD = 1.0 + 20.0*U()
    FINT = real(5*PICK(2))
    DGSD = merge(0.0, 2.0, U() < 0.3)
    ONTREM = 0.0
    if (U() < 0.5) ONTREM(7) = 10.0
    LORGANON = U() < 0.6
    do I = 1, POINTS
       PCCF(I) = 300.0*U()
       PTBAA(I) = 300.0*U()
       PTPA(I) = merge(0.0, 10.0 + 2000.0*U(), U() < 0.15)
       XMAXPT(I) = merge(0.0, 200.0 + 600.0*U(), U() < 0.15)
    end do
    ISCT = 0
    ITRN = 0
    do I = 1, CFG_MAXSP
       SDIDEF(I) = merge(0.0, 200.0 + 600.0*U(), U() < 0.1)
       N = PICK(6) - 2
       if (VARIANT == 'UT' .and. I == 18) N = max(N, 1)
       if (N <= 0) cycle
       ISCT(I,:) = [ITRN + 1, ITRN + N]
       ISP(ITRN+1:ITRN+N) = I
       ITRN = ITRN + N
    end do
    TPROB = merge(0.0, 100.0, mod(CASE, 37) == 5)
    NDEAD = merge(0, 25, U() < 0.3)
    if (mod(CASE, 29) == 3) then
       ITRN = 0
       ISCT = 0
       NDEAD = merge(0, 25, mod(CASE, 2) == 0)
    end if
    IREC2 = CFG_MAXTP1 - NDEAD
    do J = 1, ITRN + NDEAD
       I = J
       if (J > ITRN) then
          I = IREC2 + J - ITRN - 1
          ISP(I) = PICK(CFG_MAXSP)
       end if
       DBH(I) = SIZES(PICK(9))
       REDWOOD = (VARIANT == 'NC' .and. ISP(I) == 12) .or. &
            (any(VARIANT == ['CA','OC']) .and. any(ISP(I) == [23,50])) .or. &
            (any(VARIANT == ['OP','PN','WC']) .and. ISP(I) == 17)
       if (REDWOOD) DBH(I) = abs(DBH(I))
       HT(I) = 2.0 + 150.0*U()**2
       HTG(I) = merge(40.0, 8.0, U() < 0.1)*U()
       DG(I) = merge(60.0, 2.0, U() < 0.1)*U()
       ITRE(I) = PICK(POINTS)
       PCT(I) = merge(0.0, 100.0*U(), U() < 0.1)
       OLDPCT(I) = merge(0.0, 100.0*U(), U() < 0.1)
       NORMHT(I) = int(HT(I)*130.0)
       ITRUNC(I) = merge(int(HT(I)*(10.0 + 90.0*U())), 0, U() < 0.4)
       IORG(I) = PICK(2) - 1
       CR2(I) = U()
       ICR(I) = merge(PICK(99), 0, U() < 0.3)
       if (.not.LSTART .and. J <= ITRN) ICR(I) = merge(PICK(6), PICK(99), U() < 0.2)
       if (J <= ITRN .and. U() < 0.15) ICR(I) = -PICK(90)
       if (.not.LSTART .and. U() < 0.1) ICR(I) = 0
       IND(J) = J
       IND1(J) = J
    end do
    if (VARIANT == 'UT' .and. ITRN > 0) ICR(ISCT(18,1)) = merge(0, 50, LSTART)
    do J = ITRN, 2, -1
       K = PICK(J)
       SWAP = IND(J)
       IND(J) = IND(K)
       IND(K) = SWAP
    end do
  end subroutine SETUP

  subroutine RUN(VARIANT, CASE, CROWNS, CONSTANTS, BITS, REPORT)
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: CASE
    external :: CROWNS, CONSTANTS
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT
    call SETUP(VARIANT, CASE)
    open(newunit=JOSTND, file='report.txt', status='replace', form='formatted')
    call CONSTANTS()
    call CROWNS()
    close(JOSTND)
    REPORT = READ_BACK('report.txt')
    BITS = [TRACE(:NTRACE), ICR(:CFG_MAXTRE), transfer(OLDPCT(:CFG_MAXTRE), [0]), ICRHAB, transfer(CRCON, [0]), &
         transfer(DBH(:CFG_MAXTRE), [0]), transfer(HT(:CFG_MAXTRE), [0]), ITRUNC(:CFG_MAXTRE), IND(:CFG_MAXTRE)]
  end subroutine RUN

  subroutine COMPARE(VARIANT, NATIVE_SPECIES, OLD_CROWN, OLD_CRCONS)
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    external :: OLD_CROWN, OLD_CRCONS
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    integer :: CASE
    logical :: SAME
    CFG_VARIANTCD = VARIANT
    CFG_MAXSP = NATIVE_SPECIES
    ! Each variant starts with the settings a new process has. After that
    ! both routines carry their CRNMULT settings from case to case.
    CRMULT = 1.0
    CRDLOW = 0.0
    CRDHI = 99.0
    ICRFLG = 0
    do CASE = 1, CASES
       call RUN(VARIANT, CASE, OLD_CROWN, OLD_CRCONS, OLD_BITS, OLD_REPORT)
       call RUN(VARIANT, CASE, CROWN_FAMILY, CRCONS_FAMILY, NEW_BITS, NEW_REPORT)
       CALLS = CALLS + 1
       LIVE(merge(1, 0, LSTART)) = LIVE(merge(1, 0, LSTART)) + ITRN
       DEAD = DEAD + CFG_MAXTP1 - IREC2
       SAME = size(OLD_BITS) == size(NEW_BITS) .and. len(OLD_REPORT) == len(NEW_REPORT)
       if (SAME) SAME = all(OLD_BITS == NEW_BITS) .and. OLD_REPORT == NEW_REPORT
       if (.not.SAME) then
          FAILED = FAILED + 1
          if (FAILED < 20) print *, VARIANT, CASE, LSTART, DEBUG_ON, ' results or diagnostics differ'
       end if
    end do
  end subroutine COMPARE

@READ_BACK@
end program CHECK_CROWN
"""
    for name, text in (("IMPORTS", "\n".join(imports)), ("CALLS", "\n".join(calls)), ("READ_BACK", read_back_source())):
        driver = driver.replace(f"@{name}@", text)
    return sources, driver


# FMCBA's originals are flat routines like CROWN's, so its static check projects
# the module for one variant in the same way.
FMCBA_TABLES = "FULIVE|FULIVI|FUINIE|FUINII|FULIV|FUINI|COVINI[56]?|MAPDRY|MAPFGS|MXVCODE|MXR[56]CODE|DKRADJ"
FMCBA_HOOKS = {"BASE": ("NIFMHAB",), "CI": ("CIPVG", "CIS9B"), "EC": ("ECMOIST",), "EM": ("EMMD",),
               "PN": ("PNFGS", "PNWET"), "WC": ("PNFGS", "PNWET")}
# These hooks have a dispatcher, so the module's copy is named <hook>_FAMILY.
FMCBA_DISPATCHED = ("PNFGS", "PNWET")
FMCBA_TWO_COVERS = ("NC", "WS")
FMCBA_SORTED = ("AK", "NC", "PN", "WC", "WS")
FMCBA_BANK = "IBANK=merge(0,merge(23,34,CFG_VARIANTCD.eq.'KT'),CFG_VARIANTCD.eq.'IE')"


def fmcba_warning(text: str) -> str:
    """The text that the bare-stand warning prints, from a fixed or an A format."""
    if "FFE MODEL WARNING: NO INITIAL" not in text:
        return text
    match = re.fullmatch(r"""write\(JOSTND,"?(\(.*\))"?\)(.*)""", text, re.I)
    layout, values = squeeze(match[1]).replace("','", ""), match[2]
    for value in split_fields(values) if values else []:
        layout = layout.replace("',A", value.strip()[1:], 1)
    return f"write(JOSTND,{layout})"


def fmcba_original(table: str, variant: str, source: dict) -> tuple[list[str], list[str]]:
    """Canonical statements of the original, and the statements of its other entries."""
    code = FlatCode(source["procedures"][f"FMCBA_{table}"][1], variant)
    code.edit(lambda t: t.replace("VARACD.eq.", "CFG_VARIANTCD.eq.") if t.startswith("if(VARACD") else t)
    code.resolve()
    rows = [c for _, c in code.rows]
    hooks = rows[rows.index("return"):] if table in FMCBA_HOOKS else []
    code.drop(lambda c: not c.startswith("parameter("))
    # The largest diameter is never read.
    code.drop(lambda c: c not in ("BIGDBH=0", "BIGDBH=0.0", "if(DBH(I).gt.BIGDBH)BIGDBH=DBH(I)"))
    assert not any("BIGDBH" in c for _, c in code.rows)
    # Spellings of one operation that the originals mix.
    for index, (_, text) in enumerate(code.rows):
        if text == "PERCOV=0":
            code.rows[index][1] = "PERCOV=0.0"
        elif text == "PERCOV=100.*(1.0-EXP(-TOTCRA/43560.))":
            code.rows[index][1] = "PERCOV=100.0*(1.0-EXP(-TOTCRA/43560.))"
        elif text == "PERCOV=1.0-EXP(-TOTCRA/43560.)":
            assert code.rows[index + 1][1] == "PERCOV=PERCOV*100.0"
            code.rows[index][1], code.rows[index + 1][1] = "PERCOV=100.0*(1.0-EXP(-TOTCRA/43560.))", "continue"
        elif re.fullmatch(r"XCOV\((1\)=1|2\)=6)0\.0?", text) and text.rstrip("0") in [c for _, c in code.rows[:index]]:
            code.rows[index][1] = "continue"
        elif text == "if(ISZCL.eq.1)then":
            # LS selects three consecutive rows by size class.
            ladder = [c for _, c in code.rows[index:index + 7]]
            name, first = re.fullmatch(r"(FT\w+)=(\d+)", ladder[1]).groups()
            assert ladder[2:] == ["elseif(ISZCL.eq.2)then", f"{name}={int(first) + 1}", "else",
                                  f"{name}={int(first) + 2}", "endif"], ladder
            code.rows[index][1] = f"{name}=ISIZE" if first == "1" else f"{name}={int(first) - 1}+ISIZE"
            for row in code.rows[index + 1:index + 7]:
                row[1] = "continue"
        code.rows[index][1] = fmcba_warning(code.rows[index][1])
    if table in FMCBA_TWO_COVERS:
        # The cover weights start at zero after the percent cover is saved.
        start = [c for _, c in code.rows].index("OPERCOV=PERCOV")
        zero = code.rows[start - 4:start]
        assert [c for _, c in zero] == ["doI=1,2", "COVCA(I)=0", "COVCAWT(I)=0.0", "enddo"]
        assert code.rows[start + 1][1] == "PERCOV=0.0"
        code.rows[start - 4:start + 2] = code.rows[start:start + 2] + zero
        # The site index for the Dunning code has a name in both variants.
        rows = [c for _, c in code.rows]
        index = next(i for i, c in enumerate(rows) if c.startswith("DCYMLT="))
        site = [[set(), "TEMSI=SITEAR(ISISP)"]]
        if table == "WS":
            assert rows[index - 6:index] == ["selectcase(ISISP)", "case(21,41)", "TEMSI=SITEAR(7)", "casedefault",
                                             "TEMSI=SITEAR(ISISP)", "endselect"]
            code.rows[index - 6:index] = site + [[set(), "if(ISISP.eq.21.or.ISISP.eq.41)TEMSI=SITEAR(7)"]]
        else:
            assert "ALGSLP(SITEAR(ISISP)," in rows[index]
            code.rows[index][1] = rows[index].replace("SITEAR(ISISP)", "TEMSI")
            code.rows[index:index] = site
    # Locals that hold one expression.
    for name, value in {"NC": (("X", "OPERCOV"),), "WS": (("X", "OPERCOV"),),
                        "PN": (("TEMP", "PNWMC(ITYPE)"), ("MOIST", "PNWMD(ITYPE)")),
                        "WC": (("TEMP", "WCWMC(ITYPE)"), ("MOIST", "WCWMD(ITYPE)")), "CR": (("IREGN", "KODFOR/100"),), "BM": (("TEMP", "BMHMC(ITYPE)"), ("MOIST", "BMWMD(ITYPE)")),
                        "EC": (("TEMP", "ECHMC(ITYPE)"), ("MOIST", "ECWMD(ITYPE)"))}.get(table, ()):
        assert [c for _, c in code.rows].count(f"{name}={value}") == 1
        code.drop(lambda c: c != f"{name}={value}")
        code.edit(lambda t: re.sub(rf"\b{name}\b", value, t))
    return fmcba_setup(code, table, variant) + crown_finish(code), hooks


def fmcba_setup(code: FlatCode, table: str, variant: str) -> list[str]:
    """Take out the statements that only choose a table. The module runs them later than the original."""
    setup = [c for _, c in code.rows if c == FMCBA_BANK or re.match(r"FU\w+\(:,24\)=", c)]
    assert len(setup) == (1 if table == "BASE" else 4 if variant == "OP" else 0), (variant, setup)
    code.drop(lambda c: c not in setup)
    if table in FMCBA_SORTED:
        # The sorted variants never read the highest basal area.
        code.drop(lambda c: c != "BAMOST=0.0")
        assert not any("BAMOST" in c for _, c in code.rows)
    return setup


def fmcba_projection(variant: str, table: str, module: dict) -> list[str]:
    helpers = {n: p for n, p in module["procedures"].items() if n != "FMCBA_FAMILY"}
    code = FlatCode(module["procedures"]["FMCBA_FAMILY"][1], variant, helpers)
    code.resolve()
    code.inline()
    if table == "LS":
        rows = [c for _, c in code.rows]
        index = rows.index("ISIZE=3")
        assert rows[index + 1] == "if(ISZCL.eq.1.or.ISZCL.eq.2)ISIZE=ISZCL" and rows[index - 1] == "callFMLSFT(IFFEFT)"
        del code.rows[index:index + 2]
    rows = [c for _, c in code.rows]
    if "OPERCOV=PERCOV" in rows and table not in FMCBA_TWO_COVERS:
        assert sum("OPERCOV" in c for c in rows) == 1
        code.drop(lambda c: c != "OPERCOV=PERCOV")
    if table in ("AK", "PN", "WC"):
        # These originals set the interpolation limits in a DATA statement.
        assert rows.count("XCOV(1)=10.") == rows.count("XCOV(2)=60.") == 1
        code.drop(lambda c: c not in ("XCOV(1)=10.", "XCOV(2)=60."))
    if adjust := [c for c in rows if c.startswith("ADJ=")]:
        (row,) = adjust
        factor = re.fullmatch(r"ADJ=(DKRADJ\w*\(.*,):\)", row)[1]
        assert rows.count("DKR(I,J)=DKR(I,J)*ADJ(K)") == 1
        code.drop(lambda c: c != row)
        code.edit(lambda t: t.replace("ADJ(K)", f"{factor}K)") if "*ADJ(K)" in t else t)
    # A section of a bank starts at the row after its offset.
    code.edit(lambda t: re.sub(r"\(:,IBANK\+1:\)\((\w+),COVTYP\)", r"(\1,COVTYP+IBANK)", t))

    def native(match):
        assert match[2] == table, (variant, match[0])
        return match[1]

    code.edit(lambda t: re.sub(rf"\b({FMCBA_TABLES})_(BASE|[A-Z][A-Z])\b", native, t))
    for row in code.rows:
        row[1] = fmcba_warning(re.sub(r"(?<=\))MISSING,", "'BASAL AREA AND NO VALID HABITAT INFORMATION:',", row[1]))
    return fmcba_setup(code, table, variant) + crown_finish(code)


def fmcba_types(path: str) -> dict[str, str]:
    """Declared type of each array, and the value of each named constant."""
    types = {}
    for _, statement in statements(path):
        text = squeeze(statement)
        if match := re.match(r"(real|integer(?:\*\d)?)(?:,save)?::(.*)", text):
            types.update({f.split("(")[0]: match[1] for f in split_fields(match[2]) if "(" in f})
        elif match := re.match(r"integer,parameter::(.*)", text):
            types.update(f.split("=") for f in split_fields(match[1]))
        elif match := re.fullmatch(r"parameter\((\w+)=(\d+)\)", text):
            types[match[1]] = match[2]
    return types


def fmcba_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    path = str(ROOT / FAMILIES["FMCBA"][0])
    module, types = crown_procedures(path), fmcba_types(path)
    data = dict(module["data"])
    shared = {t: data.pop(t) for t in list(data) if re.search(r"DKRADJ|^(MYACT|XCOV|XD|YD|YS)$", t)}
    matched = {"XCOV"}
    if "'BASAL AREA AND NO VALID HABITAT INFORMATION:'" not in Path(path).read_text() and len(tables) > 2:
        errors.append("FMCBA: the habitat warning changed")
    for table, original, variants in tables:
        copy = work / "old" / original
        copy.parent.mkdir(parents=True, exist_ok=True)
        copy.write_text(git_show(revision, original))
        source, old_types = crown_procedures(str(copy)), fmcba_types(str(copy))
        for variant in variants:
            (old, hooks), new = fmcba_original(table, variant, source), fmcba_projection(variant, table, module)
            if old != new:
                first = next((i for i, pair in enumerate(zip(old, new)) if pair[0] != pair[1]), min(len(old), len(new)))
                errors.append(f"FMCBA_{variant}: statements differ at {first}: {old[first:first + 3]} "
                              f"-> {new[first:first + 3]}")
        for hook in FMCBA_HOOKS.get(table, ()):
            dispatched = hook in FMCBA_DISPATCHED
            dummies, body = module["procedures"][f"{hook}_FAMILY" if dispatched else hook]
            code = FlatCode(body, variants[-1])
            code.resolve()
            code.drop(lambda c: c != "continue")
            at = hooks.index(f"entry{hook}{f'_{table}' if dispatched else ''}({','.join(dummies)})")
            if hooks[at + 1:hooks.index("return", at)] != [re.sub(rf"_{table}\b", "", c) for _, c in code.rows]:
                errors.append(f"FMCBA_{table}: {hook} differs")
        # Each DATA statement, then the storage kind and extent of its array.
        for target, values in source["data"].items():
            common = target.replace("DKRADJ", f"DKRADJ_{table}") if table in ("PN", "WC") else target
            if common in shared or target == "XCOV":
                matched.add(common)
                if shared.get(common, "10.0,60.0") != values:
                    errors.append(f"FMCBA_{table}: {target} differs from the original (check 1)")
                continue
            if match := re.fullmatch(r"\(\((\w+)\(IBSZ,IBSP\),IBSZ=1,\w+\),IBSP=(\d+),(\d+)\)", target):
                name, section = match[1], f"(:,{match[2]}:{match[3]})"
            elif match := re.fullmatch(r"\((\w+)\(I\),I=(\d+),(\d+)\)", target):
                name, section = match[1], f"({match[2]}:{match[3]})"
            else:
                name, section = re.sub(r"\(:,1:MAXSP_TABLE\)$", "", target), ""
            new = name if f"{name}{section}" in data else f"{name}_{table}"
            if data.pop(f"{new}{section}", None) != values:
                errors.append(f"FMCBA_{table}: {target} differs from the original (check 1)")
            if types.get(new) != old_types[name]:
                errors.append(f"FMCBA_{table}: {name} is {old_types[name]}, {new} is {types.get(new)}")
        for name in ("MXVCODE", "MXR5CODE", "MXR6CODE", "NDRY", "NR2", "NR3"):
            new = f"{name}_{table}" if name.startswith("MX") else name
            if name in old_types and types.get(new) != old_types[name]:
                errors.append(f"FMCBA_{table}: {name} is {old_types[name]}, {new} is {types.get(new)}")
    if unused := sorted(data) + sorted(set(shared) - matched):
        errors.append(f"FMCBA: DATA without an original: {unused}")
    return errors


FMCBA_FIXTURES = """\
module FMCBA_FIXTURE_MOD
  ! Fixture: record each call that FMCBA makes, with the bits of its arguments.
  implicit none
  integer :: TRACE(200), NTRACE = 0
  real :: FUELS(12,3) = 0.0, PHOTO(11) = 0.0, PHOTO_SOFT(9) = 0.0, DUNNING(8) = 0.0
  logical :: DEBUG_ON = .false., SCHEDULED(3) = .false.
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    TRACE(NTRACE+1:NTRACE+size(WORDS)) = WORDS
    NTRACE = NTRACE + size(WORDS)
  end subroutine RECORD
end module FMCBA_FIXTURE_MOD

module DBCHK_MOD
  use FMCBA_FIXTURE_MOD
contains
  subroutine DBCHK(LDEBG,SUBIN,NC,ICYC)
    logical :: LDEBG
    character(len=*) :: SUBIN
    integer :: NC,ICYC
    if (SUBIN /= 'FMCBA' .or. NC /= 5) error stop 'debug name'
    LDEBG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module RCDSET_MOD
  use FMCBA_FIXTURE_MOD
contains
  subroutine RCDSET(IC,LRETRN)
    integer :: IC
    logical :: LRETRN
    call RECORD([1,IC,merge(1,0,LRETRN)])
  end subroutine RCDSET
end module RCDSET_MOD

module OPFIND_MOD
  use FMCBA_FIXTURE_MOD
contains
  subroutine OPFIND(N,MYACTS,NTODO)
    ! The activity number is 1, 2 or 3 for FUELINIT, FUELFOTO and FUELSOFT.
    integer :: N,MYACTS(N),NTODO,K
    call RECORD([2,N,MYACTS])
    K = findloc([2521,2548,2553], MYACTS(1), 1)
    NTODO = merge(K, 0, SCHEDULED(K))
  end subroutine OPFIND
  subroutine OPGET(I,MAXP,IDATE,IACTK,NP,PRM)
    integer :: I,MAXP,IDATE,IACTK,NP
    real :: PRM(MAXP)
    call RECORD([3,I,MAXP])
    IDATE = 2000
    IACTK = I
    NP = MAXP
    PRM = FUELS(:MAXP,I)
  end subroutine OPGET
  subroutine OPDONE(I,IDT)
    integer :: I,IDT
    call RECORD([4,I,IDT])
  end subroutine OPDONE
end module OPFIND_MOD

module DUNN_MOD
  use FMCBA_FIXTURE_MOD
contains
  subroutine GETDUNN(XST2)
    real :: XST2(8)
    call RECORD([6])
    XST2 = DUNNING
  end subroutine GETDUNN
end module DUNN_MOD

module FMPHOTOVAL_MOD
  use FMCBA_FIXTURE_MOD
contains
  subroutine FMPHOTOVAL(FOTOREF,FOTOCODE,FOTOVAL,FOTOVALS)
    integer :: FOTOREF,FOTOCODE
    real :: FOTOVAL(11),FOTOVALS(9)
    call RECORD([5,FOTOREF,FOTOCODE])
    FOTOVAL = PHOTO
    FOTOVALS = PHOTO_SOFT
  end subroutine FMPHOTOVAL
end module FMPHOTOVAL_MOD
"""


def fmcba_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources, imports, calls = [FMCBA_FIXTURES], [], []
    for table, path, variants in tables:
        sources.append(git_show(revision, path))
        hooks = FMCBA_HOOKS.get(table, ())
        old = {hook: f"{hook}_{table}" if hook in FMCBA_DISPATCHED else f"OLD_{hook}" for hook in hooks}
        new = {hook: f"{hook}_FAMILY" if hook in FMCBA_DISPATCHED else hook for hook in hooks}
        imports.append(f"  use FMCBA_{table}_MOD, only: FMCBA_{table}, SNGCOE_{table}"
                       + "".join(f", {old[h]}" if h in FMCBA_DISPATCHED else f", {old[h]} => {h}" for h in hooks))
        if own := [hook for hook in hooks if hook not in FMCBA_DISPATCHED]:
            imports.append(f"  use FMCBA_FAMILY_MOD, only: {', '.join(own)}")
        # PN runs before OP, which replaces a row of their tables.
        calls += [f"  call COMPARE('{v}', MAXSP_{v}, FMCBA_{table}, SNGCOE_{table})" for v in reversed(variants)]
        index, extent = {"BASE": ("IDRYB", 2), "CI": ("ICINDX", 130), "EC": ("ITYPE", 155), "EM": ("IEMTYP", 122),
                         "PN": ("ITYPE", 75), "WC": ("ITYPE", 139)}.get(table, ("", 0))
        for hook, variant in [(h, v) for h in hooks for v in variants]:
            second = {"EMMD": (", OLD_SECOND", ", NEW_SECOND")}.get(hook, ("", ""))
            calls += [f"  CFG_VARIANTCD = '{variant}'", f"  do {index} = {0 if table == 'BASE' else 1}, {extent}",
                      f"     call {old[hook]}(OLD_CLASS{second[0]})", f"     call {new[hook]}(NEW_CLASS{second[1]})",
                      "     if (OLD_CLASS /= NEW_CLASS .or. OLD_SECOND /= NEW_SECOND) FAILED = FAILED + 1",
                      "     HOOKS = HOOKS + 1", "  end do"]
    driver = """\
program CHECK_FMCBA
  use FMCBA_FIXTURE_MOD
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use ARRAYS_MOD, only: CRWDTH, DBH, ISP
  use CICOM_MOD, only: ICINDX
  use EMCOM_MOD, only: IEMTYP
  use PLOT_MOD, only: ATAVH, IFORTP, ISISP, ISTCL, ISZCL, ITYPE, KODFOR, SITEAR
  use CONTRL_MOD, only: ICYC, ITRN, IY, JOSTND, VARACD
  use FMCOM_MOD, only: COVTYP, CURKIL, CWD, DKR, DKRCLS, FLIVE, FMKOD, FMPROB, FMTBA, OLDCOVTYP, PERCOV, PRDUFF, &
       SETDECAY, TODUFF
  use FMFCOM_MOD, only: CCCHNG, ICHABT, IDRYB
  use FMCBA_FAMILY_MOD, only: FMCBA_FAMILY, PNFGS_FAMILY, PNWET_FAMILY, SNGCOE_FAMILY
@IMPORTS@
  implicit none
  integer, parameter :: CASES = 5000, TREES = 12
  integer :: CALLS = 0, FAILED = 0, HOOKS = 0, BARE = 0, OPENING = 0, STATE, OLD_CLASS, NEW_CLASS, &
       OLD_SECOND = 0, NEW_SECOND = 0

@CALLS@
  CFG_VARIANTCD = 'SN'
  DEBUG_ON = .false.
  call FMCBA_FAMILY(2000, 0)
  call PNFGS_FAMILY(NEW_CLASS)
  call PNWET_FAMILY(NEW_CLASS)
  if (UNBOUND_CALLS /= 3) FAILED = FAILED + 1
  print '(5(a,i0))', 'FMCBA calls ', CALLS, ' opening year ', OPENING, ' bare ', BARE, ' habitat classes ', HOOKS, &
       ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  function U() result(X)
    real :: X
    STATE = mod(STATE*1103 + 12289, 65536)
    X = real(STATE)/65536.0
  end function U

  integer function PICK(N)
    integer, intent(in) :: N
    PICK = 1 + int(U()*N)
  end function PICK

  subroutine FILL(N, X, LOW, HIGH)
    integer, intent(in) :: N
    real, intent(out) :: X(N)
    real, intent(in) :: LOW, HIGH
    integer :: I
    do I = 1, N
       X(I) = LOW + (HIGH - LOW)*U()
    end do
  end subroutine FILL

  subroutine SETUP(VARIANT, CASE, IYR, ISWTCH)
    ! The stand depends only on the variant and case, so both routines get it.
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: CASE
    integer, intent(out) :: IYR, ISWTCH
    integer, parameter :: CLASSES(5) = [1, 2, 3, 5, 0], NC_FORESTS(6) = [500, 600, 705, 599, 704, 610]
    integer :: I, J, MAIN
    STATE = mod(977*CASE + 31*ichar(VARIANT(1:1)) + 7*ichar(VARIANT(2:2)), 65536)
    NTRACE = 0
    ICYC = 1 + mod(CASE, 4)
    DEBUG_ON = mod(CASE, 5) == 0
    IY(1) = 2000
    IYR = merge(2000 + PICK(9), 2000, mod(CASE, 7) == 0)
    ISWTCH = merge(1, 0, U() < 0.3)
    ! Every forest type with every size class, and every vegetation code with
    ! each CR region. A bare opening year uses the vegetation code.
    IFORTP = mod(CASE, 1000)
    ISZCL = CLASSES(1 + (CASE - 1)/1000)
    ! STKVAL always sets a size class. NE's row depends on it.
    if (VARIANT == 'NE' .and. ISZCL == 0) ISZCL = 3
    ISTCL = PICK(5)
    ATAVH = 70.0*U()
    ITYPE = mod(CASE, 380) - 1
    if (VARIANT == 'BM') ITYPE = 1 + mod(CASE, 92)
    if (VARIANT == 'EC') ITYPE = 1 + mod(CASE, 155)
    if (VARIANT == 'WC') ITYPE = 1 + mod(CASE, 139)
    if (VARIANT == 'OP' .or. VARIANT == 'PN') ITYPE = 1 + mod(CASE, 75)
    if (VARIANT == 'BC' .or. VARIANT == 'IE' .or. VARIANT == 'KT') ITYPE = 1 + mod(CASE, 30)
    if (VARIANT == 'NC' .or. VARIANT == 'WS') ITYPE = mod(CASE, 410) - 1
    ICINDX = 1 + mod(CASE, 130)
    ! Only CI's call from SVSTART leaves its decay class unread, so only that
    ! call can have an invalid index.
    if (ISWTCH == 1) ICINDX = mod(CASE, 132)
    KODFOR = 100*(1 + mod(CASE/380, 4)) + PICK(20)
    if (VARIANT == 'NC') KODFOR = NC_FORESTS(1 + mod(CASE/410, 6))
    if (VARIANT == 'BC' .or. VARIANT == 'IE' .or. VARIANT == 'KT') KODFOR = merge(621, 118, mod(CASE, 3) == 0)
    FMKOD = mod(7*CASE, 1000)
    ITRN = merge(0, PICK(TREES), CASE <= 4*380 .or. U() < 0.1)
    MAIN = 1 + mod(CASE, CFG_MAXSP)
    do I = 1, TREES
       ISP(I) = merge(MAIN, PICK(CFG_MAXSP), U() < 0.5)
       DBH(I) = 0.1 + 30.0*U()**2
       CRWDTH(I) = 1.0 + 30.0*U()
       FMPROB(I) = merge(0.0, 60.0*U()**2, U() < 0.2)
       ! A stand of trees with no density has no cover type.
       if (mod(CASE, 41) == 0) FMPROB(I) = 0.0
       CURKIL(I) = -9.0
    end do
    ! Two species, each with too little basal area to be the cover type.
    if (mod(CASE, 43) == 0) then
       FMPROB(:TREES) = 0.0
       ISP(:2) = [1, 2]
       FMPROB(:2) = 0.0008/(0.0054542*DBH(:2)**2)
    end if
    COVTYP = -9
    OLDCOVTYP = PICK(CFG_MAXSP)
    ! The cover before the call, which NC and WS compare with the new cover.
    PERCOV = merge(1.0, 100.0*U(), mod(CASE, 6) == 0)
    CCCHNG = -9.0
    IDRYB = -9
    ICHABT = -9
    FLIVE = -9.0
    FMTBA = -9.0
    do I = 1, size(DKRCLS)
       DKRCLS(I) = PICK(4)
    end do
    call FILL(size(CWD), CWD, 0.0, 5.0)
    call FILL(size(DKR), DKR, 0.0, 0.9)
    call FILL(size(PRDUFF), PRDUFF, 0.0, 0.1)
    TODUFF = -9.0
    ! FUELDCAY fixed some of the decay rates.
    call FILL(size(SETDECAY), SETDECAY, -2.0, 1.0)
    do J = 1, 3
       SCHEDULED(J) = U() < 0.5
       do I = 1, 12
          FUELS(I,J) = merge(-1.0, merge(0.0, 20.0*U(), U() < 0.1), U() < 0.4)
       end do
    end do
    call FILL(11, PHOTO, 0.0, 30.0)
    call FILL(9, PHOTO_SOFT, 0.0, 10.0)
    if (U() < 0.3) PHOTO(1) = -1.0
    PHOTO(10) = merge(-1.0, PHOTO(10), U() < 0.5)
    ISISP = 1 + mod(CASE, CFG_MAXSP)
    call FILL(size(SITEAR), SITEAR, 10.0, 180.0)
    call FILL(8, DUNNING, 10.0, 180.0)
  end subroutine SETUP

  subroutine RUN(VARIANT, CASE, INITIALIZE, SNAGS, BITS, REPORT)
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: CASE
    external :: INITIALIZE, SNAGS
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: REPORT
    integer :: IYR, ISWTCH
    call SETUP(VARIANT, CASE, IYR, ISWTCH)
    open(newunit=JOSTND, file='report.txt', status='replace', form='formatted')
    call INITIALIZE(IYR, ISWTCH)
    call SNAGS()
    close(JOSTND)
    REPORT = READ_BACK('report.txt')
    BITS = [TRACE(:NTRACE), IYR, ISWTCH, COVTYP, OLDCOVTYP, ITYPE, ICINDX, ISZCL, IFORTP, IDRYB, ICHABT, ISISP, &
         transfer(CCCHNG, [0]), transfer(PERCOV, [0]), &
         transfer(FLIVE, [0]), transfer(FMTBA, [0]), transfer(CURKIL(:TREES), [0]), transfer(CWD, [0]), &
         transfer(DKR, [0]), transfer(TODUFF, [0]), transfer(PRDUFF, [0]), transfer(SETDECAY, [0])]
  end subroutine RUN

  subroutine COMPARE(VARIANT, NATIVE_SPECIES, OLD_FMCBA, OLD_SNGCOE)
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    external :: OLD_FMCBA, OLD_SNGCOE
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_REPORT, NEW_REPORT
    integer :: CASE
    logical :: SAME
    CFG_VARIANTCD = VARIANT
    VARACD = VARIANT
    CFG_MAXSP = NATIVE_SPECIES
    do CASE = 1, CASES
       call RUN(VARIANT, CASE, OLD_FMCBA, OLD_SNGCOE, OLD_BITS, OLD_REPORT)
       call RUN(VARIANT, CASE, FMCBA_FAMILY, SNGCOE_FAMILY, NEW_BITS, NEW_REPORT)
       CALLS = CALLS + 1
       if (mod(CASE, 7) /= 0) OPENING = OPENING + 1
       if (ITRN == 0) BARE = BARE + 1
       SAME = size(OLD_BITS) == size(NEW_BITS) .and. len(OLD_REPORT) == len(NEW_REPORT)
       if (SAME) SAME = all(OLD_BITS == NEW_BITS) .and. OLD_REPORT == NEW_REPORT
       if (.not.SAME) then
          FAILED = FAILED + 1
          if (FAILED < 20) print *, VARIANT, CASE, ITRN, DEBUG_ON, ' results or diagnostics differ'
       end if
    end do
  end subroutine COMPARE

@READ_BACK@
end program CHECK_FMCBA
"""
    for name, text in (("IMPORTS", "\n".join(imports)), ("CALLS", "\n".join(calls)), ("READ_BACK", read_back_source())):
        driver = driver.replace(f"@{name}@", text)
    return sources, driver


ESUCKR_UNITS = """\
FULL_ESTAB = any(CFG_VARIANTCD.eq.['AK','CI','EM','IE','KT'])
if (CFG_LMETRICVAR) then
MARGIN = ' '
AREA_LABEL = '/HA'
AREA_UNIT = ACRtoHA
HEIGHT_UNIT = FTtoM
else
MARGIN = ''
AREA_LABEL = '/ACRE'
AREA_UNIT = 1.0
HEIGHT_UNIT = 1.0
end if
""".splitlines()


# BC and ON's original did not reset these values of a new record. No BC or ON
# routine fills them, except CULL and WDLDSTEM from a tree database, and no BC
# or ON output shows those two.
ESUCKR_UNUSED = ("ABVGRD_BIO ABVGRD_CARB CARB_FRAC CUBSAW_BIO CUBSAW_CARB CULL FOLI_BIO FOLI_CARB MERCH_BIO "
                 "MERCH_CARB PSCFV SCFV WDLDSTEM").split()


def esuckr_static(tables, revision: str, work: Path) -> list[str]:
    """Fix the two selectors and fold the margin, label and unit variables into the originals' text.

    x/1.0 and x*1.0 return x exactly, so the U.S. variants need no separate report.
    """
    errors = []
    module = file_statements(work, "esuckr_family_mod.f90", (ROOT / FAMILIES["ESUCKR"][0]).read_text())
    first = squeeze("call DBCHK(DEBUG,'ESUCKR',6,ICYC)")
    code = list(map(squeeze, module))
    start = code.index(first)
    units = list(map(squeeze, ESUCKR_UNITS))
    if code[start - len(units):start] != units:
        errors.append("ESUCKR: changed selectors or units (check 3)")

    def split(body: list[str]) -> tuple[list[str], list[str]]:
        """The constant resets of the new record, sorted, and the other statements."""
        resets = [s for s in body if re.fullmatch(r"\w+\(ITRN\)=0(\.0?)?", s)]
        return [s for s in body if s not in resets], sorted(re.sub(r"=0\.0?$", "=0.", s) for s in resets)

    for table, original, variants in tables:
        metric, full = table == "METRIC", table == "ESTB"
        served = {"AK", "CI", "EM", "IE", "KT"} if full else {"BC", "ON"} if metric else None
        if served and set(variants) != served:
            errors.append(f"ESUCKR_{table}: header variants differ from the selectors (check 3)")
        source = list(map(squeeze, file_statements(work, f"old/{original}", git_show(revision, original))))
        body, resets = split(source[source.index(first):source.index(squeeze(f"end subroutine ESUCKR_{table}"))])
        projected = resolve_flags(code[start:code.index(squeeze("end subroutine ESUCKR_FAMILY"))],
                                  {"CFG_LMETRICVAR": metric, "FULL_ESTAB": full})
        # Each variant writes one of the two option lines.
        line = projected.index("if(DEBUG)then")
        assert projected[line + 2] == "endif"
        projected[line:line + 3] = [f"if(DEBUG){projected[line + 1]}".replace("(JOSTND,4)", "(JOSTND,5)")]
        options = [s for s in projected if s.startswith("format(") and "OPTSNTODO" in s.replace(" ", "")]
        assert len(options) == 2
        projected.remove(options[1 if full else 0])
        text = "\n".join(projected)
        margin = " " if metric else ""
        for old, new in ((")MARGIN,MARGIN,", ")"), (")MARGIN,", ")"), ("format(A,'", f"format('{margin}"),
                         ("/,A,'", f"/,'{margin}"), ("MARGIN//'", f"'{margin}"), (",AREA_LABEL", ""),
                         ("'SPECIES  ',A5,'  HEIGHT'", f"'SPECIES  {'/HA  ' if metric else '/ACRE'}  HEIGHT'"),
                         ("/AREA_UNIT", "/ACRtoHA" if metric else ""), ("*HEIGHT_UNIT", "*FTtoM" if metric else "")):
            assert old in text, old
            text = text.replace(old, new)
        projected, kept = split(text.split("\n"))
        if [s.replace("WTAVEHT=0.0", "WTAVEHT=0.") for s in body] != \
                [s.replace("WTAVEHT=0.0", "WTAVEHT=0.") for s in projected]:
            errors.append(f"ESUCKR_{table}: projected statements differ from the original (check 3)")
        if metric:
            resets = sorted(resets + [f"{n}(ITRN)={'0' if n == 'WDLDSTEM' else '0.'}" for n in ESUCKR_UNUSED])
        if resets != kept:
            errors.append(f"ESUCKR_{table}: a new record resets other values than the original's (check 3)")
    return errors


ESUCKR_FIXTURES = """\
module PROBE_LOG_MOD
  ! Fixture: collaborator calls append their arguments' bits.
  implicit none
  integer :: NLOG = 0, CALL_LOG(200000), NTODO_SET = 0, ROOM = 0
  logical :: DEBUG_ON = .false.
  real :: PRM_SET(5,4)
contains
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    CALL_LOG(NLOG + 1:NLOG + size(WORDS)) = WORDS
    NLOG = NLOG + size(WORDS)
  end subroutine RECORD
end module PROBE_LOG_MOD

module DBCHK_MOD
  use PROBE_LOG_MOD, only: DEBUG_ON
  implicit none
contains
  subroutine DBCHK(DEBUG, NAME, NUMBER, CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: NUMBER, CYCLE
    if (NAME /= 'ESUCKR' .or. NUMBER /= 6) error stop 2
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD

module OPFIND_MOD
  use PROBE_LOG_MOD, only: RECORD, NTODO_SET, PRM_SET
  implicit none
contains
  subroutine OPFIND(NMYA, MYACTS, NTODO)
    integer :: NMYA, MYACTS(*), NTODO
    call RECORD([11, NMYA, MYACTS(1)])
    NTODO = NTODO_SET
  end subroutine OPFIND
  subroutine OPGET(I, NPARMS, IDATE, IACTK, NP, PRM)
    integer :: I, NPARMS, IDATE, IACTK, NP
    real :: PRM(*)
    call RECORD([12, I, NPARMS])
    IDATE = 2000 + I; IACTK = 450; NP = 5
    PRM(1:5) = PRM_SET(:,I)
  end subroutine OPGET
  subroutine OPDONE(I, IDATE)
    integer :: I, IDATE
    call RECORD([13, I, IDATE])
  end subroutine OPDONE
end module OPFIND_MOD

module DBSSPRT_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine DBSSPRT(CSP, TPASUM, HTAVE, TPATOT, WTHTAVE, TOT, IYEAR)
    character(len=3) :: CSP
    real :: TPASUM, HTAVE, TPATOT, WTHTAVE
    integer :: TOT, IYEAR
    call RECORD([21, ichar(CSP(1:1)), ichar(CSP(2:2)), ichar(CSP(3:3)), transfer(TPASUM, 0), transfer(HTAVE, 0), &
                 transfer(TPATOT, 0), transfer(WTHTAVE, 0), TOT, IYEAR])
  end subroutine DBSSPRT
end module DBSSPRT_MOD

module EXRD_MOD
  use PROBE_LOG_MOD, only: RECORD, ROOM
  implicit none
contains
  subroutine RDESCP(MAXIMUM, MXRR)
    integer :: MAXIMUM, MXRR
    call RECORD([31, MAXIMUM])
    MXRR = ROOM
  end subroutine RDESCP
end module EXRD_MOD

module EXMIST_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine MISPUTZ(ITREE, IRATE)
    integer :: ITREE, IRATE
    call RECORD([32, ITREE, IRATE])
  end subroutine MISPUTZ
end module EXMIST_MOD

module ESNEWT_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine ESNEWT(I)
    integer, intent(in) :: I
    call RECORD([33, I])
  end subroutine ESNEWT
end module ESNEWT_MOD

module ESCPRS_MOD
  use PROBE_LOG_MOD, only: RECORD
  use CONTRL_MOD, only: ITRN
  implicit none
contains
  subroutine ESCPRS(ITRGT, DEBUG)
    integer :: ITRGT
    logical :: DEBUG
    call RECORD([34, ITRGT, merge(1, 0, DEBUG)])
    ITRN = min(ITRN, ITRGT)
  end subroutine ESCPRS
end module ESCPRS_MOD

module ESSIZE_MOD
  use PROBE_LOG_MOD, only: RECORD
  use ARRAYS_MOD, only: DBH, HT, ICR, PROB
  use CONTRL_MOD, only: ITRN
  implicit none
contains
  subroutine ESSIZE(ISSP, ISHAG, PREM, SMULT, HMULT, DEBUG)
    integer :: ISSP, ISHAG
    real :: PREM, SMULT, HMULT
    logical :: DEBUG
    call RECORD([35, ISSP, ISHAG, transfer(PREM, 0), transfer(SMULT, 0), transfer(HMULT, 0)])
    HT(ITRN) = (1.7 + 0.13 * ISSP + 0.37 * ISHAG) * HMULT
    DBH(ITRN) = 0.1 + 0.01 * ISSP
    ICR(ITRN) = 70
    PROB(ITRN) = PREM * SMULT
  end subroutine ESSIZE
end module ESSIZE_MOD

module CWCALC_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
contains
  subroutine CWCALC(ISPC, P, D, H, CR, IICR, CW, IWHO, JOSTND)
    integer :: ISPC, IICR, IWHO, JOSTND
    real :: P, D, H, CR, CW
    call RECORD([36, ISPC, transfer(P, 0), transfer(D, 0), transfer(H, 0), transfer(CR, 0), IICR, IWHO])
    CW = 0.5 * H
  end subroutine CWCALC
end module CWCALC_MOD

module ESSPRT_MOD
  use PROBE_LOG_MOD, only: RECORD
  implicit none
  interface ESSPRT
    module procedure ESSPRT_ARGS4, ESSPRT_ARGS5
  end interface ESSPRT
contains
  subroutine NSPREC(VAR, ISPC, NMSPRC, DSTMP)
    character(len=2) :: VAR
    integer :: ISPC, NMSPRC
    real :: DSTMP
    call RECORD([41, ichar(VAR(1:1)), ichar(VAR(2:2)), ISPC, NMSPRC, transfer(DSTMP, 0)])
    NMSPRC = 1 + mod(ISPC, 3)
  end subroutine NSPREC
  subroutine ESASID(VAR, INDXAS)
    character(len=2) :: VAR
    integer :: INDXAS
    call RECORD([42, INDXAS])
    INDXAS = 4
  end subroutine ESASID
  subroutine ASSPTN(ISHAG, ASBAR, ASTPAR, PREM, TREES)
    integer :: ISHAG
    real :: ASBAR, ASTPAR, PREM, TREES
    call RECORD([43, ISHAG, transfer([ASBAR, ASTPAR, PREM, TREES], [0])])
    TREES = 3.3 * PREM
  end subroutine ASSPTN
  subroutine ESSPRT_ARGS4(VAR, ISPC, PREM, DSTMP)
    character(len=2) :: VAR
    integer :: ISPC
    real :: PREM, DSTMP
    call RECORD([44, ISPC, transfer(PREM, 0), transfer(DSTMP, 0)])
    PREM = merge(0.0, PREM * 0.7, ISPC == 5)
  end subroutine ESSPRT_ARGS4
  subroutine ESSPRT_ARGS5(VAR, ISPC, NSPT, PREM, DSTMP)
    character(len=2) :: VAR
    integer :: ISPC, NSPT
    real :: PREM, DSTMP
    call RECORD([45, ISPC, NSPT, transfer(PREM, 0), transfer(DSTMP, 0)])
    PREM = merge(0.0, PREM * 0.9, ISPC == 5)
  end subroutine ESSPRT_ARGS5
end module ESSPRT_MOD
"""


def esuckr_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [ESUCKR_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use ESUCKR_{t}_MOD, only: ESUCKR_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(ESUCKR_{t}, '{v}', NSPSPE_{v}, {'.true.' if t == 'METRIC' else '.false.'})"
                      for t, _, variants in tables for v in variants)
    # Every record value that a sprout can change.
    reals = ("ABIRTH BFV CFV CRWDTH DBH DG HT HTG OLDPCT OLDRN PCT PROB WK1 WK2 WK4 ZRAND MCFV SCFV CULL ABVGRD_BIO "
             "MERCH_BIO CUBSAW_BIO ABVGRD_CARB MERCH_CARB CUBSAW_CARB CARB_FRAC FOLI_BIO FOLI_CARB PDBH PHT PMRBFV "
             "PMRCFV PTOCFV PSCFV PTBALT").split()
    integers = "DEFECT ICR IDTREE IMC ISP ISPECL ITRE ITRUNC NORMHT DECAYCD WDLDSTEM IESTAT NBFDEF NCFDEF".split()
    poison = "\n".join([*(f"    {n} = -7.25" for n in reals), *(f"    {n} = -7" for n in integers), "    if (CFG_LMETRICVAR) then",
                        *(f"      {n} = 0" for n in ESUCKR_UNUSED), "    end if"])
    dump = "\n".join([*(f"    BITS = [BITS, transfer({n}(:SHOWN), [0])]" for n in reals),
                      *(f"    BITS = [BITS, {n}(:SHOWN)]" for n in integers)])
    driver = f"""\
program CHECK_ESUCKR
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_LMETRICVAR, CFG_MAXTRE, CFG_NSPSPE
  use NATIVE_EXTENTS_MOD
  use PROBE_LOG_MOD, only: NLOG, CALL_LOG, NTODO_SET, PRM_SET, ROOM, DEBUG_ON
  use ESHOOT_MOD, only: ISHOOT, JSHAGE, ASBAR, ASTPAR, DSTUMP, PRBREM
  use ESCOMN_MOD, only: ISPSPE
  use ESHAP_MOD, only: IPRINT, ITRNRM, JOREGT
  use ESTREE_MOD, only: IESTAT
  use STDSTK_MOD, only: NBFDEF, NCFDEF, PDBH, PHT, PMRBFV, PMRCFV, PTOCFV, PSCFV
  use VARCOM_MOD, only: PTBALT
  use ARRAYS_MOD
  use PLOT_MOD, only: MGMID, NPLT, NSP
  use CONTRL_MOD, only: VARACD, ICYC, ITRN, JOSTND, ISPGRP, IY
  use ESUCKR_FAMILY_MOD, only: ESUCKR_FAMILY
{imports}
  implicit none
  integer, parameter :: SHOWN = 600
  integer :: CALLS = 0, SPROUTS = 0, FAILED = 0

{calls}
  print '(a,i0,a,i0,a,i0)', 'ESUCKR calls ', CALLS, ' sprouts ', SPROUTS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

{read_back_source()}
  subroutine SET_STATE(CASE)
    integer, intent(in) :: CASE
    integer :: I, S
{poison}
    ICYC = 2; IY = [(1990 + 10 * I, I = 0, size(IY) - 1)]
    MGMID = 'MGMT'; NPLT = 'PLOT-ID-WITH-26-CHARACTERS'
    ISPSPE = 0
    do I = 1, CFG_NSPSPE
      ISPSPE(I) = I + 1
    end do
    do I = 1, size(NSP, 1)
      NSP(I,:) = achar(65 + mod(I, 26)) // achar(65 + mod(I / 3, 26)) // '1'
    end do
    ISPGRP = 0
    ISPGRP(2,1:4) = [3, 3, 5, 99]
    ASBAR = 41.5; ASTPAR = 310.25
    IPRINT = merge(1, 0, btest(CASE, 1))
    ! No sprouts, a short list, and one that needs more than two digits.
    ITRNRM = merge(130, 12, btest(CASE, 2))
    if (CASE == 64) ITRNRM = 0
    ROOM = merge(60, 5000, btest(CASE, 3))
    ITRN = 20
    NTODO_SET = merge(3, 0, btest(CASE, 4))
    ! All species, a species group and one species, in different stump sizes.
    PRM_SET = 0.0
    PRM_SET(:,1) = [0.0, 0.6, 1.3, 0.0, 12.0]
    PRM_SET(:,2) = [-2.0, 1.4, 0.8, 6.0, 99.0]
    PRM_SET(:,3) = [4.0, 0.0, 1.0, 3.0, 99.0]
    ! SPROUT with no multiplier for any stump: nothing sprouts (bug 29).
    if (CASE == 66) PRM_SET(:,1:3) = spread([0.0, 0.0, 1.0, 0.0, 999.0], 2, 3)
    if (CASE == 66) NTODO_SET = 3
    do I = 1, size(ISHOOT)
      S = 1 + mod(I * 5, CFG_NSPSPE)
      if (CASE == 65 .and. I == 7) S = 900
      ISHOOT(I) = mod(I, 8) * 10000000 + S * 10000 + 1 + mod(I, 9)
      JSHAGE(I) = 1 + mod(I, 10)
      DSTUMP(I) = 0.7 * mod(I * 3, 31)
      PRBREM(I) = merge(0.0005, 0.3 * mod(I, 17) + 0.11, mod(I, 11) == 3)
    end do
  end subroutine SET_STATE

  subroutine RUN(SPROUT, CASE, BITS, TEXT)
    external :: SPROUT
    integer, intent(in) :: CASE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: TEXT
    call SET_STATE(CASE)
    NLOG = 0
    open(newunit=JOSTND, file='listing.txt', status='replace')
    open(newunit=JOREGT, file='regen.txt', status='replace')
    call SPROUT()
    close(JOSTND)
    close(JOREGT)
    BITS = [NLOG, CALL_LOG(:NLOG), ITRN, ITRNRM]
{dump}
    TEXT = READ_BACK('listing.txt') // '|' // READ_BACK('regen.txt')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NATIVE_SPROUTERS, METRIC)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPROUTERS
    logical, intent(in) :: METRIC
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_TEXT, NEW_TEXT
    integer :: CASE
    CFG_VARIANTCD = VARIANT; VARACD = VARIANT; CFG_LMETRICVAR = METRIC
    CFG_NSPSPE = NATIVE_SPROUTERS; CFG_MAXTRE = 3000
    do CASE = 0, 66
      DEBUG_ON = btest(CASE, 0) .or. CASE >= 64
      call RUN(OLD, CASE, OLD_BITS, OLD_TEXT)
      call RUN(ESUCKR_FAMILY, CASE, NEW_BITS, NEW_TEXT)
      CALLS = CALLS + 1
      SPROUTS = SPROUTS + ITRN - 20
      if (size(OLD_BITS) /= size(NEW_BITS) .or. len(OLD_TEXT) /= len(NEW_TEXT) .or. OLD_TEXT /= NEW_TEXT) then
        print *, 'ESUCKR ', VARIANT, CASE, ': calls or reports differ'
        FAILED = FAILED + 1
      else if (any(OLD_BITS /= NEW_BITS)) then
        print *, 'ESUCKR ', VARIANT, CASE, ': state differs'
        FAILED = FAILED + 1
      end if
    end do
  end subroutine COMPARE

end program CHECK_ESUCKR
"""
    return sources, driver


def cutstk_static(tables, revision: str, work: Path) -> list[str]:
    """Compare the tables and both routines. CS has five stocking categories.

    Its sixth has no species, so its basal area is zero and it adds 0.0*1.0
    to a sum of nonnegative areas times TPA.
    """
    errors = []
    module = list(map(squeeze, file_statements(work, "cutstk_family_mod.f90", (ROOT / FAMILIES["CUTSTK"][0]).read_text())))

    def part(code: list[str], first: str, last: str) -> list[str]:
        start = code.index(squeeze(first))
        return code[start:code.index(squeeze(last), start)]

    def values(code: list[str], name: str) -> list[str]:
        data, = [s for s in code if re.match(rf"data{name}(\(1:MAXSP_TABLE\))?/", s)]
        return [value for item in data.split("/")[1].split(",") for count, _, value in [item.rpartition("*")]
                for _ in range(int(count or 1))]

    stocking = part(module, "do I = 1,NCAT", "end subroutine NORMAL_STOCKING")
    classes = part(module, "CSTOCK = 0.0", "end subroutine CLSSTK_FAMILY")
    if "integer,parameter::NCAT=6" not in module:
        errors.append("CUTSTK: changed number of stocking categories (check 3)")
    for table, original, _ in tables:
        source = list(map(squeeze, file_statements(work, f"old/{original}", git_show(revision, original))))
        if part(source, "CSTOCK = 0.0", f"end subroutine AUTSTK_{table}") != classes:
            errors.append(f"CLSSTK_{table}: statements differ from the original (check 3)")
        if table in ("CR", "IE"):
            first, routine = (("SLP = 1.70008", "COLORADO_STOCKING") if table == "CR"
                              else ("TOTBA = 0.0", "WEIGHTED_SDI_STOCKING"))
            old = part(source, first, f"entry CLSSTK_{table}(CSTOCK,JTYP,JSPCUT,DL,DU,HL,HU,JPNUM)")
            start = module.index(squeeze(f"subroutine {routine}(FSTOCK)"))
            if part(module[start:], first, f"end subroutine {routine}") != old:
                errors.append(f"AUTSTK_{table}: SDI calculation differs from the original (check 3)")
            continue
        bank = "CS" if table == "CS" else "LS"
        for name in ("A1", "A2", "A3"):
            if values(module, f"{name}_{bank}") != values(source, name) + ["0."] * (table == "CS"):
                errors.append(f"CUTSTK_{table}: {name} differs from the original (check 1)")
        species = values(source, "JJSP")
        merged = values(module, f"JJSP_{bank}")
        if merged[:len(species)] != species or len(merged) != {"CS": 96, "LS": 72}[bank]:
            errors.append(f"CUTSTK_{table}: JJSP differs from the original (check 1)")
        count = "5" if table == "CS" else "6"
        projected = [s.replace("doI=1,NCAT", f"doI=1,{count}") for s in stocking]
        if table == "CS":
            projected = [s.replace("+BASP(6)*TPRED(6)", "") for s in projected]
        if part(source, f"do I = 1,{count}", f"entry CLSSTK_{table}(CSTOCK,JTYP,JSPCUT,DL,DU,HL,HU,JPNUM)") != projected:
            errors.append(f"AUTSTK_{table}: projected statements differ from the original (check 3)")
    ie_variants = next(variants for table, _, variants in tables if table == "IE")
    ie_case = "(" + ",".join(f"'{variant}'" for variant in ie_variants) + ")"
    cases = ["select case (CFG_VARIANTCD)", "case ('CS')", "call NORMAL_STOCKING(JJSP_CS,A1_CS,A2_CS,A3_CS,FSTOCK)",
             "case ('LS','ON')", "call NORMAL_STOCKING(JJSP_LS,A1_LS,A2_LS,A3_LS,FSTOCK)",
             "case ('CR')", "call COLORADO_STOCKING(FSTOCK)",
             f"case {ie_case}", "call WEIGHTED_SDI_STOCKING(FSTOCK)",
             "case default", "call DISPATCH_UNBOUND('AUTSTK_FAMILY')"]
    if part(module, cases[0], "end select") != list(map(squeeze, cases)):
        errors.append("CUTSTK: changed variant dispatch (check 3)")
    return errors


def cutstk_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [git_show(revision, original) for _, original, _ in tables]
    imports = "\n".join(f"  use CUTSTK_{t}_MOD, only: AUTSTK_{t}, CLSSTK_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(AUTSTK_{t}, CLSSTK_{t}, '{v}', MAXSP_{v})" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_CUTSTK
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP
  use DISPATCH_MOD, only: UNBOUND_CALLS
  use NATIVE_EXTENTS_MOD
  use ARRAYS_MOD, only: DBH, HT, ISP, ITRE, PROB, WK4
  use PLOT_MOD, only: IMODTY, NONSTK, PI, RMSQD, SDIDEF
  use CONTRL_MOD, only: LEAVESP, ITRN, ISPGRP
  use CUTSTK_FAMILY_MOD, only: AUTSTK_FAMILY, CLSSTK_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0
  real :: FSTOCK

{calls}
  CFG_VARIANTCD = 'NE'
  FSTOCK = -1.0
  call AUTSTK_FAMILY(FSTOCK)
  if (UNBOUND_CALLS /= 1 .or. FSTOCK /= -1.0) FAILED = FAILED + 1
  print '(a,i0,a,i0)', 'CUTSTK calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine CHECK(OLD, NEW, LABEL)
    real, intent(in) :: OLD, NEW
    character(len=*), intent(in) :: LABEL
    CALLS = CALLS + 1
    if (transfer(OLD, 0) /= transfer(NEW, 0)) then
      FAILED = FAILED + 1
      print *, LABEL, ' ', CFG_VARIANTCD, OLD, NEW
    end if
  end subroutine CHECK

  subroutine COMPARE(OLD_AUTSTK, OLD_CLSSTK, VARIANT, NATIVE_SPECIES)
    external :: OLD_AUTSTK, OLD_CLSSTK
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NATIVE_SPECIES
    real, parameter :: LIMITS(2,3) = reshape([0.0, 999.0, 5.0, 12.0, 8.5, 60.0], [2, 3])
    real :: OLD, NEW
    integer :: I, J, K, M, T, S, P
    CFG_VARIANTCD = VARIANT
    CFG_MAXSP = NATIVE_SPECIES
    PI = 11.0; NONSTK = 2
    ISPGRP = 0
    ISPGRP(1,1:4) = [3, 2, 9, NATIVE_SPECIES]
    LEAVESP = .false.
    LEAVESP(3) = .true.
    ! One stand of each species, then mixed stands of every size up to 400 trees.
    do M = 1, NATIVE_SPECIES + 400
      ITRN = merge(5, M - NATIVE_SPECIES, M <= NATIVE_SPECIES)
      do I = 1, ITRN
        ISP(I) = merge(M, 1 + mod(I * 7 + M, NATIVE_SPECIES), M <= NATIVE_SPECIES)
        ! Half units, so that some trees are exactly on a class limit.
        DBH(I) = 0.5 + 0.5 * mod(I * 13 + M, 83)
        HT(I) = 4.5 + 0.5 * mod(I * 11 + M, 171)
        PROB(I) = 0.21 + 1.7 * mod(I * 3 + M, 19)
        WK4(I) = 0.8 * PROB(I)
        ITRE(I) = 1 + mod(I, 4)
      end do
      RMSQD = 0.5 + 0.29 * mod(M, 101)
      IMODTY = 1 + mod(M, 6)
      SDIDEF = 0.0
      select case (mod(M/6,3))
      case (1)
        SDIDEF(NATIVE_SPECIES) = 519.0
      case (2)
        SDIDEF(1:NATIVE_SPECIES) = [(380.0 + 2.0*I, I=1,NATIVE_SPECIES)]
      end select
      OLD = -1.0; NEW = -2.0
      call OLD_AUTSTK(OLD)
      call AUTSTK_FAMILY(NEW)
      call CHECK(OLD, NEW, 'AUTSTK')
      ! The class filter is identical across these implementations, as checked
      ! by the source comparison. Exercise it using each native routine.
      if (VARIANT /= 'CS' .and. VARIANT /= 'LS' .and. VARIANT /= 'ON' .and. &
          VARIANT /= 'CR' .and. VARIANT /= 'IE') cycle
      if (mod(M, 5) /= 0) cycle
      do T = 1, 2
        do S = -1, NATIVE_SPECIES
          do P = 0, 2
            do J = 1, 3
              do K = 1, 3
                OLD = -1.0; NEW = -2.0
                call OLD_CLSSTK(OLD, T, S, LIMITS(1,J), LIMITS(2,J), LIMITS(1,K), LIMITS(2,K), P)
                call CLSSTK_FAMILY(NEW, T, S, LIMITS(1,J), LIMITS(2,J), LIMITS(1,K), LIMITS(2,K), P)
                call CHECK(OLD, NEW, 'CLSSTK')
              end do
            end do
          end do
        end do
      end do
    end do
  end subroutine COMPARE

end program CHECK_CUTSTK
"""
    return sources, driver


def routine_statements(name: str, text: str, work: Path, first: str, last: str) -> list[str]:
    """The squeezed statements from FIRST up to, not including, LAST."""
    code = list(map(squeeze, file_statements(work, name, text)))
    start = code.index(squeeze(first))
    return code[start:code.index(squeeze(last), start)]


def fold(code: list[str], *pairs: tuple[str, str]) -> list[str]:
    """Replace text in squeezed statements. Every replacement must apply."""
    text = "\n".join(code)
    for old, new in pairs:
        assert old in text, old
        text = text.replace(old, new)
    return [line for line in text.split("\n") if line]


# Collaborators of the s-u probes draw their results from one generator and log
# their arguments, so a changed call or a changed order shows as a difference.
DICE_FIXTURE = """\
module DICE_MOD
  implicit none
  integer :: SEED = 1, NLOG = 0, CALL_LOG(400000)
  logical :: DEBUG_ON = .false.
contains
  integer function ROLL(N)
    integer, intent(in) :: N
    SEED = int(mod(int(SEED, 8) * 48271_8, 2147483647_8))
    ROLL = mod(SEED / 8, N)
  end function ROLL
  real function DRAW(LOW, HIGH)
    real, intent(in) :: LOW, HIGH
    DRAW = LOW + (HIGH - LOW) * real(ROLL(10000)) / 10000.0
  end function DRAW
  subroutine RECORD(WORDS)
    integer, intent(in) :: WORDS(:)
    CALL_LOG(NLOG + 1:NLOG + size(WORDS)) = WORDS
    NLOG = NLOG + size(WORDS)
  end subroutine RECORD
end module DICE_MOD

module DBCHK_MOD
  use DICE_MOD, only: DEBUG_ON
  implicit none
contains
  subroutine DBCHK(DEBUG, NAME, NUMBER, CYCLE)
    logical :: DEBUG
    character(len=*) :: NAME
    integer :: NUMBER, CYCLE
    if (len(NAME) /= NUMBER) error stop 2
    DEBUG = DEBUG_ON
  end subroutine DBCHK
end module DBCHK_MOD
"""


def fmsout_static(tables, revision: str, work: Path) -> list[str]:
    """BC and ON allocated the work arrays, which changes no result."""
    errors = []
    module = (ROOT / FAMILIES["FMSOUT"][0]).read_text()
    first = "call DBCHK (DEBUG,'FMSOUT',6,ICYC)"
    body = routine_statements("fmsout_family_mod.f90", module, work, first, "end subroutine FMSOUT_FAMILY")
    for table, original, _ in tables:
        code = routine_statements(f"old/{original}", git_show(revision, original), work, first, f"end subroutine FMSOUT_{table}")
        if table == "METRIC":
            code = fold([line for line in code if not line.startswith("DEALLOCATE(")], ("goto999", "return"))
        if [line for line in code if line != "continue"] != [line for line in body if line != "continue"]:
            errors.append(f"FMSOUT_{table}: statements differ from the original (check 3)")
    return errors


FMSOUT_FIXTURES = DICE_FIXTURE + """
module OPFIND_MOD
  use DICE_MOD, only: RECORD, ROLL
  implicit none
contains
  subroutine OPFIND(NMYA, MYACTS, NTODO)
    integer :: NMYA, MYACTS(*), NTODO
    call RECORD([1, NMYA, MYACTS(1)])
    NTODO = ROLL(3)
  end subroutine OPFIND
  subroutine OPGET(I, NPARMS, IDATE, IACTK, NP, PRM)
    integer :: I, NPARMS, IDATE, IACTK, NP
    real :: PRM(*)
    call RECORD([2, I, NPARMS])
    IDATE = 2000; IACTK = 2512; NP = 4
    PRM(:4) = [real(ROLL(3) * 10), 1.0, real(13 + ROLL(2)), real(ROLL(2))]
  end subroutine OPGET
  subroutine OPDONE(I, IDATE)
    integer :: I, IDATE
    call RECORD([3, I, IDATE])
  end subroutine OPDONE
end module OPFIND_MOD

module FMSVOL_MOD
  use DICE_MOD, only: RECORD, DRAW
  implicit none
contains
  subroutine FMSVOL(II, XHT, VOL2HT, DEBUG, IOUT)
    integer :: II, IOUT
    real :: XHT, VOL2HT
    logical :: DEBUG
    call RECORD([4, II, transfer(XHT, 0), merge(1, 0, DEBUG), IOUT])
    VOL2HT = DRAW(0.0, 300.0)
  end subroutine FMSVOL
end module FMSVOL_MOD

module FMSRECORD_MOD
  use DICE_MOD, only: RECORD
  use VARCFG_MOD, only: CFG_MAXSP
  implicit none
contains
  subroutine FMSRECORD(IYR, YRLAST, A, B, C, D, E, F, G)
    include 'PRGPRM.f90'
    integer :: IYR, YRLAST, I, J, K
    real, dimension(MAXSP,100,6) :: A, B, C, D, E, F, G
    call RECORD([5, IYR, YRLAST])
    do I = 1, CFG_MAXSP
      do J = 1, YRLAST
        do K = 1, 6
          if (F(I,J,K) + G(I,J,K) > 0.0) call RECORD([I, J, K, transfer([A(I,J,K), B(I,J,K), C(I,J,K), D(I,J,K), &
               E(I,J,K), F(I,J,K), G(I,J,K)], [0])])
        end do
      end do
    end do
  end subroutine FMSRECORD
end module FMSRECORD_MOD
"""


def fmsout_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [FMSOUT_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use FMSOUT_{t}_MOD, only: FMSOUT_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(FMSOUT_{t})" for t, _, _ in tables)
    driver = f"""\
program CHECK_FMSOUT
  use VARCFG_MOD, only: CFG_MAXSP
  use DICE_MOD
  use FMCOM_MOD, only: DBHS, DENIH, DENIS, HARD, HTIH, HTIS, LSHEAD, NSNAG, SNPRCL, SPS, YRDEAD
  use FMFCOM_MOD, only: ISNAGB, ISNAGE, JSNOUT
  use CONTRL_MOD, only: ICYC, JOSTND
  use FMSOUT_FAMILY_MOD, only: FMSOUT_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, REPORTS = 0, FAILED = 0

{calls}
  print '(a,i0,a,i0,a,i0)', 'FMSOUT calls ', CALLS, ' reports ', REPORTS, ' failures ', FAILED
  if (FAILED /= 0 .or. REPORTS == 0) error stop 1

contains

{read_back_source()}
  subroutine RUN(ROUTINE, CASE, BITS, TEXT)
    external :: ROUTINE
    integer, intent(in) :: CASE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: TEXT
    integer :: I, IYR
    SEED = 1000 + 7919 * CASE
    NLOG = 0
    DEBUG_ON = ROLL(2) == 0
    CFG_MAXSP = 11
    ICYC = 1 + ROLL(9)
    IYR = merge(0, 2000 + 10 * ROLL(3), ROLL(10) == 0)
    ISNAGB = merge(0, 1990 + 10 * ROLL(4), IYR == 0); ISNAGE = ISNAGB + 10 * ROLL(4) - 10
    JSNOUT = -7; LSHEAD = .false.
    SNPRCL = [0.0, 12.0, 18.0, 24.0, 30.0, 36.0]
    if (ROLL(2) == 0) SNPRCL(1) = 5.0
    NSNAG = ROLL(4) * 15
    do I = 1, 60
      SPS(I) = 1 + ROLL(11); YRDEAD(I) = IYR - ROLL(130); HARD(I) = ROLL(2) == 0
      DBHS(I) = DRAW(0.5, 45.0); HTIH(I) = DRAW(0.0, 150.0); HTIS(I) = DRAW(0.0, 150.0)
      DENIH(I) = merge(0.0, DRAW(0.0, 50.0), ROLL(3) == 0); DENIS(I) = merge(0.0, DRAW(0.0, 50.0), ROLL(3) == 0)
    end do
    open(newunit=JOSTND, file='listing.txt', status='replace')
    call ROUTINE(IYR)
    close(JOSTND)
    BITS = [NLOG, CALL_LOG(:NLOG), SEED, ISNAGB, ISNAGE, JSNOUT, merge(1, 0, LSHEAD)]
    TEXT = READ_BACK('listing.txt')
  end subroutine RUN

  subroutine COMPARE(OLD)
    external :: OLD
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_TEXT, NEW_TEXT
    integer :: CASE
    logical :: SAME
    do CASE = 1, 1500
      call RUN(OLD, CASE, OLD_BITS, OLD_TEXT)
      call RUN(FMSOUT_FAMILY, CASE, NEW_BITS, NEW_TEXT)
      CALLS = CALLS + 1
      if (NLOG > 200) REPORTS = REPORTS + 1
      SAME = size(OLD_BITS) == size(NEW_BITS) .and. len(OLD_TEXT) == len(NEW_TEXT) .and. OLD_TEXT == NEW_TEXT
      if (SAME) SAME = all(OLD_BITS == NEW_BITS)
      if (.not. SAME) then
        FAILED = FAILED + 1
        if (FAILED < 10) print *, 'FMSOUT ', CASE, ': calls, state or listing differ'
      end if
    end do
  end subroutine COMPARE

end program CHECK_FMSOUT
"""
    return sources, driver


def disply_static(tables, revision: str, work: Path) -> list[str]:
    """Compare the summary calculations. The probe compares the reports' bytes."""
    errors = []
    module = (ROOT / FAMILIES["DISPLY"][0]).read_text()
    part = ("IKNT = ICYC+1", "do I = 7,10")
    body = routine_statements("disply_family_mod.f90", module, work, *part)
    for table, original, _ in tables:
        if resolve_flags(body, {"CFG_LMETRICVAR": table == "METRIC"}) != routine_statements(
                f"old/{original}", git_show(revision, original), work, *part):
            errors.append(f"DISPLY_{table}: projected statements differ from the original (check 3)")
    return errors


def logger(module: str, name: str, code: int) -> str:
    """A collaborator without arguments that logs its call."""
    return f"""
module {module}
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine {name}
    call RECORD([{code}])
  end subroutine {name}
end module {module}
"""


DISPLY_FIXTURES = (DICE_FIXTURE + logger("DBSCARBBIOSUMRY_MOD", "DBSCARBBIOSUMRY", 1) + logger("SUMHED_MOD", "SUMHED", 2)
                   + logger("DBSSUMRY_MOD", "DBSSUMRY2", 3) + """
module CMDLINE_MOD
  use DICE_MOD, only: ROLL
  implicit none
contains
  subroutine fvsGetRtnCode(CODE)
    integer :: CODE
    CODE = merge(1, 0, ROLL(8) == 0)
  end subroutine fvsGetRtnCode
end module CMDLINE_MOD

module ECVOLS_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine ECEND
    call RECORD([4])
  end subroutine ECEND
  subroutine ECLBL
    call RECORD([5])
  end subroutine ECLBL
end module ECVOLS_MOD

module SUMOUT_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine SUMOUT(IOSUM, I20, ICALLF, JOPRT, JSTND2, JSUM2, LENG, MGMID, NPLT, SAMWT, ITITLE, IPTINV)
    integer :: I20, IOSUM(I20,*), ICALLF, JOPRT, JSTND2, JSUM2, LENG, IPTINV
    character(len=*) :: MGMID, NPLT, ITITLE
    real :: SAMWT
    call RECORD([6, I20, ICALLF, merge(1, 0, JOPRT == 0), merge(1, 0, JSTND2 == 0), JSUM2, LENG, transfer(SAMWT, 0), &
                 IPTINV, IOSUM(:,LENG)])
  end subroutine SUMOUT
end module SUMOUT_MOD

module LBSPLW_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine LBSPLW(JOSTND)
    integer :: JOSTND
    call RECORD([7])
  end subroutine LBSPLW
end module LBSPLW_MOD

module GROHED_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine GROHED(IUNIT)
    integer :: IUNIT
    call RECORD([8])
  end subroutine GROHED
end module GROHED_MOD

module OPLIST_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine OPLIST(LFIRST, NPLT, MGMID, ITITLE)
    logical :: LFIRST
    character(len=*) :: NPLT, MGMID, ITITLE
    call RECORD([9, merge(1, 0, LFIRST)])
  end subroutine OPLIST
end module OPLIST_MOD

module PRTEXM_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine PRTEXM(INPUT, IPRINT, ITITLE)
    integer :: INPUT, IPRINT
    character(len=*) :: ITITLE
    call RECORD([10])
  end subroutine PRTEXM
end module PRTEXM_MOD

module FORTYP_MOD
  use DICE_MOD, only: RECORD, ROLL
  use PLOT_MOD, only: IFORTP, ISZCL, ISTCL
  implicit none
contains
  subroutine FORTYP(IXF, SDIFIA)
    integer :: IXF
    real :: SDIFIA
    call RECORD([11, IXF, transfer(SDIFIA, 0)])
    IFORTP = 101 + ROLL(900); ISZCL = ROLL(6); ISTCL = 1 + ROLL(5)
  end subroutine FORTYP
end module FORTYP_MOD
""")


def disply_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [DISPLY_FIXTURES, (ROOT / "vbase/disptrees_mod.f90").read_text(),
               *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use DISPLY_{t}_MOD, only: DISPLY_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(DISPLY_{t}, '{v}', {'.true.' if t == 'METRIC' else '.false.'})"
                      for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_DISPLY
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_LMETRICVAR
  use DICE_MOD
  use SCREEN_MOD, only: JOSCRN, LSCRN
  use OUTCOM_MOD
  use SUMTAB_MOD, only: MAIFLG, IBTAVH, IBTCCF, IOLDBA, ISDI, ISDIAT, TOTREM, BCYMAI, QDBHAT, QSDBT
  use ECON_MOD, only: LECON
  use ARRAYS_MOD, only: ABIRTH, DBH, ISP, PROB
  use PLOT_MOD, only: MGMID, NPLT, FIAJSP, IAGE, ICAGE, IFINT, IFORTP, IPTINV, ISTCL, ISZCL, ATAVD, ATAVH, ATBA, &
       ATCCF, ATTPA, GROSPC, OLDAVH, OLDBA, OLDTPA, ORMSQD, RELDM1, SAMWT, SDIAC, SDIAC2, SDIBC, SDIBC2
  use CONTRL_MOD, only: VARACD, LBVOLS, LCVOLS, LMORT, LSTART, LSUMRY, LZEIDE, ICL6, ICYC, IFST, ITRN, JOSTND, JOSUM, &
       JOTREE, NCYC, ITABLE, IY
  use DISPLY_FAMILY_MOD, only: DISPLY_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0

{calls}
  print '(a,i0,a,i0)', 'DISPLY calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

{read_back_source()}
  subroutine AMOUNTS(A, HIGH)
    real, intent(out) :: A(7)
    real, intent(in) :: HIGH
    integer :: K
    do K = 1, 6
      A(K) = DRAW(0.0, 60.0)
    end do
    A(7) = DRAW(0.0, HIGH)
  end subroutine AMOUNTS

  subroutine SHARES(A, NAMES)
    real, intent(out) :: A(4)
    character(len=3), intent(out) :: NAMES(4)
    integer :: K
    do K = 1, 4
      A(K) = DRAW(0.0, 100.0)
      NAMES(K) = achar(65 + ROLL(26)) // achar(65 + ROLL(26)) // achar(49 + ROLL(3))
    end do
  end subroutine SHARES

  ! Log the sample tree records as PRTEXM reads them. It never reads the stand
  ! density index that the originals put after the other stand statistics.
  subroutine LOG_TREES
    ! Bytes after the record type: names only, two kinds of stand, the year and the trees.
    integer, parameter :: LENGTHS(0:5) = [0, 24, 24, 20, 8, 138]
    integer :: UNIT, KIND, STATUS, K
    character(len=138) :: BYTES
    open(newunit=UNIT, file='trees.bin', form='unformatted', status='old', position='rewind')
    do
      read(UNIT, iostat=STATUS) KIND
      if (STATUS /= 0) exit
      backspace(UNIT)
      read(UNIT) KIND, BYTES(:LENGTHS(KIND))
      call RECORD([KIND, (ichar(BYTES(K:K)), K = 1, LENGTHS(KIND))])
    end do
    close(UNIT)
  end subroutine LOG_TREES

  subroutine RUN(ROUTINE, CASE, BITS, TEXT)
    external :: ROUTINE
    integer, intent(in) :: CASE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: TEXT
    integer :: I
    SEED = 1000 + 7919 * CASE
    NLOG = 0
    LSTART = ROLL(4) == 0
    ICYC = merge(0, 1 + ROLL(6), LSTART)
    NCYC = 5
    ICL6 = merge(1, ROLL(3) - 1, LSTART .or. ROLL(3) == 0)
    if (LSTART .and. ROLL(5) == 0) ICL6 = 0
    ITABLE = [(merge(1, 0, ROLL(5) == 0), I = 1, size(ITABLE))]
    IY = [(1990 + 10 * I, I = 0, size(IY) - 1)]
    LCVOLS = ROLL(2) == 0; LBVOLS = ROLL(2) == 0; LMORT = ROLL(2) == 0; LZEIDE = ROLL(2) == 0
    LSUMRY = ROLL(2) == 0; LSCRN = ROLL(2) == 0; LECON = ROLL(2) == 0
    IFST = 99 * ROLL(2); IFINT = 10; IAGE = ROLL(3) * 40; ICAGE = -7; IPTINV = 1 + ROLL(20); MAIFLG = ROLL(2)
    MGMID = 'MGMT'; NPLT = 'STAND'; ITITLE = 'TITLE'; JOSUM = 4
    GROSPC = merge(1.0, 0.8, ROLL(2) == 0); SAMWT = merge(DRAW(0.0, 0.9), DRAW(1.0, 50.0), ROLL(2) == 0)
    call AMOUNTS(ONTREM, 900.0); if (ROLL(2) == 0) ONTREM(7) = 0.0
    call AMOUNTS(ONTRES, 900.0); call AMOUNTS(ONTCUR, 9000.0)
    call AMOUNTS(OCVREM, 9000.0); call AMOUNTS(OMCREM, 9000.0); call AMOUNTS(OSCREM, 9000.0); call AMOUNTS(OBFREM, 90000.0)
    call AMOUNTS(OCVCUR, 20000.0); call AMOUNTS(OMCCUR, 20000.0); call AMOUNTS(OSCCUR, 20000.0); call AMOUNTS(OBFCUR, 200000.0)
    call AMOUNTS(OACC, 400.0); call AMOUNTS(OMORT, 400.0)
    call SHARES(OSPTT, IOSPTT); call SHARES(OSPRT, IOSPRT); call SHARES(OSPCT, IOSPCT); call SHARES(OSPTV, IOSPTV)
    call SHARES(OSPMR, IOSPMR); call SHARES(OSPSR, IOSPSR); call SHARES(OSPBR, IOSPBR); call SHARES(OSPCV, IOSPCV)
    call SHARES(OSPMC, IOSPMC); call SHARES(OSPSC, IOSPSC); call SHARES(OSPBV, IOSPBV); call SHARES(OSPAC, IOSPAC)
    call SHARES(OSPMO, IOSPMO)
    do I = 1, 6
      IONSP(I) = achar(64 + I) // 'X1'
      IOICR(I) = ROLL(99)
      DBHIO(I) = DRAW(0.1, 60.0); HTIO(I) = DRAW(1.0, 200.0); DGIO(I) = DRAW(0.0, 5.0); PCTIO(I) = DRAW(0.0, 100.0)
      PRBIO(I) = DRAW(0.0, 500.0)
    end do
    TRTPA = DRAW(0.0, 900.0); TRTCUFT = DRAW(0.0, 900.0); TRMCUFT = DRAW(0.0, 900.0); TRSCUFT = DRAW(0.0, 900.0)
    TRBDFT = DRAW(0.0, 900.0); TOTREM = DRAW(0.0, 900.0)
    ORMSQD = DRAW(0.0, 40.0); OLDTPA = DRAW(0.0, 3000.0); OLDBA = DRAW(0.0, 400.0); OLDAVH = DRAW(0.0, 200.0)
    RELDM1 = DRAW(0.0, 500.0); ATAVD = DRAW(0.0, 40.0); ATTPA = DRAW(0.0, 3000.0); ATBA = DRAW(0.0, 400.0)
    ATAVH = DRAW(0.0, 200.0); ATCCF = DRAW(0.0, 500.0)
    SDIAC = DRAW(0.0, 900.0); SDIAC2 = DRAW(0.0, 900.0); SDIBC = DRAW(0.0, 900.0); SDIBC2 = DRAW(0.0, 900.0)
    FIAJSP(1:4) = ['202 ', '746 ', '--  ', '122 ']
    ITRN = 12 * ROLL(3)
    do I = 1, 24
      ISP(I) = 1 + ROLL(4); DBH(I) = DRAW(0.5, 20.0); ABIRTH(I) = DRAW(1.0, 200.0); PROB(I) = DRAW(0.1, 50.0)
    end do
    IOSUM = 7; ISDI = -7; ISDIAT = -7; IOLDBA = -7; IBTAVH = -7; IBTCCF = -7; BCYMAI = -7.0; QDBHAT = -7.0; QSDBT = -7.0
    open(newunit=JOSTND, file='listing.txt', status='replace')
    open(newunit=JOSCRN, file='screen.txt', status='replace')
    open(newunit=JOTREE, file='trees.bin', form='unformatted', status='replace')
    call ROUTINE()
    close(JOSTND); close(JOSCRN); close(JOTREE)
    call LOG_TREES
    BITS = [NLOG, CALL_LOG(:NLOG), SEED, IOSUM, ISDI, ISDIAT, IOLDBA, IBTAVH, IBTCCF, transfer(BCYMAI, [0]), &
            transfer(QDBHAT, [0]), transfer(QSDBT, [0]), ICAGE, IAGE, IFST, IFORTP, ISZCL, ISTCL, &
            transfer([TRTPA, TRTCUFT, TRMCUFT, TRSCUFT, TRBDFT, TOTREM], [0])]
    TEXT = READ_BACK('listing.txt') // '|' // READ_BACK('screen.txt')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, METRIC)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    logical, intent(in) :: METRIC
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_TEXT, NEW_TEXT
    integer :: CASE
    logical :: SAME
    CFG_VARIANTCD = VARIANT; VARACD = VARIANT; CFG_LMETRICVAR = METRIC
    do CASE = 1, 400
      call RUN(OLD, CASE, OLD_BITS, OLD_TEXT)
      call RUN(DISPLY_FAMILY, CASE, NEW_BITS, NEW_TEXT)
      CALLS = CALLS + 1
      SAME = size(OLD_BITS) == size(NEW_BITS) .and. len(OLD_TEXT) == len(NEW_TEXT) .and. OLD_TEXT == NEW_TEXT
      if (SAME) SAME = all(OLD_BITS == NEW_BITS)
      if (.not. SAME) then
        FAILED = FAILED + 1
        if (FAILED < 10) print *, 'DISPLY ', VARIANT, CASE, ': calls, state or files differ'
      end if
    end do
  end subroutine COMPARE

end program CHECK_DISPLY
"""
    return sources, driver


def dice_probe(family: str, tables, revision: str, fixtures: str, uses: str, setup: str, results: str,
               arguments: str = "", declare: str = "", cases: str = "2000",
               unlisted: str = ".false.") -> tuple[list[str], str]:
    """Call each original and the merged routine with the same seeded state, and compare results, calls and listing.

    SETUP can use CASE, VARIANT and NSP (the variant's number of species). The listing of UNLISTED cases is ignored."""
    sources = [fixtures, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use {family}_{t}_MOD, only: {family}_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE({family}_{t}, '{v}', MAXSP_{v})"
                      for t, _, variants in tables for v in variants)
    return sources, f"""\
program CHECK_{family}
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP, CFG_MAXTRE
  use DICE_MOD
  use NATIVE_EXTENTS_MOD
  use CONTRL_MOD, only: JOSTND
{uses}
  use {family}_FAMILY_MOD, only: {family}_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0

{calls}
  print '(a,i0,a,i0)', '{family} calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

{read_back_source()}
  subroutine RUN(ROUTINE, CASE, VARIANT, NSP, BITS, TEXT)
    external :: ROUTINE
    integer, intent(in) :: CASE, NSP
    character(len=2), intent(in) :: VARIANT
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: TEXT
    integer :: I, J
{declare}
    SEED = 1000 + 7919 * CASE
    NLOG = 0
    DEBUG_ON = ROLL(4) == 0
{setup}
    open(newunit=JOSTND, file='listing.txt', status='replace')
    call ROUTINE({arguments})
    close(JOSTND)
    BITS = [NLOG, CALL_LOG(:NLOG), SEED, {results}]
    TEXT = READ_BACK('listing.txt')
    if ({unlisted}) TEXT = ''
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, NSP)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, intent(in) :: NSP
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_TEXT, NEW_TEXT
    integer :: CASE, I
    logical :: SAME
    CFG_VARIANTCD = VARIANT; CFG_MAXSP = NSP
    do CASE = 1, {cases}
      call RUN(OLD, CASE, VARIANT, NSP, OLD_BITS, OLD_TEXT)
      call RUN({family}_FAMILY, CASE, VARIANT, NSP, NEW_BITS, NEW_TEXT)
      CALLS = CALLS + 1
      SAME = size(OLD_BITS) == size(NEW_BITS) .and. len(OLD_TEXT) == len(NEW_TEXT) .and. OLD_TEXT == NEW_TEXT
      if (SAME) SAME = all(OLD_BITS == NEW_BITS)
      if (.not. SAME) then
        FAILED = FAILED + 1
        I = min(size(OLD_BITS), size(NEW_BITS))
        if (FAILED < 10) print *, '{family} ', VARIANT, CASE, ': results, calls or listing differ', size(OLD_BITS), &
                                  size(NEW_BITS), findloc(OLD_BITS(:I) /= NEW_BITS(:I), .true.), OLD_TEXT == NEW_TEXT
      end if
    end do
  end subroutine COMPARE

end program CHECK_{family}
"""


VOLUME_FIXTURES = DICE_FIXTURE + """
module FORMCL_MOD
  use DICE_MOD, only: RECORD, DRAW
  implicit none
contains
  subroutine FORMCL(ISPC, IFOR, D, FC)
    integer :: ISPC, IFOR
    real :: D, FC
    call RECORD([1, ISPC, IFOR, transfer(D, 0)])
    FC = DRAW(60.0, 90.0)
  end subroutine FORMCL
end module FORMCL_MOD

module RXDIBS_MOD
  use DICE_MOD, only: RECORD, DRAW, ROLL
  implicit none
contains
  subroutine RXDIBS(D, FC, H, TD, SMDIA, GLOGLN, NUMLOG, JOSTND)
    real :: D, FC, H, TD, SMDIA(20), GLOGLN(20)
    integer :: NUMLOG, JOSTND, I
    call RECORD([2, transfer([D, FC, H, TD], [0])])
    NUMLOG = min(19, max(2, int(H / 16.0)))
    do I = 1, 20
      GLOGLN(I) = DRAW(8.0, 17.0)
      SMDIA(I) = D * (1.0 - 0.6 * I / (NUMLOG + 1.0))
    end do
    if (ROLL(8) == 0) SMDIA = SMDIA + 125.0
  end subroutine RXDIBS
end module RXDIBS_MOD

module RCDSET_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine RCDSET(CODE, RETURNS)
    integer :: CODE
    logical :: RETURNS
    call RECORD([3, CODE])
  end subroutine RCDSET
end module RCDSET_MOD

module KTFCTR_MOD
  use DICE_MOD, only: RECORD, DRAW
  implicit none
contains
  subroutine KTFCTR(ISPC, TOP, D, FACTOR)
    integer :: ISPC
    real :: TOP, D, FACTOR
    call RECORD([4, ISPC, transfer([TOP, D], [0])])
    FACTOR = max(0.0, DRAW(-1.0, 1.0))
  end subroutine KTFCTR
end module KTFCTR_MOD
"""


def cfvol_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    return dice_probe("CFVOL", tables, revision, VOLUME_FIXTURES, """\
  use COEFFS_MOD, only: AHAT, BHAT
  use VOLSTD_MOD, only: ICTRAN, CFVEQL, CFVEQS, CTRAN
  use PLOT_MOD, only: IFOR
  use CONTRL_MOD, only: METHC, DBHMIN, STMP, TOPD""", """\
    ISPC = 1 + ROLL(NSP); IFOR = 1 + ROLL(11)
    METHC(ISPC) = 1 + ROLL(4); DBHMIN(ISPC) = DRAW(1.0, 9.0); TOPD(ISPC) = DRAW(2.0, 8.0); STMP(ISPC) = DRAW(0.5, 2.0)
    ICTRAN(ISPC) = ROLL(2); CTRAN(ISPC) = merge(3000.0, 15.0, ICTRAN(ISPC) == 1)
    CFVEQS(:,ISPC) = [DRAW(-2.0, 2.0), 0.02, 0.001, DRAW(0.001, 0.003), 0.0003, 1.5, 0.75]
    CFVEQL(:,ISPC) = [DRAW(-9.0, 2.0), 0.03, 0.001, DRAW(0.001, 0.003), 0.0004, 1.25, 0.9]
    D = DRAW(0.9, 50.0); H = DRAW(20.0, 200.0); D2H = D * D * H; BARK = DRAW(0.8, 1.0)
    VN = 0.0; VM = 0.0; VMAX = 0.0; TKILL = ROLL(2) == 0; LCONE = .false.; CTKFLG = .false.
    ITHT = int(100.0 * H * DRAW(0.1, 1.0)); AHAT = 0.0; BHAT = 0.0""",
                      "transfer([VN, VM, VMAX, D, H, AHAT, BHAT], [0]), merge(1, 0, LCONE), merge(1, 0, CTKFLG)",
                      "ISPC,D,H,D2H,VN,VM,VMAX,TKILL,LCONE,BARK,ITHT,CTKFLG",
                      "    integer :: ISPC, ITHT\n    real :: D, H, D2H, VN, VM, VMAX, BARK\n    logical :: TKILL, LCONE, CTKFLG",
                      "6000")


def logs_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    return dice_probe("LOGS", tables, revision, DICE_FIXTURE, "", """\
    ISPC = 1 + mod(CASE, NSP); IBCD = 4 + ROLL(6)
    D = DRAW(1.0, 60.0); H = DRAW(10.0, 220.0); BDMIN = DRAW(5.0, 12.0); STUMP = DRAW(0.0, 2.0); BV = -1.0""",
                      "transfer(BV, 0)", "D,H,IBCD,BDMIN,ISPC,STUMP,BV",
                      "    integer :: ISPC, IBCD\n    real :: D, H, BDMIN, STUMP, BV", "100 * NSP")


def formcl_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    return dice_probe("FORMCL", tables, revision, DICE_FIXTURE, "  use CONTRL_MOD, only: FRMCLS", """\
    ISPC = 1 + mod(CASE, NSP); IFOR = mod(CASE / NSP, 13); D = DS(1 + CASE / NSP / 13)
    FRMCLS = 0.0
    if (ROLL(9) == 0) FRMCLS(ISPC) = DRAW(-5.0, 90.0)
    FC = -1.0""", "transfer(FC, 0)", "ISPC,IFOR,D,FC",
                      "    integer :: ISPC, IFOR\n    real :: D, FC\n"
                      "    real, parameter :: DS(8) = [0.0, 5.0, 10.99, 11.0, 25.0, 35.0, 40.95, 60.0]", "8 * 13 * NSP - 1")


VOLS_FIXTURES = DICE_FIXTURE + """
module VOLKEY_MOD
  implicit none
contains
  subroutine VOLKEY(DEBUG)
    logical :: DEBUG
  end subroutine VOLKEY
end module VOLKEY_MOD

module BRATIO_MOD
  use DICE_MOD, only: RECORD, DRAW
  implicit none
contains
  real function BRATIO(ISPC, D, H)
    integer :: ISPC
    real :: D, H
    call RECORD([2, ISPC, transfer([D, H], [0])])
    BRATIO = DRAW(0.8, 1.0)
  end function BRATIO
end module BRATIO_MOD

module NATCRS_MOD
  use DICE_MOD, only: RECORD, DRAW, ROLL
  implicit none
contains
  subroutine NATCRS(TCF, MCF, SCF, BBFV, ISPC, D, H, TKILL, CRATIO, BARK, ITRNC, VMAX, BFMAX, RCULL, DECAY, WDSTMS, &
                    BIODRYIN, LIVEDEAD, CTKFLG, BTKFLG, IT)
    real :: TCF, MCF, SCF, BBFV, D, H, BARK, VMAX, BFMAX, BIODRYIN(15), RCULL
    integer :: ISPC, CRATIO, ITRNC, DECAY, WDSTMS, IT, K
    logical :: TKILL, CTKFLG, BTKFLG
    character(len=1) :: LIVEDEAD
    call RECORD([3, ISPC, CRATIO, ITRNC, DECAY, WDSTMS, IT, ichar(LIVEDEAD), transfer([D, H, BARK, RCULL], [0])])
    TCF = max(0.0, DRAW(-10.0, 200.0)); MCF = TCF * DRAW(0.0, 1.0); SCF = MCF * max(0.0, DRAW(-0.3, 1.0))
    BBFV = SCF * 5.0; VMAX = TCF; BFMAX = BBFV; CTKFLG = ROLL(2) == 0; BTKFLG = ROLL(2) == 0
    do K = 1, 15
      BIODRYIN(K) = DRAW(0.0, 900.0)
    end do
  end subroutine NATCRS
  subroutine OCFVOL(VN, VM, ISPC, D, H, TKILL, BARK, ITRNC, VMAX, LCONE, CTKFLG, IT)
    real :: VN, VM, D, H, BARK, VMAX
    integer :: ISPC, ITRNC, IT
    logical :: TKILL, LCONE, CTKFLG
    call RECORD([4, ISPC, ITRNC, IT, transfer([D, H, BARK], [0])])
    VN = DRAW(0.0, 90.0); VM = VN; VMAX = VN; LCONE = ROLL(2) == 0; CTKFLG = ROLL(2) == 0
  end subroutine OCFVOL
  subroutine OBFVOL(BBFV, ISPC, D, H, TKILL, BARK, ITRNC, VMAX, LCONE, BTKFLG, IT)
    real :: BBFV, D, H, BARK, VMAX
    integer :: ISPC, ITRNC, IT
    logical :: TKILL, LCONE, BTKFLG
    call RECORD([5, ISPC, ITRNC, IT, transfer([D, H, BARK], [0])])
    BBFV = DRAW(-9.0, 900.0); VMAX = BBFV; LCONE = ROLL(2) == 0; BTKFLG = ROLL(2) == 0
  end subroutine OBFVOL
end module NATCRS_MOD

module CFVOL_MOD
  use DICE_MOD, only: RECORD, DRAW, ROLL
  implicit none
contains
  subroutine CFVOL(ISPC, D, H, D2H, VN, VM, VMAX, TKILL, LCONE, BARK, ITHT, CTKFLG)
    integer :: ISPC, ITHT
    real :: D, H, D2H, VN, VM, VMAX, BARK
    logical :: TKILL, LCONE, CTKFLG
    call RECORD([6, ISPC, ITHT, transfer([D, H, D2H, BARK], [0])])
    VN = DRAW(0.0, 90.0); VM = VN; VMAX = VN; LCONE = ROLL(2) == 0; CTKFLG = ROLL(2) == 0
  end subroutine CFVOL
end module CFVOL_MOD

module BFVOL_MOD
  use DICE_MOD, only: RECORD, DRAW, ROLL
  implicit none
contains
  subroutine BFVOL(ISPC, D, H, D2H, BBFV, TKILL, LCONE, BARK, VMAX, ITHT, BTKFLG)
    integer :: ISPC, ITHT
    real :: D, H, D2H, BBFV, BARK, VMAX
    logical :: TKILL, LCONE, BTKFLG
    call RECORD([7, ISPC, ITHT, transfer([D, H, D2H, BARK], [0])])
    BBFV = DRAW(-9.0, 900.0); VMAX = BBFV; BTKFLG = ROLL(2) == 0
  end subroutine BFVOL
end module BFVOL_MOD

module CFTOPK_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine CFTOPK(ISPC, D, H, TCF, MCF, SCF, VMAX, LCONE, BARK, ITHT)
    integer :: ISPC, ITHT
    real :: D, H, TCF, MCF, SCF, VMAX, BARK
    logical :: LCONE
    call RECORD([8, ISPC, ITHT, transfer([D, H, VMAX], [0])])
    TCF = 0.9 * TCF; MCF = 0.8 * MCF; SCF = 0.7 * SCF
  end subroutine CFTOPK
end module CFTOPK_MOD

module BFTOPK_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine BFTOPK(ISPC, D, H, BBFV, LCONE, BARK, VMAX, ITHT)
    integer :: ISPC, ITHT
    real :: D, H, BBFV, BARK, VMAX
    logical :: LCONE
    call RECORD([9, ISPC, ITHT, transfer([D, H, VMAX], [0])])
    BBFV = 0.6 * BBFV
  end subroutine BFTOPK
end module BFTOPK_MOD

module EXECON_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine ECVOL(TREEID, LOGDIA, LOGVOL, ISCUBIC)
    integer :: TREEID
    real :: LOGDIA(21,3), LOGVOL(7,20)
    logical :: ISCUBIC
    call RECORD([10, TREEID, merge(1, 0, ISCUBIC)])
  end subroutine ECVOL
end module EXECON_MOD

module COMP_MOD
  use DICE_MOD, only: RECORD
  use VARCFG_MOD, only: CFG_MAXSP
  use CONTRL_MOD, only: ITRN
  implicit none
  include 'PRGPRM.f90'
contains
  subroutine COMP(CMP, ICMP, ATTR)
    real :: CMP(4), ATTR(MAXSP,3)
    character(len=3) :: ICMP(4)
    call RECORD([11])
    if (ITRN > 0) call RECORD(transfer(ATTR(:CFG_MAXSP,:), [0]))  ! Not set without trees.
  end subroutine COMP
end module COMP_MOD

module PCTILE_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine PCTILE(N, INDEX, CHAR, PERCNT, TOT)
    integer :: N, INDEX(*)
    real :: CHAR(*), PERCNT(*), TOT
    call RECORD([12, N])
  end subroutine PCTILE
end module PCTILE_MOD

module DIST_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine DIST(N, ATTR, PCTWK)
    integer :: N
    real :: ATTR(*), PCTWK(*)
    call RECORD([13, N])
  end subroutine DIST
end module DIST_MOD

subroutine ORGSPC(INSPEC, OUTSPC)
  use DICE_MOD, only: RECORD, ROLL
  implicit none
  integer :: INSPEC, OUTSPC
  call RECORD([14, INSPEC])
  OUTSPC = merge(202, 312, ROLL(2) == 0)
end subroutine ORGSPC

subroutine VOLCAL(VERSION, SPP, CFTD, CFSH, LOGLL, LOGML, LOGTD, LOGSH, LOGTA, D, H, CR, VERROR, TERROR, VWARNING, &
                  TWARNING, IERROR, CFVOL, BFVOL)
  use DICE_MOD, only: RECORD, DRAW, ROLL
  implicit none
  integer :: VERSION, SPP, VERROR(5), TERROR(4), VWARNING(5), TWARNING, IERROR
  real :: CFTD, CFSH, LOGLL, LOGML, LOGTD, LOGSH, LOGTA, D, H, CR, CFVOL, BFVOL
  call RECORD([15, VERSION, SPP, transfer([CFTD, CFSH, LOGLL, LOGML, LOGTD, LOGSH, LOGTA, D, H, CR], [0])])
  VERROR = ROLL(2); TERROR = ROLL(2); VWARNING = ROLL(2); TWARNING = ROLL(2); IERROR = ROLL(2)
  CFVOL = max(0.0, DRAW(-20.0, 99.0)); BFVOL = max(0.0, DRAW(-200.0, 999.0))
end subroutine VOLCAL
"""


def vols_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    reals = "BFV CFV MCFV SCFV WK5 ABVGRD_BIO MERCH_BIO CUBSAW_BIO ABVGRD_CARB MERCH_CARB CUBSAW_CARB CARB_FRAC FOLI_BIO FOLI_CARB"
    return dice_probe("VOLS", tables, revision, VOLS_FIXTURES, """\
  use COEFFS_MOD, only: BFDEFT, BFLA0, BFLA1, CFDEFT, CFLA0, CFLA1
  use VOLSTD_MOD, only: VEQNNC, BFMIND, BFTOPD, CFLDIA, CFLVOL, BFLDIA, BFLVOL
  use ORGANON_MOD, only: LORGVOLS, CFSH, CFTD, CFTDHW, LOGLL, LOGML, LOGSH, LOGTA, LOGTD
  use ARRAYS_MOD
  use PLOT_MOD, only: FIAJSP, IMODTY, FINT
  use CONTRL_MOD, only: VARACD, LBVOLS, LCVOLS, LSTART, LFIANVB, ICYC, IREC2, ITRN, METHB, METHC, DBHMIN, SCFMIND""", f"""\
    CFG_MAXTRE = 30; VARACD = VARIANT; ICYC = 1; FINT = 10.0; IMODTY = 1
    LSTART = ROLL(2) == 0; LFIANVB = ROLL(3) == 0; LCVOLS = ROLL(2) == 0; LBVOLS = ROLL(2) == 0
    LORGVOLS = (VARIANT == 'OC' .or. VARIANT == 'OP') .and. ROLL(3) == 0
    CFSH = 0.5; CFTD = 4.0; CFTDHW = 5.0; LOGLL = 32.0; LOGML = 8.0; LOGSH = 0.5; LOGTA = 8.0; LOGTD = 6.0
    ITRN = merge(0, 12, ROLL(20) == 0); IREC2 = 28 + ROLL(4)
    do I = 1, NSP
      METHC(I) = 1 + ROLL(10); METHB(I) = 1 + ROLL(9); DBHMIN(I) = DRAW(1.0, 9.0); SCFMIND(I) = DRAW(6.0, 12.0)
      BFMIND(I) = DRAW(1.0, 12.0); BFTOPD(I) = DRAW(1.0, 8.0); VEQNNC(I) = merge('NVB0000202', 'I00FW2W202', ROLL(2) == 0)
      FIAJSP(I) = merge('202 ', merge('122 ', '62  ', ROLL(2) == 0), ROLL(2) == 0)
      BFLA0(I) = merge(0.0, DRAW(-0.1, 0.1), ROLL(2) == 0); BFLA1(I) = merge(1.0, 0.98, BFLA0(I) == 0.0)
      CFLA0(I) = merge(0.0, DRAW(-0.1, 0.1), ROLL(2) == 0); CFLA1(I) = merge(1.0, 0.98, CFLA0(I) == 0.0)
      do J = 1, 9
        BFDEFT(J,I) = max(0.0, DRAW(-1.0, 1.1)); CFDEFT(J,I) = max(0.0, DRAW(-1.0, 1.1))
      end do
    end do
    do I = 1, 30
      ISP(I) = 1 + ROLL(NSP); PROB(I) = merge(0.0, DRAW(0.1, 50.0), ROLL(9) == 0); DBH(I) = DRAW(0.5, 40.0)
      HT(I) = DRAW(2.0, 150.0); DG(I) = DRAW(0.0, 3.0); IMC(I) = 1 + ROLL(3) + merge(0, 5, I <= 12); ICR(I) = 10 + ROLL(80); IND(I) = I
      ITRUNC(I) = merge(0, 1000 + ROLL(5000), ROLL(2) == 0); NORMHT(I) = 2000 + ROLL(9000); DECAYCD(I) = ROLL(6)
      CULL(I) = ROLL(50); WDLDSTEM(I) = ROLL(3)
      DEFECT(I) = merge(0, (ROLL(100) * 100 + ROLL(100)) * 10000, ROLL(2) == 0)
    end do
    HT2TD(:30,:) = 5.0
{"".join(f"    {name}(:30) = 0.0" + chr(10) for name in reals.split())}    CFV(1:30:3) = 90.0; CFLDIA = 1.0; CFLVOL = 1.0; BFLDIA = 1.0; BFLVOL = 1.0""",
                      ", &\n            ".join(f"transfer({name}(:30), [0])" for name in reals.split())
                      + ", &\n            DEFECT(:30), DECAYCD(:30), transfer(HT2TD(:30,:), [0]), transfer([BFMIND(:NSP), BFTOPD(:NSP)], [0]), &\n"
                      "            transfer([CFLDIA(1,1), CFLVOL(1,1), BFLDIA(1,1), BFLVOL(1,1)], [0])",
                      # The ORGANON debug line prints VM, and the others species totals that are not set without live trees.
                      unlisted="LORGVOLS .or. ITRN == 0")


ERRGRO_FIXTURE = """
module ERRGRO_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine ERRGRO(WARNING, CODE)
    logical :: WARNING
    integer :: CODE
    call RECORD([1, merge(1, 0, WARNING), CODE])
  end subroutine ERRGRO
end module ERRGRO_MOD
"""


def forkod_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    return dice_probe("FORKOD", tables, revision, DICE_FIXTURE + ERRGRO_FIXTURE,
                      "  use PLOT_MOD, only: ELEV, IFOR, IGL, IMODTY, KODFOR, TLAT, TLONG", """\
    ! Every code below 1000 and from 7000 to 8499, then WS codes with a district and other long codes.
    KODFOR = CASE - 1
    if (CASE > 1000) KODFOR = CASE + 5999
    if (CASE > 2500) KODFOR = 40000 + ROLL(15000)
    if (CASE > 7000) KODFOR = ROLL(1000000)
    IFOR = merge(ROLL(7), 1 + ROLL(3), VARIANT == 'CR'); IMODTY = ROLL(6)
    IGL = merge(1, 2, VARIANT == 'BM' .or. VARIANT == 'CR')
    TLAT = merge(0.0, 41.0, ROLL(2) == 0); TLONG = merge(0.0, 99.0, ROLL(2) == 0); ELEV = merge(0.0, 7.0, ROLL(2) == 0)""",
                      "KODFOR, IFOR, IGL, transfer([TLAT, TLONG, ELEV], [0])", cases="7500")


def habtyp_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    pvref = "".join(f"""
module PVREF{region}_MOD
  use DICE_MOD, only: RECORD, ROLL
  use CODES_MOD, only: ANY_CODE
  implicit none
contains
  subroutine PVREF{region}(KARD2, ARRAY2, LPVCOD, LPVREF)
    character(len=10) :: KARD2
    real :: ARRAY2
    logical :: LPVCOD, LPVREF
    call RECORD([{region}, transfer(KARD2 // '  ', [0]), transfer(ARRAY2, 0)])
    LPVCOD = ROLL(3) /= 0; LPVREF = ROLL(3) /= 0
    KARD2 = merge(ANY_CODE(), '        ', LPVCOD .and. LPVREF .and. ROLL(4) /= 0)
    ARRAY2 = 0.0
  end subroutine PVREF{region}
end module PVREF{region}_MOD
""" for region in (4, 5, 6, 9))
    codes = re.findall(r"'([^']{8})'", (ROOT / FAMILIES["HABTYP"][0]).read_text().split("contains", 1)[0])
    rows = ",&\n    ".join(", ".join(f"'{code}'" for code in codes[i:i + 8]) for i in range(0, len(codes), 8))
    fixtures = DICE_FIXTURE + ERRGRO_FIXTURE + f"""
module CODES_MOD
  use DICE_MOD, only: ROLL
  implicit none
  character(len=8), parameter :: CODES({len(codes)}) = [&
    {rows}]
contains
  character(len=8) function ANY_CODE()
    ANY_CODE = CODES(1 + ROLL(size(CODES)))
  end function ANY_CODE
end module CODES_MOD
""" + pvref
    return dice_probe("HABTYP", tables, revision, fixtures, """\
  use CODES_MOD, only: ANY_CODE
  use VARCOM_MOD, only: PCOM, PCOMX
  use PLOT_MOD, only: CPVREF, ITYPE, KODFOR, KODTYP
  use CONTRL_MOD, only: LSTART, ICL5, ICYC""", """\
    ICYC = 0; LSTART = ROLL(4) /= 0; CPVREF = merge('          ', '601       ', ROLL(3) /= 0)
    KODFOR = FORESTS(1 + ROLL(size(FORESTS))); KODTYP = merge(0, ROLL(60), ROLL(4) /= 0); ITYPE = KODTYP; ICL5 = -7
    PCOM = merge('2NDPASS ', 'UNKNOWN ', ROLL(4) == 0); PCOMX = merge('2NDPASS ', '        ', ROLL(4) == 0)
    KARD2 = ANY_CODE()
    if (ROLL(4) == 0) KARD2 = '  ' // KARD2(:8)
    if (ROLL(8) == 0) KARD2 = merge('NOTACODE  ', 'UNKNOWN   ', ROLL(2) == 0)
    if (ROLL(8) == 0) KARD2 = ' '
    ARRAY2 = real(ROLL(600))
    if (ROLL(6) == 0) write(KARD2, '(i10)') int(ARRAY2)
    if (verify(trim(adjustl(KARD2)), '0123456789') == 0 .and. KARD2 /= ' ') read(KARD2, *) ARRAY2
    if (any(VARIANT == ['CA','NC','OC','SO','TT','UT','WS']) .and. mod(CASE, 17) == 0) then
      KARD2 = '       -40'
      ARRAY2 = -40.0
      CPVREF = ' '
    end if
    if (mod(CASE, 19) == 0) then
      ARRAY2 = merge(1.e30, -1.e30, mod(CASE, 2) == 0)
      write(KARD2, '(es10.2)') ARRAY2
      KODTYP = 0
      CPVREF = ' '
    end if""",
                      "KODTYP, ITYPE, ICL5, transfer(KARD2 // PCOM // PCOMX // '  ', [0])", "KARD2,ARRAY2",
                      "    character(len=10) :: KARD2\n    real :: ARRAY2\n    integer, parameter :: FORESTS(*) = &\n"
                      "         [0, 505, 506, 509, 511, 514, 601, 602, 610, 611, 620, 701, 705, 710, 712, 799, 800]", "20000",
                      # The debug lines are no longer the same. With a reference code, BM and EC could print them
                      # from an unset flag.
                      unlisted="DEBUG_ON .or. ((VARIANT == 'BM' .or. VARIANT == 'EC') .and. CPVREF /= ' ')")


def sichg_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    return dice_probe("SICHG", tables, revision, DICE_FIXTURE, "", """\
    ISISP = 1 + mod(CASE, NSP); SSITE = DRAW(5.0, 200.0); SIAGE = -1.0""", "transfer(SIAGE, [0])", "ISISP,SSITE,SIAGE",
                      "    include 'PRGPRM.f90'\n    integer :: ISISP\n    real :: SSITE, SIAGE(MAXSP)")


def esnutr_static(tables, revision: str, work: Path) -> list[str]:
    errors = []
    module = (ROOT / FAMILIES["ESNUTR"][0]).read_text()
    selector = squeeze("FULL_ESTAB = any(CFG_VARIANTCD.eq.['AK','CI','EM','IE','KT'])")
    body = routine_statements("esnutr_family_mod.f90", module, work, selector, "end subroutine ESNUTR_FAMILY")[1:]
    for table, original, variants in tables:
        full = table == "ESTB"
        if full and set(variants) != {"AK", "CI", "EM", "IE", "KT"}:
            errors.append("ESNUTR_ESTB: header variants differ from the selector (check 3)")
        code = body if full else resolve_flags(body, {"FULL_ESTAB.and.LAUTAL": False, "FULL_ESTAB.and.LINGRW": False})
        code = fold(code, ("merge(99,1,FULL_ESTAB)", "99" if full else "1"), ("repeat(' ',merge(11,12,FULL_ESTAB)),", ""),
                    ("L2/A,'NTALLY='", f"L2/T{12 if full else 13},'NTALLY='"), *([("FULL_ESTAB.and.", "")] if full else []))
        if code != routine_statements(f"old/{original}", git_show(revision, original), work, "LONE = .false.",
                                      f"end subroutine ESNUTR_{table}"):
            errors.append(f"ESNUTR_{table}: projected statements differ from the original (check 3)")
    return errors


ESNUTR_FIXTURES = DICE_FIXTURE + """
module RDPSRT_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine RDPSRT(N, A, INDEX, LSEQ)
    integer :: N, INDEX(*)
    real :: A(*)
    logical :: LSEQ
    call RECORD([1, N, merge(1, 0, LSEQ)])
  end subroutine RDPSRT
end module RDPSRT_MOD

module SPESRT_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine SPESRT
    call RECORD([2])
  end subroutine SPESRT
end module SPESRT_MOD

module ESADDT_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine ESADDT(ICALL)
    integer :: ICALL
    call RECORD([3, ICALL])
  end subroutine ESADDT
end module ESADDT_MOD

module ESCPRS_MOD
  use DICE_MOD, only: RECORD
  use CONTRL_MOD, only: ITRN
  implicit none
contains
  subroutine ESCPRS(ITRGT, DEBUG)
    integer :: ITRGT
    logical :: DEBUG
    call RECORD([4, ITRGT, merge(1, 0, DEBUG)])
    ITRN = min(ITRN, ITRGT)
  end subroutine ESCPRS
end module ESCPRS_MOD

module ESUCKR_MOD
  use DICE_MOD, only: RECORD, ROLL
  use CONTRL_MOD, only: ITRN
  implicit none
contains
  subroutine ESUCKR
    call RECORD([5, ITRN])
    ITRN = ITRN + ROLL(3)
  end subroutine ESUCKR
end module ESUCKR_MOD

module ESTAB_MOD
  use DICE_MOD, only: RECORD, ROLL
  use CONTRL_MOD, only: ITRN
  use ESHAP_MOD, only: IDSDAT, NTALLY
  implicit none
contains
  subroutine ESTAB(KDT)
    integer :: KDT
    call RECORD([6, KDT, IDSDAT, NTALLY])
    ITRN = ITRN + ROLL(3)
  end subroutine ESTAB
end module ESTAB_MOD

module OPFIND_MOD
  use DICE_MOD, only: RECORD, ROLL, DRAW
  use CONTRL_MOD, only: ICYC, IY
  implicit none
  integer :: ASKED = 0
contains
  subroutine OPFIND(NMYA, MYACTS, NTODO)
    integer :: NMYA, MYACTS(*), NTODO
    call RECORD([7, NMYA, MYACTS(:NMYA)])
    ASKED = MYACTS(1)
    NTODO = max(0, ROLL(5) - 2)
  end subroutine OPFIND
  subroutine OPGET(I, NPARMS, IDATE, IACTK, NP, PRM)
    integer :: I, NPARMS, IDATE, IACTK, NP
    real :: PRM(*)
    integer, parameter :: OPTIONS(3) = [95, 440, 442]
    call RECORD([8, I, NPARMS])
    IDATE = IY(ICYC); NP = NPARMS
    if (ASKED == 95) then
      IACTK = OPTIONS(1 + ROLL(3))
      PRM(1) = real(ROLL(4) - 1)
      PRM(2) = DRAW(0.1, 2.0)
    else
      IACTK = ASKED
      ! A cycle number, or a year up to 50 years ago.
      PRM(1) = real(IY(ICYC + 1) - ROLL(50))
      if (ROLL(4) == 0) PRM(1) = real(1 + ROLL(ICYC))
    end if
    if (ROLL(8) == 0) IACTK = -1
  end subroutine OPGET
  subroutine OPDONE(I, IDATE)
    integer :: I, IDATE
    call RECORD([9, I, IDATE])
  end subroutine OPDONE
  subroutine OPDEL1(I)
    integer :: I
    call RECORD([10, I])
  end subroutine OPDEL1
end module OPFIND_MOD

module OPSTUS_MOD
  use DICE_MOD, only: RECORD, ROLL
  implicit none
contains
  subroutine OPSTUS(IACTK, IYR1, IYR2, ISQNUM, NTIMES, IDT, NPRMS, ISTAT, KODE)
    integer :: IACTK, IYR1, IYR2, ISQNUM, NTIMES, IDT, NPRMS, ISTAT, KODE
    call RECORD([11, IACTK, IYR1, IYR2, ISQNUM])
    NTIMES = 1; NPRMS = 1
    IDT = IYR2
    ISTAT = IYR1 + ROLL(3) - 1
    KODE = ROLL(2)
  end subroutine OPSTUS
end module OPSTUS_MOD

module OPADD_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine OPADD(IDT, IACTK, ISTUS, NPRMS, PRMS, KODE)
    integer :: IDT, IACTK, ISTUS, NPRMS, KODE
    real :: PRMS(*)
    call RECORD([12, IDT, IACTK, ISTUS, NPRMS, transfer(PRMS(:NPRMS), [0])])
    KODE = 0
  end subroutine OPADD
end module OPADD_MOD

module OPCSET_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine OPCSET(ICYC)
    integer :: ICYC
    call RECORD([13, ICYC])
  end subroutine OPCSET
end module OPCSET_MOD
"""


def esnutr_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [ESNUTR_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use ESNUTR_{t}_MOD, only: ESNUTR_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(ESNUTR_{t}, '{v}')" for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_ESNUTR
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP, CFG_MAXTRE
  use DICE_MOD
  use OUTCOM_MOD, only: OCVCUR, OCVREM, ONTCUR, ONTREM
  use ESHAP_MOD, only: LAUTAL, LINGRW, LSPRUT, IDSDAT, IPINFO, ITRNRM, IYRLRM, NTALLY, STOADJ, THRES1, THRES2, &
       XTES, HTADJ, XESMLT
  use PLOT_MOD, only: NPLT, IFINT
  use CONTRL_MOD, only: ICYC, IFST, IREC1, ITRN, JOSTND, ISPGRP, IY
  use ESNUTR_FAMILY_MOD, only: ESNUTR_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0

{calls}
  print '(a,i0,a,i0)', 'ESNUTR calls ', CALLS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

{read_back_source()}
  subroutine RUN(ROUTINE, CASE, BITS, TEXT)
    external :: ROUTINE
    integer, intent(in) :: CASE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: TEXT
    integer :: I
    SEED = 1000 + 7919 * CASE
    NLOG = 0
    DEBUG_ON = ROLL(2) == 0
    CFG_MAXSP = 11; CFG_MAXTRE = 3000
    ICYC = 1 + ROLL(6)
    IFINT = merge(10, 25, ROLL(4) /= 0)
    IY = [(1990 + IFINT * I, I = 0, size(IY) - 1)]
    ISPGRP = 0
    ISPGRP(1,1:4) = [3, 2, 5, 9]
    NPLT = 'ESNUTR'
    XESMLT = 1.0; HTADJ = 0.0; STOADJ = 1.0; XTES = -1.0
    LAUTAL = ROLL(2) == 0; LINGRW = ROLL(2) == 0; LSPRUT = ROLL(3) /= 0
    IDSDAT = merge(-9999, IY(ICYC) - ROLL(45), ROLL(4) == 0)
    IYRLRM = merge(-9999, IY(ICYC) - ROLL(45), ROLL(4) == 0)
    IPINFO = merge(4, 0, ROLL(8) == 0)
    ITRNRM = ROLL(3) * 700
    ITRN = ROLL(4) * 900
    NTALLY = ROLL(4)
    THRES1 = 0.1; THRES2 = 0.3
    ONTCUR = merge(0.0, 500.0, ROLL(5) == 0); ONTREM = merge(0.0, DRAW(0.0, 250.0), ROLL(3) == 0)
    OCVCUR = merge(0.0, 2000.0, ROLL(5) == 0); OCVREM = DRAW(0.0, 1000.0)
    IFST = 0; IREC1 = -7
    open(newunit=JOSTND, file='listing.txt', status='replace')
    call ROUTINE()
    close(JOSTND)
    BITS = [NLOG, CALL_LOG(:NLOG), SEED, IDSDAT, ITRNRM, IYRLRM, NTALLY, IFST, IREC1, ITRN, &
            transfer(XESMLT, [0]), transfer(HTADJ, [0]), transfer(STOADJ, 0), transfer(XTES, 0)]
    TEXT = READ_BACK('listing.txt')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_TEXT, NEW_TEXT
    integer :: CASE
    logical :: SAME
    CFG_VARIANTCD = VARIANT
    do CASE = 1, 1500
      call RUN(OLD, CASE, OLD_BITS, OLD_TEXT)
      call RUN(ESNUTR_FAMILY, CASE, NEW_BITS, NEW_TEXT)
      CALLS = CALLS + 1
      SAME = size(OLD_BITS) == size(NEW_BITS) .and. len(OLD_TEXT) == len(NEW_TEXT) .and. OLD_TEXT == NEW_TEXT
      if (SAME) SAME = all(OLD_BITS == NEW_BITS)
      if (.not. SAME) then
        FAILED = FAILED + 1
        if (FAILED < 10) print *, 'ESNUTR ', VARIANT, CASE, ': calls, state or listing differ'
      end if
    end do
  end subroutine COMPARE

end program CHECK_ESNUTR
"""
    return sources, driver


def fvsstd_static(tables, revision: str, work: Path) -> list[str]:
    """Compare everything but the record writes, whose bytes the probe compares.

    x/1.0 and x*1.0 return x exactly, so the U.S. needs no separate statements.
    """
    errors = []
    module = (ROOT / FAMILIES["FVSSTD"][0]).read_text()
    call = squeeze("call WRITE_RECORD(I,TID,P,DP,DGI,CW,IDMR,IPTBAL,ICDF,IBDF,PDBHI,PHTI)")
    body = routine_statements("fvsstd_family_mod.f90", module, work, "do I = 1,6", "end subroutine FVSSTD_FAMILY")
    for table, original, _ in tables:
        source = routine_statements(f"old/{original}", git_show(revision, original), work, "do I = 1,6",
                                    f"end subroutine FVSSTD_{table}")
        # Both loops choose volumes, then write one of two formats.
        for last in ("PHT(I)=0.", "P=0."):
            start = source.index(last) + 1
            source[start:source.index("continue", start)] = [call]
        if table == "METRIC":
            code = fold(body, ("/AREA_UNIT", "/ACRtoHA"), ("*BA_UNIT", "*FT2pACRtoM2pHA"), ("*HEIGHT_UNIT", "*FTtoM"))
            # BC and ON calculate no sawlog volume, so its previous value is already zero.
            code.remove("PSCFV(I)=0.")
        else:
            code = fold(body, ("(TEMSDI/AREA_UNIT)", "TEMSDI"), ("(BA*BA_UNIT)", "BA"), ("(TEMBA*BA_UNIT)", "TEMBA"),
                        ("*BA_UNIT", ""), ("*HEIGHT_UNIT", ""))
        if code != source:
            errors.append(f"FVSSTD_{table}: projected statements differ from the original (check 3)")
    return errors


FVSSTD_FIXTURES = DICE_FIXTURE + """
module GRDTIM_MOD
  implicit none
contains
  subroutine GRDTIM(DAT, TIM)
    character(len=10) :: DAT
    character(len=8) :: TIM
    DAT = '12-07-2026'; TIM = '12:00:00'
  end subroutine GRDTIM
end module GRDTIM_MOD

module REVISE_MOD
  implicit none
contains
  subroutine REVISE(VAR, REV)
    character(len=2) :: VAR
    character(len=10) :: REV
    REV = VAR // ' REV'
  end subroutine REVISE
end module REVISE_MOD

module MYOPEN_MOD
  use DICE_MOD, only: RECORD, ROLL
  implicit none
contains
  subroutine MYOPEN(IUNIT, CNAME, ISTAT, IRECL, IZNUL, IFORM, IACC, ICNTRL, KODE)
    integer :: IUNIT, ISTAT, IRECL, IZNUL, IFORM, IACC, ICNTRL, KODE
    character(len=*) :: CNAME
    call RECORD([1, IUNIT, ISTAT, IRECL, IZNUL, IFORM, IACC, ICNTRL])
    KODE = merge(1, 0, ROLL(6) == 0)
    if (KODE == 0) open(IUNIT, file=CNAME, status='replace')
  end subroutine MYOPEN
end module MYOPEN_MOD

module RCDSET_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine RCDSET(IC, LRETRN)
    integer :: IC
    logical :: LRETRN
    call RECORD([2, IC])
  end subroutine RCDSET
end module RCDSET_MOD

module BRATIO_MOD
  implicit none
contains
  real function BRATIO(IS, D, H)
    integer :: IS
    real :: D, H
    BRATIO = 0.8 + 0.01 * IS
  end function BRATIO
end module BRATIO_MOD

module EXMIST_MOD
  implicit none
contains
  subroutine MISGET(ITREE, IDMR)
    integer :: ITREE, IDMR
    IDMR = mod(ITREE, 7)
  end subroutine MISGET
end module EXMIST_MOD

module SDICAL_MOD
  use DICE_MOD, only: DRAW
  implicit none
contains
  subroutine SDICLS(JSPEC, DLO, DHI, IWHO, SDIC, SDIC2, A, B, JPNUM)
    integer :: JSPEC, IWHO, JPNUM
    real :: DLO, DHI, SDIC, SDIC2, A, B
    SDIC = DRAW(0.0, 900.0)
    SDIC2 = SDIC; A = 0.0; B = 0.0
  end subroutine SDICLS
end module SDICAL_MOD

module OPFIND_MOD
  use DICE_MOD, only: RECORD, ROLL
  implicit none
contains
  subroutine OPFIND(NMYA, MYACTS, NTODO)
    integer :: NMYA, MYACTS(*), NTODO
    call RECORD([3, MYACTS(1)])
    NTODO = ROLL(3)
  end subroutine OPFIND
  subroutine OPGET(I, NPARMS, IDATE, IACTK, NP, PRM)
    integer :: I, NPARMS, IDATE, IACTK, NP
    real :: PRM(*)
    call RECORD([4, I, NPARMS])
    IDATE = 1990; NP = ROLL(3)
    IACTK = merge(-1, 204, ROLL(8) == 0)
    PRM(1) = real(ROLL(3))
  end subroutine OPGET
  subroutine OPDONE(I, IDATE)
    integer :: I, IDATE
    call RECORD([5, I, IDATE])
  end subroutine OPDONE
end module OPFIND_MOD
"""


def fvsstd_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [FVSSTD_FIXTURES, git_show(revision, "vbase/fvsstdrec_mod.f90"),
               *(git_show(revision, original) for _, original, _ in tables)]
    imports = "\n".join(f"  use FVSSTD_{t}_MOD, only: FVSSTD_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE(FVSSTD_{t}, '{v}', {'.true.' if t == 'METRIC' else '.false.'})"
                      for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_FVSSTD
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_LMETRICVAR, CFG_MAXSP, CFG_MAXTRE
  use DICE_MOD
  use FVSSTD_STATE_MOD, only: FSTOPEN, KOLIST
  use HTCAL_MOD, only: IHTG
  use STDSTK_MOD, only: NBFDEF, NCFDEF, PDBH, PHT, PMRBFV, PMRCFV, PTOCFV, PSCFV
  use VARCOM_MOD, only: PTBALT
  use WORKCM_MOD, only: WORK1
  use ARRAYS_MOD
  use PLOT_MOD, only: MGMID, NPLT, FIAJSP, NSP, IAGE, IFINT, IPTINV, ISISP, KODFOR, IPVEC, BA, FINT, GROSPC, SAMWT, SITEAR
  use CONTRL_MOD, only: VARACD, KWDFIL, LSTART, ICYC, IDG, IREC2, ITRN, JOSTND, ISCT, IY, FINTM
  use FVSSTD_FAMILY_MOD, only: FVSSTD_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, FAILED = 0, DENSE = 0

{calls}
  print '(a,i0,a,i0,a,i0)', 'FVSSTD calls ', CALLS, ' dense records ', DENSE, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

{read_back_source()}
  subroutine RUN(ROUTINE, CASE, BITS, TEXT)
    external :: ROUTINE
    integer, intent(in) :: CASE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: TEXT
    real, parameter :: DENSITIES(8) = [0.0, 0.37, 12.125, 812.25, 3999.96, 9999.99, 10000.0, 123456.0]
    integer :: I, IWHO
    logical :: OPENED
    SEED = 1000 + 7919 * CASE
    NLOG = 0
    CFG_MAXSP = 11; CFG_MAXTRE = 60
    LSTART = ROLL(3) == 0
    ICYC = merge(0, 1 + ROLL(5), LSTART)
    IWHO = merge(1, 1 + ROLL(2), LSTART)
    IY = [(1990 + 10 * I, I = 0, size(IY) - 1)]
    IFINT = 10; FINT = 10.0; FINTM = 5.0
    IAGE = 30 + ROLL(90); IPTINV = 1 + ROLL(20); ISISP = 1 + ROLL(11); KODFOR = 11606 + 100000 * ROLL(9)
    GROSPC = merge(1.0, 0.8, ROLL(2) == 0); SAMWT = DRAW(0.0, 50.0); BA = DRAW(0.0, 400.0)
    SITEAR = DRAW(5.0, 150.0)
    MGMID = 'MGMT'; NPLT = 'PLOT-ID-WITH-26-CHARACTERS'; KWDFIL = 'stand'
    IDG = ROLL(4); IHTG = ROLL(4)
    ITRN = 5 * ROLL(6)
    IREC2 = 61 - ROLL(5)
    ISCT = 0
    do I = 1, 11
      NSP(I,:) = achar(64 + I) // 'X1'
      FIAJSP(I) = achar(64 + I) // '22'
    end do
    ! Five records of each species.
    do I = 1, ITRN / 5
      ISCT(I,:) = [5 * I - 4, 5 * I]
    end do
    IPVEC = [(7 * I, I = 1, size(IPVEC))]
    do I = 1, 60
      IND1(I) = I
      ISP(I) = min(11, (I + 4) / 5)
      IDTREE(I) = I + 10000000 * ROLL(3)
      if (I >= IREC2) IDTREE(I) = I
      IMC(I) = 1 + ROLL(3); ISPECL(I) = ROLL(100); ITRE(I) = 1 + ROLL(20); ICR(I) = 1 + ROLL(99)
      DEFECT(I) = ROLL(100000); ITRUNC(I) = ROLL(15000); NORMHT(I) = ROLL(15000)
      PROB(I) = DENSITIES(1 + ROLL(8)); WK2(I) = DENSITIES(1 + ROLL(8)); WK3(I) = DENSITIES(1 + ROLL(8))
      DBH(I) = DRAW(0.1, 60.0); DG(I) = merge(0.0, DRAW(0.0, 9.0), ROLL(4) == 0); WORK1(I) = DRAW(-1.0, 4.0)
      HT(I) = DRAW(4.5, 250.0); HTG(I) = merge(0.0, DRAW(0.0, 40.0), ROLL(4) == 0)
      CRWDTH(I) = DRAW(0.5, 70.0); PCT(I) = DRAW(0.0, 100.0); PTBALT(I) = DRAW(0.0, 500.0)
      CFV(I) = DRAW(0.0, 900.0); MCFV(I) = DRAW(0.0, 900.0); SCFV(I) = DRAW(0.0, 900.0); WK1(I) = DRAW(0.0, 900.0)
      BFV(I) = DRAW(0.0, 9000.0); YRDLOS(I) = DRAW(0.0, 1.0); ABIRTH(I) = DRAW(0.0, 300.0)
      PTOCFV(I) = DRAW(0.0, 900.0); PMRCFV(I) = DRAW(0.0, 900.0); PMRBFV(I) = DRAW(0.0, 9000.0)
      PSCFV(I) = DRAW(0.0, 900.0); PDBH(I) = DRAW(0.0, 40.0); PHT(I) = DRAW(0.0, 200.0)
      ! Fixture limit: BC and ON never have sawlog volume.
      if (CFG_LMETRICVAR) PSCFV(I) = 0.0
    end do
    NCFDEF = -7; NBFDEF = -7
    KOLIST = 27
    FSTOPEN = ROLL(2) == 0
    if (FSTOPEN) open(KOLIST, file='stand.fst', status='replace')
    open(newunit=JOSTND, file='listing.txt', status='replace')
    call ROUTINE(IWHO)
    close(JOSTND)
    inquire(unit=KOLIST, opened=OPENED)
    if (OPENED) close(KOLIST)
    BITS = [NLOG, CALL_LOG(:NLOG), SEED, merge(1, 0, FSTOPEN), NCFDEF, NBFDEF, transfer(PDBH, [0]), transfer(PHT, [0]), &
            transfer(PTOCFV, [0]), transfer(PMRCFV, [0]), transfer(PMRBFV, [0]), transfer(PSCFV, [0])]
    TEXT = READ_BACK('stand.fst') // '|' // READ_BACK('listing.txt')
  end subroutine RUN

  subroutine COMPARE(OLD, VARIANT, METRIC)
    external :: OLD
    character(len=2), intent(in) :: VARIANT
    logical, intent(in) :: METRIC
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_TEXT, NEW_TEXT
    integer :: CASE
    logical :: SAME
    CFG_VARIANTCD = VARIANT; VARACD = VARIANT; CFG_LMETRICVAR = METRIC
    do CASE = 1, 300
      call RUN(OLD, CASE, OLD_BITS, OLD_TEXT)
      call RUN(FVSSTD_FAMILY, CASE, NEW_BITS, NEW_TEXT)
      CALLS = CALLS + 1
      if (index(NEW_TEXT, ' 10000.00 ') > 0) DENSE = DENSE + 1
      SAME = size(OLD_BITS) == size(NEW_BITS) .and. len(OLD_TEXT) == len(NEW_TEXT) .and. OLD_TEXT == NEW_TEXT
      if (SAME) SAME = all(OLD_BITS == NEW_BITS)
      if (.not. SAME) then
        FAILED = FAILED + 1
        if (FAILED < 10) print *, 'FVSSTD ', VARIANT, CASE, ': calls, state or files differ'
      end if
    end do
  end subroutine COMPARE

end program CHECK_FVSSTD
"""
    return sources, driver


def fmpofl_static(tables, revision: str, work: Path) -> list[str]:
    """Compare the calculations. The probe compares the report and database values."""
    errors = []
    module = (ROOT / FAMILIES["FMPOFL"][0]).read_text()
    last = "if (.not.LNMOUT) return"
    fire = routine_statements("fmpofl_family_mod.f90", module, work, "call DBCHK (DEBUG,'FMPOFL',6,ICYC)", last)
    fire.remove("USE_CFIM=CFG_LMETRICVAR.and.CFIM_ON")
    torch = routine_statements("fmpofl_family_mod.f90", module, work, "PTR1 = 0.", "end subroutine FMPOFL_FMPTRH_FAMILY")
    normal = routine_statements("fmpofl_family_mod.f90", module, work, "ZABS = ABS(Z)", "end subroutine FMPOFL_NPROB_FAMILY")
    limits = list(map(squeeze, ["TOP_TPA = 40.0", "if (CFG_LMETRICVAR) TOP_TPA = 40.47"]))
    start = torch.index(limits[0])
    if torch[start:start + len(limits)] != limits:
        errors.append("FMPOFL: changed top-height limits (check 3)")
    torch = torch[:start] + torch[start + len(limits):]
    flag = list(map(squeeze, ["CHKFLG = .false.", "if (PRB(I).gt.1000.) then", "CHKFLG = .true.",
                              "else if (RAN .gt. EXP(-PRB(I)*PSIZE)) then", "CHKFLG = .true.", "end if", "if (CHKFLG) then"]))
    for table, original, _ in tables:
        text = git_show(revision, original)

        def old(first: str, stop: str) -> list[str]:
            return routine_statements(f"old/{original}", text, work, first, stop)

        before = old("call DBCHK (DEBUG,'FMPOFL',6,ICYC)", last)
        if table == "METRIC":
            # The original sets moisture, wind and season twice.
            start = before.index("if(PRESVL(IDPL,1).eq.1)then")
            size = before.index("BURNSEAS=POTSEAS(IDPL)") + 1 - start
            assert before[start:start + size] == before[start + size:start + 2 * size]
            del before[start:start + size]
            before.remove("PINSTY(FMOIS)=INTSTY")  # never used
            # Only CS and SN leave the fire type blank.
            after = fold(fire, ("USE_CFIM", "CFIM_ON"), ("CFTYPE(FMOIS)=' '\n", ""),
                         ("elseif(CFTYPE(FMOIS).eq.' ')then\nPOTTYP(IK)=0\n", ""))
            top = fold(torch, ("TOP_TPA", "40.47"),
                       ("\n".join(flag), "if(PRB(I).gt.1000..or.RAN.gt.EXP(-PRB(I)*PSIZE))then"))
        else:
            after = fold(resolve_flags(fire, {"USE_CFIM": False}), ("'LS','ON','SN'", "'LS','SN'"))
            top = fold(torch, ("TOP_TPA", "40.0"))
        if after != before:
            errors.append(f"FMPOFL_{table}: projected statements differ from the original (check 3)")
        if top != old("PTR1 = 0.", f"end subroutine FMPOFL_FMPTRH_{table}"):
            errors.append(f"FMPOFL_FMPTRH_{table}: projected statements differ from the original (check 3)")
        if normal != old("ZABS = ABS(Z)", f"end subroutine FMPOFL_NPROB_{table}"):
            errors.append(f"FMPOFL_NPROB_{table}: statements differ from the original (check 3)")
    return errors


FMPOFL_FIXTURES = DICE_FIXTURE + """
module CMDLINE_MOD
  use DICE_MOD, only: ROLL
  implicit none
contains
  subroutine fvsGetRtnCode(CODE)
    integer :: CODE
    CODE = merge(1, 0, ROLL(60) == 0)
  end subroutine fvsGetRtnCode
end module CMDLINE_MOD

module EVTSTV_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine EVSET4(I, VALUE)
    integer :: I
    real :: VALUE
    call RECORD([1, I, transfer(VALUE, 0)])
  end subroutine EVSET4
end module EVTSTV_MOD

module FMPOTCOND_MOD
  use DICE_MOD, only: RECORD
  implicit none
contains
  subroutine FMPOTCOND
    call RECORD([2])
  end subroutine FMPOTCOND
end module FMPOTCOND_MOD

module DBSFMPF_MOD
  use DICE_MOD, only: RECORD, ROLL
  implicit none
contains
  subroutine DBSFMPF(IYEAR, NPLT, SFLMSU, MFLMSU, SFLMTO, MFLMTO, SFTYPE, MFTYPE, SPTRCH, MPTRCH, TORCHI, CROWNI, &
       CNPYHT, CNPYDNST, SMORTBA, MMORTBA, SMORTVOL, MMORTVOL, SPSMOKE, MPSMOKE, SFUELMOD, SFUELWT, FUELMOD, FUELWT, KODE)
    integer :: IYEAR, CNPYHT, SMORTBA, MMORTBA, SMORTVOL, MMORTVOL, SFUELMOD(4), FUELMOD(4), KODE
    character(len=26) :: NPLT
    character(len=8) :: SFTYPE, MFTYPE
    real :: SFLMSU, MFLMSU, SFLMTO, MFLMTO, SPTRCH, MPTRCH, TORCHI, CROWNI, CNPYDNST, SPSMOKE, MPSMOKE, SFUELWT(4), FUELWT(4)
    call RECORD([3, IYEAR, CNPYHT, SMORTBA, MMORTBA, SMORTVOL, MMORTVOL, SFUELMOD, FUELMOD, KODE, &
         ichar(SFTYPE(1:1)), ichar(MFTYPE(1:1)), transfer([SFLMSU, MFLMSU, SFLMTO, MFLMTO, SPTRCH, MPTRCH, TORCHI, &
         CROWNI, CNPYDNST, SPSMOKE, MPSMOKE, SFUELWT, FUELWT], [0])])
    if (ROLL(8) == 0) KODE = 0
  end subroutine DBSFMPF
end module DBSFMPF_MOD

module FMCONS_MOD
  use DICE_MOD, only: RECORD, DRAW
  implicit none
contains
  subroutine FMCONS(FMOIS, BTYPE, PLAREA, IYR, ICALL, PSMOKE, PSBURN)
    integer :: FMOIS, BTYPE, IYR, ICALL
    real :: PLAREA, PSMOKE, PSBURN
    call RECORD([4, FMOIS, BTYPE, IYR, ICALL, transfer([PLAREA, PSBURN], [0])])
    PSMOKE = DRAW(0.0, 9000.0)
  end subroutine FMCONS
end module FMCONS_MOD

module FMCFMD_MOD
  use DICE_MOD, only: RECORD, ROLL
  use FMFCOM_MOD, only: FMOD, FWT, NFMODS
  implicit none
contains
  subroutine FMCFMD(IYR, FMD)
    integer :: IYR, FMD
    call RECORD([5, IYR, FMD])
    NFMODS = 1 + ROLL(4)
    FMOD(:4) = [8, 10, 105, 12]
    FWT(:4) = 1.0 / NFMODS
  end subroutine FMCFMD
end module FMCFMD_MOD

module FMPOFL_MOD
  use DICE_MOD, only: RECORD, DRAW
  implicit none
contains
  subroutine FMPOFL_FMPTRH(IYR, MXI, PRB, FLM1, FLM2, PTR1, PTR2)
    integer :: IYR, MXI
    real :: PRB(MXI), FLM1, FLM2, PTR1, PTR2
    call RECORD([6, IYR, MXI, transfer([FLM1, FLM2], [0])])
    PTR1 = DRAW(0.0, 1.0); PTR2 = DRAW(0.0, 1.0)
  end subroutine FMPOFL_FMPTRH
  subroutine FMPOFL_NPROB(Z, P, Q, PDF)
    double precision :: Z, P, Q, PDF
    call RECORD([7, transfer(Z, [0])])
    Q = merge(1.0d-8, 0.5d0 / (1.0d0 + abs(Z)), Z > 2.0d0)
    P = 1.0d0 - Q; PDF = 0.0d0
  end subroutine FMPOFL_NPROB
end module FMPOFL_MOD

module FMMOIS_MOD
  use DICE_MOD, only: RECORD, DRAW
  implicit none
contains
  subroutine FMMOIS(FMOIS, MOIS)
    integer :: FMOIS, I
    real :: MOIS(2,5)
    call RECORD([8, FMOIS])
    do I = 1, 5
      MOIS(:,I) = [DRAW(0.02, 3.5), DRAW(0.5, 2.0)]
    end do
  end subroutine FMMOIS
end module FMMOIS_MOD

module FMFINT_MOD
  use DICE_MOD, only: RECORD, ROLL, DRAW
  use FMFCOM_MOD, only: FWIND, MOIS, RFINAL, SFRATE, SXIR, TCLOAD
  implicit none
contains
  subroutine FMFINT(IYR, BYRAM, FLAME, FTYP, HPA, ICALL)
    integer :: IYR, FTYP, ICALL
    real :: BYRAM, FLAME, HPA
    call RECORD([9, IYR, FTYP, ICALL, transfer(FWIND, 0), transfer(MOIS, [0])])
    BYRAM = merge(0.0, DRAW(1.0, 90000.0), ROLL(8) == 0); FLAME = DRAW(0.0, 40.0); HPA = DRAW(1.0, 3000.0)
    SFRATE(FTYP) = DRAW(0.0, 90.0); SXIR(FTYP) = DRAW(0.0, 9000.0)
    RFINAL = DRAW(1.0, 90.0); TCLOAD = DRAW(0.0, 1.0)
  end subroutine FMFINT
end module FMFINT_MOD

module FIRE_TYPE_MOD
  use DICE_MOD, only: ROLL, DRAW
  use FMCOM_MOD, only: CRBURN
  implicit none
contains
  subroutine PICK_TYPE(CFTMP)
    character(len=8) :: CFTMP
    character(len=8), parameter :: TYPES(4) = ['SURFACE ', 'COND_CRN', 'PASSIVE ', 'ACTIVE  ']
    CFTMP = TYPES(1 + ROLL(4))
    CRBURN = merge(0.0, DRAW(0.01, 1.0), CFTMP == 'SURFACE')
  end subroutine PICK_TYPE
end module FIRE_TYPE_MOD

module FMCFIR_MOD
  use DICE_MOD, only: RECORD, DRAW
  use FIRE_TYPE_MOD, only: PICK_TYPE
  implicit none
contains
  subroutine FMCFIR(IYR, FMOIS, WMULT, SWIND, CFTMP, OINIT1, OACT1, HPA)
    integer :: IYR, FMOIS, SWIND
    real :: WMULT, OINIT1(3), OACT1(3), HPA
    character(len=8) :: CFTMP
    call RECORD([10, IYR, FMOIS, SWIND, transfer([WMULT, HPA], [0])])
    OINIT1(FMOIS) = DRAW(-1.0, 400.0); OACT1(FMOIS) = DRAW(-1.0, 400.0)
    call PICK_TYPE(CFTMP)
  end subroutine FMCFIR
end module FMCFIR_MOD

module EXCFIM_MOD
  use DICE_MOD, only: RECORD, ROLL, DRAW
  use FIRE_TYPE_MOD, only: PICK_TYPE
  use FMFCOM_MOD, only: POTCONS
  implicit none
contains
  subroutine FMCFIM(IYR, FMD, UWIND, IBYRAM, FLAMEHT, CANBURN, ROS)
    integer :: IYR, FMD, CANBURN
    real :: UWIND, IBYRAM, FLAMEHT, ROS
    call RECORD([11, IYR, FMD, CANBURN, transfer([UWIND, IBYRAM, FLAMEHT], [0])])
    IBYRAM = DRAW(1.0, 900.0); FLAMEHT = DRAW(0.0, 40.0); ROS = DRAW(0.0, 12.0)
    CANBURN = ROLL(2)
    POTCONS(2,1:3) = [DRAW(0.0, 1.0), DRAW(0.0, 1.0), DRAW(0.0, 1.0)]
  end subroutine FMCFIM
  subroutine FMCANC(IYR, FMOIS, CFTMP, CANBURN, ROS, INTSTY, FCLS)
    integer :: IYR, FMOIS, CANBURN, FCLS
    real :: ROS, INTSTY
    character(len=8) :: CFTMP
    call RECORD([12, IYR, FMOIS, CANBURN, ichar(CFTMP(1:1)), transfer(ROS, 0)])
    call PICK_TYPE(CFTMP)
    INTSTY = 1.0; FCLS = 1 + ROLL(6)
  end subroutine FMCANC
end module EXCFIM_MOD

module FMEFF_MOD
  use DICE_MOD, only: RECORD, DRAW
  use FMFCOM_MOD, only: SCH
  implicit none
contains
  subroutine FMEFF(IYR, FM, FLAME, ICALL, POMORT, PVOLKL, MKODE, PSBURN)
    integer :: IYR, FM, ICALL, MKODE
    real :: FLAME, POMORT, PVOLKL, PSBURN
    call RECORD([13, IYR, FM, ICALL, MKODE, transfer([FLAME, PSBURN, SCH], [0])])
    POMORT = DRAW(0.0, 1.0); PVOLKL = DRAW(0.0, 200000.0)
  end subroutine FMEFF
end module FMEFF_MOD

module GENRPT_MOD
  implicit none
  integer :: REPORT_UNIT
contains
  subroutine GETLUN(UNIT)
    integer :: UNIT
    UNIT = REPORT_UNIT
  end subroutine GETLUN
end module GENRPT_MOD

module RANN_MOD
  use DICE_MOD, only: RECORD, DRAW
  implicit none
contains
  subroutine RANN(SEL)
    real :: SEL
    SEL = DRAW(0.0, 1.0)
  end subroutine RANN
  subroutine RANNGET(SAVES0)
    double precision :: SAVES0
    call RECORD([14])
    SAVES0 = 55329.0d0
  end subroutine RANNGET
  subroutine RANNPUT(SAVES0)
    double precision :: SAVES0
    call RECORD([15, transfer(SAVES0, [0])])
  end subroutine RANNPUT
end module RANN_MOD
"""


def fmpofl_probe(tables, revision: str, work: Path) -> tuple[list[str], str]:
    sources = [FMPOFL_FIXTURES, *(git_show(revision, original) for _, original, _ in tables)]
    names = ("FMPOFL_{}", "FMPOFL_FMPTRH_{}", "FMPOFL_NPROB_{}")
    imports = "\n".join(f"  use FMPOFL_{t}_MOD, only: " + ", ".join(n.format(t) for n in names) for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE({', '.join(n.format(t) for n in names)}, '{v}', {'.true.' if t == 'METRIC' else '.false.'})"
                      for t, _, variants in tables for v in variants)
    driver = f"""\
program CHECK_FMPOFL
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_LMETRICVAR
  use DICE_MOD
  use GENRPT_MOD, only: REPORT_UNIT
  use FMCOM_MOD, only: CRBURN, FMKOD, FMPROB, PERCOV
  use FMFCOM_MOD, only: ACTCBH, BURNSEAS, CANCLS, CORFAC, CBD, FMOD, FWIND, FWT, IFLOGIC, IDPFLM, IPFPAS, LARGE, SMALL, &
       MOIS, NFMODS, PFLAM, POTSEAS, POTTYP, POTPAB, POTEMP, POTKIL, POTVOL, POTFSR, POTRINT, PRESVL, PREWND, SCH, &
       CFIM_ON, CFIM_DC, POTCONS
  use ARRAYS_MOD, only: HT, ICR
  use PLOT_MOD, only: MGMID, NPLT
  use CONTRL_MOD, only: VARACD, ICYC, ITRN, JOSTND
  use FMPOFL_FAMILY_MOD, only: FMPOFL_FAMILY, FMPOFL_FMPTRH_FAMILY, FMPOFL_NPROB_FAMILY
{imports}
  implicit none
  integer :: CALLS = 0, REPORTS = 0, FAILED = 0

{calls}
  print '(a,i0,a,i0,a,i0)', 'FMPOFL calls ', CALLS, ' reports ', REPORTS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

{read_back_source()}
  subroutine RUN(ROUTINE, CASE, BITS, TEXT)
    external :: ROUTINE
    integer, intent(in) :: CASE
    integer, allocatable, intent(out) :: BITS(:)
    character(len=:), allocatable, intent(out) :: TEXT
    integer :: I, YEAR, MODEL
    logical :: PRINTED
    SEED = 1000 + 7919 * CASE
    NLOG = 0
    DEBUG_ON = ROLL(2) == 0
    YEAR = 1990 + ROLL(100); MODEL = 8 + ROLL(5); PRINTED = ROLL(8) /= 0
    ICYC = 3; ITRN = 20
    NPLT = 'PLOT-ID-WITH-26-CHARACTERS'; MGMID = 'MGMT'
    PERCOV = DRAW(0.0, 100.0); CANCLS = [5.0, 17.5, 37.5, 75.0]; CORFAC = [0.5, 0.3, 0.2, 0.1]
    ACTCBH = ROLL(1200) - 1; CBD = merge(0.0, DRAW(0.001, 0.4), ROLL(6) == 0)
    FMKOD = MODEL; LARGE = 3.5; SMALL = 12.25; FMPROB = 1.5
    NFMODS = 1 + ROLL(4); FMOD = 0; FWT = 0.0
    FMOD(:4) = [9, 10, 161, 12]; FWT(:4) = 1.0 / NFMODS
    IFLOGIC = ROLL(2); IDPFLM = merge(0, 43, ROLL(8) == 0); IPFPAS = ROLL(2)
    PREWND = [DRAW(0.0, 60.0), merge(0.0, DRAW(0.0, 20.0), ROLL(4) == 0)]; POTEMP = [DRAW(20.0, 120.0), DRAW(20.0, 90.0)]; POTSEAS = [1, 3]
    do I = 1, size(PRESVL, 2)
      PRESVL(:,I) = DRAW(0.03, 2.0)
    end do
    PRESVL(1,1) = real(ROLL(2)); PRESVL(2,1) = real(ROLL(2))
    CFIM_ON = ROLL(2) == 0; CFIM_DC = DRAW(1.0, 900.0)
    POTTYP = -7; POTPAB = 50.0; POTKIL = -7.0; POTVOL = -7.0; POTFSR = -7.0; POTRINT = -7.0; POTCONS = -7.0
    PFLAM = -7.0; CRBURN = 0.0; MOIS = -7.0; SCH = -7.0; FWIND = -7.0; BURNSEAS = -7
    open(newunit=JOSTND, file='listing.txt', status='replace')
    open(newunit=REPORT_UNIT, file='report.txt', status='replace')
    call ROUTINE(YEAR, MODEL, PRINTED)
    close(JOSTND)
    close(REPORT_UNIT)
    BITS = [NLOG, CALL_LOG(:NLOG), SEED, IPFPAS, BURNSEAS, POTTYP, transfer(POTPAB, [0]), transfer(POTKIL, [0]), &
            transfer(POTVOL, [0]), transfer(POTFSR, [0]), transfer(POTRINT, [0]), transfer(POTCONS, [0]), &
            transfer(PFLAM, [0]), transfer(MOIS, [0]), transfer([CRBURN, SCH, FWIND], [0])]
    TEXT = READ_BACK('report.txt') // '|' // READ_BACK('listing.txt')
  end subroutine RUN

  subroutine TORCH(ROUTINE, CASE, BITS)
    external :: ROUTINE
    integer, intent(in) :: CASE
    integer, allocatable, intent(out) :: BITS(:)
    real :: PRB(60), FLAMES(2), CHANCE(2), SCALE
    integer :: I, N
    SEED = 1000 + 7919 * CASE
    NLOG = 0
    N = ROLL(61)
    SCALE = merge(3.0, 0.05, ROLL(2) == 0)
    do I = 1, 60
      PRB(I) = merge(DRAW(900.0, 1100.0), DRAW(0.1, 20.0) * SCALE, ROLL(20) == 0)
      HT(I) = DRAW(1.0, merge(140.0, 12.0, ROLL(2) == 0)); ICR(I) = 5 + ROLL(86)
    end do
    FLAMES = [merge(0.0, DRAW(0.01, 40.0), ROLL(6) == 0), merge(0.0, DRAW(0.01, 40.0), ROLL(6) == 0)]
    CHANCE = -7.0
    call ROUTINE(1990 + ROLL(30), N, PRB, FLAMES(1), FLAMES(2), CHANCE(1), CHANCE(2))
    BITS = [NLOG, CALL_LOG(:NLOG), SEED, transfer(CHANCE, [0])]
  end subroutine TORCH

  subroutine COMPARE(OLD, OLD_TORCH, OLD_NPROB, VARIANT, METRIC)
    external :: OLD, OLD_TORCH, OLD_NPROB
    character(len=2), intent(in) :: VARIANT
    logical, intent(in) :: METRIC
    integer, allocatable :: OLD_BITS(:), NEW_BITS(:)
    character(len=:), allocatable :: OLD_TEXT, NEW_TEXT
    double precision :: Z, OLD_P(3), NEW_P(3)
    integer :: CASE
    logical :: SAME
    CFG_VARIANTCD = VARIANT; VARACD = VARIANT; CFG_LMETRICVAR = METRIC
    do CASE = 1, 800
      call RUN(OLD, CASE, OLD_BITS, OLD_TEXT)
      call RUN(FMPOFL_FAMILY, CASE, NEW_BITS, NEW_TEXT)
      if (index(NEW_TEXT, 'POTENTIAL FIRE REPORT') > 0) REPORTS = REPORTS + 1
      SAME = size(OLD_BITS) == size(NEW_BITS) .and. len(OLD_TEXT) == len(NEW_TEXT) .and. OLD_TEXT == NEW_TEXT
      if (SAME) SAME = all(OLD_BITS == NEW_BITS)
      call COUNT_RESULT(SAME, 'FMPOFL', CASE)
      call TORCH(OLD_TORCH, CASE, OLD_BITS)
      call TORCH(FMPOFL_FMPTRH_FAMILY, CASE, NEW_BITS)
      SAME = size(OLD_BITS) == size(NEW_BITS)
      if (SAME) SAME = all(OLD_BITS == NEW_BITS)
      call COUNT_RESULT(SAME, 'FMPTRH', CASE)
      Z = (CASE - 400) / 30.0d0
      call OLD_NPROB(Z, OLD_P(1), OLD_P(2), OLD_P(3))
      call FMPOFL_NPROB_FAMILY(Z, NEW_P(1), NEW_P(2), NEW_P(3))
      call COUNT_RESULT(all(transfer(OLD_P, [0]) == transfer(NEW_P, [0])), 'NPROB ', CASE)
    end do
  end subroutine COMPARE

  subroutine COUNT_RESULT(SAME, NAME, CASE)
    logical, intent(in) :: SAME
    character(len=6), intent(in) :: NAME
    integer, intent(in) :: CASE
    CALLS = CALLS + 1
    if (SAME) return
    FAILED = FAILED + 1
    if (FAILED < 10) print *, NAME, ' ', CFG_VARIANTCD, CASE, ': results differ'
  end subroutine COUNT_RESULT

end program CHECK_FMPOFL
"""
    return sources, driver


FIXTURES = """\
module VARCFG_MOD
  ! Fixture: the probe sets the selected variant directly.
  implicit none
  character(len=2) :: CFG_VARIANTCD = '  '
  integer :: CFG_MAXSP = 0, CFG_MAXPLT = 0, CFG_MAXTP1 = 0, CFG_MAXTRE = 0, CFG_NSPSPE = 0
  logical :: CFG_LMETRICVAR = .false.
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


def initializer_probe(family: str, tables, revision: str) -> tuple[list[str], str]:
    """Compare initialized state and sentinel values in unused slots."""
    sources = [git_show(revision, original) for _, original, _ in tables]
    uses = "\n".join(f"  use {family}_{t}_MOD, only: {family}_{t}" for t, _, _ in tables)
    calls = "\n".join(f"  call COMPARE({family}_{t}, '{v}')" for t, _, variants in tables for v in variants)
    if family == "ESBLKD":
        owners = """\
  use ESRANN_MOD, only: ESS0, ESSS
  use ESCOM2_MOD, only: CHAB, CPRE, DHAB, DPRE, FHAB, FPRE, SPEHAB, XPREP
  use ESHAP_MOD, only: JOREGT"""
        poison = """\
    JOREGT = UNSET
    ESS0 = -111.5D0
    ESSS = -112.5
    CHAB = -113.0; CPRE = -114.0; DHAB = -115.0; DPRE = -116.0
    FHAB = -117.0; FPRE = -118.0; SPEHAB = -119.0; XPREP = -120.0"""
        image = """\
    BITS = [JOREGT, transfer(ESS0, [0]), transfer(ESSS, 0), &
            transfer(CHAB, [0]), transfer(CPRE, [0]), transfer(DHAB, [0]), transfer(DPRE, [0]), &
            transfer(FHAB, [0]), transfer(FPRE, [0]), transfer(SPEHAB, [0]), transfer(XPREP, [0])]"""
    else:
        owners = "  use FMPROP_MOD, only: BIOGRP, FAPROP"
        poison = "    BIOGRP = UNSET\n    FAPROP = -999.25"
        image = "    BITS = [BIOGRP, transfer(FAPROP, [0])]"
    driver = f"""\
program CHECK_{family}
  use VARCFG_MOD, only: CFG_VARIANTCD
  use DISPATCH_MOD, only: UNBOUND_CALLS
{owners}
  use {family}_FAMILY_MOD, only: {family}_FAMILY
{uses}
  implicit none
  integer, parameter :: UNSET = -77
  integer :: COMPARED = 0, ELEMENTS = 0, FAILED = 0
  integer, allocatable :: BEFORE(:)

{calls}
  ! An unknown variant must leave the entire owner alone.
  CFG_VARIANTCD = '??'
  call POISON()
  BEFORE = IMAGE()
  call {family}_FAMILY()
  if (UNBOUND_CALLS /= 1 .or. any(IMAGE() /= BEFORE)) FAILED = FAILED + 1
  print '(a,i0,a,i0,a,i0)', '{family} variants ', COMPARED, &
       &' elements ', ELEMENTS, ' failures ', FAILED
  if (FAILED /= 0) error stop 1

contains

  subroutine POISON()
{poison}
  end subroutine POISON

  function IMAGE() result(BITS)
    integer, allocatable :: BITS(:)
{image}
  end function IMAGE

  subroutine COMPARE(OLD, VARIANT)
    external :: OLD
    character(len=2) :: VARIANT
    integer, allocatable :: ORIGINAL(:), MERGED(:)

    ! The sentinels distinguish untouched state from a write of zero.
    call POISON()
    call OLD()
    ORIGINAL = IMAGE()
    CFG_VARIANTCD = VARIANT
    call POISON()
    call {family}_FAMILY()
    MERGED = IMAGE()
    COMPARED = COMPARED + 1
    ELEMENTS = ELEMENTS + size(MERGED)
    if (any(MERGED /= ORIGINAL)) then
      print *, '{family} ', VARIANT, ': ', count(MERGED /= ORIGINAL), ' elements differ'
      FAILED = FAILED + 1
    end if
  end subroutine COMPARE

end program CHECK_{family}
"""
    return sources, driver


STATIC_CHECKS = {
    "ESNUTR": esnutr_static,
    "FMPOFL": fmpofl_static,
    "DISPLY": disply_static,
    "FMSOUT": fmsout_static,
    "FVSSTD": fvsstd_static,
    "CUTSTK": cutstk_static,
    "ESUCKR": esuckr_static,
    "FMCBA": fmcba_static,
    "CROWN": crown_static,
    "INITRE": initre_static,
    "FMVINIT": fmvinit_static,
    "ESIN": esin_static,
    "MISPRT": misprt_static,
    "BLKDAT": blkdat_static,
    "GRINIT": grinit_static,
    "ESSUBH": essubh_static,
    "FMFOUT": fmfout_static,
    "VARMRT": varmrt_static,
    "DBSFMPF": dbsfmpf_static,
    "ECOCLS": ecocls_static,
    "CUBRDS": cubrds_static,
    "FMBIOGRP": fmbiogrp_static,
    "FMCBLK": fmcblk_static,
    "ESBLKD": esblkd_static,
    "ESMSGS": esmsgs_static,
    "ESFIXH": esfixh_static,
    "ESGENT": esgent_static,
    "ESOUT": esout_static,
    "ESINIT": esinit_static,
    "CFTOPK": cftopk_static,
    "PVREF1": pvref1_static,
    "MISINT": misint_static,
    "FMCROWW": fmcroww_static,
    "MISTOE": mistoe_static,
    "SUMOUT": sumout_static,
    "MAICAL": maical_static,
    "ESPADV": espadv_static,
    "NBOLT": nbolt_static,
    "FMSFALL": fmsfall_static,
    "BFVOL": bfvol_static,
    "FMCROW": fmcrow_static,
}
PROBES = {
    "FORKOD": forkod_probe,
    "HABTYP": habtyp_probe,
    "SICHG": sichg_probe,
    "CFVOL": cfvol_probe,
    "VOLS": vols_probe,
    "LOGS": logs_probe,
    "FORMCL": formcl_probe,
    "ESNUTR": esnutr_probe,
    "FMPOFL": fmpofl_probe,
    "DISPLY": disply_probe,
    "FMSOUT": fmsout_probe,
    "FVSSTD": fvsstd_probe,
    "CUTSTK": cutstk_probe,
    "ESUCKR": esuckr_probe,
    "FMCBA": fmcba_probe,
    "CROWN": crown_probe,
    "FMVINIT": fmvinit_probe,
    "ESIN": esin_probe,
    "MISPRT": misprt_probe,
    "BLKDAT": blkdat_probe,
    "GRINIT": grinit_probe,
    "ESSUBH": essubh_probe,
    "FMFOUT": fmfout_probe,
    "VARMRT": varmrt_probe,
    "DBSFMPF": dbsfmpf_probe,
    "ECOCLS": ecocls_probe,
    "CUBRDS": cubrds_probe,
    "ESMSGS": esmsgs_probe,
    "ESFIXH": esfixh_probe,
    "ESGENT": esgent_probe,
    "ESOUT": esout_probe,
    "ESINIT": esinit_probe,
    "CFTOPK": cftopk_probe,
    "PVREF1": pvref1_probe,
    "MISINT": misint_probe,
    "FMCROWW": fmcroww_probe,
    "MISTOE": mistoe_probe,
    "SUMOUT": sumout_probe,
    "MAICAL": maical_probe,
    "ESPADV": espadv_probe,
    "NBOLT": nbolt_probe,
    "FMSFALL": fmsfall_probe,
    "BFVOL": bfvol_probe,
    "FMCROW": fmcrow_probe,
}
# Lines of the originals that no input reaches, with the reason. The gcov
# report must show exactly these lines unrun, so the list stays accurate.
GCOV_UNREACHABLE = {
    # HABTYP always sets a valid plant association in OP, PN and WC, and each
    # one has a cover species.
    "FMCBA": {"call DEFAULT_COVER(16,MISSING,'DOUGLAS-FIR')": 1},
    # The aggregate class is positive only if a species class already
    # printed a row. At that point LFIRST is false.
    "FMFOUT": {
        "if (METRIC_UNITS) then": 1,
        "write (JROUT,340) IDMRT,IYR,'ALL',ALLINE,&": 2,
        "&TOTBAK(KSP)*FT2pACRtoM2pHA,&": 1,
        "&INT(TOTVOLK(KSP)*FT3pACRtoM3pHA)": 1,
        "&TOTBAK(KSP),INT(TOTVOLK(KSP))": 1,
        "LFIRST = .false.": 1,
    },
    # D is capped at 40 before these tests (label 299), and in that section
    # D >= DCTLOW makes the pinyon and juniper branch biomass positive.
    "FMCROWW": {"P1 = 0.125": 2, "P2 = 0.183": 2, "P3 = 0.361": 2, "DBR2 = TEMP": 2},
    # The pulpwood section repeats the D < DBHMIN test that already left
    # the routine at label 100.
    "NBOLT": {"IHT1 = 0": 1, "IHT2 = 0": 1, "go to 100": 1},
}
# Include files a probe needs besides PRGPRM.f90; copied, not compiled.
PROBE_INCLUDES = {
    "VOLS": ("volume/NVEL/wdbkwtdata.inc",),
    "FMSOUT": ("fire/base/common/FMPARM.f90",),
    "FMPOFL": ("fire/base/common/FMPARM.f90",),
    "FMCBA": ("fire/base/common/FMPARM.f90",),
    "FMVINIT": ("fire/base/common/FMPARM.f90",),
    "FMFOUT": ("fire/base/common/FMPARM.f90",),
    "FMSFALL": ("fire/base/common/FMPARM.f90",),
    "FMCROW": ("fire/base/common/FMPARM.f90",),
}
FIRE_PROPERTIES = ("base/native_extents_mod.f90", "fire/base/fmprop_mod.f90")
PROBE_DEPENDENCIES = {
    "FORKOD": ("base/native_extents_mod.f90", "base/contrl_mod.f90", "base/plot_mod.f90"),
    "HABTYP": (
        "base/native_extents_mod.f90",
        "base/contrl_mod.f90",
        "base/plot_mod.f90",
        "base/varcom_mod.f90",
        "base/upcase_mod.f90",
        "base/hbdecd_mod.f90",
        "cr/crdecd_mod.f90",
    ),
    "SICHG": ("base/native_extents_mod.f90", "base/contrl_mod.f90"),
    "CFVOL": (
        "base/native_extents_mod.f90",
        "base/contrl_mod.f90",
        "base/plot_mod.f90",
        "base/coeffs_mod.f90",
        "base/volstd_mod.f90",
        "base/behprm_mod.f90",
        "base/behre_mod.f90",
    ),
    "VOLS": (
        "base/native_extents_mod.f90",
        "base/contrl_mod.f90",
        "base/plot_mod.f90",
        "base/coeffs_mod.f90",
        "base/volstd_mod.f90",
        "base/arrays_mod.f90",
        "base/outcom_mod.f90",
        "vorganon/organon_mod.f90",
        "base/algslp_mod.f90",
    ),
    "LOGS": ("base/native_extents_mod.f90", "base/contrl_mod.f90"),
    "FORMCL": ("base/native_extents_mod.f90", "base/contrl_mod.f90"),
    "DISPLY": (
        "base/arrays_mod.f90",
        "base/contrl_mod.f90",
        "econ/econ_mod.f90",
        "base/metric_mod.f90",
        "base/outcom_mod.f90",
        "base/plot_mod.f90",
        "base/screen_mod.f90",
        "base/sumtab_mod.f90",
        "base/units_mod.f90",
    ),
    "FMSOUT": ("base/contrl_mod.f90", "fire/base/fmcom_mod.f90", "fire/base/fmfcom_mod.f90"),
    "ESNUTR": (
        "base/arrays_mod.f90",
        "base/contrl_mod.f90",
        "base/eshap_mod.f90",
        "base/outcom_mod.f90",
        "base/plot_mod.f90",
    ),
    "FMPOFL": (
        "base/algslp_mod.f90",
        "base/arrays_mod.f90",
        "base/contrl_mod.f90",
        "base/metric_mod.f90",
        "base/plot_mod.f90",
        "base/rdpsrt_mod.f90",
        "fire/base/fmcom_mod.f90",
        "fire/base/fmfcom_mod.f90",
    ),
    "FVSSTD": (
        "base/arrays_mod.f90",
        "base/contrl_mod.f90",
        "base/fvsstd_state_mod.f90",
        "base/htcal_mod.f90",
        "base/istlnb_mod.f90",
        "base/metric_mod.f90",
        "base/plot_mod.f90",
        "base/stdstk_mod.f90",
        "base/varcom_mod.f90",
        "base/workcm_mod.f90",
    ),
    "CUTSTK": ("base/native_extents_mod.f90", "base/arrays_mod.f90", "base/plot_mod.f90", "base/contrl_mod.f90"),
    "ESUCKR": (
        "base/native_extents_mod.f90",
        "base/metric_mod.f90",
        "base/arrays_mod.f90",
        "base/contrl_mod.f90",
        "base/escomn_mod.f90",
        "base/eshap_mod.f90",
        "base/eshoot_mod.f90",
        "base/estree_mod.f90",
        "base/plot_mod.f90",
        "base/stdstk_mod.f90",
        "base/varcom_mod.f90",
    ),
    "FMCBA": (
        "base/native_extents_mod.f90",
        "base/algslp_mod.f90",
        "base/arrays_mod.f90",
        "base/cicom_mod.f90",
        "base/contrl_mod.f90",
        "base/emcom_mod.f90",
        "base/plot_mod.f90",
        "base/rdpsrt_mod.f90",
        "fire/base/fmcom_mod.f90",
        "fire/base/fmfcom_mod.f90",
        "fire/base/fmsnft_mod.f90",
        "fire/ls/fmlsft_mod.f90",
        "fire/ne/fmneft_mod.f90",
    ),
    "CROWN": (
        "base/native_extents_mod.f90",
        "base/arrays_mod.f90",
        "base/bachlo_mod.f90",
        "base/calcom_mod.f90",
        "base/coeffs_mod.f90",
        "base/contrl_mod.f90",
        "base/outcom_mod.f90",
        "base/pden_mod.f90",
        "base/plot_mod.f90",
        "base/varcom_mod.f90",
        "vorganon/organon_mod.f90",
    ),
    "FMVINIT": (
        "base/native_extents_mod.f90",
        "base/contrl_mod.f90",
        "fire/base/fmcom_mod.f90",
        "fire/base/fmfcom_mod.f90",
        "fire/base/fmspecies_mod.f90",
    ),
    "ESIN": (
        "base/metric_mod.f90",
        "base/eshap_mod.f90",
        "base/eshap2_mod.f90",
        "base/eswsbw_mod.f90",
        "base/escomn_mod.f90",
        "base/plot_mod.f90",
        "base/contrl_mod.f90",
        "base/fndkey_mod.f90",
    ),
    "MISPRT": (
        "base/native_extents_mod.f90",
        "base/metric_mod.f90",
        "base/arrays_mod.f90",
        "base/contrl_mod.f90",
        "base/plot_mod.f90",
        "mistoe/miscom_mod.f90",
        "canada/newmist/dmcom_mod.f90",
        "mistoe/misclass_mod.f90",
    ),
    "BLKDAT": (
        "base/native_extents_mod.f90",
        "base/native_species_mod.f90",
        "canada/bc/bcplot_mod.f90",
        "base/cicom_mod.f90",
        "base/coeffs_mod.f90",
        "kt/bratio_kt_mod.f90",
        "base/contrl_mod.f90",
        "econ/econ_mod.f90",
        "base/escomn_mod.f90",
        "base/fvsstd_state_mod.f90",
        "base/ggcom_mod.f90",
        "base/htcal_mod.f90",
        "base/kotcom_mod.f90",
        "base/pden_mod.f90",
        "base/plot_mod.f90",
        "base/rann_mod.f90",
        "base/screen_mod.f90",
        "base/varcom_mod.f90",
    ),
    "GRINIT": (
        "base/native_extents_mod.f90",
        "base/metric_mod.f90",
        "base/sumtab_mod.f90",
        "econ/econ_mod.f90",
        "base/cwdcom_mod.f90",
        "base/calcom_mod.f90",
        "base/coeffs_mod.f90",
        "base/htcal_mod.f90",
        "base/multcm_mod.f90",
        "base/varcom_mod.f90",
        "base/volstd_mod.f90",
        "base/workcm_mod.f90",
        "base/opcom_mod.f90",
        "base/plot_mod.f90",
        "base/contrl_mod.f90",
        "canada/bc/bcplot_mod.f90",
        "base/cicom_mod.f90",
        "base/ggcom_mod.f90",
        "vorganon/organon_mod.f90",
        "base/sncom_mod.f90",
        "base/twigcom_mod.f90",
    ),
    "ESSUBH": ("base/native_extents_mod.f90", "base/escomn_mod.f90", "base/contrl_mod.f90"),
    "FMFOUT": (
        "base/native_extents_mod.f90",
        "base/metric_mod.f90",
        "fire/base/fmcom_mod.f90",
        "fire/base/fmfcom_mod.f90",
        "base/arrays_mod.f90",
        "base/plot_mod.f90",
        "base/contrl_mod.f90",
    ),
    "VARMRT": (
        "base/native_extents_mod.f90",
        "base/arrays_mod.f90",
        "base/contrl_mod.f90",
        "base/plot_mod.f90",
        "vbase/mortalloc_mod.f90",
    ),
    "DBSFMPF": (
        "dbsqlite/db_state_mod.f90",
        "dbsqlite/db_text_mod.f90",
        "base/contrl_mod.f90",
        "vdbsqlite/dbsfmpfbind_mod.f90",
    ),
    "CUBRDS": ("base/native_extents_mod.f90", "base/volstd_mod.f90"),
    "FMBIOGRP": FIRE_PROPERTIES,
    "FMCBLK": FIRE_PROPERTIES,
    "ESBLKD": ("base/escom2_mod.f90", "base/eshap_mod.f90", "estb/esrann_mod.f90"),
    "ESFIXH": ("base/native_extents_mod.f90",),
    "PVREF1": ("base/plot_mod.f90",),
    "MISINT": ("base/native_extents_mod.f90", "base/contrl_mod.f90", "mistoe/miscom_mod.f90"),
    "FMCROWW": ("base/algslp_mod.f90",),
    "CFTOPK": ("base/native_extents_mod.f90", "base/coeffs_mod.f90", "base/contrl_mod.f90",
               "base/behprm_mod.f90", "base/behre_mod.f90", "kt/ktfctr_mod.f90"),
    "ESOUT": ("base/istlnb_mod.f90", "base/eshap_mod.f90", "base/contrl_mod.f90"),
    "ESINIT": ("base/native_extents_mod.f90", "base/eshap_mod.f90", "base/eshap2_mod.f90",
               "base/eswsbw_mod.f90", "base/contrl_mod.f90", "estb/esrann_mod.f90"),
    "ESGENT": ("base/native_extents_mod.f90", "base/arrays_mod.f90", "base/contrl_mod.f90", "base/escomn_mod.f90"),
    "MISTOE": ("base/native_extents_mod.f90", "base/contrl_mod.f90", "base/arrays_mod.f90", "base/plot_mod.f90", "mistoe/miscom_mod.f90", "canada/newmist/dmcom_mod.f90", "canada/newmist/dmmdmr_mod.f90",),
    "SUMOUT": ("base/sumtab_mod.f90", "base/contrl_mod.f90", "base/metric_mod.f90", "base/istlnb_mod.f90"),
    "MAICAL": ("base/native_extents_mod.f90", "base/plot_mod.f90", "base/contrl_mod.f90"),
    "ESPADV": ("base/escomn_mod.f90", "base/escom2_mod.f90", "base/eshap_mod.f90", "base/pden_mod.f90", "base/plot_mod.f90",),
    "NBOLT": ("base/native_extents_mod.f90", "base/plot_mod.f90",),
    "FMSFALL": ("base/native_extents_mod.f90", "base/contrl_mod.f90", "base/algslp_mod.f90", "fire/base/fmcom_mod.f90",),
    "BFVOL": ("base/native_extents_mod.f90", "base/volstd_mod.f90", "base/plot_mod.f90", "base/contrl_mod.f90",),
    "FMCROW": ("base/native_extents_mod.f90", "fire/base/fmcom_mod.f90", "base/arrays_mod.f90", "base/plot_mod.f90", "base/contrl_mod.f90",),
}


def gcov_command() -> str:
    """The gcov of the GCC that gfortran belongs to (macOS's gcov is LLVM's)."""
    major = subprocess.check_output(["gfortran", "-dumpversion"], text=True).strip().split(".")[0]
    versioned = f"gcov-{major}"
    return versioned if subprocess.run(["which", versioned], capture_output=True).returncode == 0 else "gcov"


# Dependencies that the probe takes from the pre-merge revision. FMVINIT's
# originals call LOAD_FIRE_SPECIES_ROW, which DOR10 removed.
FROZEN_DEPENDENCIES = {"fire/base/fmspecies_mod.f90"}


def run_probe(family: str, tables, revision: str, work: Path) -> list[str]:
    errors = []
    probe = work / family.lower()
    probe.mkdir()
    (probe / "PRGPRM.f90").write_text((ROOT / "common/PRGPRM.f90").read_text())
    for include in PROBE_INCLUDES.get(family, ()):
        (probe / Path(include).name).write_text((ROOT / include).read_text())
    if family in PROBES:
        originals, driver = PROBES[family](tables, revision, work)
    else:
        originals, driver = initializer_probe(family, tables, revision)
    (probe / "fixtures.f90").write_text(FIXTURES)
    order = ["fixtures.f90"]
    for name in PROBE_DEPENDENCIES.get(family, ()):
        frozen = name in FROZEN_DEPENDENCIES
        (probe / Path(name).name).write_text(git_show(revision, name) if frozen else (ROOT / name).read_text())
        order.append(Path(name).name)
    for index, text in enumerate(originals):
        (probe / f"original_{index}.f90").write_text(text)
        order.append(f"original_{index}.f90")
    family_text = (ROOT / FAMILIES[family][0]).read_text()
    if family in ("CROWN", "ECOCLS", "PVREF1"):
        # The probe reads the private tables, or resets CROWN's CRNMULT
        # settings: export them in the probe's copy only. The line count is
        # unchanged, so gcov lines match the source.
        family_text = family_text.replace("\n  private\n", "\n  public\n", 1)
    if family == "ESOUT":
        family_text = esout_test_io(family_text)
    if family == "ESINIT":
        family_text = esinit_test_io(family_text)
    family_name = Path(FAMILIES[family][0]).name
    (probe / family_name).write_text(family_text)
    (probe / "driver.f90").write_text(driver)
    order += [family_name, "driver.f90"]
    for setting, flags in FLAGS.items():
        build = probe / setting
        build.mkdir()
        command = ["gfortran", "-g", "-fbacktrace", "-cpp", f"-I{probe}", f"-J{build}"]
        objects = []
        for name in order:
            obj = build / (Path(name).stem + ".o")
            # Coverage is required for the merged routine. Some of its
            # dependencies still have ENTRY groups that gcov cannot instrument.
            options = [flag for flag in flags if flag != "--coverage" or name == family_name]
            compiled = subprocess.run([*command, *options, "-c", str(probe / name), "-o", str(obj)], cwd=build,
                                      capture_output=True, text=True)
            if compiled.returncode != 0:
                raise SystemExit(f"{family}: {name} did not compile at {setting}:\n{compiled.stderr}")
            objects.append(str(obj))
        subprocess.run([*command, *flags, *objects, "-o", str(build / "check")], check=True, cwd=build)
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
            unreachable = GCOV_UNREACHABLE.get(family, {})
            if unreachable:
                texts = [l.split(":", 2)[2].strip() for l in missed]
                if {t: texts.count(t) for t in texts} == unreachable:
                    print(f"  {family} coverage: {len(missed)} lines unreachable in the originals, as declared")
                    missed = []
            executed = [l for l in report if l.split(":", 1)[0].strip().rstrip("*").isdigit()]
            print(f"  {family} coverage: {len(executed)} executable lines run, {len(missed)} not run")
            if missed:
                errors.append(f"{family}: lines not run under the direct check:\n" + "\n".join(missed))
    return errors


# Compared inside a live library, not by a static check and a probe.
LIVE_READERS = ("FMIN", "DBSSTANDIN", "MISIN", "MISIN0")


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
            if family in LIVE_READERS:
                print(f"{family}: callers {'PASS' if not found else 'FAIL'}; check_reader_families.py compares the code")
                errors += found
                continue
            title = "callers"
            if family in STATIC_CHECKS:
                title = "transcription and folding"
                found += STATIC_CHECKS[family](tables, revision, work)
            print(f"{family}: {len(tables)} tables for {sum(len(t[2]) for t in tables)} variants; "
                  f"{title} {'PASS' if not found else 'FAIL'}")
            if not args.static_only:
                if family == "INITRE":
                    print("  INITRE direct probe uses the live library: check_initre_family.py")
                else:
                    found += run_probe(family, tables, revision, work)
            errors += found
    for error in errors:
        print("ERROR:", error)
    print("PASS" if not errors else f"FAIL ({len(errors)})")
    sys.exit(1 if errors else 0)


if __name__ == "__main__":
    main()
