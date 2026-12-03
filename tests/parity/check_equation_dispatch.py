"""Check per-variant dispatch: MOD12 + SP10 (equations), SP11 + MOD14 (fire),
SP08 + MOD14 (stubbed extensions), SP09 + MOD14 (establishment) and SP12
(remaining collisions), and the whole-file moves of MOD14 (stub-only
extensions) and MOD13 (core orchestration and restart).

Each batch moved every implementation of some colliding families into its
own module and put one dispatcher per family in dispatch/. For an
implementation file `dir/name.f90` that defined NAME (and perhaps ENTRY
points), module NAME_TAG_MOD in `dir/name_tag_mod.f90` now holds its units,
with NAME renamed NAME_TAG and each ENTRY E renamed E_TAG (TAG is SP02's
proposed suffix). Module `HOST_MOD` in `dispatch/host_mod.f90` gives callers a
checked interface for every name of the family group; it calls through a
procedure pointer that the variant's BINDIMPL routine, called first by BLKINIT
when the program or library is loaded, binds to that variant's
implementation. Names whose implementations have different argument lists are
generic interfaces with one specific per argument list. Files of the family
without a name collision moved whole into modules by the MOD10/MOD11 method.

--task selects the task. MOD12, SP11, SP08, SP09, MOD14 and SP12 compare the
commit that completed them (--candidate, default MOD12_DONE, SP11_DONE,
SP08_DONE, SP09_DONE, MOD14_DONE or SP12_DONE) with the commit before them
(PRE_MOD12, PRE_SP11, PRE_SP08, PRE_SP09, PRE_MOD14, PRE_SP12); MOD13, the
default, compares the working tree with the commit before it (PRE_MOD13).
MOD14 and MOD13 dispatch nothing: they only move files whole, so their
compiler controls have no dispatcher or unbound control. MOD13 also requires
the !DEC$ export attributes to be on the external wrappers only
(MOD13_DEC_MOVES).
SP12's hosts VARVOL (ON) and FVSVOL (U.S.) keep their names, like SP08's stub
hosts; ON's thirteen-argument NATCRS is dispatched under its own name,
NATCRS_ARGS13; BC's copy of NVEL's voleqdef.f90 is renamed NAME_BC (calls
among its units too) and only VOLEQDEF is dispatched, with no legacy external,
the other variants binding the NVEL adapter VOLEQDEF_NVEL. In SP08 each
stubbed extension has one dispatcher, named after its stub's host routine
(SP08_HOSTS); the stub file's host keeps its name in module HOST_STUB_MOD and
its ENTRY points are the NAME_STUB implementations, compared with the frozen
stub plus the reviewed edits that give each one the real routine's argument
declarations (bug 81). In SP09 twelve names have different argument lists,
most of them AK's against the other full establishment variants, so they are
generic interfaces like MOD12's. The check requires:

* each implementation module to hold the frozen units, indented by two
  columns, changed only by the renamed SUBROUTINE/FUNCTION/ENTRY/END lines
  (a renamed function keeps its result variable with RESULT), imports of the
  dispatchers and moved modules, and removed declarations or interface blocks
  of moved names; units and ENTRY points that are not dispatched keep their
  names and an external wrapper in the legacy file;
* each dispatcher to forward every dummy, in order, to its bound pointer and
  to declare the frozen dummy arguments, and `dispatch/host_ext.f90` to keep
  an external wrapper with the legacy name, arguments and types for every
  name that is not generic (a separate file, so that no file uses a module
  it defines);
* each variant's BINDIMPL routine to bind exactly the implementations its
  frozen manifest selected, once each;
* each manifest to be the frozen one with the moved files replaced by their
  modules plus the dispatcher and binder files;
* no other definition of a dispatched name, and every caller importing it
  (DEFERRED lists the callers whose call the checked interface rejects);
* every other changed source to hold only imports, removed declarations and
  the edits in REVIEWED; for SP11, the three FMBIOGRP includes to be the
  FMBIOGRP_XX initializers that BLKINIT calls, with the same assignment.

Compiler controls then use the .mod files of a built tree: for every
dispatched name, a call with one argument too many and, where it has
arguments, a call whose arguments all have the wrong type, are rejected
through the dispatcher, while a name with a legacy external still accepts
both; binding a procedure with a different interface is rejected; and a
dispatcher called before anything is bound stops with a message.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor
import difflib
from functools import lru_cache
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from check_module_moves import (DECL, END_UNIT, TYPE_DECL, code_part, dummy_types,  # noqa: E402
                                only_names, split_top, statements, strip_names, units, wrong_literal)
from module_inventory import implementation_tag  # noqa: E402
from prepare_builds import copy_working_tree  # noqa: E402

# ---------------------------------------------------------------- MOD12 + SP10
# Last commit before MOD12 + SP10; its sources are the oracle for every batch.
PRE_MOD12 = "a30adfc43070934f043e0110d075628b4fdcf1eb"
# The commit that completed MOD12 + SP10; its sources are what --task MOD12 checks.
MOD12_DONE = "e6e1b61f7d02b071384feb90460e14ac1c06c3c5"

# Dispatched family names by batch (a group's ENTRY names are listed too).
MOD12_BATCHES = {
    "MOD12a": ("BADIST", "BRATIO", "CFTOPK", "CUTSTK", "AUTSTK", "CLSSTK", "CWCALC", "DBSFMPF",
               "DGBND", "DUNN", "GETDUNN", "ECOCLS", "FORKOD", "FORMCL", "GRINIT", "MAICAL", "NBOLT",
               "R6CRWD", "SMDGF", "SPCTRN"),
    "MOD12b": ("BALMOD", "DBSSUMRY", "DBSSUMRY2", "DUBSCR", "FNDAG", "HTCALC", "LOGS", "PVREF1", "PVREF4",
               "SICHG", "VARMRT"),
    "MOD12c": ("BFVOL", "CCFCAL", "CFVOL", "CROWN", "CRCONS", "FINDAG", "FVSSTD", "HABTYP", "MORTS",
               "MORCON", "SUMOUT"),
    "MOD12d": ("DBSSTANDIN", "DISPLY", "HTGF", "HTCONS", "SITSET", "SMHTGF"),
    "MOD12e": ("INITRE", "RCON"),
}

# SP10's colliding names that this task does not dispatch, with the reason.
MOD12_NOT_DISPATCHED = {
    "BLKINIT": "the binding point itself: each variant's load-time initializer binds the dispatchers; "
               "SP15 selects it per default",
    **{name: "NVEL boundary: US variants link NVEL's voleqdef.f90 and BC an older copy "
             "(volume/voleqdef.f90); SP12 links NVEL into BC with the Canadian volume code"
       for name in ("VOLEQDEF", "GETVARIANT", "FIAVOLEQDEF", "R1_EQN", "R2_EQN", "R3_EQN", "R4_EQN",
                    "R5_EQN", "R6_EQN", "R7_EQN", "R8_BEQN", "R8_CEQN", "R9_EQN", "R10_EQN",
                    "R5_PNWEQN", "R6_PNWEQN")},
    **{name: "ENTRY of ON's VARVOL, blocked by bug 75; SP12 gives ON's 13-argument NATCRS its own name"
       for name in ("NATCRS", "OCFVOL", "OBFVOL", "GETEQN")},
}

# Equation-family files with no name collision, moved whole into modules by
# the MOD10/MOD11 method: `dir/name.f90` -> module MAIN_MOD in
# `dir/main_mod.f90`, MAIN being the file's first procedure (so the 22
# per-variant cubrds.f90 files give unique CUBRDS_XX_MOD modules); the legacy
# file keeps one external wrapper per procedure and ENTRY.
MOD12_WHOLE_FILES = {
    "MOD12f": ("ak/cubrds.f90", "ak/seamrt.f90", "bm/bmtmrt.f90", "bm/cubrds.f90", "ca/cubrds.f90",
               "ca/pvref5.f90", "canada/bc/becset.f90", "canada/bc/log.f90", "canada/bc/min.f90",
               "canada/bc/natcrz.f90", "canada/on/cubrds.f90", "canada/on/htont.f90",
               "canada/on/onsthg.f90", "canada/on/rgnthw.f90", "canada/on/rgntsw.f90",
               "canada/on/volont.f90", "ci/cubrds.f90", "cr/crdecd.f90", "cr/cubrds.f90",
               "cr/gemcr.f90", "cr/gemdg.f90", "cr/gemht.f90", "cr/pvref2.f90", "cr/pvref3.f90",
               "cs/cubrds.f90", "ec/cubrds.f90", "em/cubrds.f90", "em/pothtg.f90",
               "fiavbc/nvb_region_check.f90", "fiavbc/nvbeqdef.f90", "ie/cubrds.f90", "kt/cubrds.f90",
               "kt/ktfctr.f90", "kt/smhtrg.f90", "ls/cubrds.f90", "ls/gvrvol.f90", "ls/pvref9.f90",
               "nc/cubrds.f90", "nc/htgr5.f90", "nc/nwcmrt.f90", "ne/cubrds.f90", "sn/cubrds.f90",
               "so/adjmai.f90", "so/avht40.f90", "so/cubrds.f90", "so/scomrt.f90", "tt/cubrds.f90",
               "tt/ttmrt.f90", "ut/cubrds.f90", "ut/dgfasp.f90", "ut/utmrt.f90",
               "volume/fvsbrucedemars.f90", "volume/fvshannbare.f90", "volume/fvsoldfst.f90",
               "volume/fvsoldgro.f90", "volume/fvsoldsec.f90", "volume/fvssierralog.f90",
               "vvolume/twigbf.f90", "vvolume/twigcf.f90", "vwc/smhgdg.f90", "vws/r5crwd.f90",
               "wc/cubrds.f90", "ws/cubrds.f90",
               # Shared leaf helpers MOD10 left for MOD12.
               "base/rxdibs.f90", "vbase/dgfeqs.f90"),
}

# Calls in shared files, in branches guarded by the compile-time variant code,
# to a moved procedure that only some of the file's variants link. Importing
# it would need its module in every build, so the call stays on the legacy
# external until SP14 compiles every module everywhere.
MOD12_LEFT_EXTERNAL = {
    ("vbase/cratet.f90", "AVHT40"), ("vbase/cratet.f90", "HTONT"), ("vbase/cratet.f90", "SMHTRG"),
    ("vbase/dgdriv.f90", "SEIMORT"), ("vbase/dgf.f90", "SEILTDG"), ("vbase/dgf.f90", "DGFASP"),
    ("vbase/dgf.f90", "GEMDG"), ("vbase/morts_vbase_mod.f90", "BMTMRT"),
    ("vbase/morts_vbase_mod.f90", "NWCMRT"), ("vbase/morts_vbase_mod.f90", "SCOMRT"),
    ("vbase/morts_vbase_mod.f90", "TTMRT"), ("vbase/morts_vbase_mod.f90", "UTMRT"),
    ("vbase/regent.f90", "SEISTHG"), ("vbase/regent.f90", "HTGR5"), ("vbase/regent.f90", "SMHGDG"),
    ("vbase/dgf.f90", "DGFCOA"), ("vbase/dgf.f90", "DGFCOB"), ("vbase/dgf.f90", "DGFJUN"),
    ("vbase/dgf.f90", "DGFRA"), ("vbase/dgf.f90", "DGFRWGS"), ("vbase/dgf.f90", "RWGSDG"),
}

# Callers left on the legacy external because the checked interface rejects
# their call (FOUND_BUGS.md); each stays deferred until its bug is fixed.
MOD12_DEFERRED = {
    ("base/cutqfa.f90", "CLSSTK"): "bug 78: integer 0 passed for the real lower height limit HL",
    ("ie/bfvol_ie_mod.f90", "RXDIBS"): "bug 79: RXDIBS's integer NUMLOG received as a REAL",
}

# Edits outside the moved files that are not import/declaration edits, reviewed
# by hand: (path, frozen line, new line); None stands for an inserted or
# deleted line. BLKINIT's edits in the 24 blkdat.f90 files are generated below.
MOD12_REVIEWED = {
    # CWCALC's API boundary interface gave way to its dispatcher (MOD12a).
    "base/fvs_api_links_mod.f90": [
        ("  public :: CWCALC, MISPUTZ, SPESRT, OPADD, OPINCR", "  public :: MISPUTZ, SPESRT, OPADD, OPINCR"),
        ("    subroutine CWCALC(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)", None),
        ("      integer :: ISPC,IICR,IWHO,JOSTND", None), ("      real    :: P,D,H,CR,CW", None),
        ("    end subroutine CWCALC", None), ("", None),
    ],
    "base/apisubs.f90": [("  use FVS_API_LINKS_MOD, only: CWCALC, MISPUTZ, SPESRT",
                          "  use FVS_API_LINKS_MOD, only: MISPUTZ, SPESRT")],
    # Comments that described the local interface blocks the generic
    # dispatchers replaced (MOD12b).
    "vbase/htgf_ls.f90": [("    ! FORM. THE LOCAL INTERFACE KEEPS THAT EXTERNAL CONTRACT EXPLICIT.",
                           "    ! FORM. BALMOD_MOD'S GENERIC INTERFACE CHECKS THIS CALL AGAINST IT.")],
    "vbase/morts.f90": [("    ! ON'S PUBLIC VARMRT TAKES DQ10 AS A FOURTH ARGUMENT. THIS LOCAL",
                         "    ! ON'S PUBLIC VARMRT TAKES DQ10 AS A FOURTH ARGUMENT. VARMRT_MOD'S"),
                        ("    ! INTERFACE KEEPS ITS CONTRACT DISTINCT FROM MORSDI'S VARMRT CALLS.",
                         "    ! GENERIC INTERFACE KEEPS ITS CONTRACT DISTINCT FROM MORSDI'S CALLS.")],
}

# ---------------------------------------------------------------- SP11 + MOD14 (fire)
# Last commit before SP11 + MOD14; its sources are the oracle for every batch.
PRE_SP11 = MOD12_DONE

SP11_BATCHES = {
    "SP11a": ("FMCBA", "SNGCOE", "PNFGS", "PNWET", "FMCONS", "FMFOUT", "FMSFALL", "FMVINIT"),
    "SP11b": ("FMCROWW", "FMSVOL", "FMSVL2", "FMCFMD", "FMCROW", "FMIN", "FMKEY", "FMKEYDMP", "FMKEYRDR",
              "FMSOUT", "FMPOFL", "FMPOFL_FMPTRH", "FMPOFL_NPROB"),
}
# Every SP11 fire family is dispatched.
SP11_NOT_DISPATCHED: dict[str, str] = {}

# Fire files without a name collision, moved whole into modules: the 22
# former FMCBLK BLOCK DATA initializers (MOD14a) and the shared fire routines
# (MOD14b).
SP11_WHOLE_FILES = {
    "MOD14a": ("canada/fire/on/fmcblk.f90",) + tuple(
        f"fire/{d}/fmcblk.f90" for d in ("ak", "base", "bm", "ca", "ci", "cr", "cs", "ec", "em", "ls", "nc",
                                         "ne", "op", "pn", "sn", "so", "tt", "ut", "wc", "ws")),
    "MOD14b": ("fire/base/findjss.f90", "fire/base/findmod.f90", "fire/base/fmbrkt.f90",
               "fire/base/fmcadd.f90", "fire/base/fmcbio.f90", "fire/base/fmcfir.f90",
               "fire/base/fmchkfwt.f90", "fire/base/fmchrvout.f90", "fire/base/fmcmpr.f90",
               "fire/base/fmcrbout.f90", "fire/base/fmcwd.f90", "fire/base/fmdout.f90", "fire/base/fmdyn.f90",
               "fire/base/fmevmon.f90", "fire/base/fmfint.f90", "fire/base/fmgfmv.f90", "fire/base/fmhide.f90",
               "fire/base/fminit.f90", "fire/base/fmkill.f90", "fire/base/fmmain.f90",
               "fire/base/fmmodsel.f90", "fire/base/fmmois.f90", "fire/base/fmoldc.f90",
               "fire/base/fmphotocode.f90", "fire/base/fmphotoval.f90", "fire/base/fmprun.f90",
               "fire/base/fmsadd.f90", "fire/base/fmsalv.f90", "fire/base/fmscro.f90", "fire/base/fmscut.f90",
               "fire/base/fmsdit.f90", "fire/base/fmsnft.f90", "fire/base/fmssee.f90", "fire/base/fmssum.f90",
               "fire/base/fmsvfl.f90", "fire/base/fmsvout.f90", "fire/base/fmsvsync.f90",
               "fire/base/fmsvtobj.f90", "fire/base/fmsvtree.f90", "fire/base/fmtdel.f90",
               "fire/base/fmtret.f90", "fire/base/fmtrip.f90", "fire/base/fmusrfm.f90", "fire/ls/fmlsft.f90",
               "fire/ne/fmneft.f90", "fire/vbase/fmburn.f90", "fire/vbase/fmcfmd2.f90",
               "fire/vbase/fmcrowe.f90", "fire/vbase/fmeff.f90", "fire/vbase/fmpocr.f90",
               "fire/vbase/fmr6fall.f90", "fire/vbase/fmr6htls.f90", "fire/vbase/fmr6sdcy.f90",
               "fire/vbase/fmsnag.f90", "fire/vbase/fmsngdk.f90", "fire/vbase/fmsnght.f90",
               "fire/vbase/fmsoilheat.f90", "fire/ws/cwhr.f90", "fire/ws/fmshrub.f90"),
}
SP11_LEFT_EXTERNAL: set[tuple[str, str]] = set()
SP11_DEFERRED: dict[tuple[str, str], str] = {}

# FMCBLK_BASE no longer includes the per-variant FMBIOGRP fragment; each of
# BC, IE and KT has an FMBIOGRP_XX initializer that its BLKINIT calls.
FMBIOGRP = {"bc": "canada/fire/bc", "ie": "fire/ie", "kt": "fire/kt"}
SP11_REVIEWED = {
    "fire/base/fmcblk.f90": [
        ("  !  THE MANIFEST SELECTS ONE NATIVE BIOMASS-MAPPING INCLUDE; THIS DOES",
         "  !  EACH VARIANT'S BLKINIT THEN SETS ITS NATIVE BIOGRP BY CALLING"),
        ("  !  NOT CHANGE THE FMPROP COMMON-BLOCK LAYOUT OR REQUIRE A RUNTIME INIT.",
         "  !  FMBIOGRP_BC, FMBIOGRP_IE OR FMBIOGRP_KT (SP11 + MOD14)."),
        ("  include 'FMBIOGRP.f90'",
         "  !     (BIOGRP ITSELF IS SET BY THE VARIANT'S FMBIOGRP_XX ROUTINE.)"),
    ],
}

# The commit that completed SP11 + MOD14; its sources are what --task SP11 checks.
SP11_DONE = "dca1cc911396043057dc537cbce108e0c046100c"

# ---------------------------------------------------------------- SP08 + MOD14 (stubbed extensions)
# Last commit before SP08 + MOD14; its sources are the oracle for every batch.
PRE_SP08 = SP11_DONE

# One batch per extension. A variant that links the extension binds its real
# routines; one that linked the stub library (base/ex*.f90, fire/base/ex*.f90)
# binds the stubs, now NAME_STUB ENTRY points of HOST_STUB_MOD.
SP08_BATCHES = {
    "SP08a": ("CLINIT", "CLACTV", "CLSETACTV", "CLPUT", "CLGET", "CLIN", "CLKEY", "CLGMULT", "CLMORTS",
              "CLMAXDEN", "CLAUESTB", "CLSPVIAB"),
    "SP08b": ("CVINIT", "CVIN", "CVGO", "CVCNOP", "CVBROW", "CVOUT", "CVKEY", "CVGET", "CVPUT"),
    "SP08c": ("ECSETP", "ECSTATUS", "ECHARV", "ECCALC", "ECIN", "ECKEY", "ECINIT", "ECNGET", "ECNPUT", "ECVOL",
              "GETISPRETENDACTIVE"),
    "SP08d": ("FFIN", "FFERT"),
    "SP08e": ("ORIN", "ORGTRIP", "ORGTAB", "GETORGV"),
    "SP08f": ("RDATV", "RDCMPR", "RDDAM", "RDESCP", "RDESIN", "RDESTB", "RDIN", "RDINIT", "RDKEY", "RDMN1", "RDMN2",
              "RDPPGT", "RDPPPT", "RDPR", "RDPRIN", "RDSTR", "RDTDEL", "RDTREG", "RDTRES", "RDTRIP", "RDTRP"),
    "SP08g": ("MISACT", "MISCNT", "MISCPF", "MISDAM", "MISDGF", "MISGET", "MISHGF", "MISIN", "MISIN0", "MISINF",
              "MISINT", "MISKEY", "MISMRT", "MISPRT", "MISPUT", "MISPUTZ", "MISRAN", "MISTOE", "MSCHGET", "MSCHPUT",
              "MSPPGT", "MSPPPT"),
    "SP08h": ("FMCANC", "FMCFIM"),
    "SP08i": ("HTDBH",),
}
# Each extension's dispatcher is named after its stub's host routine.
SP08_HOSTS = {"SP08a": "EXCLIM", "SP08b": "EXCOV", "SP08c": "EXECON", "SP08d": "EXFERT", "SP08e": "EXORGANON",
              "SP08f": "EXRD", "SP08g": "EXMIST", "SP08h": "EXCFIM", "SP08i": "HTDBH"}
SP08_NOT_DISPATCHED: dict[str, str] = {}

# Each extension's files without a name collision, moved whole in the same
# batch. canada/newmist/dmblkd.f90 is still BLOCK DATA and stays as it is;
# organon/ (the ORGANON library itself) is a boundary and stays external,
# except GETORGV and ORGTRIP, which are dispatched; organon/vols.f90 is SP12's.
SP08_WHOLE_FILES = {
    "MOD14c": ("clim/bc/clcwd.f90", "clim/bc/clhab.f90"),
    "MOD14d": ("covr/cvbcal.f90", "covr/cvclas.f90", "covr/cvcw.f90", "covr/cvnohd.f90", "covr/cvscon.f90",
               "covr/cvsum.f90", "vcovr/cvcbms.f90", "vcovr/cvmapsp.f90", "vcovr/cvshap.f90"),
    "MOD14e": ("vorganon/org_intree.f90",),
    "MOD14f": tuple(f"rd/{n}.f90" for n in (
        "rdarea rdbb1 rdbb2 rdbb3 rdbb4 rdbbdo rdblk1 rdblk1bc rdblk1bm rdblk1ci rdblk1cr rdblk1ec rdblk1em "
        "rdblk1ie rdblk1nc rdblk1pn rdblk1so rdblk1tt rdblk1ut rdblk1wc rdblk1ws rdbout rdcent rdcloc rdcntl "
        "rdcsd rddbug rddout rddst rdend rdgrow rdinf rdinoc rdinsd rdinup rdiout rdiprp rdjump rdload rdmort "
        "rdmrec rdoagm rdowi rdowin rdpush rdrani rdrann rdranp rdrate rdrdel rdroot rdsadd rdsetp rdshrk "
        "rdshst rdslp rdsout rdspl1 rdspl2 rdspor rdsprd rdspup rdssiz rdstp rdsum rdtim rdtout rdzero").split()),
    "MOD14g": tuple(f"canada/newmist/{n}.f90" for n in (
        "bndist dbsmisdm dmadlv dmauto dmbshd dmcw dmcycl dmfbrk dmfdns dmfinf dmfshd dminitbc dmmdmr dmmtrx "
        "dmnac dmnb dmndmr dmntrd dmopts dmothr dmrann dmsamp dmshap dmslop dmslst dmsrc dmsum dmtlst "
        "dmtreg").split()),
}
SP08_LEFT_EXTERNAL: set[tuple[str, str]] = set()
SP08_DEFERRED = {
    ("canada/bc/vols.f90", "ECVOL"): "bug 80: BC's VOLS passes ECVOL an older five-argument list",
}
# Stub files are compared with their frozen text; REVIEWED (filled in below)
# lists the reviewed edits that give each stub ENTRY the real routine's
# argument types, shapes and intents.
SP08_REVIEWED: dict[str, list] = {
    'base/exclim.f90': [
        ('  real    :: SDIDEF(MAXSP),XMAX,TREEMULT(MAXTRE),WK3(MAXTRE),VIA', '  real    :: SDIDEF(MAXSP),XMAX,TREEMULT(MAXTRE),WK3(*),VIA'),
    ],
    'base/excov.f90': [
        (None, '  ! Common blocks'),
        (None, "  include 'PRGPRM.f90'"),
        (None, ''),
        ('  real    :: XDUM(*)', '  real    :: XDUM(MAXTRE)'),
    ],
    'base/execon.f90': [
        ('  integer :: I1,I2,I3,ICYC,IT,IS,II,IRECNT,KEY', None),
        (None, '  !  SP08 + MOD14: EACH ENTRY DECLARES ITS DUMMY ARGUMENTS AS THE REAL ECON'),
        ('  real    :: PREM2,GROSPC,ARRAY22,D', None),
        (None, '  !  ROUTINE DOES (TYPE, SHAPE AND INTENT), SO THAT IT CAN BE BOUND TO THE'),
        ('  logical :: LKECHO,LPRTND,LTMP', None),
        (None, '  !  DISPATCHER IN DISPATCH/EXECON_MOD.F90. WHERE TWO ENTRIES NEED DIFFERENT'),
        ('  character(len=4) :: CARRAY(*)', None),
        (None, "  !  DECLARATIONS FOR ONE NAME, THE LATER ENTRY'S DUMMY IS RENAMED. THE STUBS"),
        ('  character(len=4) :: CH1_4', None),
        (None, '  !  STILL IGNORE THEM.'),
        ('  character(len=4) :: CARRAY2(*)', None),
        (None, '  integer, intent(in) :: IY(*)'),
        (None, '  integer, intent(in) :: I1,I2,I3,IARRAY(I2)'),
        (None, '  real,    intent(in) :: BFPERTREE,D,ARRAY22,GROSPC'),
        (None, '  real    :: PREM2'),
        (None, '  integer, intent(in) :: IS,IT,ICYC,IY_ECHARV(MAXCY1)'),
        (None, '  integer, intent(in) :: IY_ECCALC(MAXCY1),II'),
        (None, '  character(len=4),  intent(in) :: CARRAY(MAXSP),CH1_4'),
        (None, '  character(len=26), intent(in) :: NPLT'),
        (None, '  character(len=72), intent(in) :: ITITLE'),
        (None, '  logical, intent(out) :: LPRTND'),
        (None, '  integer, intent(inout) :: IRECNT,IREAD,JOSTND,ICYC_ECIN'),
        (None, '  character(len=4), intent(in) :: CARRAY2(MAXSP,3)'),
        (None, '  logical :: LKECHO'),
        (None, '  integer, intent(in) :: ISPGRP(10,52)'),
        (None, '  integer :: KEY'),
        ('  character(len=26) :: NPLT', None),
        (None, '  integer, intent(in) :: TREEID'),
        ('  character(len=72) :: ITITLE', None),
        (None, '  real,    intent(in) :: LOGDIA(MAX_LOGS+1,3),LOGVOL(7,MAX_LOGS)'),
        (None, '  logical :: LTMP'),
        (None, '  real    :: ARRAY(MAXTRE)'),
        (None, '  integer :: IPNT,ILIMIT'),
        ('  real    :: ARRAY(*),ARRAY1(*)', None),
        ('  integer :: IY(*),IARRAY(*)', None),
        ('', None),
        ('  entry ECHARV (ARRAY,D,ARRAY22,GROSPC,PREM2,IS, &', '  entry ECHARV_STUB (BFPERTREE,D,ARRAY22,GROSPC,PREM2,IS, &'),
        ('       & IT,ICYC,IY)', '       & IT,ICYC,IY_ECHARV)'),
        ('  RDANUW = ARRAY(1)', '  RDANUW = BFPERTREE'),
        ('  IDANUW = IY(1)', '  IDANUW = IY_ECHARV(1)'),
        ('  entry ECCALC(IARRAY,II,CARRAY, CH1_4, NPLT, ITITLE)', '  entry ECCALC_STUB(IY_ECCALC,II,CARRAY, CH1_4, NPLT, ITITLE)'),
        ('  IDANUW = IARRAY(1)', '  IDANUW = IY_ECCALC(1)'),
        ('  entry ECIN(IRECNT,I1,I2,CARRAY2,I3,LKECHO,IARRAY)', '  entry ECIN_STUB(IRECNT,IREAD,JOSTND,CARRAY2,ICYC_ECIN,LKECHO,ISPGRP)'),
        ('  IDANUW = I1', '  IDANUW = IREAD'),
        ('  IDANUW = I2', '  IDANUW = JOSTND'),
        ('  CDANUW = CARRAY2(1)(1:1)', '  CDANUW = CARRAY2(1,1)(1:1)'),
        ('  IDANUW = I3', '  IDANUW = ICYC_ECIN'),
        ('  IDANUW = IARRAY(1)', '  IDANUW = ISPGRP(1,1)'),
        ('  entry ECVOL (I1,I2,ARRAY,ARRAY1,LTMP)', '  entry ECVOL_STUB (TREEID,LOGDIA,LOGVOL,LTMP)'),
        ('  IDANUW = I1', '  IDANUW = TREEID'),
        ('  IDANUW = I2', '  RDANUW = LOGDIA(1,1)'),
        ('  RDANUW = ARRAY(1)', '  RDANUW = LOGVOL(1,1)'),
        ('  RDANUW = ARRAY1(1)', None),
        ('  entry ECNGET (ARRAY,I1,I2)', '  entry ECNGET_STUB (ARRAY,IPNT,ILIMIT)'),
        ('  IDANUW = I1', '  IDANUW = IPNT'),
        ('  IDANUW = I2', '  IDANUW = ILIMIT'),
        ('  entry ECNPUT (ARRAY,I1,I2)', '  entry ECNPUT_STUB (ARRAY,IPNT,ILIMIT)'),
        ('  IDANUW = I1', '  IDANUW = IPNT'),
        ('  IDANUW = I2', '  IDANUW = ILIMIT'),
    ],
    'base/exfert.f90': [
        ('  integer :: IRECNT,JOSTND', '  integer :: IRECNT,JOSTND,IPRMPT,ICYC,IREAD'),
        ('  entry FFIN (JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,LKECHO)', '  entry FFIN_STUB (JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,ICYC,IREAD,LKECHO)'),
        (None, '  IDANUW = IPRMPT'),
        (None, '  IDANUW = ICYC'),
        (None, '  IDANUW = IREAD'),
    ],
    'base/exorganon.f90': [
        ('  logical :: DEBUG,LKECHO', '  logical :: DEBUG,LKECHO,LNOTRE'),
        ('  integer :: I,ITFN,JOSTND,IMODTY', '  integer :: I,ITFN'),
        ('  entry ORIN(DEBUG,LKECHO)', '  entry ORIN_STUB(DEBUG,LKECHO,LNOTRE)'),
        (None, '  LDANUW = LNOTRE'),
        ('  entry ORGTAB(JOSTND,IMODTY)', '  entry ORGTAB_STUB'),
        ('', None),
        ('  !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION', None),
        ('', None),
        ('  if (.true.)return', None),
        ('  IDANUW = JOSTND', None),
        ('  IDANUW = IMODTY', None),
    ],
    'fire/base/excfim.f90': [
        ('  integer :: IYR,FMOIS,CANBURN,FCLS,FLAME,FMD', '  integer :: IYR,FMOIS,CANBURN,FCLS,FMD'),
        ('  real    :: ROS,INTSTY,UWIND,IBYRAM', '  real    :: ROS,INTSTY,UWIND,IBYRAM,FLAME'),
        ('  IDANUW = FLAME', '  RDANUW = FLAME'),
    ],
    'base/exmist.f90': [
        ('  integer :: I,ITREE,IDMR,KEY,IDMR1,ISIZE,ILIMIT,IPNT', '  integer :: I,ITREE,IDMR,KEY,IDMR1,ISIZE,ILIMIT,IPNT,LNCBUF'),
        ('  logical :: LNOTBK(12),DMFLAG,MFLAG,NFLAG,LKECHO', '  logical :: LNOTBK(12),MFLAG,NFLAG,LKECHO'),
        ('  real    :: ARRAY(12),PRFCUT(MAXSP),WK3(MAXTRE)', '  real    :: ARRAY(12),PRFCUT(MAXSP,6),WK3(MAXTRE)'),
        ('  character(len=1) :: CBUFF', '  character(len=1) :: CBUFF(LNCBUF)'),
        ('     PRFCUT(I) = 0.0', '     PRFCUT(I,1) = 0.0'),
        ('  entry MISINF(DMFLAG)', '  entry MISINF_STUB'),
        ('', None),
        ('  !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION', None),
        ('', None),
        ('  if (.true.)return', None),
        ('  LDANUW = DMFLAG', None),
        ('  entry MSCHPUT (CBUFF, IPNT, ILIMIT)', '  entry MSCHPUT_STUB (CBUFF, IPNT, LNCBUF)'),
        ('  IDANUW = ILIMIT', '  IDANUW = LNCBUF'),
        ('  entry MSCHGET (CBUFF, IPNT, ILIMIT)', '  entry MSCHGET_STUB (CBUFF, IPNT, LNCBUF)'),
        ('  IDANUW = ILIMIT', '  IDANUW = LNCBUF'),
    ],
    'base/exrd.f90': [
        ('  integer :: ICODES(6),I3(*),I2(*),ITN1,ITN2,II,I,I1,II1', '  integer :: ICODES(6),I3(MAXTRE),I2(MAXTRE),ITN1,ITN2,II,I,I1,II1'),
        ('  real    :: ARRAY(12),R1(*),RR2,RR1,OLD,WK3', '  real    :: ARRAY(12),R1(MAXTRE),RR2,RR1,OLD,WK3(*),ANS'),
        ('  entry RDESTB (I1,R1)', '  entry RDESTB_STUB (I1,ANS)'),
        ('  RDANUW = R1(1)', '  RDANUW = ANS'),
        ('  RDANUW = WK3', '  RDANUW = WK3(1)'),
        ('  RDANUW = WK3', '  RDANUW = WK3(1)'),
    ],
    # MISPUTZ's MOD09 boundary interface gave way to its dispatcher (SP08g),
    # as CWCALC's did in MOD12a.
    'base/fvs_api_links_mod.f90': [
        ('  public :: MISPUTZ, SPESRT, OPADD, OPINCR', '  public :: SPESRT, OPADD, OPINCR'),
        ('    subroutine MISPUTZ(ITREE,IDMR)', None),
        ('      integer :: ITREE,IDMR', None),
        ('    end subroutine MISPUTZ', None),
        ('', None),
    ],
    'base/apisubs.f90': [
        ('  use FVS_API_LINKS_MOD, only: MISPUTZ, SPESRT', '  use FVS_API_LINKS_MOD, only: SPESRT'),
    ],
}

# The commit that completed SP08 + MOD14; its sources are what --task SP08 checks.
SP08_DONE = "2f874ab7302b7acaef32ca3b463b0f094c9a4ced"

# ---------------------------------------------------------------- SP09 + MOD14 (establishment)
# Last commit before SP09 + MOD14; its sources are the oracle for every batch.
PRE_SP09 = SP08_DONE

# Leaf-first over SP02's levels: level 0 with one argument list; level 0 with
# different argument lists (generics, mostly AK's against the other full
# establishment variants), with ESSPRT's ENTRY group; levels 1-3.
SP09_BATCHES = {
    "SP09a": ("ESDLAY", "ESINIT", "ESEZCR", "ESFIXH", "ESGENT", "ESMSGS", "ESOUT"),
    "SP09b": ("ESSPRT", "ESASID", "NSPREC", "ASSPTN", "SPRTHT", "ESNSPE", "ESPADV", "ESPREP", "ESPSUB",
              "ESPXCS", "ESTIME", "ESTOCK", "ESTPP", "ESXCSH"),
    "SP09c": ("ESADVH", "ESIN", "ESNOAU", "ESKEY", "ESSUBH", "ESUCKR", "ESTAB", "ESNUTR"),
}
# Every SP09 establishment family is dispatched.
SP09_NOT_DISPATCHED: dict[str, str] = {}

# Establishment files without a name collision, moved whole: the shared
# routines every variant links, and the two former ESBLKD BLOCK DATA
# initializers (SP07), which BLKINIT now imports.
SP09_WHOLE_FILES = {
    "MOD14h": ("estb/esaddt.f90", "estb/esblkd.f90", "estb/escprs.f90", "estb/esetpr.f90", "estb/esfltr.f90",
               "estb/esplt1.f90", "estb/esplt2.f90", "estb/esprin.f90", "estb/estump.f90", "strp/esblkd.f90"),
}
SP09_LEFT_EXTERNAL: set[tuple[str, str]] = set()
SP09_DEFERRED: dict[tuple[str, str], str] = {}
SP09_REVIEWED: dict[str, list] = {}

# The commit that completed SP09 + MOD14; its sources are what --task SP09 checks.
SP09_DONE = "8fbe63f0d4a71826673bf508cc528c20d890285f"

# ---------------------------------------------------------------- MOD14 (stub-only extensions)
# Last commit before MOD14; its sources are the oracle.
PRE_MOD14 = SP09_DONE

# MOD14 dispatches nothing: the stub-only extensions have one implementation
# each, the stub. Their files move whole, ENTRY groups intact. EXBM
# (base/exbm.f90) stays blocked by bug 13, and newmist's DMBLKD
# (canada/newmist/dmblkd.f90) stays BLOCK DATA for MOD20's mistletoe state.
MOD14_BATCHES: dict[str, tuple[str, ...]] = {}
MOD14_NOT_DISPATCHED: dict[str, str] = {}
MOD14_WHOLE_FILES = {
    "MOD14i": ("base/exbgc.f90", "base/exbrus.f90", "base/exbudl.f90", "base/exdfb.f90", "base/exdftm.f90",
               "base/exmpb.f90"),
}
MOD14_LEFT_EXTERNAL: set[tuple[str, str]] = set()
MOD14_DEFERRED: dict[tuple[str, str], str] = {}
MOD14_REVIEWED: dict[str, list] = {}

# The commit that completed MOD14; its sources are what --task MOD14 checks.
MOD14_DONE = "d3de4dd3b2021d0d072bc4f97f6e27d83cbe28d9"

# ---------------------------------------------------------------- SP12 (remaining collisions)
# Last commit before SP12; its sources are the oracle.
PRE_SP12 = MOD14_DONE

# SP12a (bug 75's repair) and SP12b (DGCONS) are reviewed edits below. SP12c
# dispatches the volume ENTRY points of ON's VARVOL and the U.S. FVSVOL, whose
# hosts keep their names (module HOST_TAG_MOD, like SP08's stub hosts); SP12d
# dispatches VOLS; SP12e renames BC's copy of NVEL's voleqdef.f90 and
# dispatches VOLEQDEF.
SP12_BATCHES = {
    "SP12c": ("NATCRS", "OCFVOL", "OBFVOL", "GETEQN"),
    "SP12d": ("VOLS",),
    "SP12e": ("VOLEQDEF", "GETVARIANT", "FIAVOLEQDEF", "R1_EQN", "R2_EQN", "R3_EQN", "R4_EQN", "R5_EQN",
              "R6_EQN", "R7_EQN", "R8_BEQN", "R8_CEQN", "R9_EQN", "R10_EQN", "R5_PNWEQN", "R6_PNWEQN"),
}
SP12_HOSTS = {"SP12c": "NATCRS", "SP12d": "VOLS", "SP12e": "VOLEQDEF"}
# ON's thirteen-argument NATCRS has a different contract from the U.S.
# twenty-one-argument NATCRS, so it is dispatched under its own name.
SP12_OWN_NAMES = {("canada/on/varvol.f90", "NATCRS"): "NATCRS_ARGS13"}
# NVEL owns these external names. BC's copies are renamed NAME_BC and called
# only inside VOLEQDEF_BC_MOD, so only VOLEQDEF is dispatched; the others are
# renamed, not dispatched.
SP12_RENAMED_ONLY = set(SP12_BATCHES["SP12e"]) - {"VOLEQDEF"}
# VOLEQDEF's dispatcher keeps no legacy external (NVEL's VOLEQDEF is that
# symbol). A variant whose frozen manifest linked NVEL's voleqdef.f90 binds
# the adapter that calls it.
SP12_NVEL_NAMES = {"VOLEQDEF": ("VOLEQDEF_NVEL", "volume/voleqdef_nvel_mod.f90", "../volume/NVEL/voleqdef.f90")}
# The adapter's own call is the NVEL boundary: it calls NVEL's external
# VOLEQDEF, not the dispatcher.
SP12_BOUNDARY_CALLS = {("volume/voleqdef_nvel_mod.f90", "VOLEQDEF"): "VOLEQDEF_NVEL calls NVEL's VOLEQDEF"}
# Inside VOLEQDEF_BC_MOD the calls among the renamed units are renamed with
# them; under the old names they would reach NVEL's routines once BC links it.
SP12_RENAMED_CALLS = {"volume/voleqdef.f90": SP12_BATCHES["SP12e"]}
SP12_NOT_DISPATCHED = {
    "BLKINIT": "each variant's load-time root, which binds the dispatchers: MOD12 + SP10 left it per "
               "variant until SP15 selects the initialization per default, and SP12 keeps that decision",
}
# SP10 names that MOD12 + SP10 left to SP12 and SP12 resolved.
SP12_RESOLVES = set(SP12_BATCHES["SP12c"]) | set(SP12_BATCHES["SP12e"])
SP12_WHOLE_FILES: dict[str, tuple[str, ...]] = {}
SP12_LEFT_EXTERNAL: set[tuple[str, str]] = set()
SP12_DEFERRED = {
    ("fire/base/fmcroww_base_mod.f90", "NATCRS"): "bug 82: FMCROWW passes a LOGICAL for NATCRS's "
                                                  "one-character LIVEDEAD",
    # SP08's bug 80 call, moved with BC's VOLS into VOLS_BC_MOD.
    ("canada/bc/vols_bc_mod.f90", "ECVOL"): "bug 80: BC's VOLS passes ECVOL an older five-argument list",
}
# SP12b deletes the per-variant DGCONS_ENTRY includes; SP12e adds the NVEL
# adapter. Manifests drop the includes, BC's gains NVEL (the block the other
# 23 variants link) and the other variants' gain the adapter.
SP12_REMOVED = ("common/DGCONS_ENTRY.f90", "em/common/DGCONS_ENTRY.f90")
SP12_ADDED = ("volume/voleqdef_nvel_mod.f90",)
SP12_REVIEWED: dict[str, list] = {
    # SP12a, bug 75: OCFVOL and OBFVOL pass GVRVOL a local logical in place of
    # the flag their entry does not receive.
    "canada/on/varvol.f90": [
        (None, "  !  BUG 75 (SP12): OCFVOL DOES NOT RECEIVE BTKFLG AND OBFVOL DOES NOT"),
        (None, "  !  RECEIVE CTKFLG. EACH PASSES GVRVOL THIS LOCAL IN PLACE OF THE FLAG IT"),
        (None, "  !  LACKS; GVRVOL IGNORES BOTH FLAGS."),
        (None, "  logical :: LNOFLG"),
        (None, "     LNOFLG = .false."),
        ("          &CTKFLG,BTKFLG,IT)", "          &CTKFLG,LNOFLG,IT)"),
        (None, "     LNOFLG = .false."),
        ("          &CTKFLG,BTKFLG,IT)", "          &LNOFLG,BTKFLG,IT)"),
    ],
    # SP12b: one DGF for every variant; EM's entry has its own name.
    "vbase/dgf.f90": [
        ("  !  THE DGCONS ENTRY IS SELECTED BY THE BUILD: EM'S **RCON** PASSES THE",
         "  !  EM'S **RCON** CALLS ENTRY **DGCONS_EM**, WHICH RECEIVES THE HABITAT"),
        ("  !  HABITAT TYPE INDEX IDTYPE (em/common/DGCONS_ENTRY.f90); ALL OTHER",
         "  !  TYPE INDEX IDTYPE; ALL OTHER VARIANTS CALL **DGCONS** WITHOUT AN"),
        ("  !  VARIANTS USE common/DGCONS_ENTRY.f90 WITHOUT AN ARGUMENT.",
         "  !  ARGUMENT. ONLY EM'S CODE READS IDTYPE. (UNTIL SP12 THE BUILD SELECTED"),
        (None, "  !  ONE DGCONS ENTRY FROM A PER-VARIANT INCLUDE, DGCONS_ENTRY.)"),
        ("  !   IDTYPE -- EM HABITAT TYPE INDEX PASSED TO **DGCONS** (EM ONLY).",
         "  !   IDTYPE -- EM HABITAT TYPE INDEX PASSED TO **DGCONS_EM** (EM ONLY)."),
        ("  include 'DGCONS_ENTRY.f90'", "  entry DGCONS"),
        (None, "  LCONS = .true."),
        (None, "  go to 1"),
        (None, "  entry DGCONS_EM(IDTYPE)"),
    ],
    "em/rcon_em_mod.f90": [("    call DGCONS(IDTYPE)", "    call DGCONS_EM(IDTYPE)")],
    # SP12c: ON's VOLS calls its NATCRS by its own name.
    "canada/on/vols.f90": [
        ("        call NATCRS (VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRUNC(I),VMAX,&",
         "        call NATCRS_ARGS13 (VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRUNC(I),VMAX,&"),
        ("           call NATCRS (VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRUNC(I),VMAX,&",
         "           call NATCRS_ARGS13 (VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRUNC(I),VMAX,&"),
    ],
    # SP12c: the bug 55 adapter imports NATCRS_ARGS13 in place of its local interface.
    "fire/base/fmsvol_base_mod.f90": [
        (None, "      use NATCRS_MOD, only: NATCRS_ARGS13"),
        ("      ! AS ITS LIVE-TREE VOLS CALL. KEEP THAT CHECKED CONTRACT LOCAL, SO",
         "      ! AS ITS LIVE-TREE VOLS CALL. SINCE SP12 IT IS DISPATCHED UNDER ITS OWN"),
        ("      ! THE NEWER U.S. BIOMASS/LIVE-DEAD ARGUMENTS CANNOT SHIFT ITS INPUTS.",
         "      ! NAME, NATCRS_ARGS13, WHOSE CHECKED INTERFACE KEEPS THE NEWER U.S."),
        (None, "      ! BIOMASS/LIVE-DEAD ARGUMENTS FROM SHIFTING ITS INPUTS."),
        ("      interface", None),
        ("         subroutine NATCRS(VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,CTKFLG,BTKFLG,IT)", None),
        ("           implicit none", None),
        ("           integer :: ISPC,ITRNC,IT", None),
        ("           real :: VN,VM,BBFV,D,H,BARK,VMAX", None),
        ("           logical :: TKILL,CTKFLG,BTKFLG", None),
        ("         end subroutine NATCRS", None),
        ("      end interface", None),
        ("", None),
        ("      call NATCRS(TCF,MCF,BBFV,ISPC,D,H,LTKIL,BARK,IHT,VMAX,CTKFLG,BTKFLG,IT)",
         "      call NATCRS_ARGS13(TCF,MCF,BBFV,ISPC,D,H,LTKIL,BARK,IHT,VMAX,CTKFLG,BTKFLG,IT)"),
    ],
    # SP12e: BC's copy, the description of its renamed units.
    "volume/voleqdef.f90": [],
}


# The commit that completed SP12; its sources are what --task SP12 checks.
SP12_DONE = "b2d02d8239d5592ab3b6549ba682751e257cf930"

# ---------------------------------------------------------------- MOD13 (core orchestration)
# Last commit before MOD13; its sources are the oracle.
PRE_MOD13 = SP12_DONE

# MOD13 dispatches nothing: the core simulation and restart files have one
# implementation each and move whole, ENTRY groups intact, in dependency order
# (callees first). EXBM stays blocked by bug 13 (MOD14), SVBLKD stays BLOCK
# DATA (MOD25), and the SP08 stub hosts (EXCLIM, EXCOV...) already moved.
MOD13_BATCHES: dict[str, tuple[str, ...]] = {}
MOD13_NOT_DISPATCHED: dict[str, str] = {}
MOD13_WHOLE_FILES = {
    # Debugging controls, errors, files, reports and numeric leaves.
    "MOD13a": ("base/dbinit.f90", "base/dbadd.f90", "base/dbscan.f90", "base/dball.f90", "base/dbchk.f90",
               "base/dbprse.f90", "base/errgro.f90", "base/rcdset.f90", "base/genrpt.f90", "base/filopn.f90",
               "base/getsed.f90", "base/eigen.f90", "base/tvalue.f90", "base/autcor.f90"),
    # Activity scheduling (the option processor) and stand/activity labels.
    "MOD13b": ("base/opinit.f90", "base/opcset.f90", "base/opcycl.f90", "base/opdon2.f90", "base/opstus.f90",
               "base/opexpn.f90", "base/opmerg.f90", "base/mcnvrt.f90", "base/oplist.f90", "base/opcact.f90",
               "base/opeval.f90", "base/opnew.f90", "base/opnewc.f90", "base/opsame.f90", "base/opadd.f90",
               "base/opfind.f90", "base/opget2.f90", "base/opget3.f90", "base/oprdat.f90", "base/lnkint.f90",
               "base/lnkchn.f90", "base/lbget1.f90", "base/lbmemr.f90", "base/lbsplw.f90", "base/lbintr.f90",
               "base/lbunin.f90", "base/lbdset.f90", "base/lbstrd.f90", "base/lbtrim.f90", "base/lbaglr.f90",
               "base/lbsplr.f90", "base/ecopls.f90"),
    # Decoders, initialization, site and stand-definition input.
    "MOD13c": ("base/spdecd.f90", "base/sgdecd.f90", "base/ptgdecd.f90", "base/hbdecd.f90", "base/setup.f90",
               "base/notre.f90", "base/intrdead.f90", "base/intrfin.f90", "base/intrscrn.f90",
               "base/spesrt.f90", "vbase/pvref6.f90", "vbase/siterange.f90", "vbase/setcubicdflts.f90",
               "vbase/mortalloc.f90", "vbase/fortyp.f90", "vbase/gheads.f90", "vbase/grohed.f90",
               "vbase/sdical.f90", "base/sdichk.f90", "vbase/stkval.f90", "vbase/ptbal.f90",
               "base/mbacal.f90", "base/behprm.f90", "base/behre.f90", "base/trnasp.f90", "base/trnslo.f90",
               "base/damcds.f90", "base/dampro.f90", "base/basdam.f90", "base/volkey.f90", "base/resage.f90",
               "base/sdefet.f90", "base/sdefln.f90"),
    # Stand visualization.
    "MOD13d": ("base/svcdbh.f90", "base/svcmp1.f90", "base/svcmp2.f90", "base/svcmp3.f90", "base/svcrol.f90",
               "base/svcuts.f90", "base/svcwd.f90", "base/svdfln.f90", "base/svestb.f90", "base/svgrnd.f90",
               "base/svgtpl.f90", "base/svgtpt.f90", "base/svhabt.f90", "base/svinit.f90", "base/svkey.f90",
               "base/svlcol.f90", "base/svlnol.f90", "base/svlsol.f90", "base/svmort.f90", "base/svntr.f90",
               "base/svobol.f90", "base/svonln.f90", "base/svrmov.f90", "base/svsalv.f90", "base/svsnad.f90",
               "base/svsnage.f90", "base/svtdel.f90", "base/svtrip.f90", "vbase/svout.f90",
               "vbase/svstart.f90"),
    # Tree records, statistics, damage and structural stage.
    "MOD13e": ("base/tredel.f90", "base/tremov.f90", "base/tresor.f90", "base/triple.f90", "base/reass.f90",
               "base/comprs.f90", "base/comcup.f90", "base/update.f90", "base/dense.f90", "base/comp.f90",
               "base/dist.f90", "base/dgscor.f90", "base/extree.f90", "base/isstag.f90", "base/ksstag.f90",
               "base/sstage.f90", "base/cwidth.f90", "base/scalef.f90", "base/bftopk.f90", "base/msbmrt.f90",
               "base/cutqfa.f90", "base/ecvols.f90", "base/mults.f90", "base/htgstp.f90", "vbase/prtexm.f90",
               "vbase/prtrls.f90"),
    # Growth and the cycle driver.
    "MOD13f": ("vbase/dgf.f90", "vbase/dgdriv.f90", "vbase/regent.f90", "vbase/cratet.f90", "vbase/cuts.f90",
               "base/gradd.f90", "base/grincr.f90", "base/tregro.f90"),
    # Restart and the stand loop, FVS itself.
    "MOD13g": ("pg/stash.f90", "pg/putgetsubs.f90", "vbase/varget.f90", "vbase/varput.f90", "pg/chget.f90",
               "pg/chput.f90", "pg/fmppget.f90", "pg/fmppput.f90", "pg/getstd.f90", "pg/putstd.f90",
               "base/fvs.f90"),
}
# Calls kept on the legacy external, each for a structural reason:
# * CMDLINE_MOD (MOD09) calls FILOPN, FILCLOSE, GENRPT, GETSTD and PUTSTD
#   through FVS_API_LINKS_MOD's boundary interfaces. Their modules import
#   CMDLINE_MOD's accessors, so importing them back would make a module cycle.
# * OPLIST calls MCNVRT, and MCNVRT calls OPLIST's entry OPKEY (the recursion
#   OPLIST declares); MCNVRT's call stays external to break the module cycle.
# * Shared files whose variants do not all link the callee (MOD12's reason):
#   REGENT calls SITERANGE (5 variants) and MORTS_VBASE calls MSBMRT (19).
# * MOD12's variant-guarded calls, moved with their files.
MOD13_LEFT_EXTERNAL = {
    ("base/cmdline_mod.f90", "FILOPN"), ("base/cmdline_mod.f90", "FILCLOSE"),
    ("base/cmdline_mod.f90", "GENRPT"), ("base/cmdline_mod.f90", "GETSTD"),
    ("base/cmdline_mod.f90", "PUTSTD"),
    ("base/mcnvrt_mod.f90", "OPKEY"), ("vbase/regent_mod.f90", "SITERANGE"),
    ("vbase/morts_vbase_mod.f90", "MSBMRT"),
    ("vbase/cratet_mod.f90", "AVHT40"), ("vbase/cratet_mod.f90", "HTONT"), ("vbase/cratet_mod.f90", "SMHTRG"),
    ("vbase/dgdriv_mod.f90", "SEIMORT"), ("vbase/dgf_mod.f90", "SEILTDG"), ("vbase/dgf_mod.f90", "DGFASP"),
    ("vbase/dgf_mod.f90", "GEMDG"), ("vbase/dgf_mod.f90", "DGFCOA"), ("vbase/dgf_mod.f90", "DGFCOB"),
    ("vbase/dgf_mod.f90", "DGFJUN"), ("vbase/dgf_mod.f90", "DGFRA"), ("vbase/dgf_mod.f90", "DGFRWGS"),
    ("vbase/dgf_mod.f90", "RWGSDG"), ("vbase/regent_mod.f90", "SEISTHG"), ("vbase/regent_mod.f90", "HTGR5"),
    ("vbase/regent_mod.f90", "SMHGDG"),
}
MOD13_DEFERRED = {
    # MOD12a's bug 78 call, moved with CUTQFA into CUTQFA_MOD (MOD13e).
    ("base/cutqfa_mod.f90", "CLSSTK"): "bug 78: integer 0 passed for the real lower height limit HL",
    ("base/opadd_mod.f90", "OPCYCL"): "bug 83: OPINCR passes its IY(1) dummy's element IY(1) for OPCYCL's "
                                      "IY(MAXCY1)",
}
# FVS_API_LINKS_MOD keeps the boundary interfaces of the cycle's callees.
MOD13_KEPT_INTERFACES = {"base/fvs_api_links_mod.f90": {"FILOPN", "FILCLOSE", "GENRPT", "GETSTD", "PUTSTD"}}
# The !DEC$ export attributes of the exported names belong to the external
# symbol, which is the wrapper's: each wrapper takes those of its name, and
# the module procedure has none (under Intel Fortran both would otherwise
# claim the alias). GENRPT's REFERENCE line names two ENTRY dummies; each
# entry's wrapper names its own.
MOD13_DEC_MOVES = {
    "base/fvs.f90": {"FVS": ['!DEC$ ATTRIBUTES DLLEXPORT, C, DECORATE, ALIAS : "FVS" :: FVS',
                             "!DEC$ ATTRIBUTES REFERENCE :: IRTNCD"]},
    "base/errgro.f90": {"FVSGETICCODE": ["!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSGETICCODE",
                                         "!DEC$ ATTRIBUTES ALIAS : 'FVSGETICCODE' :: FVSGETICCODE",
                                         "!DEC$ ATTRIBUTES REFERENCE :: I"]},
    "base/genrpt.f90": {"GENRPT": ["!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'GENRPT'::GENRPT"],
                        "GETID": ["!DEC$ ATTRIBUTES REFERENCE :: IFID"],
                        "GETLUN": ["!DEC$ ATTRIBUTES REFERENCE :: JROUT"],
                        "GETNRPTS": ["!DEC$ ATTRIBUTES REFERENCE :: IFID"],
                        "SETNRPTS": ["!DEC$ ATTRIBUTES REFERENCE :: IFID"]},
}
MOD13_REVIEWED: dict[str, list] = {
    # MOD13a: the DEC lines leave the module bodies (see MOD13_DEC_MOVES).
    "base/errgro.f90": [("!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSGETICCODE", None),
                        ("!DEC$ ATTRIBUTES ALIAS : 'FVSGETICCODE' :: FVSGETICCODE", None),
                        ("!DEC$ ATTRIBUTES REFERENCE :: I", None)],
    "base/genrpt.f90": [("!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'GENRPT'::GENRPT", None),
                        ("!DEC$ ATTRIBUTES REFERENCE :: JROUT,IFID", None)],
    # MOD13g: FVS's DEC lines leave its module body too.
    "base/fvs.f90": [('!DEC$ ATTRIBUTES DLLEXPORT, C, DECORATE, ALIAS : "FVS" :: FVS', None),
                     ("!DEC$ ATTRIBUTES REFERENCE :: IRTNCD", None)],
    # MOD09's boundary interfaces give way to the modules; FILOPN, FILCLOSE,
    # GENRPT, GETSTD and PUTSTD stay for CMDLINE_MOD (MOD13_LEFT_EXTERNAL).
    "base/fvs_api_links_mod.f90": [
        ("  public :: FVS, fvsGetICCode, FILOPN, FILCLOSE, GENRPT, GETSTD, PUTSTD",
         "  public :: FILOPN, FILCLOSE, GENRPT, GETSTD, PUTSTD"),
        ("  public :: SPESRT, OPADD, OPINCR", None), ("", None),
        ("  !     These routines still belong to the simulator families that define",
         "  !     The external contracts of the routines CMDLINE_MOD calls. Since"),
        ("  !     them. Declare their existing external contracts here for the API",
         "  !     MOD13 they are module procedures, but their modules import"),
        ("  !     callers. Replace each interface with a USE when its family moves.",
         "  !     CMDLINE_MOD, so importing them back would make a module cycle;"),
        ("  !     Keep the Intel calling convention on the two exported entries.",
         "  !     CMDLINE_MOD calls their legacy external wrappers through these"),
        (None, "  !     interfaces instead. Every other API caller imports its callee's"),
        (None, "  !     module."),
        ("    subroutine FVS(IRTNCD)", None),
        ('!DEC$ ATTRIBUTES C, DECORATE, ALIAS : "FVS" :: FVS', None),
        ("!DEC$ ATTRIBUTES REFERENCE :: IRTNCD", None), ("      integer :: IRTNCD", None),
        ("    end subroutine FVS", None), ("", None),
        ("    subroutine fvsGetICCode(I)", None),
        ("!DEC$ ATTRIBUTES C, DECORATE, ALIAS : 'FVSGETICCODE' :: FVSGETICCODE", None),
        ("!DEC$ ATTRIBUTES REFERENCE :: I", None), ("      integer :: I", None),
        ("    end subroutine fvsGetICCode", None), ("", None),
        ("    subroutine SPESRT", None), ("    end subroutine SPESRT", None), ("", None),
        ("    subroutine OPADD(IDT,IACTK,ISTUS,NPRMS,PRMS,KODE)", None),
        ("      integer :: IDT,IACTK,ISTUS,NPRMS,KODE", None), ("      real    :: PRMS(NPRMS)", None),
        ("    end subroutine OPADD", None), ("", None), ("    subroutine OPINCR(IY,ICYC,NCYC)", None),
        ("      integer :: IY(1),ICYC,NCYC", None), ("    end subroutine OPINCR", None),
    ],
    "base/main.f90": [("  USE FVS_API_LINKS_MOD, ONLY: FVS, FVSGETICCODE", None)],
    "base/apisubs.f90": [("  use FVS_API_LINKS_MOD, only: OPADD, OPINCR", None),
                         ("  use FVS_API_LINKS_MOD, only: SPESRT", None)],
}


def is_stub(path: str) -> bool:
    """A file of the former stub library: a NAME_STUB implementation under SP08."""
    return TASK == "SP08" and path.startswith(("base/ex", "fire/base/ex"))


def keeps_host(path: str, top: list[dict], rename: dict) -> bool:
    """A host that is not dispatched keeps its name in module HOST_TAG_MOD and
    its ENTRY points are the implementations: SP08's stub hosts (TAG STUB) and
    SP12's VARVOL and FVSVOL."""
    return (is_stub(path) or TASK == "SP12") and top[0]["name"] not in rename


TASKS = {
    "MOD12": {"label": "MOD12 + SP10", "frozen": PRE_MOD12, "candidate": MOD12_DONE, "batches": MOD12_BATCHES,
              "not_dispatched": MOD12_NOT_DISPATCHED, "whole": MOD12_WHOLE_FILES,
              "left_external": MOD12_LEFT_EXTERNAL, "deferred": MOD12_DEFERRED, "reviewed": MOD12_REVIEWED,
              "plan_task": "SP10"},
    "SP11": {"label": "SP11 + MOD14", "frozen": PRE_SP11, "candidate": SP11_DONE, "batches": SP11_BATCHES,
             "not_dispatched": SP11_NOT_DISPATCHED, "whole": SP11_WHOLE_FILES,
             "left_external": SP11_LEFT_EXTERNAL, "deferred": SP11_DEFERRED, "reviewed": SP11_REVIEWED,
             "plan_task": "SP11"},
    "SP08": {"label": "SP08 + MOD14", "frozen": PRE_SP08, "candidate": SP08_DONE, "batches": SP08_BATCHES,
             "not_dispatched": SP08_NOT_DISPATCHED, "whole": SP08_WHOLE_FILES,
             "left_external": SP08_LEFT_EXTERNAL, "deferred": SP08_DEFERRED, "reviewed": SP08_REVIEWED,
             "plan_task": "SP08"},
    "SP09": {"label": "SP09 + MOD14", "frozen": PRE_SP09, "candidate": SP09_DONE, "batches": SP09_BATCHES,
             "not_dispatched": SP09_NOT_DISPATCHED, "whole": SP09_WHOLE_FILES,
             "left_external": SP09_LEFT_EXTERNAL, "deferred": SP09_DEFERRED, "reviewed": SP09_REVIEWED,
             "plan_task": "SP09"},
    "MOD14": {"label": "MOD14", "frozen": PRE_MOD14, "candidate": MOD14_DONE, "batches": MOD14_BATCHES,
              "not_dispatched": MOD14_NOT_DISPATCHED, "whole": MOD14_WHOLE_FILES,
              "left_external": MOD14_LEFT_EXTERNAL, "deferred": MOD14_DEFERRED, "reviewed": MOD14_REVIEWED,
              "plan_task": "MOD14"},
    "SP12": {"label": "SP12", "frozen": PRE_SP12, "candidate": SP12_DONE, "batches": SP12_BATCHES,
             "not_dispatched": SP12_NOT_DISPATCHED, "whole": SP12_WHOLE_FILES,
             "left_external": SP12_LEFT_EXTERNAL, "deferred": SP12_DEFERRED, "reviewed": SP12_REVIEWED,
             "plan_task": "SP12", "resolves": SP12_RESOLVES, "renamed_only": SP12_RENAMED_ONLY,
             "own_names": tuple(SP12_OWN_NAMES.values()), "boundary_calls": SP12_BOUNDARY_CALLS},
    "MOD13": {"label": "MOD13", "frozen": PRE_MOD13, "candidate": None, "batches": MOD13_BATCHES,
              "not_dispatched": MOD13_NOT_DISPATCHED, "whole": MOD13_WHOLE_FILES,
              "left_external": MOD13_LEFT_EXTERNAL, "deferred": MOD13_DEFERRED, "reviewed": MOD13_REVIEWED,
              "plan_task": "MOD13"},
}

# The tables of the task being checked; configure() selects them.
TASK = "MOD13"
BATCHES: dict = {}
NOT_DISPATCHED: dict = {}
WHOLE_FILES: dict = {}
LEFT_EXTERNAL: set = set()
DEFERRED: dict = {}
REVIEWED: dict = {}


def configure(task: str) -> None:
    global TASK, BATCHES, NOT_DISPATCHED, WHOLE_FILES, LEFT_EXTERNAL, DEFERRED, REVIEWED
    TASK = task
    spec = TASKS[task]
    BATCHES, NOT_DISPATCHED, WHOLE_FILES = spec["batches"], spec["not_dispatched"], spec["whole"]
    LEFT_EXTERNAL, DEFERRED = spec["left_external"], spec["deferred"]
    REVIEWED = {path: list(pairs) for path, pairs in spec["reviewed"].items()}


configure("MOD13")

VARIANT_DIRS = {v: v for v in ("ak", "bm", "ca", "ci", "cr", "cs", "ec", "em", "ie", "kt", "ls", "nc",
                               "ne", "oc", "op", "pn", "sn", "so", "tt", "ut", "wc", "ws")}
VARIANT_DIRS.update({"bc": "canada/bc", "on": "canada/on"})


def git(*args: str) -> str:
    return subprocess.check_output(["git", "-C", str(ROOT), *args], text=True, encoding="latin1")


FROZEN_CACHE: dict[str, tuple[str, ...]] = {}


def preload(paths) -> None:
    """Read many frozen files with one git cat-file process."""
    wanted = [p for p in paths if p not in FROZEN_CACHE]
    if not wanted:
        return
    query = "".join(f"{ARGS.frozen}:{p}\n" for p in wanted).encode()
    out = subprocess.run(["git", "-C", str(ROOT), "cat-file", "--batch"], input=query,
                         capture_output=True, check=True).stdout
    pos = 0
    for path in wanted:
        header_end = out.index(b"\n", pos)
        header = out[pos:header_end].split()
        if header[-1] == b"missing":
            pos = header_end + 1
            continue
        size = int(header[2])
        body = out[header_end + 1:header_end + 1 + size]
        FROZEN_CACHE[path] = tuple(body.decode("latin1").replace("\r\n", "\n").split("\n"))
        pos = header_end + 1 + size + 1


def frozen(path: str) -> tuple[str, ...]:
    if path not in FROZEN_CACHE:
        # git show keeps a CRLF file's carriage returns (base/main.f90);
        # current() reads with universal newlines, so drop them here too.
        FROZEN_CACHE[path] = tuple(git("show", f"{ARGS.frozen}:{path}").replace("\r\n", "\n").split("\n"))
    return FROZEN_CACHE[path]


def current(path: str) -> list[str]:
    return (ARGS.root / path).read_text(encoding="latin1").split("\n")


@lru_cache(maxsize=None)
def frozen_views() -> dict[str, list[str]]:
    views = {}
    for name in git("ls-tree", "--name-only", ARGS.frozen, "bin/").split():
        if re.fullmatch(r"bin/FVS\w\w_sourceList\.txt", name):
            views[name[7:9]] = [p for p in git("show", f"{ARGS.frozen}:{name}").split("\n")]
    return views


@lru_cache(maxsize=None)
def frozen_definitions() -> dict[str, dict[str, set[str]]]:
    """Name -> {frozen source: selecting variants}, top-level units and ENTRY points."""
    includes = set(git("show", f"{ARGS.frozen}:bin/fortran_includes.txt").split())
    selected: dict[str, set[str]] = {}
    for variant, paths in frozen_views().items():
        for entry in paths:
            path = entry[3:] if entry.startswith("../") else entry
            if path.endswith(".f90") and not path.startswith("volume/NVEL/") and entry not in includes:
                selected.setdefault(path, set()).add(variant)
    preload(sorted(selected))
    result: dict[str, dict[str, set[str]]] = {}
    for path, variants in selected.items():
        for unit in units(list(frozen(path))):
            for name in [unit["name"]] + [e["name"] for e in unit["entries"]]:
                result.setdefault(name, {})[path] = variants
    return result


def dispatched(batches) -> list[str]:
    return [n for b in batches for n in BATCHES[b]]


def plan(names: list[str]) -> dict:
    """Implementation files, new names and modules of the dispatched names."""
    defs = frozen_definitions()
    every = set(dispatched(BATCHES))
    sources: dict[str, dict] = {}
    for name in names:
        for path, variants in defs[name].items():
            info = sources.setdefault(path, {"variants": set(), "rename": {}})
            info["variants"] |= variants
    for path, info in sources.items():
        variants = sorted(info["variants"])
        top = units(list(frozen(path)))
        for unit in top:
            for name in [unit["name"]] + [e["name"] for e in unit["entries"]]:
                if name in every:
                    tag = implementation_tag(path, sorted(defs[name][path]), name)
                    info["rename"][name] = (f"{name}_{tag}", f"{name}_FVS_{tag}")
        main = next((u["name"] for u in top if u["name"] in info["rename"]), None)
        # A stub's host routine (EXCLIM...) is not dispatched: it keeps its name
        # in module HOST_STUB_MOD, and its ENTRY points are the implementations.
        info["stub_host"] = keeps_host(path, top, info["rename"])
        info["main"] = top[0]["name"] if info["stub_host"] else main
        info["others"] = [u["name"] for u in top if u["name"] not in info["rename"]]
        # ENTRY points of a dispatched unit that are not themselves dispatched
        # (SP11's NIFMHAB, CIPVG, CIS9B, ECMOIST, EMMD; the cover stub's
        # CVACTV; econ's SETPRETENDSTATUS) keep their names.
        info["kept"] = [e["name"] for u in top if u["name"] in info["rename"] or info["stub_host"]
                        for e in u["entries"] if e["name"] not in info["rename"]]
        info["implicit"] = all(any(re.match(r"^implicit\b", c, re.I) for _, _, c in
                                   statements(list(frozen(path))[u["header_end"] + 1:u["end"]])) for u in top)
        info["variants"] = variants
    return sources


def resolve_names(path: str, info: dict) -> list[str]:
    """Pick each name's actual new spelling (NAME_TAG, or NAME_FVS_TAG after an NVEL clash)."""
    problems = []
    chosen = {}
    if info.get("stub_host"):
        tag = "STUB" if is_stub(path) else implementation_tag(path, info["variants"], info["main"])
        module_file = str(Path(path).parent / f"{info['main'].lower()}_{tag.lower()}_mod.f90")
        if not (ARGS.root / module_file).exists():
            return [f"{path}: no module file {module_file}"]
        info["module_file"], info["module"] = module_file, f"{info['main']}_{tag}_MOD"
        text = "\n".join(current(module_file))
        for name, spellings in info["rename"].items():
            chosen[name] = spellings[0] if re.search(r"\b" + spellings[0] + r"\b", text) else None
            if chosen[name] is None:
                problems.append(f"{module_file}: no renamed {name}")
        info["new"] = chosen
        return problems
    for candidate in (0, 1):
        main_new = info["rename"][info["main"]][candidate]
        module_file = str(Path(path).parent / (main_new.lower() + "_mod.f90"))
        if (ARGS.root / module_file).exists():
            info["module_file"], info["module"] = module_file, main_new + "_MOD"
            text = "\n".join(current(module_file))
            for name, spellings in info["rename"].items():
                chosen[name] = next((s for s in spellings if re.search(r"\b" + s + r"\b", text)), None)
                if chosen[name] is None:
                    problems.append(f"{module_file}: no renamed {name}")
            info["new"] = chosen
            return problems
    return [f"{path}: no module file for {info['main']}"]


def allowed_imports(modules: dict[str, set[str]], line: str) -> bool:
    m = re.match(r"^\s*use (\w+), only: ([\w, ]+)$", line)
    return bool(m and m[1].upper() in modules and
                {n.strip().upper() for n in m[2].split(",")} <= modules[m[1].upper()])


def drop_interfaces(lines: list[str], names: set[str]) -> list[str]:
    """Frozen lines without interface blocks that declare only dispatched names."""
    out, i = [], 0
    while i < len(lines):
        if re.match(r"^\s*interface\s*$", code_part(lines[i])[0], re.I):
            j = i
            while not re.match(r"^\s*end\s*interface", code_part(lines[j])[0], re.I):
                j += 1
            block = "\n".join(code_part(x)[0] for x in lines[i:j + 1])
            declared = {m[1].upper() for m in re.finditer(r"(?im)^\s*(?:subroutine|function)\s+(\w+)", block)}
            if declared and declared <= names:
                i = j + 1
                continue
            if declared & names:
                # Only the dispatched procedures' interface bodies go.
                out.append(lines[i])
                k = i + 1
                while k < j:
                    m = re.match(r"(?i)^\s*(?:subroutine|function)\s+(\w+)", code_part(lines[k])[0])
                    if m and m[1].upper() in names:
                        while not re.match(r"(?i)^\s*end\s*(subroutine|function)", code_part(lines[k])[0]):
                            k += 1
                        k += 1
                        continue
                    out.append(lines[k])
                    k += 1
                out.append(lines[j])
                i = j + 1
                continue
        out.append(lines[i])
        i += 1
    return out


def strip_continued(line: str, names: set[str]) -> str | None:
    """A continuation line of a declaration (`&RDRANN,RRNINF(IRRTRE),...`)
    without the moved names it lists (SP08's RD whole-file moves), or None."""
    code = code_part(line)[0].rstrip()
    if not code.lstrip().startswith("&"):
        return None
    for name in names:
        if re.search(r"(?i)\b" + name + r"\b(?!\s*\()", code):
            stripped = re.sub(r"(?i),\s*" + name + r"\b(?!\s*\()", "", code, count=1)
            if stripped == code:
                stripped = re.sub(r"(?i)\b" + name + r"\b(?!\s*\()\s*,\s*", "", code, count=1)
            code = stripped
    return code


def compare(path: str, old: list[str], new: list[str], modules: dict[str, set[str]], names: set[str],
            pairs: set[tuple[str, str]] = frozenset(), key: str | None = None) -> list[str]:
    """Differences other than imports, removed declarations/interfaces and accepted pairs."""
    if TASK == "MOD13":
        names = names - MOD13_KEPT_INTERFACES.get(key or path, set())
    old = drop_interfaces(old, names)
    in_declaration = set()
    for first, last, code in statements(old):
        if DECL.match(code):
            in_declaration.update(old[k] for k in range(first, last + 1))
    reviewed = list(REVIEWED.get(key or path, []))
    problems = []
    matcher = difflib.SequenceMatcher(None, old, new, autojunk=False)
    for op, i1, i2, j1, j2 in matcher.get_opcodes():
        if op == "equal":
            continue
        rest_new = [line for line in new[j1:j2] if not allowed_imports(modules, line)]
        rest_old = []
        for line in old[i1:i2]:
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
            if (DECL.match(line) or line in in_declaration) and strip_names(line, names) == code_part(other)[0].rstrip() \
                    and strip_names(other, names) == code_part(other)[0].rstrip():
                continue
            if line in in_declaration and strip_continued(line, names) == code_part(other)[0].rstrip():
                continue
            if (line.strip().lower(), other.strip().lower()) in pairs:
                continue
            problems.append(f"{path}: {line.strip()!r} became {other.strip()!r}")
        for line in rest_new[len(rest_old):]:
            if (None, line) in reviewed:
                reviewed.remove((None, line))
                continue
            problems.append(f"{path}: added {line.strip()!r}")
    return problems


def check_module(path: str, info: dict, modules: dict[str, set[str]], names: set[str]) -> list[str]:
    old = list(frozen(path))
    top = units(old)
    first = top[0]["start"]
    module_file, module = info["module_file"], info["module"]
    text = current(module_file)
    problems = []
    header = old[:first]
    while header and not header[-1].strip():
        header.pop()
    if text[:len(header)] != header:
        problems.append(f"{module_file}: the frozen banner is not kept")
    try:
        start = text.index(f"module {module}")
        contains = text.index("contains", start)
        end = text.index(f"end module {module}")
    except ValueError:
        return [f"{module_file}: missing module {module} structure"]
    if not all(line.startswith("!") for line in text[len(header):start]):
        problems.append(f"{module_file}: unexpected lines before the module statement")
    head = [x for x in text[start + 1:contains] if x.strip()]
    expected_head = (["  implicit none"] if info["implicit"] else []) + ["  private"]
    if head[:len(expected_head)] != expected_head or not all(x.startswith("  public :: ") for x in head[len(expected_head):]):
        problems.append(f"{module_file}: header is not {'implicit none/' if info['implicit'] else ''}private/public")
    public = {n.strip().upper() for x in head[len(expected_head):] for n in x[len("  public :: "):].split(",")}
    expected = set(info["others"])
    for unit in top:
        for name in [unit["name"]] + [e["name"] for e in unit["entries"]]:
            expected.add(info["new"].get(name, name))
    if public != expected:
        problems.append(f"{module_file}: public {sorted(public)} is not {sorted(expected)}")
    body = text[contains + 1:end]
    while body and not body[0].strip():
        body.pop(0)
    while body and not body[-1].strip():
        body.pop()
    dedented = []
    for line in body:
        if line.strip() and not line.startswith("#"):
            if not line.startswith("  "):
                problems.append(f"{module_file}: unindented line {line!r}")
            line = line[2:]
        dedented.append(line)
    original = old[first:]
    while original and not original[-1].strip():
        original.pop()
    pairs = set()
    for unit in top:
        new = info["new"].get(unit["name"])
        end_name = new or unit["name"]
        pairs.add((old[unit["end"]].strip().lower(), f"end {unit['kind']} {end_name}".lower()))
        if new:
            header_line = old[unit["start"]]
            renamed = re.sub(r"(?i)\b(subroutine|function)(\s+)" + unit["name"] + r"\b",
                             lambda m: m[1] + m[2] + new, header_line, count=1)
            if unit["kind"] == "function":
                code, _ = code_part(renamed)
                renamed = code.rstrip() + f" result({unit['name']})" + renamed[len(code):]
            pairs.add((header_line.strip().lower(), renamed.strip().lower()))
        for entry in unit["entries"]:
            if entry["name"] in info["new"]:
                for line in old[unit["start"]:unit["end"]]:
                    if re.match(r"(?i)^\s*entry\s+" + entry["name"] + r"\b", line):
                        pairs.add((line.strip().lower(), re.sub(
                            r"(?i)^(\s*entry\s+)" + entry["name"] + r"\b",
                            lambda m: m[1] + info["new"][entry["name"]], line, count=1).strip().lower()))
    # SP12e: calls among the renamed units use the new names, and none may
    # use an old one: an old name would reach NVEL's routine of that name.
    if TASK == "SP12" and path in SP12_RENAMED_CALLS:
        for line in old:
            m = re.match(r"(?i)^(\s*call\s+)(\w+)(\s*\(.*)$", line)
            if m and m[2].upper() in SP12_RENAMED_CALLS[path] and m[2].upper() in info["new"]:
                pairs.add((line.strip().lower(), (m[1] + info["new"][m[2].upper()] + m[3]).strip().lower()))
        for _, _, code in statements(text):
            m = re.match(r"(?i)^call\s+(\w+)", code)
            if m and m[1].upper() in SP12_RENAMED_CALLS[path]:
                problems.append(f"{module_file}: calls {m[1].upper()}, NVEL's name, not {info['new'][m[1].upper()]}")
    return problems + compare(module_file, original, dedented, modules, names, pairs, key=path)


def check_legacy(path: str, info: dict) -> list[str]:
    """Wrappers for the units and ENTRY points that keep their names, or no legacy file at all."""
    keep = set(info["others"]) | set(info.get("kept", []))
    if not keep:
        return [f"{path}: legacy file still exists"] if (ARGS.root / path).exists() else []
    return check_whole_wrappers(path, {"module": info["module"]}, keep)


def whole_file_plan(batches) -> dict:
    plan = {}
    for batch in batches:
        for path in WHOLE_FILES.get(batch, ()):
            top = units(list(frozen(path)))
            # MOD10's file-stem module name, or the first procedure's where
            # several variants have a file of that name (cubrds.f90).
            repeated = len({e for files in frozen_views().values() for e in files
                            if e.endswith("/" + Path(path).name)}) > 1
            main = top[0]["name"] if repeated else Path(path).stem.upper()
            names = []
            for unit in top:
                names += [unit["name"]] + [e["name"] for e in unit["entries"]]
            implicit = all(any(re.match(r"^implicit\b", c, re.I) for _, _, c in
                               statements(list(frozen(path))[u["header_end"] + 1:u["end"]])) for u in top)
            plan[path] = {"module": f"{main}_MOD", "module_file": str(Path(path).parent / f"{main.lower()}_mod.f90"),
                          "names": names, "implicit": implicit, "batch": batch,
                          "functions": {u["name"] for u in top if u["kind"] == "function"}}
    return plan


def check_whole_module(path: str, info: dict, modules: dict[str, set[str]], names: set[str]) -> list[str]:
    """MOD10/MOD11 shape: frozen units indented, bare END completed, nothing renamed."""
    fake = {"module_file": info["module_file"], "module": info["module"], "implicit": info["implicit"],
            "others": info["names"], "new": {}}
    return check_module(path, fake, modules, names | info["functions"])


def check_whole_wrappers(path: str, info: dict, only: set[str] | None = None) -> list[str]:
    old = list(frozen(path))
    new = current(path)
    problems, seen = [], set()
    expected = {}
    for unit in units(old):
        types = typed(old, unit)
        expected[unit["name"]] = (unit["kind"], unit["args"], types)
        for entry in unit["entries"]:
            expected[entry["name"]] = ("subroutine", entry["args"], types)
    if only is not None:
        expected = {n: v for n, v in expected.items() if n in only}
    for unit in units(new):
        name = unit["name"]
        seen.add(name)
        if name not in expected:
            problems.append(f"{path}: unexpected wrapper {name}")
            continue
        kind, args, types = expected[name]
        if unit["kind"] != kind or unit["args"] != args:
            problems.append(f"{path}: {name} is {unit['kind']}({','.join(unit['args'])}), was {kind}({','.join(args)})")
        mine = dummy_types(new, unit)
        for arg in args + ([name] if kind == "function" else []):
            if mine.get(arg) != types.get(arg, implicit_type(arg)):
                problems.append(f"{path}: {name} declares {arg} as {mine.get(arg)}, was {types.get(arg)}")
        body = [c for _, _, c in statements(new[unit["header_end"] + 1:unit["end"]]) if c]
        call = f"call {name}_CHECKED({','.join(args)})"
        if kind == "function":
            call = f"{name} = {name}_CHECKED({','.join(args)})"
        executable = [c for c in body if not (c.lower().startswith(("use ", "implicit none", "include"))
                                              or TYPE_DECL.match(c))]
        if body[0] != f"use {info['module']}, only: {name}_CHECKED => {name}" or executable != [call, "return"]:
            problems.append(f"{path}: {name} does not only forward to {name}_CHECKED")
    problems += [f"{path}: no wrapper for {n}" for n in sorted(set(expected) - seen)]
    return problems


def implicit_type(name: str) -> str:
    return "integer" if name[0] in "IJKLMN" else "real"


def typed(lines: list[str], unit: dict) -> dict[str, str]:
    """dummy_types, plus undeclared dummies typed by the unit's IMPLICIT statements.

    SP11's FMPOFL_NPROB declares nothing: `implicit double precision (A-H,O-Z)`
    makes its four dummies DOUBLE PRECISION, which the default rule would miss.
    A function's result type may also be given in its header.
    """
    types = dummy_types(lines, unit)
    rules = {}
    stop = unit["contains"] if unit["contains"] is not None else unit["end"]
    for _, _, code in statements(lines[unit["header_end"] + 1:stop]):
        m = re.match(r"(?i)^implicit\s+(?!none)(.+?)\s*\(([^)]*)\)\s*$", code)
        if m:
            kind = m[1].lower().replace(" ", "")
            for span in m[2].split(","):
                first, _, last = span.strip().upper().partition("-")
                for code_point in range(ord(first), ord(last or first) + 1):
                    rules[chr(code_point)] = kind
    for name in unit["args"] + [a for e in unit["entries"] for a in e["args"]] + [unit["name"]]:
        if name not in types and name[0] in rules:
            types[name] = rules[name[0]]
    # MOD13e: SSTGHP types six array dummies implicitly and bounds them only
    # in a DIMENSION statement; they keep those bounds.
    for _, _, code in statements(lines[unit["header_end"] + 1:stop]):
        if code.lower().startswith("dimension"):
            for ent in split_top(code[9:].lstrip(" :")):
                m = re.match(r"([A-Za-z]\w*)\s*(\(.*\))", ent)
                name = m[1].upper()
                dummies = unit["args"] + [a for e in unit["entries"] for a in e["args"]]
                if name in dummies and name not in types:
                    types[name] = implicit_type(name) + m[2].replace(" ", "").upper()
    # SP08: bounds that use the unit's own integer constants (ECVOL's
    # MAX_DIA_TYPE and MAX_VOL_TYPE) are compared by value, as a binding is.
    if TASK == "SP08":
        local = {}
        for _, _, code in statements(lines[unit["header_end"] + 1:stop]):
            m = re.match(r"(?i)^integer\s*,\s*parameter\s*::\s*(.*)$", code)
            for part in (m[1].split(",") if m else []):
                key, _, value = part.partition("=")
                if value.strip().isdigit():
                    local[key.strip().upper()] = value.strip()
        for name, text in list(types.items()):
            for key, value in local.items():
                text = re.sub(r"\b" + key + r"\b", value, text)
            types[name] = text
    # A function typed in its header (MOD14b's `logical function FMCHKFWT`).
    head = re.match(r"(?i)^\s*(.*?)\s*\bfunction\b", unit["header"])
    prefix = re.sub(r"(?i)\b(recursive|pure|elemental)\b", "", head[1]).strip() if head else ""
    if unit["kind"] == "function" and prefix and unit["name"] not in types:
        types[unit["name"]] = prefix.lower().replace(" ", "")
    return types


def own_name(path: str, name: str) -> str:
    """The dispatched name of an implementation: its frozen name, or (SP12) its own name."""
    return SP12_OWN_NAMES.get((path, name), name) if TASK == "SP12" else name


def frozen_name(name: str) -> str:
    """The frozen name an own dispatched name stands for (NATCRS_ARGS13 -> NATCRS)."""
    if TASK == "SP12":
        return next((n for (_, n), own in SP12_OWN_NAMES.items() if own == name), name)
    return name


def implementations(name: str, sources: dict) -> list:
    """(path, info) of the implementations a dispatched name binds."""
    old = frozen_name(name)
    return [(p, i) for p, i in sources.items() if old in i["rename"] and own_name(p, old) == name]


def check_dispatcher(host: str, group_names: list[str], sources: dict) -> tuple[list[str], dict]:
    """Forwarders, binding routines and external wrappers of one dispatcher file."""
    path = f"dispatch/{host.lower()}_mod.f90"
    if not (ARGS.root / path).exists():
        return [f"{path}: missing"], {}
    text = current(path)
    module = f"{host}_MOD"
    problems = []
    if units(text):
        problems.append(f"{path}: holds more than module {module}")
    # The legacy externals are in a separate file, so that no file uses a
    # module it defines (gfortran's dependency file would make that circular).
    ext_path = f"dispatch/{host.lower()}_ext.f90"
    ext = current(ext_path) if (ARGS.root / ext_path).exists() else []
    found = {u["name"]: u for u in units(ext)}
    try:
        start = text.index(f"module {module}")
        end = text.index(f"end module {module}")
    except ValueError:
        return [f"{path}: missing module {module}"], {}
    inner = text[start:end + 1]
    generics = {m[1].upper() for line in inner for m in [re.match(r"^\s*interface\s+(\w+)\s*$", line)] if m}
    binds: dict[str, list[str]] = {}
    for name in group_names:
        # A stub now declares the real routine's arguments (reviewed), so the
        # dispatcher's contract comes from the real implementations.
        old = frozen_name(name)
        refs = [(p, i) for p, i in implementations(name, sources) if not is_stub(p)] or \
            implementations(name, sources)
        signatures, spellings = {}, {}
        for p, info in refs:
            unit = next(u for u in units(list(frozen(p))) if old in [u["name"]] + [e["name"] for e in u["entries"]])
            args = unit["args"] if unit["name"] == old else next(e["args"] for e in unit["entries"] if e["name"] == old)
            types = typed(list(frozen(p)), unit)
            key = tuple(types.get(a, implicit_type(a)) for a in args)
            signatures.setdefault(key, (args, unit["kind"] if unit["name"] == old else "subroutine"))
            spellings.setdefault(key, []).append(args)
        bind_names = sorted(m[1].upper() for line in inner for m in [re.match(r"^\s*subroutine\s+(" + name + r"(?:_\w+)?_BIND)\(IMPL\)", line, re.I)] if m
                            and not any(o != name and o.startswith(name + "_") and m[1].upper().startswith(o + "_")
                                        for o in group_names))
        binds[name] = bind_names
        if name in generics:
            if len(signatures) < 2:
                problems.append(f"{path}: {name} is generic but has one argument list")
            if name in found:
                problems.append(f"{path}: generic {name} has an external procedure")
            # Each specific forwards every dummy, in order, to its bound
            # pointer and declares one of the frozen argument lists (added for
            # SP09 + MOD14; MOD12b's generics pass it too). The compiler
            # cannot see two arguments of one type swapped here.
            tail = inner[inner.index("contains"):]
            specifics = {u["name"]: u for u in units(tail)}
            if len(bind_names) != len(signatures):
                problems.append(f"{path}: {name} has {len(bind_names)} specifics for {len(signatures)} argument lists")
            for bind in bind_names:
                stem = bind[:-len("_BIND")]
                proc = specifics.get(stem)
                if proc is None:
                    problems.append(f"{path}: no specific {stem}")
                    continue
                body = [c for _, _, c in statements(tail[proc["header_end"] + 1:proc["end"]]) if c]
                executable = [c for c in body if not (c.lower().startswith(("use ", "implicit none", "include"))
                                                      or TYPE_DECL.match(c))]
                if executable != [f"if (.not.associated({stem}_IMPL)) call DISPATCH_UNBOUND('{name}')",
                                  f"call {stem}_IMPL({','.join(proc['args'])})"]:
                    problems.append(f"{path}: {stem} does not only forward to {stem}_IMPL")
                mine = dummy_types(tail, proc)
                key = tuple(mine.get(a, implicit_type(a)) for a in proc["args"])
                if key not in signatures or proc["args"] not in spellings[key]:
                    problems.append(f"{path}: {stem} declares ({','.join(proc['args'])}), no frozen argument list")
            continue
        if len(bind_names) != len(signatures) and len(bind_names) != 1:
            problems.append(f"{path}: {name} has {len(bind_names)} binding routines for {len(signatures)} argument lists")
        args, kind = next(iter(signatures.values()))
        proc = next((u for u in units(inner[inner.index("contains"):]) if u["name"] == name), None)
        if proc is None:
            problems.append(f"{path}: no module procedure {name}")
            continue
        if not any(proc["args"] == a for v in spellings.values() for a in v):
            problems.append(f"{path}: {name} takes ({','.join(proc['args'])}), frozen ({','.join(args)})")
        args = proc["args"]
        body = [c for _, _, c in statements(inner[inner.index("contains"):][proc["header_end"] + 1:proc["end"]]) if c]
        executable = [c for c in body if not (c.lower().startswith(("use ", "implicit none", "include"))
                                              or TYPE_DECL.match(c))]
        call = (f"{name} = {name}_IMPL({','.join(args)})" if kind == "function" else f"call {name}_IMPL({','.join(args)})")
        if len(signatures) == 1:
            if executable != [f"if (.not.associated({name}_IMPL)) call DISPATCH_UNBOUND('{name}')", call]:
                problems.append(f"{path}: {name} does not only forward to {name}_IMPL")
        else:
            labels = [b[len(name) + 1:-5] for b in bind_names]
            expected = []
            for k, label in enumerate(labels):
                expected += [f"{'if' if k == 0 else 'else if'} (associated({name}_{label}_IMPL)) then",
                             f"call {name}_{label}_IMPL({','.join(args)})"]
            expected += ["else", f"call DISPATCH_UNBOUND('{name}')", "end if"]
            if executable != expected:
                problems.append(f"{path}: {name} does not only forward to its bound implementation")
        # External wrapper with the legacy contract. An own name (SP12's
        # NATCRS_ARGS13) is new and has none; NVEL owns VOLEQDEF's external.
        wrapper = found.get(name)
        if TASK == "SP12" and (name in SP12_NVEL_NAMES or name != frozen_name(name)):
            if wrapper is not None:
                problems.append(f"{path}: {name} has an external procedure")
            continue
        if wrapper is None:
            problems.append(f"{path}: no external {name}")
            continue
        wtypes = dummy_types(ext, wrapper)
        for sig in signatures:
            for arg, t in zip(args, sig):
                got = wtypes.get(arg)
                if got != t and not (len(signatures) > 1 and got and got.startswith("character(len=*)")
                                     and t.startswith("character")):
                    problems.append(f"{path}: external {name} declares {arg} as {got}, frozen {t}")
        wbody = [c for _, _, c in statements(ext[wrapper["header_end"] + 1:wrapper["end"]]) if c]
        wexec = [c for c in wbody if not (c.lower().startswith(("use ", "implicit none", "include")) or TYPE_DECL.match(c))]
        wcall = (f"{name} = {name}_CHECKED({','.join(args)})" if kind == "function" else f"call {name}_CHECKED({','.join(args)})")
        if wbody[0] != f"use {module}, only: {name}_CHECKED => {name}" or wexec != [wcall, "return"]:
            problems.append(f"{path}: external {name} does not only forward to {name}_CHECKED")
    for line_no, line in enumerate(inner):
        m = re.match(r"^\s*subroutine\s+(\w+_BIND)\(IMPL\)", line, re.I)
        if m:
            body = [x.strip() for x in inner[line_no + 1:line_no + 3]]
            stem = m[1][:-5]
            if body != [f"procedure({stem}_IFACE) :: IMPL", f"{stem}_IMPL => IMPL"] or \
                    inner[line_no + 3].strip() != f"end subroutine {m[1]}":
                problems.append(f"{path}: {m[1]} does more than bind {stem}_IMPL")
    externals = set(found) - set(group_names)
    if externals:
        problems.append(f"{ext_path}: unexpected external procedures {sorted(externals)}")
    if ext and not set(group_names) - generics:
        problems.append(f"{ext_path}: only generic names, so there should be no external file")
    return problems, binds


def check_binders(names: list[str], sources: dict, binds: dict) -> list[str]:
    problems = []
    every = set(dispatched(BATCHES)) | set(TASKS[TASK].get("own_names", ()))
    for variant, vdir in VARIANT_DIRS.items():
        path = f"{vdir}/bindimpl_{variant}_mod.f90"
        if not (ARGS.root / path).exists():
            problems.append(f"{path}: missing")
            continue
        calls = []
        for line in current(path):
            m = re.match(r"^\s*call (\w+)\((\w+)\)\s*$", line)
            if m:
                calls.append((m[1].upper(), m[2].upper()))
        expected = {}
        for name in names:
            old = frozen_name(name)
            for p, info in implementations(name, sources):
                if variant in frozen_definitions()[old].get(p, set()):
                    expected[name] = info["new"][old]
            # SP12: a variant that linked NVEL's routine binds the adapter.
            if TASK == "SP12" and name in SP12_NVEL_NAMES and SP12_NVEL_NAMES[name][2] in frozen_views()[variant]:
                expected[name] = SP12_NVEL_NAMES[name][0]
        bound = {}
        for bind, impl in calls:
            name = next((n for n in every if bind.startswith(n + "_") and bind[len(n) + 1:] in
                         (["BIND"] + [b[len(n) + 1:] for b in binds.get(n, [])])), None)
            if name is None or bind not in binds.get(name, [f"{name}_BIND"]):
                if name in names:
                    problems.append(f"{path}: unknown binding {bind}")
                continue
            if name in bound:
                problems.append(f"{path}: {name} is bound twice")
            bound[name] = impl
        for name in names:
            if expected.get(name) != bound.get(name):
                problems.append(f"{path}: {name} bound to {bound.get(name)}, expected {expected.get(name)}")
    return problems


def check_manifests(sources: dict, whole: dict) -> list[str]:
    problems = []
    for variant, old in frozen_views().items():
        new = (ARGS.root / f"bin/FVS{variant}_sourceList.txt").read_text().split("\n")
        expected = []
        for entry in old:
            path = entry[3:] if entry.startswith("../") else None
            if biogrp() and variant in FMBIOGRP and path == f"{FMBIOGRP[variant]}/FMBIOGRP.f90":
                expected.append(f"../{FMBIOGRP[variant]}/fmbiogrp_{variant}_mod.f90")
                continue
            if path in whole:
                expected += ["../" + whole[path]["module_file"], entry]
                continue
            if path in sources:
                expected.append("../" + sources[path]["module_file"])
                if sources[path]["others"] or sources[path]["kept"]:
                    expected.append(entry)
                continue
            expected.append(entry)
        if TASK == "SP12":
            # SP12b drops the per-variant DGCONS_ENTRY includes. SP12e adds the
            # NVEL adapter where NVEL's voleqdef.f90 was linked, and links into
            # BC the NVEL block that every other variant links.
            expected = [x for x in expected if x[3:] not in SP12_REMOVED]
            adapter, _, nvel_source = SP12_NVEL_NAMES["VOLEQDEF"]
            if nvel_source in old:
                expected.append("../" + SP12_ADDED[0])
            elif variant == "bc":
                expected += [x for x in frozen_views()["ie"] if x.startswith("../volume/NVEL/") and x not in expected]
        rest = [x for x in new if not x.startswith("../dispatch/")
                and x != f"../{VARIANT_DIRS[variant]}/bindimpl_{variant}_mod.f90"]
        expected = [x for x in expected if not x.startswith("../dispatch/")
                    and x != f"../{VARIANT_DIRS[variant]}/bindimpl_{variant}_mod.f90"]
        # Files moved by batches not being checked keep whatever they are now.
        if rest != expected and [x for x in rest if x not in expected] + [x for x in expected if x not in rest]:
            extra = [x for x in rest if x not in expected]
            missing = [x for x in expected if x not in rest]
            problems.append(f"bin/FVS{variant}_sourceList.txt: extra {extra[:5]} missing {missing[:5]}")
        disp = {x for x in new if x.startswith("../dispatch/")}
        # The task's dispatchers join those the frozen manifest already had.
        need = {"../dispatch/dispatch_mod.f90"} | {x for x in old if x.startswith("../dispatch/")}
        need |= {f"../dispatch/{h.lower()}_mod.f90" for h in HOSTS}
        need |= {f"../dispatch/{h.lower()}_ext.f90" for h in HOSTS
                 if (ARGS.root / f"dispatch/{h.lower()}_ext.f90").exists()}
        if disp != need:
            problems.append(f"bin/FVS{variant}_sourceList.txt: dispatchers {sorted(disp ^ need)} differ")
    return problems


def check_nvel_adapter() -> list[str]:
    """SP12e: VOLEQDEF_NVEL only forwards its frozen arguments, in order, to NVEL's VOLEQDEF.

    Its dummies and the interface it declares for NVEL's external both have
    the frozen VOLEQDEF's types (BC's copy, which NVEL's matches).
    """
    adapter, path, _ = SP12_NVEL_NAMES["VOLEQDEF"]
    module = adapter + "_MOD"
    if not (ARGS.root / path).exists():
        return [f"{path}: missing"]
    text = current(path)
    unit = next(u for u in units(list(frozen("volume/voleqdef.f90"))) if u["name"] == "VOLEQDEF")
    types = typed(list(frozen("volume/voleqdef.f90")), unit)
    args = ",".join(unit["args"])
    decls = [f"{types[a].split('(')[0] if not types[a].startswith('character') else types[a]} :: {a}"
             for a in unit["args"]]
    expected = (["module " + module, "implicit none", "private", f"public :: {adapter}", "contains",
                 f"subroutine {adapter}({args})", "implicit none"] + decls +
                ["interface", f"subroutine VOLEQDEF({args})", "implicit none"] + decls +
                ["end subroutine VOLEQDEF", "end interface", f"call VOLEQDEF({args})",
                 f"end subroutine {adapter}", f"end module {module}"])
    code = [c for _, _, c in statements(text) if c]
    return [] if code == expected else [f"{path}: is not only {adapter} forwarding to NVEL's VOLEQDEF"]


def blkinit_pairs(variant: str) -> list:
    v = variant.upper()
    if TASK in ("SP08", "SP09", "MOD14", "SP12", "MOD13"):
        return []
    if TASK == "SP11":
        if not biogrp():
            return []
        # BLKINIT's note on BINDIMPL now covers the fire families too.
        pairs = [(f"!     BINDIMPL_{v} RUNS FIRST: IT BINDS THE VARIANT'S EQUATION",
                  f"!     BINDIMPL_{v} RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE"),
                 ("!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10).",
                  "!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).")]
        if variant in FMBIOGRP:
            pairs += [(None, "!"),
                      (None, f"!     FMBIOGRP_{v} SETS THE NATIVE JENKINS BIOMASS GROUPS THAT FMCBLK_BASE"),
                      (None, "!     TOOK FROM A MANIFEST-SELECTED INCLUDE UNTIL SP11 + MOD14."),
                      (None, f"  call FMBIOGRP_{v}")]
        return pairs
    return [(None, "!"), (None, f"!     BINDIMPL_{v} RUNS FIRST: IT BINDS THE VARIANT'S EQUATION"),
            (None, "!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10)."),
            (None, f"  use BINDIMPL_{v}_MOD, only: BINDIMPL_{v}"), (None, f"  call BINDIMPL_{v}")]


def definitions_left(names: set[str], sources: dict) -> list[str]:
    """Top-level or ENTRY definitions of dispatched names outside their dispatchers."""
    problems = []
    for manifest in sorted((ARGS.root / "bin").glob("FVS??_sourceList.txt")):
        for entry in manifest.read_text().split():
            path = entry[3:]
            if not path.endswith(".f90") or path.startswith(("volume/NVEL/", "dispatch/")):
                continue
            if not (ARGS.root / path).exists():
                problems.append(f"{manifest.name}: {path} does not exist")
                continue
            for unit in units(current(path)):
                for name in [unit["name"]] + [e["name"] for e in unit["entries"]]:
                    if name in names:
                        problems.append(f"{path}: still defines {name}")
    return sorted(set(problems))


def check_dec_moves(whole: dict) -> list[str]:
    """MOD13: each exported wrapper keeps its !DEC$ attributes; no module body has any."""
    problems = []
    for path, info in sorted(whole.items()):
        if info["batch"] not in ARGS.batch:
            continue
        if any(line.lstrip().upper().startswith("!DEC$") for line in current(info["module_file"])):
            problems.append(f"{info['module_file']}: a module procedure keeps !DEC$ attributes")
        new = current(path)
        for unit in units(new):
            wanted = MOD13_DEC_MOVES.get(path, {}).get(unit["name"], [])
            have = [x for x in new[unit["start"]:unit["end"]] if x.upper().startswith("!DEC$")]
            if have != wanted:
                problems.append(f"{path}: wrapper {unit['name']} has DEC lines {have}, not {wanted}")
    return problems


def biogrp() -> bool:
    """FMBIOGRP's initializers came with the FMCBLK batch (MOD14a)."""
    return TASK == "SP11" and "MOD14a" in ARGS.batch


def check_fmbiogrp() -> list[str]:
    """SP11: BC, IE and KT's FMBIOGRP includes became FMBIOGRP_XX initializers.

    Each module holds the include's assignment unchanged in subroutine
    FMBIOGRP_XX (with the PRGPRM and FMPROP includes it needs), the include and
    its fortran_includes.txt entry are gone, and the variant's BLKINIT calls it
    right after FMCBLK_BASE.
    """
    problems = []
    includes = (ARGS.root / "bin/fortran_includes.txt").read_text().split()
    for variant, directory in FMBIOGRP.items():
        v = variant.upper()
        old_path = f"{directory}/FMBIOGRP.f90"
        path = f"{directory}/fmbiogrp_{variant}_mod.f90"
        if (ARGS.root / old_path).exists() or old_path in includes:
            problems.append(f"{old_path}: still present or listed as an include")
        if not (ARGS.root / path).exists():
            problems.append(f"{path}: missing")
            continue
        old = [c for _, _, c in statements(list(frozen(old_path))) if c]
        text = current(path)
        found = units(text)
        if [u["name"] for u in found] or f"module FMBIOGRP_{v}_MOD" not in text:
            problems.append(f"{path}: is not module FMBIOGRP_{v}_MOD")
            continue
        start = text.index(f"  subroutine FMBIOGRP_{v}")
        end = text.index(f"  end subroutine FMBIOGRP_{v}")
        body = [c for _, _, c in statements(text[start + 1:end]) if c]
        expected = ["implicit none", "include 'PRGPRM.f90'", "include 'FMPROP.f90'"] + old
        if body != expected:
            problems.append(f"{path}: FMBIOGRP_{v} is not the frozen assignment")
        blk = [c for _, _, c in statements(current(f"{VARIANT_DIRS[variant]}/blkdat.f90")) if c]
        if f"call FMBIOGRP_{v}" not in blk or blk.index(f"call FMBIOGRP_{v}") != blk.index("call FMCBLK_BASE") + 1:
            problems.append(f"{VARIANT_DIRS[variant]}/blkdat.f90: BLKINIT does not call FMBIOGRP_{v} after FMCBLK_BASE")
    return problems


HOSTS: list[str] = []
WHOLE: dict = {}


def main() -> int:
    global ARGS
    first = argparse.ArgumentParser(add_help=False)
    first.add_argument("--task", choices=sorted(TASKS), default="MOD13")
    configure(first.parse_known_args()[0].task)
    spec = TASKS[TASK]
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--task", choices=sorted(TASKS), default="MOD13",
                        help="MOD12 (equations, MOD12 + SP10), SP11 (fire, SP11 + MOD14), SP08 (stubbed "
                             "extensions, SP08 + MOD14), SP09 (establishment, SP09 + MOD14), MOD14 "
                             "(stub-only extensions), SP12 (remaining collisions) or MOD13 (core "
                             "orchestration; default)")
    parser.add_argument("--frozen", default=spec["frozen"],
                        help="Commit before the task (PRE_MOD12, PRE_SP11, PRE_SP08, PRE_SP09, PRE_MOD14, "
                             "PRE_SP12 or PRE_MOD13)")
    parser.add_argument("--candidate", default=spec["candidate"],
                        help="Commit to check instead of the working tree (default MOD12_DONE for MOD12, "
                             "SP11_DONE for SP11, SP08_DONE for SP08, SP09_DONE for SP09, MOD14_DONE for "
                             "MOD14, SP12_DONE for SP12)")
    parser.add_argument("--batch", nargs="+", choices=sorted(BATCHES) + sorted(WHOLE_FILES),
                        default=sorted(BATCHES) + sorted(WHOLE_FILES))
    parser.add_argument("--build-tree", type=Path,
                        help="Tree already built for IE and the variants selected for whole-file probes")
    parser.add_argument("--static-only", action="store_true", help="Skip the compiler controls")
    parser.add_argument("--root", type=Path, default=ROOT, help="Read the working tree from this copy")
    ARGS = parser.parse_args()
    if TASK == "SP11" and "MOD14a" not in ARGS.batch:
        REVIEWED.pop("fire/base/fmcblk.f90", None)
    with tempfile.TemporaryDirectory(prefix="mfvs-dispatch-candidate-") as holder:
        if ARGS.candidate:
            # Check a commit: its tree, extracted, stands in for the working tree.
            ARGS.root = Path(holder) / "tree"
            ARGS.root.mkdir()
            archive = subprocess.run(["git", "-C", str(ROOT), "archive", ARGS.candidate], capture_output=True,
                                     check=True).stdout
            subprocess.run(["tar", "-x", "-C", str(ARGS.root)], input=archive, check=True)
        return check()


def check() -> int:

    # Only the batches being checked are planned, so a batch can be checked
    # before the later ones of its task exist.
    every = dispatched(sorted(b for b in BATCHES if b in ARGS.batch))
    names = set(every)
    sources = plan(every)
    problems = []
    for path, info in sources.items():
        problems += resolve_names(path, info)
    # Group names by dispatcher host: the first top-level dispatched name of a file group.
    hosts, groups = {}, {}
    if TASK == "SP08":
        # One dispatcher per extension, named after its stub's host routine.
        hosts = {name: SP08_HOSTS[batch] for batch in sorted(BATCHES) if batch in ARGS.batch
                 for name in BATCHES[batch]}
    renamed_only = set(TASKS[TASK].get("renamed_only", ()))
    if TASK == "SP12":
        # One dispatcher per batch; an own name joins its frozen name's group,
        # and names that are only renamed (NVEL's) have none.
        hosts = {name: SP12_HOSTS[batch] for batch in sorted(BATCHES) if batch in ARGS.batch
                 for name in BATCHES[batch] if name not in renamed_only}
        for (_, old), own in SP12_OWN_NAMES.items():
            if old in hosts:
                hosts[own] = hosts[old]
    for path, info in sources.items():
        top = [u["name"] for u in units(list(frozen(path))) if u["name"] in info["rename"]]
        if not top:
            continue
        host = hosts.get(top[0], top[0])
        for name in info["rename"]:
            if name not in renamed_only:
                hosts.setdefault(name, host)
    for name, host in hosts.items():
        groups.setdefault(host, []).append(name)
    HOSTS[:] = sorted(groups)
    whole = whole_file_plan(sorted(b for b in WHOLE_FILES if b in ARGS.batch))
    WHOLE.update(whole)
    modules = {f"{h}_MOD": set(g) for h, g in groups.items()}
    for path, info in whole.items():
        modules[info["module"]] = set(info["names"])
    moved_names = names | {n for info in whole.values() for n in info["names"]}
    for path, info in sources.items():
        if (info["others"] or info["kept"]) and "module" in info:
            modules[info["module"]] = set(info["others"]) | set(info["kept"])
    if biogrp():
        for variant in FMBIOGRP:
            modules[f"FMBIOGRP_{variant.upper()}_MOD"] = {f"FMBIOGRP_{variant.upper()}"}
    selected = set(dispatched([b for b in ARGS.batch if b in BATCHES]))
    selected |= {own for own in TASKS[TASK].get("own_names", ()) if frozen_name(own) in selected}
    binds = {}
    for host, group in sorted(groups.items()):
        found, b = check_dispatcher(host, group, sources)
        binds.update(b)
        if set(group) & selected:
            problems += found
    for path, info in sorted(sources.items()):
        if "module" not in info or not set(info["rename"]) & selected:
            continue
        problems += check_module(path, info, modules, moved_names | set(info["others"]))
        problems += check_legacy(path, info)
    for path, info in sorted(whole.items()):
        if info["batch"] not in ARGS.batch:
            continue
        problems += check_whole_module(path, info, modules, moved_names)
        problems += check_whole_wrappers(path, info)
    bound_names = (names - set(TASKS[TASK].get("renamed_only", ()))) | set(TASKS[TASK].get("own_names", ()))
    problems += check_binders(sorted(bound_names), sources, binds)
    if biogrp():
        problems += check_fmbiogrp()
    problems += check_manifests(sources, whole)
    problems += definitions_left(names, sources)
    if TASK == "SP12" and "SP12e" in ARGS.batch:
        problems += check_nvel_adapter()
    if TASK == "MOD13":
        problems += check_dec_moves(whole)

    moved = set(sources) | {i["module_file"] for i in sources.values() if "module_file" in i}
    moved |= set(whole) | {i["module_file"] for i in whole.values()}
    if biogrp():
        moved |= {f"{d}/FMBIOGRP.f90" for d in FMBIOGRP.values()}
        moved |= {f"{d}/fmbiogrp_{v}_mod.f90" for v, d in FMBIOGRP.items()}
    if TASK == "SP12":
        # The deleted DGCONS_ENTRY includes and the new NVEL adapter (checked below).
        moved |= set(SP12_REMOVED) | set(SP12_ADDED)
    if ARGS.candidate:
        changed = [line.split("\t") for line in git("diff", "--name-status", "--no-renames", ARGS.frozen,
                                                     ARGS.candidate, "--", "*.f90").splitlines()]
    else:
        changed = [line.split("\t") for line in git("diff", "--name-status", "--no-renames", ARGS.frozen,
                                                     "--", "*.f90").splitlines()]
        changed += [["A", p] for p in git("ls-files", "--others", "--exclude-standard", "--", "*.f90").split()]
    if ARGS.root.resolve() != ROOT.resolve() and not ARGS.candidate:
        # A copy with planted changes: also check the files it changed.
        listed = {entry[1] for entry in changed}
        for path in sorted(ARGS.root.rglob("*.f90")):
            relative = path.relative_to(ARGS.root).as_posix()
            if relative in listed or relative.startswith(("tests/", "volume/NVEL/")):
                continue
            mine = ROOT / relative
            if not mine.exists() or mine.read_bytes() != path.read_bytes():
                changed.append(["M", relative])
    others = 0
    for status, path, *_ in changed:
        if path in moved or path.startswith(("tests/", "dispatch/")) or re.search(r"/bindimpl_\w\w_mod\.f90$", path):
            continue
        if status != "M":
            problems.append(f"{path}: {status} is not a moved file")
            continue
        others += 1
        old = list(frozen(path))
        new = current(path)
        variant = next((v for v, d in VARIANT_DIRS.items() if path == f"{d}/blkdat.f90"), None)
        if variant:
            REVIEWED.setdefault(path, []).extend(p for p in blkinit_pairs(variant) if p not in REVIEWED.get(path, []))
        problems += compare(path, old, new, modules, moved_names)
    for path, left in REVIEWED.items():
        home = sources.get(path) or whole.get(path) or {}
        if "module_file" in home:
            new = [x[2:] if x.startswith("  ") else x for x in current(home["module_file"])]
        elif not (ARGS.root / path).exists():
            problems.append(f"{path}: reviewed file is missing")
            continue
        else:
            new = current(path)
        old = list(frozen(path))
        missing = [pair for pair in left if (pair[0] is not None and pair[0] not in old)
                   or (pair[1] is not None and pair[1] not in new)]
        problems += [f"{path}: reviewed edit {pair} not present" for pair in missing]
    print(f"dispatch: {len(groups)} dispatchers, {sum(1 for i in sources.values() if 'module' in i)} "
          f"implementation modules; {others} other changed sources hold only imports, removed "
          "declarations and reviewed edits")

    if not ARGS.static_only:
        # Pick a build that actually links each module. Use the frozen
        # manifests so a missing candidate entry cannot change the choice.
        views = frozen_views()
        preferred = ["ie", *sorted(views.keys() - {"ie"})]
        probe_variants = {path: next(v for v in preferred if f"../{path}" in views[v])
                          for path in whole}
        targets = [f"FVS{v}.setup" for v in sorted({"ie", *probe_variants.values()})]
        with tempfile.TemporaryDirectory(prefix="mfvs-dispatch-") as scratch:
            work = Path(scratch)
            tree = ARGS.build_tree
            if tree is None:
                tree = work / "tree"
                if ARGS.candidate:
                    shutil.copytree(ARGS.root, tree)
                else:
                    copy_working_tree(ROOT, tree)
                copy_working_tree(ROOT / "volume/NVEL", tree / "volume/NVEL")
                run = subprocess.run(["make", *targets, "-j8"], cwd=tree / "bin", capture_output=True, text=True)
                if run.returncode:
                    raise SystemExit(f"build failed ({', '.join(targets)}):\n{run.stdout[-2000:]}{run.stderr[-2000:]}")
            problems += controls(groups, sources, selected, tree.resolve(), work / "probes", probe_variants)
    for problem in problems:
        print("FAIL " + problem)
    print("PASS" if not problems else f"FAIL {len(problems)} problems")
    return 1 if problems else 0


def compile_ok(directory: Path, source: str, include: Path, link: list[str] | None = None) -> tuple[bool, str]:
    directory.mkdir(parents=True, exist_ok=True)
    (directory / "probe.f90").write_text(source)
    command = ["gfortran", "-cpp", f"-I{include}", "probe.f90"]
    command += (["-o", "probe", *link] if link is not None else ["-c", "-fsyntax-only"])
    run = subprocess.run(command, cwd=directory, capture_output=True, text=True)
    return run.returncode == 0, run.stderr


def controls(groups: dict, sources: dict, selected: set[str], tree: Path, work: Path,
             probe_variants: dict[str, str]) -> list[str]:
    include = tree / "bin" / "FVSie_buildDir"
    jobs = []
    for host, names in sorted(groups.items()):
        module = f"{host}_MOD"
        text = (tree / f"dispatch/{host.lower()}_mod.f90").read_text(encoding="latin1").split("\n")
        generics = {m[1].upper() for line in text for m in [re.match(r"^\s*interface\s+(\w+)\s*$", line)] if m}
        for name in names:
            if name not in selected:
                continue
            ref_path, info = sorted(implementations(name, sources), key=lambda s: is_stub(s[0]))[0]
            old = frozen_name(name)
            unit = next(u for u in units(list(frozen(ref_path))) if old in [u["name"]] + [e["name"] for e in u["entries"]])
            args = unit["args"] if unit["name"] == old else next(e["args"] for e in unit["entries"] if e["name"] == old)
            kind = unit["kind"] if unit["name"] == old else "subroutine"
            types = typed(list(frozen(ref_path)), unit)
            extra = ",".join(["1"] * (len(args) + 1))
            wrong = ",".join(wrong_literal(types.get(a, implicit_type(a))) for a in args)
            for label, actual in (("one argument too many", extra), ("wrong argument types", wrong)):
                if label == "wrong argument types" and not args:
                    continue
                result = "integer :: R\n" if kind == "function" else ""
                stmt = f"R = {name}({actual})" if kind == "function" else f"call {name}({actual})"
                checked = f"program P\n  use {module}, only: {name}\n  implicit none\n  {result}  {stmt}\nend program P\n"
                legacy = None
                # An own name (SP12's NATCRS_ARGS13) has no legacy external.
                if name not in generics and name == old:
                    legacy = (f"program P\n  implicit none\n  {result}  "
                              + (f"integer, external :: {name}\n" if kind == "function" else f"external :: {name}\n")
                              + f"  {stmt}\nend program P\n")
                jobs.append(("call", module, name, label, checked, legacy))
        # Binding a procedure with another interface is rejected.
        name = names[0]
        bind = sorted(m[1] for line in text for m in [re.match(r"^\s*subroutine\s+(\w+_BIND)\(IMPL\)", line)] if m)[0]
        probe = (f"module WRONG_MOD\n  implicit none\ncontains\n  subroutine WRONG(A,B,C,D,E,F,G,H,I,J,K,L)\n"
                 "    character(len=3) :: A,B,C,D,E,F,G,H,I,J,K,L\n  end subroutine WRONG\nend module WRONG_MOD\n"
                 f"program P\n  use {module}, only: {bind}\n  use WRONG_MOD, only: WRONG\n  implicit none\n"
                 f"  call {bind}(WRONG)\nend program P\n")
        if set(names) & selected:
            jobs.append(("bind", module, bind, "a procedure with another interface", probe, None))

    # Some whole-file modules are absent from IE, so use the selected build.
    for path, info in sorted(WHOLE.items()):
        if info["batch"] not in ARGS.batch:
            continue
        variant = probe_variants[path]
        old = list(frozen(path))
        for unit in units(old):
            types = typed(old, unit)
            for name, args, kind in [(unit["name"], unit["args"], unit["kind"])] + \
                    [(e["name"], e["args"], "subroutine") for e in unit["entries"]]:
                extra = ",".join(["1"] * (len(args) + 1))
                wrong = ",".join(wrong_literal(types.get(a, implicit_type(a))) for a in args)
                for label, actual in (("one argument too many", extra), ("wrong argument types", wrong)):
                    if label == "wrong argument types" and not args:
                        continue
                    result = "integer :: R\n" if kind == "function" else ""
                    stmt = f"R = {name}({actual})" if kind == "function" else f"call {name}({actual})"
                    checked = (f"program P\n  use {info['module']}, only: {name}\n  implicit none\n"
                               f"  {result}  {stmt}\nend program P\n")
                    legacy = (f"program P\n  implicit none\n  {result}  "
                              + (f"integer, external :: {name}\n" if kind == "function" else f"external :: {name}\n")
                              + f"  {stmt}\nend program P\n")
                    jobs.append(("call", info["module"], name, label, checked, legacy,
                                 tree / "bin" / f"FVS{variant}_buildDir"))

    def run(job):
        kind, module, name, label, checked, legacy, *where = job
        include_dir = where[0] if where else include
        base = work / f"{name}-{label.replace(' ', '_')}"
        ok, message = compile_ok(base / "checked", checked, include_dir)
        if kind == "bind":
            if ok:
                return f"{module}: {name} accepted {label}"
            if "Interface mismatch" not in message:
                return f"{module}: {name} with {label} failed for another reason: {message.strip()[:300]}"
            return None
        expected = (("More actual than formal arguments", "There is no specific")
                    if label == "one argument too many"
                    else ("Type mismatch in argument", "Rank mismatch in argument", "There is no specific"))
        if ok:
            return f"{module}: {name} with {label} was accepted through the dispatcher"
        if "Fatal Error" in message or not any(e in message for e in expected):
            return f"{module}: {name} with {label} failed for another reason: {message.strip()[:300]}"
        if legacy is not None:
            accepted, error = compile_ok(base / "legacy", legacy, include_dir)
            if not accepted:
                return f"{module}: {name} with {label} was rejected as a legacy external: {error.strip()[:200]}"
        return None

    with ThreadPoolExecutor(max_workers=8) as pool:
        results = list(pool.map(run, jobs))
    problems = [r for r in results if r]
    # A dispatcher called before anything is bound stops with a message
    # (MOD14 moves whole files only, so it has no dispatcher to probe).
    if not groups:
        print(f"compiler controls: {len(jobs)} probes, {sum(r is None for r in results)} as expected; "
              "no dispatcher, so no unbound control")
        return problems
    # The first group whose first name is a top-level unit of its reference
    # (SP12's NATCRS group holds only ENTRY points).
    for host in sorted(groups):
        name = groups[host][0]
        ref_path, _ = sorted(implementations(name, sources), key=lambda s: is_stub(s[0]))[0]
        unit = next((u for u in units(list(frozen(ref_path))) if u["name"] == name), None)
        if unit is not None:
            break
    types = dummy_types(list(frozen(ref_path)), unit)
    decls = "".join(f"  {types.get(a, implicit_type(a)).split('(')[0] if not types.get(a, '').startswith('character') else types[a]} :: {a}\n"
                    for a in unit["args"])
    probe = (f"program P\n  use {host}_MOD, only: {name}\n  implicit none\n{decls}"
             f"  call {name}({','.join(unit['args'])})\nend program P\n")
    objects = [str(include / f) for f in ("dispatch_mod.o", f"{host.lower()}_mod.o", "varcfg_mod.o")]
    ok, message = compile_ok(work / "unbound", probe, include, objects)
    if not ok:
        problems.append(f"unbound control did not build: {message.strip()[:300]}")
    else:
        run_ = subprocess.run([str(work / "unbound/probe")], capture_output=True, text=True)
        if run_.returncode == 0 or f"no implementation of {name} is bound" not in run_.stderr:
            problems.append(f"unbound {name} did not stop with a message: {run_.returncode} {run_.stderr[:200]}")
    print(f"compiler controls: {len(jobs)} probes, {sum(r is None for r in results)} as expected; "
          f"unbound control {'passed' if not problems or not problems[-1].startswith('unbound') else 'failed'}")
    return problems


ARGS = None

if __name__ == "__main__":
    sys.exit(main())
