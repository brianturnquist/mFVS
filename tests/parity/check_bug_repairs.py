"""Direct checks of repairs that no test deck can show.

  python3 -B tests/parity/check_bug_repairs.py /path/to/built/tree

Bug 2: BC and ON tree input must correct decay codes, as the other variants do:
0 for a live tree, and 3 for a dead tree without a valid code. No BC or ON
output shows the code.
Bug 3: the seedlings that ADDTREES exports must be counted by FIA code.
Bug 8: an ADDTREES activity with one parameter and no reply from its program
must use that parameter and delete the empty reply file. The check adds the
activity itself, because no keyword can. ESADDT is compiled with its unset integers made 1.
Bug 14: FMMODSEL must return fuel model 8 when no model has any weight.
Bug 127: new trees must not keep the crown, merchantable height or age flag of the
tree that had their record before.
Bugs 66 and 137: the database writers must leave a caller's transaction open and
release every statement that they prepare.
Bug 82: an aspen's stem volume must come from the tree's own species. No
variant uses that crown equation, so the check calls the routine.
Bug 90: ORGANON's two western hemlock curves must not change each other.
Bug 96: one poor-site red spruce must not change later bolt counts. No NE
keyword selects the volume method that counts bolts.
Bug 97: EM board-foot methods 2 and 7 must return their equation. Only the API
can select them. Before the repair, the result included an unset local, so
the check compiles the routine with unset locals made NaN. It uses the module
files and library of a tree built with Make.
Bugs 105 and 122: fsql3_coltext, fsql3_colname and fsql3_errmsg must not read
or write past a field that their text fills. The check compiles
dbsqlite/fvsqlite3.c with AddressSanitizer.
Bug 145: FVSSTAND must write a live record of 10,000 or more trees per acre.
"""

from __future__ import annotations

import argparse
import os
from pathlib import Path
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True

COLTEXT_DRIVER = r"""
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "sqlite3.h"
extern sqlite3 *dbset[];
extern sqlite3_stmt *stmtset[];
int fsql3_coltext_(int *dbnum, int *col, char *txt, int *mxlen, char *ifnull);
int fsql3_colname_(int *dbnum, int *col, char *txt, int *mxlen);
int fsql3_errmsg_(int *dbnum, char *msg, int *mxlen);

int main(void)
{
  int db = 0, col = 0, size, length;
  char sql[120], value[41], upper[41];
  if (sqlite3_open(":memory:", &dbset[db])) return 1;
  for (size = 10; size <= 30; size += 20) {
    for (length = 0; length <= size + 2; length++) {
      char *field = malloc(size);
      int expected = length < size ? length : size, got;
      memset(value, 'x', length);
      memset(upper, 'X', length);
      value[length] = upper[length] = 0;
      snprintf(sql, sizeof sql, "SELECT '%s' AS \"%s\";", value, value);
      if (sqlite3_prepare_v2(dbset[db], sql, -1, &stmtset[db], NULL)) return 2;
      if (sqlite3_step(stmtset[db]) != SQLITE_ROW) return 3;
      got = fsql3_coltext_(&db, &col, field, &size, "");
      if (got != expected || memcmp(field, value, expected)) {
        printf("field %d, text %d: length %d\n", size, length, got);
        return 4;
      }
      got = fsql3_colname_(&db, &col, field, &size);
      if (got != expected || memcmp(field, upper, expected)) {
        printf("field %d, column name %d: length %d\n", size, length, got);
        return 5;
      }
      sqlite3_finalize(stmtset[db]);
      free(field);
    }
    /* "no such table: t" has 16 characters. */
    char *message = malloc(size);
    sqlite3_exec(dbset[db], "SELECT * FROM t;", NULL, NULL, NULL);
    if (fsql3_errmsg_(&db, message, &size) != (size < 16 ? size : 16)) return 6;
    free(message);
  }
  return 0;
}
"""


BFVOL_DRIVER = """program BFVOL_CHECK
  use BFVOL_FAMILY_MOD, only: BFVOL_FAMILY
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use CONTRL_MOD, only: METHB
  use VOLSTD_MOD, only: BFVEQL, BFVEQS, BTRAN, IBTRAN
  implicit none
  integer :: METHOD,I,N,KODE
  real :: D,H,VOLUME,EXPECTED
  logical :: TOPKILL

  call FVS_SELECT_VARIANT('em',KODE)
  N = 0
  BTRAN(1) = 20.5
  IBTRAN(1) = 0
  BFVEQS(1:7,1) = [5.,0.,0.,.01,0.,1.,1.]
  BFVEQL(1:7,1) = [7.,0.,0.,.02,0.,1.,1.]
  do METHOD = 2,7,5
    METHB(1) = METHOD
    do I = 1,3
      D = 10.*I
      H = 60.
      EXPECTED = 5.+.01*(D*D*H)
      if (D.ge.BTRAN(1)) EXPECTED = 7.+.02*(D*D*H)
      call BFVOL_FAMILY(1,D,H,D*D*H,VOLUME,.false.,.false.,.9,0.,0,TOPKILL)
      if (.not.abs(VOLUME-EXPECTED).le.1.e-5*EXPECTED) then
        write(*,*) 'method',METHOD,' volume',VOLUME,' expected',EXPECTED
        stop 1
      end if
      N = N+1
    end do
  end do
  write(*,*) N
end program BFVOL_CHECK
"""


ESADDT_KEYWORDS = """STDIDENT
ADDT
INVYEAR       1990.0
NUMCYCLE         1.0
NOTREES
PROCESS
STOP
"""

DECAY_DRIVER = """program DECAY_CHECK
  use FVS_CONTROL_MOD, only: fvsSetCmdLine
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use ARRAYS_MOD, only: DECAYCD
  use CONTRL_MOD, only: IREC1
  use VARCFG_MOD, only: CFG_MAXTRE
  implicit none
  character(len=80) :: LINE
  integer :: KODE

  call FVS_SELECT_VARIANT('@VARIANT@',KODE)
  LINE = '--keywordfile=decay.key --stoppoint=1,1990'
  call fvsSetCmdLine(LINE,len_trim(LINE),KODE)
  DECAYCD = 4
  call FVS(KODE)
  if (IREC1.ne.2) stop 1
  print '(3I2)', DECAYCD(1:2),DECAYCD(CFG_MAXTRE)
end program DECAY_CHECK
"""
# A live, a dead and a live tree.
DECAY_KEYWORDS = """STDIDENT
DECAY
DESIGN                                         1.0       0.0
INVYEAR       1990.0
NUMCYCLE         1.0
TREEFMT
(T24,I4,T1,I4,T31,F2.0,I1,A3,F3.1,F2.1,T45,F3.0,T63,F3.0,T60,F3.1,T48,I1,
T52,I2,T66,5I1,T54,7I1,T75,F3.0)
TREEDATA        15.0
   1                   0101   011@SP@ 300      205
   2                   0101   016@SP@ 300      205
   3                   0101   011@SP@ 300      205
-999
PROCESS
STOP
"""

DENSE_DRIVER = """program DENSE_CHECK
  use FVS_CONTROL_MOD, only: fvsSetCmdLine
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  implicit none
  character(len=80) :: LINE
  integer :: KODE

  call FVS_SELECT_VARIANT('@VARIANT@',KODE)
  LINE = '--keywordfile=dense.key --stoppoint=1,1990'
  call fvsSetCmdLine(LINE,len_trim(LINE),KODE)
  call FVS(KODE)
  flush(27)
  open(10,file='dense.fst',status='old')
  read(10,'(A)') LINE
  read(10,'(A)') LINE
  print '(A)', LINE(32:39)
end program DENSE_CHECK
"""
# One small tree with a count of 99 on a plot of 1/130 acre: 12,870 trees per acre.
DENSE_KEYWORDS = """STDIDENT
DENSE
DESIGN          40.0     130.0       5.0       1.0       0.0
INVYEAR       1990.0
NUMCYCLE         1.0
FVSSTAND         0.0
TREEFMT
(T24,I4,T1,I4,T31,F2.0,I1,A3,F3.1,F2.1,T45,F3.0,T63,F3.0,T60,F3.1,T48,I1,
T52,I2,T66,5I1,T54,7I1,T75,F3.0)
TREEDATA        15.0
   1                   0101   991@SP@ 001      006
-999
PROCESS
STOP
"""

TRANSACTION_DRIVER = """program TRANSACTION_CHECK
  use FVS_CONTROL_MOD, only: fvsSetCmdLine
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use DBSCASE_MOD, only: DBSCASE
  use DBSTRLS_MOD, only: DBSTRLS
  use DBSATRTLS_MOD, only: DBSATRTLS
  use DBS_FIAVBC_TRLS_MOD, only: DBS_FIAVBC_TRLS
  use DBS_FIAVBC_CUTLST_MOD, only: DBS_FIAVBC_CUTLST
  use DBS_FIAVBC_ATRTLS_MOD, only: DBS_FIAVBC_ATRTLS
  use DBSMIS_MOD, only: DBSMIS2, DBSMIS3
  use DBSMISDM_MOD, only: DBSMIS5
  use DBSSUMRY_METRIC_MOD, only: DBSSUMRY2_METRIC
  use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE
  use DBSCARBBIOSUMRY_MOD, only: DBSCARBBIOSUMRY
  use DB_STATE_MOD
  use MISCOM_MOD, only: MISFIT
  use CONTRL_MOD, only: LFIANVB
  use OUTCOM_MOD, only: ONTREM, OCVREM
  use PLOT_MOD, only: NPLT
  implicit none
  character(len=80) :: LINE
  character(len=3) :: LABELS(5)
  real    :: TEM,X(10)
  integer :: KODE,I,fsql3_exec,fsql3_close

  call FVS_SELECT_VARIANT('bc',KODE)
  LINE = '--keywordfile=decay.key --stoppoint=1,1990'
  call fvsSetCmdLine(LINE,len_trim(LINE),KODE)
  call FVS(KODE)
  LFIANVB = .true.
  MISFIT = 1
  ONTREM = 1.
  OCVREM = 1.
  X = 0.
  TEM = 0.
  LABELS = 'ABC'
  call DBSCASE(1)
  do I = 1,11
     if (fsql3_exec(IoutDBref,'Begin;'//char(0)).ne.0) stop 100
     ITREELIST = 1
     IATRTLIST = 1
     IVBCTRELST = 1
     IVBCCUTLST = 1
     IVBCATRLST = 1
     IDM2 = 1
     IDM3 = 1
     IDM5 = 1
     ISUMARY = 2
     IVBCSUM = 1
     select case (I)
     case (1)
        call DBSTRLS(1,KODE,TEM)
     case (2)
        call DBSATRTLS(3,KODE,TEM)
     case (3)
        call DBS_FIAVBC_TRLS
     case (4)
        call DBS_FIAVBC_CUTLST
     case (5)
        call DBS_FIAVBC_ATRTLS
     case (6)
        call DBSMIS2(1990,NPLT,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0.,0.,KODE)
     case (7)
        call DBSMIS3(1990,NPLT,LABELS,X,X,X,X,X,KODE)
     case (8)
        call DBSMIS5(1990,KODE)
     case (9)
        call DBSSUMRY2_METRIC
     case (10)
        call DBSSUMRY2_VDBSQLITE
     case (11)
        call DBSCARBBIOSUMRY
     end select
     if (IVBCCUTLST.ne.1.or.IDM2.ne.1) print '(A,I3)', 'disabled',I
     ! The caller's rollback works only if the writer left the transaction open.
     if (fsql3_exec(IoutDBref,'Rollback;'//char(0)).ne.0) print '(A,I3)', 'committed',I
     ! An abandoned statement keeps the connection busy.
     if (fsql3_close(IoutDBref).ne.0) print '(A,I3)', 'statements',I
     IoutDBref = -1
     CASEID = ' '
     call DBSCASE(1)
  end do
end program TRANSACTION_CHECK
"""

NEWTREE_DRIVER = """program NEWTREE_CHECK
  use FVS_CONTROL_MOD, only: fvsSetCmdLine
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use ARRAYS_MOD, only: HT2TD, LBIRTH
  use CONTRL_MOD, only: ICYC, ITRN
  use FMCOM_MOD, only: CROWNW, GROW, OLDCRL, OLDCRW, OLDHT
  implicit none
  character(len=80) :: LINE
  integer :: KODE,I

  call FVS_SELECT_VARIANT('@VARIANT@',KODE)
  LINE = '--keywordfile=new.key'
  call fvsSetCmdLine(LINE,len_trim(LINE),KODE)
  call fvsSetStoppointCodes(1,-1)
  do while (ICYC.lt.2)
     call FVS(KODE)
     if (KODE.ne.0) stop 1
     if (ICYC.ne.1.or.ITRN.ne.0) cycle
     ! Values left by earlier trees.
     HT2TD = 7.
     LBIRTH = .true.
     CROWNW = 7.
     GROW = -7
     OLDCRL = 7.
     OLDCRW = 7.
     OLDHT = 7.
  end do
  if (ITRN.eq.0) stop 2
  do I = 1,ITRN
     if (any(HT2TD(I,:).ne.0.).or.LBIRTH(I).or.CROWNW(I,1).eq.7..or.GROW(I).ne.1.or.OLDCRL(I).ne.0..or.&
          &any(OLDCRW(I,:).ne.0.).or.OLDHT(I).ne.0.) stop 3
  end do
end program NEWTREE_CHECK
"""
NEWTREE_KEYWORDS = """STDIDENT
NEW
INVYEAR       1990.0
NUMCYCLE         2.0
NOTREES
FMIN
END
ESTAB         1990.0
PLANT         1992.0         3     300.0
END
PROCESS
STOP
"""

ESADDT_DRIVER = """program ESADDT_CHECK
  use ESADDT_MOD, only: ESADDT
  use FVS_CONTROL_MOD, only: fvsSetCmdLine
  use OPCACT_MOD, only: OPCACT
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use CONTRL_MOD, only: ICYC, IY
  implicit none
  character(len=80) :: LINE
  character(len=30) :: STAND
  integer :: KODE,YEAR,DELAY
  logical :: REPLY

  call FVS_SELECT_VARIANT('ie',KODE)
  LINE = '--keywordfile=addt.key --stoppoint=1,1990'
  call fvsSetCmdLine(LINE,len_trim(LINE),KODE)
  call FVS(KODE)
  if (ICYC.ne.1) stop 1
  call fvsAddActivity(1990,432,[3.d0],1,KODE)
  if (KODE.ne.0) stop 2
  call OPCACT(KODE,'echo')
  call ESADDT(1)
  open(50,file='addt_ADDT_1999_IE.es1',status='old')
  read(50,'(A30)') STAND
  read(50,*) YEAR
  read(50,*) DELAY
  if (DELAY.ne.3.or.YEAR.ne.IY(2)-1+3) stop 3
  inquire(file='addt_ADDT_1999_IE.es2',exist=REPLY)
  if (REPLY) stop 4
end program ESADDT_CHECK
"""

# Every species of a variant as one seedling record, its number as its trees per acre.
SEEDLING_DRIVER = """program SEEDLING_CHECK
  use ESADDT_MOD, only: ESADDT
  use FVS_CONTROL_MOD, only: fvsSetCmdLine
  use OPCACT_MOD, only: OPCACT
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use VARCFG_MOD, only: CFG_MAXSP
  use ARRAYS_MOD, only: DBH, ISP, PROB
  use CONTRL_MOD, only: ITRN
  implicit none
  character(len=80) :: LINE
  integer :: I,KODE
  real :: FIELD(20)

  call FVS_SELECT_VARIANT('@VARIANT@',KODE)
  LINE = '--keywordfile=addt.key --stoppoint=1,1990'
  call fvsSetCmdLine(LINE,len_trim(LINE),KODE)
  call FVS(KODE)
  ITRN = CFG_MAXSP
  do I = 1,ITRN
    ISP(I) = I
    DBH(I) = 0.5
    PROB(I) = I
  end do
  call fvsAddActivity(1990,432,[3.d0],1,KODE)
  call OPCACT(KODE,'echo')
  call ESADDT(1)
  open(50,file='addt_ADDT_1999_@UPPER@.es1',status='old')
  read(50,*)
  read(50,*) FIELD(2:20)
  print '(8I4)', nint(FIELD(13:20))
end program SEEDLING_CHECK
"""
# Species numbers of grand fir, subalpine fir, larch, lodgepole pine, white pine,
# Engelmann spruce, ponderosa pine and Douglas-fir. Zero: not in the variant.
SEEDLINGS = {"ak": [0, 2, 0, 9, 0, 0, 0, 0], "em": [0, 9, 2, 7, 0, 8, 10, 3], "ie": [4, 9, 2, 7, 1, 8, 10, 3],
             "pn": [3, 4, 0, 11, 14, 10, 15, 16]}

ASPEN_DRIVER = """program ASPEN_CHECK
  use FMCROWW_MOD, only: FMCROWW
  use NATCRS_MOD, only: NATCRS
  use FVS_CONTROL_MOD, only: fvsSetCmdLine
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  implicit none
  integer, parameter :: ASPEN = 18
  character(len=80) :: LINE
  character(len=1) :: LIVE
  integer :: KODE,SPECIES(2),I
  real :: D,FOLIAGE(2),XV(0:5),V(2),VM,SCF,BF,VMAX,BFMAX,BIO(15)
  logical :: CTK,BTK

  call FVS_SELECT_VARIANT('ie',KODE)
  LINE = '--keywordfile=addt.key --stoppoint=1,1990'
  call fvsSetCmdLine(LINE,len_trim(LINE),KODE)
  call FVS(KODE)
  SPECIES = [ASPEN,2]
  do I = 1,2
    D = 12.
    BIO = 0.
    LIVE = 'L'
    call NATCRS(V(I),VM,SCF,BF,SPECIES(I),D,60.,.false.,0,0.,0,VMAX,BFMAX,0.,0,0,BIO,LIVE,CTK,BTK,-1)
    D = 12.
    XV = 0.
    call FMCROWW(2,SPECIES(I),D,60.,0,50,80.,20.,XV)
    FOLIAGE(I) = XV(0)
  end do
  ! Foliage is 0.5 + 0.2*V + 89.2*D*D kilograms, with V in cubic metres.
  if (abs(V(1)-V(2)).lt.0.5) stop 1
  if (.not.abs((FOLIAGE(1)-FOLIAGE(2))-0.2*0.028317*(V(1)-V(2))*2.2046).le.2.e-3) then
    write(*,*) V,FOLIAGE
    stop 2
  end if
end program ASPEN_CHECK
"""

HEMLOCK_DRIVER = """program HEMLOCK_CHECK
  implicit none
  real :: AGE,EDIT(2),GROW(2)
  integer :: I

  do I = 1,10
    AGE = 10.*I
    call SITECV_F_EDIT(30.,AGE,EDIT(1))
    call SITECV_F(31.3716,AGE,GROW(1))
    call SITECV_F_EDIT(30.,AGE,EDIT(2))
    call SITECV_F(31.3716,AGE,GROW(2))
    if (EDIT(1).ne.EDIT(2).or.GROW(1).ne.GROW(2)) stop 1
  end do
end program HEMLOCK_CHECK
"""

NBOLT_DRIVER = """program NBOLT_CHECK
  use NBOLT_FAMILY_MOD, only: NBOLT_FAMILY
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use PLOT_MOD, only: BA
  implicit none
  include 'PRGPRM.f90'
  real :: LIMIT(MAXSP),SITE(3)
  integer :: I,SAW,PULP(3),KODE

  call FVS_SELECT_VARIANT('ne',KODE)
  BA = 110.
  LIMIT = 5.
  SITE = [65.,30.,65.]
  do I = 1,3
    call NBOLT_FAMILY(4,60.,14.,LIMIT,LIMIT,SITE(I),4.,9.,6,.false.,SAW,PULP(I))
  end do
  if (PULP(1).ne.5.or.PULP(3).ne.5) stop 1
end program NBOLT_CHECK
"""

FMMODSEL_DRIVER = """program FMMODSEL_CHECK
  use FMMODSEL_MOD, only: FMMODSEL
  use FMFCOM_MOD, only: FMOD, FWT, NFMODS
  implicit none
  integer :: FMD,I

  do I = 0,1
    FMOD = 0
    FWT = 0.
    call FMMODSEL(I.eq.1,FMD)
    if (FMD.ne.8.or.FMOD(1).ne.8.or.FWT(1).ne.1..or.NFMODS.ne.1) stop 1
  end do
end program FMMODSEL_CHECK
"""


def run_driver(tree: Path, bug: str, source: str | None, driver: str, *flags: str, files: dict[str, str] | None = None) -> str:
    """Compile SOURCE, if any, again with FLAGS, link a driver to the tree's library and run it."""
    with tempfile.TemporaryDirectory(prefix="mfvs-repair-") as name:
        work = Path(name)
        for file, text in {"driver.f90": driver, **(files or {})}.items():
            (work / file).write_text(text)
        library = next(path for path in (tree / "bin/FVS.so", tree / "bin/FVS.dll") if path.is_file())
        subprocess.run(["gfortran", "-O0", "-cpp", "-DCMPgcc", "-w", *flags, "-ffpe-trap=",
                        f"-I{tree / 'bin/FVS_buildDir'}", *([str(tree / source)] if source else []), "driver.f90",
                        str(library), "-o", "driver"], cwd=work, check=True)
        run = subprocess.run([work / "driver"], cwd=work, capture_output=True, text=True,
                             env={**os.environ, "DYLD_LIBRARY_PATH": str(tree / "bin"),
                                  "LD_LIBRARY_PATH": str(tree / "bin")})
        assert run.returncode == 0, f"bug {bug}: exit {run.returncode}: {(run.stdout + run.stderr).strip()}"
    return run.stdout.strip()


def check_decay(tree: Path) -> None:
    for variant, species in (("bc", "PL"), ("on", "PW")):
        output = run_driver(tree, "2", None, DECAY_DRIVER.replace("@VARIANT@", variant),
                            files={"decay.key": DECAY_KEYWORDS.replace("@SP@", species)})
        codes = output.splitlines()[-1].split()
        assert codes == ["0", "0", "3"], f"bug 2: {variant} decay codes {codes}"
    print("PASS bug 2: BC and ON decay codes")


def check_addtrees(tree: Path) -> None:
    run_driver(tree, "8", "estb/esaddt_mod.f90", ESADDT_DRIVER, "-finit-integer=1", files={"addt.key": ESADDT_KEYWORDS})
    print("PASS bug 8: ADDTREES with one parameter and no reply")


def check_seedlings(tree: Path) -> None:
    for variant, expected in SEEDLINGS.items():
        driver = SEEDLING_DRIVER.replace("@VARIANT@", variant).replace("@UPPER@", variant.upper())
        output = run_driver(tree, "3", "estb/esaddt_mod.f90", driver, files={"addt.key": ESADDT_KEYWORDS})
        found = [int(value) for value in output.splitlines()[-1].split()]
        assert found == expected, f"bug 3: {variant} exports {found}, not {expected}"
    print(f"PASS bug 3: ADDTREES seedlings in {len(SEEDLINGS)} variants")


def check_transactions(tree: Path) -> None:
    output = run_driver(tree, "66", None, TRANSACTION_DRIVER, files={"decay.key": DECAY_KEYWORDS.replace("@SP@", "PL")})
    found = [line for line in output.splitlines() if line.startswith(("committed", "disabled", "statements"))]
    assert not found, f"bugs 66 and 137: {', '.join(found)}"
    print("PASS bugs 66 and 137: 11 database writers inside a caller's transaction")


def check_new_trees(tree: Path) -> None:
    variants = ("ak", "bc", "ie", "ls", "ne")  # one for each establishment routine, and BC
    for variant in variants:
        run_driver(tree, f"127 ({variant})", None, NEWTREE_DRIVER.replace("@VARIANT@", variant), files={"new.key": NEWTREE_KEYWORDS})
    print(f"PASS bug 127: planted trees in {len(variants)} variants")


def check_aspen(tree: Path) -> None:
    run_driver(tree, "82", "vbase/fmcroww_family_mod.f90", ASPEN_DRIVER, files={"addt.key": ESADDT_KEYWORDS})
    print("PASS bug 82: aspen crown weights use the tree's own species")


def check_hemlock(tree: Path) -> None:
    run_driver(tree, "90", None, HEMLOCK_DRIVER)
    print("PASS bug 90: interleaved western hemlock curves")


def check_red_spruce(tree: Path) -> None:
    run_driver(tree, "96", "vbase/nbolt_family_mod.f90", NBOLT_DRIVER)
    print("PASS bug 96: red spruce bolts after a poor site")


def check_fuel_failsafe(tree: Path) -> None:
    run_driver(tree, "14", "fire/base/fmmodsel_mod.f90", FMMODSEL_DRIVER)
    print("PASS bug 14: fuel model 8 with static and dynamic models")


def check_em_board_feet(tree: Path) -> None:
    """Compare EM's BFVOL, with its unset locals made NaN, with its user equation."""
    cases = run_driver(tree, "97", "vbase/bfvol_family_mod.f90", BFVOL_DRIVER, "-finit-real=nan")
    print(f"PASS bug 97: {cases} EM board-foot volumes")


def check_dense_record(tree: Path) -> None:
    for variant, species, expected in (("ie", "DF", "12870.00"), ("sn", "LP", "12870.00")):
        output = run_driver(tree, f"145 ({variant})", None, DENSE_DRIVER.replace("@VARIANT@", variant),
                            files={"dense.key": DENSE_KEYWORDS.replace("@SP@", species)})
        found = output.splitlines()[-1]
        assert found == expected, f"bug 145: {variant} FVSSTAND record has {found} trees, not {expected}"
    print("PASS bug 145: FVSSTAND record above 10,000 trees per acre")


def check_coltext(tree: Path) -> None:
    source = tree / "dbsqlite"
    with tempfile.TemporaryDirectory(prefix="mfvs-coltext-") as name:
        work = Path(name)
        (work / "driver.c").write_text(COLTEXT_DRIVER)
        # Apple's compiler supplies a working AddressSanitizer on macOS.
        compiler = "clang" if sys.platform == "darwin" else "gcc"
        subprocess.run([compiler, "-g", "-O1", "-fsanitize=address", "-Dunix", "-DCMPgcc",
                        "-DSQLITE_THREADSAFE=0", "-DSQLITE_OMIT_LOAD_EXTENSION", "-w", f"-I{source}",
                        "driver.c", str(source / "fvsqlite3.c"), str(source / "sqlite3.c"),
                        "-lm", "-o", "driver"], cwd=work, check=True)
        run = subprocess.run([work / "driver"], capture_output=True, text=True,
                             env={**os.environ, "ASAN_OPTIONS": "detect_leaks=0"})
        report = next((line for line in run.stderr.splitlines() if "ERROR" in line), run.stdout.strip())
        assert run.returncode == 0, f"bugs 105 and 122: exit {run.returncode}: {report}"
    print("PASS bugs 105 and 122: text, column names and messages in 10- and 30-character fields")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("tree", type=Path, help="source tree with a finished Make build in its bin folder")
    tree = parser.parse_args().tree.resolve()
    failures = []
    for check in (check_decay, check_seedlings, check_addtrees, check_fuel_failsafe, check_transactions, check_new_trees, check_aspen, check_hemlock, check_red_spruce,
                   check_em_board_feet, check_coltext, check_dense_record):
        try:
            check(tree)
        except AssertionError as error:
            failures.append(str(error))
    sys.exit("\n".join(failures) if failures else 0)


if __name__ == "__main__":
    main()
