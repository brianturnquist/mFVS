"""Direct checks of repairs that no test deck can show.

  python3 -B tests/parity/check_bug_repairs.py /path/to/built/tree

Bug 8: an ADDTREES activity with one parameter and no reply from its program
must use that parameter and delete the empty reply file. The check adds the
activity itself, because no keyword can. ESADDT is compiled with its unset integers made 1.
Bug 14: FMMODSEL must return fuel model 8 when no model has any weight.
Bug 97: EM board-foot methods 2 and 7 must return their equation. Only the API
can select them. Before the repair, the result included an unset local, so
the check compiles the routine with unset locals made NaN. It uses the module
files and library of a tree built with Make.
Bugs 105 and 122: fsql3_coltext, fsql3_colname and fsql3_errmsg must not read
or write past a field that their text fills. The check compiles
dbsqlite/fvsqlite3.c with AddressSanitizer.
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
  use BFVOL_EM_MOD, only: BFVOL_EM
  use CONTRL_MOD, only: METHB
  use VOLSTD_MOD, only: BFVEQL, BFVEQS, BTRAN, IBTRAN
  implicit none
  integer :: METHOD,I,N
  real :: D,H,VOLUME,EXPECTED
  logical :: TOPKILL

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
      call BFVOL_EM(1,D,H,D*D*H,VOLUME,.false.,.false.,.9,0.,0,TOPKILL)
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


def run_driver(tree: Path, bug: str, source: str, driver: str, *flags: str, files: dict[str, str] | None = None) -> str:
    """Compile one module again with FLAGS, link a driver to the tree's library and run it."""
    with tempfile.TemporaryDirectory(prefix="mfvs-repair-") as name:
        work = Path(name)
        for file, text in {"driver.f90": driver, **(files or {})}.items():
            (work / file).write_text(text)
        library = next(path for path in (tree / "bin/FVS.so", tree / "bin/FVS.dll") if path.is_file())
        subprocess.run(["gfortran", "-O0", "-cpp", "-DCMPgcc", "-w", *flags, "-ffpe-trap=",
                        f"-I{tree / 'bin/FVS_buildDir'}", str(tree / source), "driver.f90",
                        str(library), "-o", "driver"], cwd=work, check=True)
        run = subprocess.run([work / "driver"], cwd=work, capture_output=True, text=True,
                             env={**os.environ, "DYLD_LIBRARY_PATH": str(tree / "bin"),
                                  "LD_LIBRARY_PATH": str(tree / "bin")})
        assert run.returncode == 0, f"bug {bug}: exit {run.returncode}: {(run.stdout + run.stderr).strip()}"
    return run.stdout.strip()


def check_addtrees(tree: Path) -> None:
    run_driver(tree, "8", "estb/esaddt_mod.f90", ESADDT_DRIVER, "-finit-integer=1", files={"addt.key": ESADDT_KEYWORDS})
    print("PASS bug 8: ADDTREES with one parameter and no reply")


def check_fuel_failsafe(tree: Path) -> None:
    run_driver(tree, "14", "fire/base/fmmodsel_mod.f90", FMMODSEL_DRIVER)
    print("PASS bug 14: fuel model 8 with static and dynamic models")


def check_em_board_feet(tree: Path) -> None:
    """Compare BFVOL_EM, with its unset locals made NaN, with its user equation."""
    cases = run_driver(tree, "97", "em/bfvol_em_mod.f90", BFVOL_DRIVER, "-finit-real=nan")
    print(f"PASS bug 97: {cases} EM board-foot volumes")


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
    for check in (check_addtrees, check_fuel_failsafe, check_em_board_feet, check_coltext):
        try:
            check(tree)
        except AssertionError as error:
            failures.append(str(error))
    sys.exit("\n".join(failures) if failures else 0)


if __name__ == "__main__":
    main()
