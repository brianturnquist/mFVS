"""Direct checks of repairs that no test deck can show.

  python3 -B tests/parity/check_bug_repairs.py /path/to/built/tree

Bug 97: EM board-foot methods 2 and 7 must return their equation. Only the API
can select them. Before the repair, the result included an unset local, so
the check compiles the routine with unset locals made NaN. It uses the module
files and library of a tree built with Make.
Bug 105: fsql3_coltext must not read past a field that its text fills. The
check compiles dbsqlite/fvsqlite3.c with AddressSanitizer.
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

int main(void)
{
  int db = 0, col = 0, size, length;
  char sql[80], value[41];
  if (sqlite3_open(":memory:", &dbset[db])) return 1;
  for (size = 10; size <= 30; size += 20) {
    for (length = 0; length <= size + 2; length++) {
      char *field = malloc(size);
      int expected = length < size ? length : size, got;
      memset(value, 'X', length);
      value[length] = 0;
      snprintf(sql, sizeof sql, "SELECT '%s';", value);
      if (sqlite3_prepare_v2(dbset[db], sql, -1, &stmtset[db], NULL)) return 2;
      if (sqlite3_step(stmtset[db]) != SQLITE_ROW) return 3;
      got = fsql3_coltext_(&db, &col, field, &size, "");
      if (got != expected || memcmp(field, value, expected)) {
        printf("field %d, text %d: length %d\n", size, length, got);
        return 4;
      }
      sqlite3_finalize(stmtset[db]);
      free(field);
    }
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


def check_em_board_feet(tree: Path) -> None:
    """Compare BFVOL_EM, with its unset locals made NaN, with its user equation."""
    with tempfile.TemporaryDirectory(prefix="mfvs-bfvol-") as name:
        work = Path(name)
        (work / "driver.f90").write_text(BFVOL_DRIVER)
        library = next(path for path in (tree / "bin/FVS.so", tree / "bin/FVS.dll") if path.is_file())
        subprocess.run(["gfortran", "-O0", "-cpp", "-DCMPgcc", "-w", "-finit-real=nan", "-ffpe-trap=",
                        f"-I{tree / 'bin/FVS_buildDir'}", str(tree / "em/bfvol_em_mod.f90"), "driver.f90",
                        str(library), "-o", "driver"], cwd=work, check=True)
        run = subprocess.run([work / "driver"], capture_output=True, text=True,
                             env={**os.environ, "DYLD_LIBRARY_PATH": str(tree / "bin"),
                                  "LD_LIBRARY_PATH": str(tree / "bin")})
        assert run.returncode == 0, f"bug 97: exit {run.returncode}: {(run.stdout + run.stderr).strip()}"
    print(f"PASS bug 97: {run.stdout.strip()} EM board-foot volumes")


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
        assert run.returncode == 0, f"bug 105: exit {run.returncode}: {report}"
    print("PASS bug 105: text of every length in 10- and 30-character fields")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("tree", type=Path, help="source tree with a finished Make build in its bin folder")
    tree = parser.parse_args().tree.resolve()
    failures = []
    for check in (check_em_board_feet, check_coltext):
        try:
            check(tree)
        except AssertionError as error:
            failures.append(str(error))
    sys.exit("\n".join(failures) if failures else 0)


if __name__ == "__main__":
    main()
