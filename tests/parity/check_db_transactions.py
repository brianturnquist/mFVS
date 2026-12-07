"""Compare DBSREFERENCE's batched rows with the pre-batching routine.

The regression decks only reach DBSREFERENCE with no transaction open and
every statement succeeding. db_transaction_cases.f90 drives both routines
through the repository's SQLite wrapper in the other states: an outer
transaction opened by the caller, a prepare failure part-way through the
species loop, and a commit refused because another connection is reading.
Five more cases make DBSFMCANPR or DBSECHARV fail after BEGIN (bug 66): a
failed writer must release its own transaction and leave a caller's
transaction for the caller to finish. Printed observations (autocommit
state, outstanding statements, rows each connection sees, close codes) and
the final typed rows must match exactly. A few expected facts are asserted,
so that each case is known to reach its path. Test-only controls: DBSCASE is
a stub (CASEID is preset), and the lock cases remove the busy handler so a
refusal is immediate. No generated files remain in the checkout. Since MOD11
the current DBSREFERENCE, DBSFMCANPR and DBSECHARV live in modules that
import DBSCASE_MOD, so the stub is also built as that module; the frozen
routines still call the driver's external stub. Since MOD19 both sides take
the connection index and CASEID from DB_STATE_MOD.

R06 repaired bug 65's orphaned statements. The frozen routine therefore gets
the same per-row finalize, and
the current routine must leave no statement outstanding. An unrepaired copy
runs the two-stand case to show that the check still sees the leak.
"""

from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
from compare_outputs import database
from prepare_builds import source_entries

ROOT = Path(__file__).resolve().parents[2]
BASELINE = "f1a2538e58dfac63198f3d6b2047e27f87a695a1"  # before the batch
CASES = ("normal", "outer", "midfail", "busy", "writer_prepare", "writer_create",
         "writer_outer", "writer_busy", "econ_prepare")
LINE = re.compile(r"(?P<label>[^:]+): autocommit (?P<auto>\d+), outstanding statements (?P<stmts>\d+), "
                  r"rows (?P<rows>-?\d+), rows seen by another connection (?P<seen>-?\d+)")
# (case, label): (autocommit, rows, rows seen by another connection), with
# IE's 23 species less the blank one giving 22 rows per stand.
EXPECTED = {
    ("normal", "first stand"): (1, 22, 22),
    ("normal", "second stand"): (1, 44, 44),
    ("outer", "inside caller transaction"): (0, 44, 22),
    ("outer", "after caller rollback"): (1, 22, 22),
    ("midfail", "after prepare failure"): (1, 2, 2),
    ("busy", "while another connection reads"): (1, 22, 22),
    ("busy", "after the read ends"): (1, 22, 22),
    ("writer_prepare", "after failed writer"): (1, -1, -1),
    ("writer_prepare", "after reference rows"): (1, 22, 22),
    ("writer_create", "after failed writer"): (1, -1, -1),
    ("writer_create", "after reference rows"): (1, 22, 22),
    ("writer_outer", "after failed writer"): (0, 22, -1),
    ("writer_outer", "after successful writer"): (0, 22, -1),
    ("writer_outer", "after caller rollback"): (1, -1, -1),
    ("writer_busy", "after failed commit"): (1, -1, -1),
    ("writer_busy", "after reference rows"): (1, 22, 22),
    ("econ_prepare", "after failed writer"): (1, -1, -1),
    ("econ_prepare", "after reference rows"): (1, 22, 22),
}
# FVS_InvReference rows in out.db after the program exits (None: no table).
FINAL_ROWS = {"normal": 44, "outer": 22, "midfail": 2, "busy": 22, "writer_prepare": 22,
              "writer_create": 22, "writer_outer": None, "writer_busy": 22, "econ_prepare": 22}
# Bug 65 as it was: each stand left one statement per species but the last.
UNREPAIRED_STATEMENTS = {"first stand": 21, "second stand": 42}
LEAK = ("     iRet = fsql3_step(IoutDBref)\n  end do\n"
        "  iRet = fsql3_finalize(IoutDBref)\n  if (iRet.ne.0) iInvRef = 0\n")
REPAIR = ("     iRet = fsql3_step(IoutDBref)\n"
          "     iRet = fsql3_finalize(IoutDBref)\n     if (iRet.ne.0) iInvRef = 0\n  end do\n")
PROBES = r"""
/* Test-only probes of the wrapper's connections. */
#include "sqlite3.h"
extern sqlite3 *dbset[];
int fx_autocommit_(int *db) { return sqlite3_get_autocommit(dbset[*db]); }
int fx_nobusy_(int *db) { return sqlite3_busy_handler(dbset[*db], 0, 0); }
long long fx_memory_(void) { return sqlite3_memory_used(); }
int fx_statements_(int *db)
{
  int n = 0;
  sqlite3_stmt *s = 0;
  while ((s = sqlite3_next_stmt(dbset[*db], s))) n++;
  return n;
}
int fx_count_(int *db)
{
  sqlite3_stmt *s;
  int n = -1;
  if (sqlite3_prepare_v2(dbset[*db], "select count(*) from FVS_InvReference", -1, &s, 0)) return -1;
  if (sqlite3_step(s) == SQLITE_ROW) n = sqlite3_column_int(s, 0);
  sqlite3_finalize(s);
  return n;
}
"""


# The driver's DBSCASE stub, as the module that the moved routines import.
DBSCASE_STUB_MOD = """module DBSCASE_MOD
  implicit none
  private
  public :: DBSCASE
contains
  subroutine DBSCASE(IFORSURE)
    implicit none
    integer :: IFORSURE
    if (IFORSURE .lt. 0) stop 'unexpected DBSCASE argument'
  end subroutine DBSCASE
end module DBSCASE_MOD
"""


def build(directory: Path) -> Path:
    original = subprocess.check_output(
        ["git", "-C", str(ROOT), "show", f"{BASELINE}:vdbsqlite/dbsreference.f90"], text=True)
    if (original.count("subroutine DBSREFERENCE") != 1 or "Begin;" in original
            or original.count(LEAK) != 1 or original.count("do I = 1,MAXSP") != 1):
        raise SystemExit("unexpected baseline DBSREFERENCE")
    # Use one database connection for both implementations, and run the
    # frozen loop over IE's active species, its original capacity.
    original = original.replace("subroutine DBSREFERENCE\n", "subroutine DBSREFERENCE\n"
                                "  use NATIVE_EXTENTS_MOD, only: MAXSP_IE\n"
                                "  use DB_STATE_MOD, only: IoutDBref, CASEID\n"
                                "  use CONTRL_MOD, only: CFCTYPE, LZEIDE, DBHMIN, STMP, TOPD, SCFMIND, SCFTOPD, SCFSTMP\n"
                                "  use PLOT_MOD, only: NPLT, FIAJSP, JSP, PLNJSP, KODFOR, SDIDEF, SITEAR\n"
                                "  use VOLSTD_MOD, only: VEQNNB, VEQNNC, BFMIND, BFSTMP, BFTOPD\n", 1)
    original = original.replace("  include 'DBSCOM.f90'\n", "", 1)
    original = original.replace("  include 'CONTRL.f90'\n", "", 1)
    original = original.replace("  include 'PLOT.f90'\n", "", 1)
    original = original.replace("  include 'VOLSTD.f90'\n", "", 1)
    original = original.replace("do I = 1,MAXSP", "do I = 1,MAXSP_IE", 1)
    (directory / "original.f90").write_text(original.replace(LEAK, REPAIR).replace(
        "subroutine DBSREFERENCE", "subroutine BASE_DBSREFERENCE"))
    (directory / "unrepaired.f90").write_text(
        original.replace("subroutine DBSREFERENCE", "subroutine UNREPAIRED_DBSREFERENCE"))
    (directory / "probes.c").write_text(PROBES)
    manifest = ROOT / "bin" / "FVS_sourceList.txt"
    selected = {(manifest.parent / name).name: (manifest.parent / name).resolve()
                for name in source_entries(manifest)}
    # The checked module routines are the same ones used in the combined build.
    modules = ("plot_mod.f90", "volstd_mod.f90", "db_state_mod.f90", "db_text_mod.f90", "db_transaction_mod.f90",
               "dbsreference_mod.f90", "dbsfmcanpr_mod.f90", "dbsecharv_mod.f90")
    for name in ("PRGPRM.f90", "contrl_mod.f90",
                 "native_extents_mod.f90", "varcfg_mod.f90", "sqlite3.c", "fvsqlite3.c",
                 *modules):
        shutil.copy2(selected[name], directory / name)
    (directory / "dbscase_stub_mod.f90").write_text(DBSCASE_STUB_MOD)
    shutil.copy2(ROOT / "dbsqlite" / "sqlite3.h", directory / "sqlite3.h")
    shutil.copy2(Path(__file__).with_name("db_transaction_cases.f90"), directory / "driver.f90")
    # The Makefile's SQLite settings on Unix; DBSCASE comes from the driver's stub.
    subprocess.run(["gcc", "-c", "-O2", "-DANSI", "-DCMPgcc", "-Dunix", "-DSQLITE_THREADSAFE=0",
                    "-DSQLITE_OMIT_LOAD_EXTENSION", "sqlite3.c", "fvsqlite3.c", "probes.c"],
                   cwd=directory, check=True)
    subprocess.run(["gfortran", "-cpp", "-DCMPgcc", "-g", "-fcheck=all", "-fbacktrace",
                    "-ffpe-trap=invalid,zero,overflow", "native_extents_mod.f90", "contrl_mod.f90",
                    "varcfg_mod.f90", "dbscase_stub_mod.f90",
                    *modules, "original.f90", "unrepaired.f90",
                    "driver.f90", "sqlite3.o", "fvsqlite3.o", "probes.o",
                    "-o", "check"], cwd=directory, check=True)
    return directory / "check"


def main() -> int:
    failures = 0
    with tempfile.TemporaryDirectory(prefix="mfvs-db-transactions-") as temporary:
        directory = Path(temporary)
        program = build(directory)
        for case in CASES:
            observed = {}
            problems = []
            for routine in ("base", "current"):
                run = directory / f"{case}-{routine}"
                run.mkdir()
                # Each case takes well under a second. A lock left behind
                # makes readers retry for 20 seconds per call instead.
                try:
                    result = subprocess.run([str(program), case, routine], cwd=run, check=True,
                                            capture_output=True, text=True, timeout=60)
                except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as error:
                    problems.append(f"{routine} routine: {error}")
                    break
                lines = result.stdout.splitlines()
                rows = database(run / "out.db")
                del rows["aliases"]
                observed[routine] = ([line for line in lines if not line.startswith("memory")], rows,
                                     [line for line in lines if line.startswith("memory")])
            if problems:
                failures += 1
                print(f"FAIL {case}\n     ! " + "\n     ! ".join(problems))
                continue
            if observed["base"][:2] != observed["current"][:2]:
                problems.append("observations or database rows differ from the pre-batching routine")
            for line in observed["current"][0]:
                match = LINE.fullmatch(line)
                if match and match["stmts"] != "0":
                    problems.append(f"{match['label']}: {match['stmts']} statements outstanding (bug 65)")
                if line.startswith("close: ") and line != "close: 0":
                    problems.append(f"{line} (bug 65 kept the connection busy)")
                if match and (case, match["label"]) in EXPECTED:
                    actual = (int(match["auto"]), int(match["rows"]), int(match["seen"]))
                    if actual != EXPECTED[case, match["label"]]:
                        problems.append(f"{match['label']}: expected {EXPECTED[case, match['label']]}, "
                                        f"observed {actual}")
            table = observed["current"][1]["tables"].get("FVS_InvReference")
            if (table and table["rows"]) != FINAL_ROWS[case]:
                problems.append(f"out.db holds {table and table['rows']} reference rows, "
                                f"expected {FINAL_ROWS[case]}")
            if case.startswith("writer_") and "FVS_CanProfile" in observed["current"][1]["tables"]:
                problems.append("failed batch or caller rollback left a canopy-profile table")
            reached = {match["label"] for match in map(LINE.fullmatch, observed["current"][0]) if match}
            problems += [f"{label}: not reported" for (name, label) in EXPECTED
                         if name == case and label not in reached]
            failures += bool(problems)
            print(("FAIL " if problems else "PASS ") + case)
            for line in observed["current"][0] + observed["current"][2]:
                print(f"       {line}")
            for problem in problems:
                print(f"     ! {problem}")
            if problems:
                for line in observed["base"][0]:
                    print(f"  base {line}")
        # The same check must still see bug 65 in the unrepaired routine.
        run = directory / "normal-unrepaired"
        run.mkdir()
        lines = subprocess.run([str(program), "normal", "unrepaired"], cwd=run, check=True,
                               capture_output=True, text=True, timeout=60).stdout.splitlines()
        leaked = {m["label"]: int(m["stmts"]) for m in map(LINE.fullmatch, lines) if m}
        detected = leaked == UNREPAIRED_STATEMENTS and "close: 5" in lines
        failures += not detected
        print(("PASS" if detected else "FAIL") + " unrepaired routine leaves "
              + ", ".join(f"{n} after the {label}" for label, n in leaked.items())
              + " outstanding; " + next((line for line in lines if line.startswith("close")), "no close"))
    total = len(CASES) + 1
    print(("FAIL" if failures else "PASS") + f" {total - failures}/{total} DBSREFERENCE checks")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
