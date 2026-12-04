"""Check the MOD07 ISTFNB pilot: SUMHED screen output and the checked interface.

The regression suite does not compare screen output, and SUMHED is ISTFNB's only
internal caller. For each variant the driver runs with the frozen pre-pilot
ISTFNB and SUMHED and with the current checked modules. Both runs must print
the same bytes for

* SUMHED's header for several titles, including blank, leading-blank, full
  72-character, tab and NUL titles, with screen output on and off; and
* ISTFNB on all 87,381 strings of length 0-8 over blank, 'a', tab and NUL,
  each also checked against VERIFY(STRING,' ').

A call passing an INTEGER to the module's ISTFNB must be rejected by the
compiler. The frozen external call control still compiles.

REVISE is the only stub (a fixed revision string), so no Git metadata enters
the output; the current build gets it as REVISE_MOD, which SUMHED imports
since MOD10a. Everything is built and run in a temporary directory.
"""

from __future__ import annotations

import argparse
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from check_suite import variants_in
from prepare_builds import git, source_entries

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
WINDOWS = sys.platform == "win32"
FLAGS = ["-O2", "-ffp-contract=off", "-g", "-cpp", "-fcheck=bounds",
         "-ffpe-trap=invalid,zero,underflow,overflow,denormal"]
# Last commit before MOD07; its ISTFNB and SUMHED are the pre-pilot oracle.
PRE_PILOT = "0cf347e4f58659de3b8f277fcb72d970d0a332f4"
FROZEN_SOURCES = ("base/istfnb.f90", "vbase/sumhed.f90", "base/istlnb.f90")
CURRENT_SOURCES = ("base/contrl_mod.f90", "base/plot_mod.f90", "base/varcfg_mod.f90",
                   "base/istfnb_mod.f90", "base/istlnb_mod.f90", "base/screen_mod.f90",
                   "base/outcom_mod.f90", "vbase/sumhed_mod.f90")

REVISE = """subroutine REVISE(VAR, REV)
  implicit none
  character(len=*) :: VAR
  character(len=10) :: REV
  REV = 'PILOTREV  '
end subroutine REVISE
"""
# The same stub as the module SUMHED imports since MOD10a.
REVISE_MOD = """module REVISE_MOD
  implicit none
  private
  public :: REVISE
contains
""" + "".join("  " + line + "\n" for line in REVISE.splitlines()) + """end module REVISE_MOD
"""

DRIVER = """program PILOT
#ifdef CURRENT
  use ISTFNB_MOD, only: ISTFNB
  use SUMHED_MOD, only: SUMHED
  use SCREEN_MOD, only: JOSCRN, LSCRN
  use OUTCOM_MOD, only: ITITLE
  use VARCFG_MOD, only: SET_VARIANT_CONFIG
  use PLOT_MOD, only: IMODTY, NPLT, MGMID
#endif
  implicit none
  include 'PRGPRM.f90'
#ifndef CURRENT
  include 'CONTRL.f90'
  include 'PLOT.f90'
  include 'OUTCOM.f90'
  include 'SCREEN.f90'
  integer, external :: ISTFNB
#endif
  character(len=72) :: TITLES(7)
  character(len=8) :: S
  character(len=1), parameter :: ALPHABET(0:3) = [' ', 'a', achar(9), achar(0)]
  integer :: I, K, N, CODE, LENGTH, TOTAL, BAD, SUMS
  integer(kind=8) :: WEIGHTED

  JOSCRN = 6
#ifdef CURRENT
  call SET_VARIANT_CONFIG(VARCODE, TEST_METRIC, MAXSP, MAXTRE, MAXPLT, NSPSPE, MXFRCDS)
#else
  VARACD = VARCODE
#endif
  IMODTY = 1
  NPLT = 'STAND-0001'
  MGMID = 'MGMT'
  TITLES(1) = ' '
  TITLES(2) = 'PILOT TITLE'
  TITLES(3) = '      LEADING BLANKS'
  TITLES(4) = repeat('X', 72)
  TITLES(5) = repeat(' ', 71) // 'Z'
  TITLES(6) = achar(9) // 'TAB TITLE'
  TITLES(7) = achar(0) // 'NUL TITLE'
  do I = 1, size(TITLES)
    ITITLE = TITLES(I)
    LSCRN = .true.
    write (*,'(A,I0)') '--- SUMHED title case ', I
    call SUMHED
  end do
  LSCRN = .false.
  write (*,'(A)') '--- SUMHED with LSCRN false'
  call SUMHED

  TOTAL = 0
  BAD = 0
  SUMS = 0
  WEIGHTED = 0
  do LENGTH = 0, 8
    do CODE = 0, 4**LENGTH - 1
      N = CODE
      S = ' '
      do K = 1, LENGTH
        S(K:K) = ALPHABET(mod(N, 4))
        N = N / 4
      end do
      I = ISTFNB(S(1:LENGTH))
      TOTAL = TOTAL + 1
      if (I .ne. verify(S(1:LENGTH), ' ')) BAD = BAD + 1
      SUMS = SUMS + I
      WEIGHTED = WEIGHTED + int(I, 8) * int(TOTAL, 8)
    end do
  end do
  write (*,'(A,I0,A,I0,A,I0,A,I0)') '--- strings ', TOTAL, ' verify-mismatches ', BAD, &
       ' sum ', SUMS, ' weighted ', WEIGHTED
end program PILOT
"""

CONTROL_CHECKED = """subroutine BADCALL
  use ISTFNB_MOD, only: ISTFNB
  implicit none
  integer :: I
  I = ISTFNB(5)
end subroutine BADCALL
"""

CONTROL_LEGACY = """subroutine BADLEGACY
  implicit none
  integer :: I, ISTFNB
  I = ISTFNB(5)
end subroutine BADLEGACY
"""


def variants() -> list[str]:
    return variants_in(ROOT)


def stage_includes(target: Path) -> None:
    """Copy the common selected include files, as the build stages them."""
    listed = {(ROOT / name).resolve() for name in (ROOT / "bin/fortran_includes.txt").read_text().split()}
    manifest = ROOT / "bin/FVS_sourceList.txt"
    target.mkdir(parents=True)
    for name in source_entries(manifest):
        path = (manifest.parent / name).resolve()
        if path in listed or path.suffix.lower() in (".f77", ".inc"):
            shutil.copy2(path, target / path.name)


def compile_and_run(directory: Path, variant: str, sources: list[Path], includes: Path,
                    current: bool, env: dict[str, str]) -> bytes:
    directory.mkdir()
    driver = directory / "pilot.f90"
    driver.write_text(DRIVER)
    (directory / "revise.f90").write_text(REVISE_MOD if current else REVISE)
    program = directory / ("pilot.exe" if WINDOWS else "pilot")
    # SUMHED selects its header by the variant code (CR, eastern, western).
    metric = ".true." if variant in ("bc", "on") else ".false."
    command = ["gfortran", *FLAGS, *(["-DCURRENT", f"-DTEST_METRIC={metric}"] if current else []),
               f"-DVARCODE='{variant.upper()}'", f"-I{includes}",
               f"-J{directory}", str(directory / "revise.f90"), *map(str, sources), str(driver),
               *(["-static"] if WINDOWS else []), "-o", str(program)]
    subprocess.run(command, cwd=directory, env=env, check=True, capture_output=True)
    return subprocess.run([str(program)], cwd=directory, env=env, check=True,
                          capture_output=True).stdout


def check_variant(variant: str, frozen: str, work: Path, env: dict[str, str]) -> str:
    root = work / variant
    includes = root / "include"
    stage_includes(includes)
    frozen_dir = root / "frozen-src"
    frozen_dir.mkdir()
    # The frozen header uses LMETRICVAR from its native PRGPRM. Give each
    # executable its own storage declarations while comparing its text.
    manifest = git(ROOT, "show", f"{frozen}:bin/FVS{variant}_sourceList.txt")
    prgprm, = [name[3:] for name in manifest.splitlines() if name.upper().endswith("/PRGPRM.F90")]
    (frozen_dir / "PRGPRM.f90").write_text(git(ROOT, "show", f"{frozen}:{prgprm}") + "\n")
    # The frozen run still uses its COMMON declarations with native capacities.
    for name in ("SCREEN.f90", "OUTCOM.f90", "PLOT.f90", "CONTRL.f90"):
        (frozen_dir / name).write_text(git(ROOT, "show", f"{frozen}:common/{name}") + "\n")
    frozen_sources = []
    for name in FROZEN_SOURCES:
        path = frozen_dir / Path(name).name
        path.write_bytes(subprocess.check_output(["git", "-C", str(ROOT), "show", f"{frozen}:{name}"]))
        frozen_sources.append(path)
    for path in includes.iterdir():
        if not (frozen_dir / path.name).exists():
            shutil.copy2(path, frozen_dir / path.name)
    before = compile_and_run(root / "frozen", variant, frozen_sources, frozen_dir, False, env)
    after = compile_and_run(root / "current", variant, [ROOT / name for name in CURRENT_SOURCES],
                            includes, True, env)
    if before != after:
        return f"FAIL {variant}: screen/string output differs ({len(before)} and {len(after)} bytes)"
    titles = before.count(b"--- SUMHED title case")
    if titles != 7 or b"verify-mismatches 0 " not in before or b"strings 87381 " not in before:
        return f"FAIL {variant}: unexpected output\n{before.decode(errors='replace')[-400:]}"
    return f"PASS {variant}: {len(before)} bytes identical; 7 titles, 87,381 strings"


def check_control(work: Path, env: dict[str, str]) -> str:
    directory = work / "control"
    directory.mkdir()
    subprocess.run(["gfortran", "-c", f"-J{directory}", str(ROOT / "base/istfnb_mod.f90"),
                    "-o", str(directory / "istfnb_mod.o")], cwd=directory, env=env, check=True,
                   capture_output=True)
    (directory / "checked.f90").write_text(CONTROL_CHECKED)
    (directory / "legacy.f90").write_text(CONTROL_LEGACY)
    checked = subprocess.run(["gfortran", "-c", f"-I{directory}", "checked.f90"], cwd=directory,
                             env=env, capture_output=True, text=True)
    legacy = subprocess.run(["gfortran", "-c", "legacy.f90"], cwd=directory, env=env,
                            capture_output=True, text=True)
    if checked.returncode == 0 or "Type mismatch in argument" not in checked.stderr:
        return "FAIL control: an INTEGER argument to ISTFNB_MOD's ISTFNB was not rejected"
    if legacy.returncode != 0:
        return "FAIL control: the legacy external call no longer compiles"
    return "PASS control: the checked call is rejected; the legacy external call is not"


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--frozen", default=PRE_PILOT,
                        help="Revision holding the pre-pilot sources (default: the commit before MOD07)")
    parser.add_argument("--variants", nargs="+", choices=variants(), default=variants())
    args = parser.parse_args()
    if not shutil.which("gfortran"):
        parser.error("gfortran is required")
    frozen = subprocess.check_output(["git", "-C", str(ROOT), "rev-parse", args.frozen], text=True).strip()
    env = dict(os.environ)
    with tempfile.TemporaryDirectory(prefix="mfvs-istfnb-",
                                     dir="/private/tmp" if sys.platform == "darwin" else None) as name:
        work = Path(name)
        results = [check_variant(variant, frozen, work, env) for variant in args.variants]
        results.append(check_control(work, env))
    for line in results:
        print(line)
    failed = [line for line in results if line.startswith("FAIL")]
    print(("FAIL " if failed else "PASS ") + f"ISTFNB pilot vs frozen {frozen[:8]}: "
          f"{len(results) - len(failed)}/{len(results)} checks")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
