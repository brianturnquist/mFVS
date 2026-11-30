"""Check MOD08a: the random-number ENTRY groups and BACHLO's checked callback.

RANN, ESRANN and SVRANN each keep a seed in COMMON and expose ENTRY points that
reseed, save or restore it; BACHLO draws normal deviates from whichever of the
three it is passed. MOD08a moved the three groups intact into RANN_MOD,
ESRANN_MOD and SVRANN_MOD, gave BACHLO_MOD's RANGEN dummy the explicit
interface UNIFORM_DRAW, and kept the legacy files as external wrappers.

One driver runs a fixed invocation order against each stream: reseeding with
odd and even seeds, restarting from the stored seed, saving and restoring the
state mid-stream, interleaving the three streams, and BACHLO with every
generator (including the zero and negative standard deviations that consume no
draws). Every value and every saved state is printed as its bit pattern. The
driver is built twice: with the frozen pre-MOD08 sources (--frozen, default
PRE_MOD08), and with the working tree's modules and wrappers. In the current
build the order runs once through the module procedures and once through the
legacy external names, so both paths are compared with the original bytes.

Compiler controls then require the module interfaces to reject calls that the
legacy externals accept: an INTEGER draw, a REAL seed passed to RANNGET, a
constant seed passed to RANSED, and RANSED or RANNGET passed to BACHLO as the
uniform generator.

Everything is built in a temporary directory. --root points the current build
at another tree, which is how a planted change is shown to be detected.
"""

from __future__ import annotations

import argparse
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
WINDOWS = sys.platform == "win32"
FLAGS = ["-O2", "-ffp-contract=off", "-g", "-cpp", "-fcheck=bounds",
         "-ffpe-trap=invalid,zero,underflow,overflow,denormal"]
# Last commit before MOD08a; its RANN, ESRANN, SVRANN and BACHLO are the oracle.
PRE_MOD08 = "ae45f35a48b38d8c447901e5638485a40426141f"
LEGACY = ("base/rann.f90", "estb/esrann.f90", "base/svrann.f90", "base/bachlo.f90")
CURRENT = ("base/rann_mod.f90", "estb/esrann_mod.f90", "base/svrann_mod.f90", "base/bachlo_mod.f90",
           *LEGACY)
INCLUDES = ("common/RANCOM.f90", "common/ESRNCM.f90", "common/SVRCOM.f90")

# The order is written once and instantiated twice: SEQMOD imports the module
# procedures (current build only), SEQEXT names the legacy externals.
SEQUENCE = """subroutine {name}(TAG)
{uses}  implicit none
  include 'RANCOM.f90'
  include 'ESRNCM.f90'
  include 'SVRCOM.f90'
  character(len=*), intent(in) :: TAG
{decls}  real :: X, Y, Z, SEED, XBAR(5), SD(5)
  double precision :: SAVED, NOW
  integer :: I, K
  data XBAR /0.0, 5.0, -3.0, 1.0, 2.0/
  data SD   /1.0, 2.5, 0.5, 0.0, -1.0/

  write (*,'(2A)') '=== sequence ', TAG
  S0 = 0D0; S1 = 0D0; SS = 55329.
  ESS0 = 0D0; ESS1 = 0D0; ESSS = 55329.
  SVS0 = 0D0; SVS1 = 0D0; SVSS = 55329.

  ! Reseed: an odd seed is kept, an even seed is made odd and returned, and
  ! LSET false restarts from the stored seed and returns it.
  SEED = 12345.
  call RANSED(.true., SEED)
  call SHOW('RANSED odd', SEED, S0)
  SEED = 1000.
  call RANSED(.true., SEED)
  call SHOW('RANSED even', SEED, S0)
  SEED = -1.
  call RANSED(.false., SEED)
  call SHOW('RANSED restart', SEED, S0)
  SEED = 2468.
  call ESRNSD(.true., SEED)
  call SHOW('ESRNSD even', SEED, ESS0)
  SEED = -1.
  call ESRNSD(.false., SEED)
  call SHOW('ESRNSD restart', SEED, ESS0)
  SEED = 777.
  call SVRSED(.true., SEED)
  call SHOW('SVRSED odd', SEED, SVS0)
  SEED = -1.
  call SVRSED(.false., SEED)
  call SHOW('SVRSED restart', SEED, SVS0)

  ! Long runs of each stream.
  do I = 1, 20000
    call RANN(X)
    call ESRANN(Y)
    call SVRANN(Z)
    write (*,'(3(1X,Z8.8))') transfer(X, 0), transfer(Y, 0), transfer(Z, 0)
  end do

  ! Save mid-stream, draw, restore and draw again: the draws must repeat.
  call RANNGET(SAVED)
  do I = 1, 5
    call RANN(X)
    call SHOW('RANN after RANNGET', X, S0)
  end do
  call RANNPUT(SAVED)
  call RANNGET(NOW)
  call SHOW('RANNPUT restored', real(I), NOW)
  do I = 1, 5
    call RANN(X)
    call SHOW('RANN after RANNPUT', X, S0)
  end do
  call SVRANNGET(SAVED)
  do I = 1, 5
    call SVRANN(Z)
    call SHOW('SVRANN after SVRANNGET', Z, SVS0)
  end do
  call SVRANNPUT(SAVED)
  do I = 1, 5
    call SVRANN(Z)
    call SHOW('SVRANN after SVRANNPUT', Z, SVS0)
  end do

  ! BACHLO with each generator. After every call the generator's state shows
  ! how many uniform draws the rejection loop consumed.
  do K = 1, 5
    do I = 1, 2000
      X = BACHLO(XBAR(K), SD(K), RANN)
      call SHOW('BACHLO RANN', X, S0)
      Y = BACHLO(XBAR(K), SD(K), ESRANN)
      call SHOW('BACHLO ESRANN', Y, ESS0)
      Z = BACHLO(XBAR(K), SD(K), SVRANN)
      call SHOW('BACHLO SVRANN', Z, SVS0)
    end do
  end do
end subroutine {name}
"""

DRIVER = """program RNGCHECK
  implicit none
#ifdef CURRENT
  call SEQMOD('module')
#else
  call SEQEXT('module')
#endif
  call SEQEXT('external')
end program RNGCHECK

subroutine SHOW(WHAT, VALUE, STATE)
  implicit none
  character(len=*), intent(in) :: WHAT
  real, intent(in) :: VALUE
  double precision, intent(in) :: STATE
  write (*,'(A,1X,Z8.8,1X,Z16.16)') WHAT, transfer(VALUE, 0), transfer(STATE, 0_8)
end subroutine SHOW
"""

MODULE_USES = """  use BACHLO_MOD, only: BACHLO
  use ESRANN_MOD, only: ESRANN, ESRNSD
  use RANN_MOD, only: RANN, RANSED, RANNGET, RANNPUT
  use SVRANN_MOD, only: SVRANN, SVRSED, SVRANNGET, SVRANNPUT
"""
EXTERNAL_DECLS = """  external RANN, RANSED, RANNGET, RANNPUT, ESRANN, ESRNSD
  external SVRANN, SVRSED, SVRANNGET, SVRANNPUT
  real, external :: BACHLO
"""

# Each control is (name, body, expected diagnostic). The checked form must be
# rejected with that diagnostic; the same statement against the legacy
# externals (no USE lines) must still compile.
CONTROLS = (
    ("INTEGER draw", "  integer :: N\n  call RANN(N)\n", "Type mismatch in argument"),
    ("REAL saved state", "  real :: X\n  call RANNGET(X)\n", "Type mismatch in argument"),
    ("constant seed", "  call RANSED(.true., 5.)\n", "variable definition context"),
    ("RANSED as generator", "  real :: X\n  X = BACHLO(0., 1., RANSED)\n", "Interface mismatch in dummy procedure"),
    ("RANNGET as generator", "  real :: X\n  X = BACHLO(0., 1., RANNGET)\n", "Interface mismatch in dummy procedure"),
)


def stage(directory: Path, root: Path, revision: str | None, names: tuple[str, ...]) -> list[Path]:
    """Write the named sources (from Git if revision is given) into directory."""
    directory.mkdir(parents=True)
    paths = []
    for name in names:
        path = directory / Path(name).name
        if revision:
            path.write_bytes(subprocess.check_output(["git", "-C", str(ROOT), "show", f"{revision}:{name}"]))
        else:
            shutil.copy2(root / name, path)
        paths.append(path)
    return paths


def build_and_run(directory: Path, sources: list[Path], includes: Path, current: bool,
                  env: dict[str, str]) -> bytes:
    (directory / "sequences.f90").write_text(
        SEQUENCE.format(name="SEQEXT", uses="", decls=EXTERNAL_DECLS)
        + ("\n" + SEQUENCE.format(name="SEQMOD", uses=MODULE_USES, decls="") if current else ""))
    (directory / "driver.f90").write_text(DRIVER)
    program = directory / ("rngcheck.exe" if WINDOWS else "rngcheck")
    command = ["gfortran", *FLAGS, *(["-DCURRENT"] if current else []), f"-I{includes}", f"-J{directory}",
               *map(str, sources), str(directory / "sequences.f90"), str(directory / "driver.f90"),
               *(["-static"] if WINDOWS else []), "-o", str(program)]
    subprocess.run(command, cwd=directory, env=env, check=True, capture_output=True)
    return subprocess.run([str(program)], cwd=directory, env=env, check=True, capture_output=True).stdout


def check_controls(work: Path, modules: Path, includes: Path, env: dict[str, str]) -> list[str]:
    results = []
    for index, (name, body, expected) in enumerate(CONTROLS):
        checked = work / f"control{index}_checked.f90"
        legacy = work / f"control{index}_legacy.f90"
        checked.write_text(f"subroutine BAD{index}\n{MODULE_USES}  implicit none\n{body}end subroutine BAD{index}\n")
        legacy.write_text(f"subroutine OLD{index}\n  implicit none\n{EXTERNAL_DECLS}{body}end subroutine OLD{index}\n")
        rejected = subprocess.run(["gfortran", "-c", f"-I{modules}", f"-I{includes}", "-o", os.devnull, str(checked)],
                                  cwd=work, env=env, capture_output=True, text=True)
        accepted = subprocess.run(["gfortran", "-c", "-o", os.devnull, str(legacy)], cwd=work, env=env,
                                  capture_output=True, text=True)
        if rejected.returncode == 0 or expected not in rejected.stderr:
            results.append(f"FAIL control {name}: the checked call was not rejected with '{expected}'")
        elif accepted.returncode != 0:
            results.append(f"FAIL control {name}: the legacy external call no longer compiles")
        else:
            results.append(f"PASS control {name}: rejected by the module interface, accepted by the legacy external")
    return results


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--frozen", default=PRE_MOD08,
                        help="Revision holding the pre-MOD08 sources (default: the commit before MOD08a)")
    parser.add_argument("--root", type=Path, default=ROOT,
                        help="Tree holding the current sources (default: this checkout)")
    args = parser.parse_args()
    if not shutil.which("gfortran"):
        parser.error("gfortran is required")
    frozen = subprocess.check_output(["git", "-C", str(ROOT), "rev-parse", args.frozen], text=True).strip()
    root = args.root.resolve()
    env = dict(os.environ)
    with tempfile.TemporaryDirectory(prefix="mfvs-rng-",
                                     dir="/private/tmp" if sys.platform == "darwin" else None) as name:
        work = Path(name)
        includes = work / "include"
        stage(includes, root, None, INCLUDES)
        old_dir, new_dir = work / "frozen", work / "current"
        try:
            before = build_and_run(old_dir, stage(old_dir / "src", root, frozen, LEGACY), includes, False, env)
            after = build_and_run(new_dir, stage(new_dir / "src", root, None, CURRENT), includes, True, env)
        except subprocess.CalledProcessError as error:
            print(f"FAIL build or run: {' '.join(map(str, error.cmd[:1]))} exited {error.returncode}\n"
                  + (error.stderr or b"").decode(errors="replace")[-2000:])
            return 1
        results = []
        lines = before.count(b"\n")
        if before != after:
            pairs = zip(before.splitlines(), after.splitlines())
            first = next((i for i, (a, b) in enumerate(pairs) if a != b), min(lines, after.count(b"\n")))
            results.append(f"FAIL sequence: output differs from {frozen[:8]} "
                           f"({len(before)} and {len(after)} bytes; first differing line {first + 1})")
        else:
            module, external = before.split(b"=== sequence external\n")
            if module.split(b"\n", 1)[1] != external:
                results.append("FAIL sequence: the frozen module and external passes disagree")
            else:
                results.append(f"PASS sequence: {len(before)} bytes, {lines} lines identical to {frozen[:8]}; "
                               "module and external paths agree")
        results += check_controls(work, new_dir, includes, env)
    for line in results:
        print(line)
    failed = [line for line in results if line.startswith("FAIL")]
    print(("FAIL " if failed else "PASS ") + f"RNG callbacks vs frozen {frozen[:8]}: "
          f"{len(results) - len(failed)}/{len(results)} checks")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
