"""Compare the stand keyword reader with the original code in a live FVS library."""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import re
import subprocess
import sys
import tempfile

from check_merged_families import FAMILIES, FLAGS, ROOT, gcov_command, git_show, provenance
from compare_outputs import compare_directories

DRIVER = """\
program CHECK_INITRE
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use FVS_CONTROL_MOD, only: fvsSetCmdLine, fvsRestart
  use CMDLINE_MOD, only: fvsGetRtnCode
  use CONTRL_MOD, only: ICL1,LSTART,LFLAG,ICYC,ITRN,IREC2,IY,NCYC
  use PLOT_MOD, only: BA,BAF,FPA,BRK,IPTINV,NONSTK,SITEAR,SDIDEF
  use ARRAYS_MOD, only: DBH,HT,ISP,ICR,PCT
  use INITRE_FAMILY_MOD, only: INITRE_FAMILY
  use INITRE_BC_MOD, only: INITRE_BC
  use INITRE_ON_MOD, only: INITRE_ON
  use INITRE_VBASE_MOD, only: INITRE_VBASE
  implicit none
  character(len=2) :: VARIANT
  character(len=3) :: WHICH
  character(len=*), parameter :: COMMAND = '--keywordfile=probe.key'
  integer :: STATUS,RESTART,UNIT
  call get_command_argument(1,VARIANT)
  call get_command_argument(2,WHICH)
  call FVS_SELECT_VARIANT(VARIANT,STATUS)
  if (STATUS /= 0) error stop 'select'
  call fvsSetCmdLine(COMMAND,len(COMMAND),STATUS)
  if (STATUS /= 0) error stop 'cmdline'
  call fvsRestart(RESTART)
  call fvsGetRtnCode(STATUS)
  if (STATUS /= 0 .or. RESTART /= 0) error stop 'initial call'
  ICL1 = 0
  LSTART = .true.
  LFLAG = .true.
  ICYC = 0
  if (WHICH == 'new') then
     call INITRE_FAMILY()
  else
     select case(VARIANT)
     case('BC')
        call INITRE_BC()
     case('ON')
        call INITRE_ON()
     case default
        call INITRE_VBASE()
     end select
  end if
  call fvsGetRtnCode(STATUS)
  open(newunit=UNIT,file='probe.state',status='replace',access='stream',form='unformatted')
  write(UNIT) STATUS,ICYC,ITRN,IREC2,IY,NCYC,BA,BAF,FPA,BRK,IPTINV,NONSTK,SITEAR,SDIDEF
  write(UNIT) DBH,HT,ISP,ICR,PCT
  close(UNIT)
end program
"""

# A U.S. numeric-field deck, its metric equivalent, and keyword dispatch
# for valid records, disabled features and the shared return paths.
def record(name,*values):
    return name.ljust(10)+''.join(10*' ' if v is None else str(v).rjust(10) for v in values)

def make_deck(native_species, scenario):
    start=['STDIDENT','DIRECT   INITRE PARITY','NOAUTOES',record('INVYEAR',2001),
           record('NUMCYCLE',2),record('TIMEINT',1,10),record('DESIGN',40.,0.01,7.,1.,6.,1.),
           'NOTREES']
    if scenario == 1:
        start += [record('STDINFO',None,None,5.,123.,15.,10.),
                  record('MAXBA',180.),record('MANAGED',1),record('THINBBA',1,50.,0.9),
                  record('THINDBH',1,0.1,10.,0.9),
                  record('THINHT',1,0.,10.,50.),record('TCONDMLT',1,0.9),
                  'STATS',record('PLOTWT',1,1.1),record('RANNSEED',1234)]
    elif scenario == 2:
        start += ['NOECHO',record('STDINFO',None,None,50.,225.,5.,10.),
                  'ECHOK',record('DGTRANS',1.),record('HTGTRANS',1.),'READCORD',
                  *['       1.0'*8 for _ in range((native_species + 7) // 8)],
                  record('MINHARV',1,50.,200.),record('MORTMSB',1,10.),record('PRMFROST',1,1.),
                  record('FIAVBC',0),record('BAMAX',120.),record('CUTOFF',250.),
                  record('TCONDMLT',1,0.65),record('GROWTH',1,1.05),record('STDSTAT',1)]
    elif scenario == 3:
        start += [record('DEBUG',1,1), 'FMIN', record('FUELMODEL',1,14), 'END',
                  'ESTAB', record('MINPLOTS',20), 'NOINGROW', 'NOAUTALY','END','ECHOSUM']
    if scenario == 4:
        return 'STDIDENT\nREPORT   STOP\nSTOP\n'
    return '\n'.join(start+['PROCESS','STOP'])+'\n'

def compare_case(build: Path, exe: Path, variant: str, index: int, native_species: int) -> str | None:
    case = build / f"{variant}-{index}"
    case.mkdir()
    results = []
    for version in ("old", "new"):
        directory = case / version
        directory.mkdir()
        if sys.platform == "darwin" and not (case / "FVS.so").exists():
            (case / "FVS.so").symlink_to(build / "FVS.so")
        (directory / "probe.key").write_text(make_deck(native_species, index))
        result = subprocess.run([str(exe), variant, version], cwd=directory, capture_output=True, timeout=30)
        if result.returncode != 0:
            return f"{variant} deck {index} {version} exit {result.returncode}: {result.stderr.decode()}"
        files = [p.name for p in directory.iterdir() if p.is_file() and p.name not in ("probe.key", "probe.state")]
        results.append((directory, files))

    old, new = results
    if (old[0] / "probe.state").read_bytes() != (new[0] / "probe.state").read_bytes():
        return f"{variant} deck {index} changed the initialized stand state"
    compared = compare_directories(old[0], new[0], old[1], new[1])
    if not compared["equal"]:
        return f"{variant} deck {index} changed output: {compared['errors']}"
    return None


def check(bin_dir: Path) -> None:
    source, revision = FAMILIES["INITRE"]
    family = ROOT / source
    tables = provenance("INITRE", source)
    variants = sorted(v for _, _, served in tables for v in served)
    extents = (ROOT / "base/native_extents_mod.f90").read_text()
    limits = {v: int(n) for v, n in re.findall(r"MAXSP_(\w\w) = (\d+)", extents)}
    library = bin_dir / ("FVS.dll" if sys.platform == "win32" else "FVS.so")

    with tempfile.TemporaryDirectory(prefix="mfvs-initre-") as directory:
        work = Path(directory)
        driver = work / "driver.f90"
        driver.write_text(DRIVER)
        originals = []
        for _, path, _ in tables:
            original = work / Path(path).name
            original.write_text(git_show(revision, path))
            originals.append(original)

        for setting, flags in FLAGS.items():
            build = work / setting
            build.mkdir()
            if sys.platform == "darwin":
                # The Make library has a relative installation name.
                (build / "FVS.so").symlink_to(library)
            cmd = ["gfortran", "-g", "-cpp", f"-I{ROOT / 'common'}",
                   f"-I{bin_dir / 'FVS_buildDir'}", f"-J{build}", f"-I{build}"]
            objects = []
            for path in [*originals, family, driver]:
                obj = build / (path.stem + ".o")
                options = [flag for flag in flags if flag != "--coverage" or path == family]
                subprocess.run([*cmd, *options, "-c", str(path), "-o", str(obj)], cwd=build, check=True)
                objects.append(str(obj))
            exe = build / "probe"
            subprocess.run([*cmd, *flags, *objects, str(library), "-o", str(exe)], cwd=build, check=True)
            scenarios = [(v, n) for v in variants for n in range(5)]

            def compare(pair):
                variant, i = pair
                return compare_case(build, exe, variant, i, limits[variant])

            with ThreadPoolExecutor(8) as pool:
                errors = [error for error in pool.map(compare, scenarios) if error]
            if errors:
                raise SystemExit("\n".join(errors))
            print(f"PASS INITRE {setting}: {len(scenarios)} stand keyword cases", flush=True)
            if setting == "gcov":
                subprocess.run([gcov_command(), "-o", str(build), str(family)], cwd=build, check=True)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build_bin", type=Path, help="GNU Make bin directory with FVS.so and FVS_buildDir")
    args = parser.parse_args()
    check(args.build_bin.resolve())


if __name__ == "__main__":
    main()
