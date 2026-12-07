"""Check SP22 against the native donor equation and through a projection."""

from __future__ import annotations

import argparse
import csv
import ctypes as C
from contextlib import closing
import json
from pathlib import Path
import shutil
import sqlite3
import subprocess
import sys
import tempfile

from check_variant_defaults import ROOT, WINDOWS, active_limits


POINTS = [(0.0, 0.0), (1.0, 6.0), (5.25, 28.0), (12.5, 56.0), (44.0, 105.0)]
RESULT_PREFIX = "BARK PROBE "
END = "END FVS COMPONENT CONFIGURATION"


def probe(library: Path, variant: str, setups: list[str]) -> None:
    """Select one model per process and evaluate the actual BRATIO dispatcher."""
    lib = C.CDLL(str(library))
    int_ptr = C.POINTER(C.c_int)
    real_ptr = C.POINTER(C.c_float)
    for routine in (lib.fvsSelectVariantC, lib.fvsSetCmdLineC):
        routine.argtypes, routine.restype = [C.c_char_p, int_ptr, int_ptr], None
    evaluate = lib.__bratio_mod_MOD_bratio
    evaluate.argtypes, evaluate.restype = [int_ptr, real_ptr, real_ptr], C.c_float

    status = C.c_int(-1)
    lib.fvsSelectVariantC(variant.encode(), C.byref(C.c_int(2)), C.byref(status))
    assert status.value == 0

    def values():
        return [[evaluate(C.byref(C.c_int(species)), C.byref(C.c_float(d)), C.byref(C.c_float(h)))
                 for d, h in POINTS] for species in range(1, active_limits(variant)["MAXSP"]+1)]

    images = [(0, values())]
    for setup in setups:
        command = setup.encode()
        lib.fvsSetCmdLineC(command, C.byref(C.c_int(len(command))), C.byref(status))
        images.append((status.value, values()))
    print(RESULT_PREFIX + json.dumps(images))


def check(build: Path, reference: Path) -> None:
    exe = build / ("FVS.exe" if WINDOWS else "FVS")
    library_name = "FVS.dll" if WINDOWS else "FVS.so"
    with tempfile.TemporaryDirectory(prefix="mfvs-bark-") as directory:
        scratch = Path(directory)

        def run(*args, cwd=scratch):
            return subprocess.run(args, cwd=cwd, input="", capture_output=True, text=True, timeout=30)

        def images(variant, *setups, bin_directory=build):
            result = run(sys.executable, "-B", str(Path(__file__).resolve()), "--probe",
                         str(bin_directory / library_name), variant, *setups)
            assert result.returncode == 0, (variant, result.stdout, result.stderr)
            line, = [line for line in result.stdout.splitlines() if line.startswith(RESULT_PREFIX)]
            return json.loads(line.removeprefix(RESULT_PREFIX))

        def crosswalk(pair, *selections):
            result = run(str(exe), f"--species-crosswalk={pair}", *selections)
            assert result.returncode == 0, result.stderr
            return list(csv.DictReader(result.stdout.splitlines()))

        (scratch / "stand.key").write_text("STOP\n")
        (scratch / "bm.cfg").write_text("bark-ratio=BM\n")
        (scratch / "kt.cfg").write_text("bark-ratio=kt\n")
        # A numeric index in the file and a named alpha code both resolve
        # an unmapped row. Entries can precede the component selection.
        (scratch / "bc.cfg").write_text("bark-ratio-surrogate=14:17\n"
                                       "bark-ratio=BM\nbark-ratio-surrogate=15:oh # BC hardwoods\n")
        key = "--keywordfile=stand.key"
        comparisons = {donor: images(donor, bin_directory=reference)[0][1] for donor in ("BM", "KT")}

        def mapped_values(rows, donor):
            assert all(int(row["donor_index"]) > 0 for row in rows), donor
            return [comparisons[donor][int(row["donor_index"])-1] for row in rows]

        expected_bm = mapped_values(crosswalk("IE,BM"), "BM")
        expected_kt = mapped_values(crosswalk("IE,KT"), "KT")
        initial = images("IE", bin_directory=reference)[0][1]
        assert expected_bm != initial and expected_kt != expected_bm
        assert images("IE", f"--component-config=bm.cfg {key}",
                      f"--component-config=kt.cfg --restart=absent.stop {key}",
                      "--component-config=kt.cfg --keywordfile=absent.key",
                      f"--component-config=kt.cfg {key}", key) == [
            [0, initial], [0, expected_bm], [8, expected_bm], [1, expected_bm], [0, expected_kt], [0, initial]
        ]
        bc_rows = crosswalk("BC,BM", "--surrogate=14:#17", "--surrogate=15:OH")
        assert images("BC", f"--component-config=bc.cfg {key}")[1] == [0, mapped_values(bc_rows, "BM")]

        for index, (base, file, options, diagnostic) in enumerate([
            ("BC", "bm.cfg", (), "2 unresolved bark-ratio species"),
            ("IE", "bm.cfg", ("--stoppoint=2,1990,unexpected.stop",), "without --stoppoint or --restart"),
            ("IE", "bm.cfg", ("--restart=absent.stop",), "without --stoppoint or --restart"),
            ("IE", "bad.cfg", (), "invalid bark-ratio surrogate"),
        ]):
            case = scratch / str(index)
            case.mkdir()
            shutil.copy2(scratch / "stand.key", case)
            shutil.copy2(scratch / "bm.cfg", case)
            (case / "bad.cfg").write_text("bark-ratio=BM\nbark-ratio-surrogate=1:WP\n")
            result = run(str(exe), f"--variant={base}", f"--component-config={file}", key, *options, cwd=case)
            assert result.returncode == 1 and not result.stdout and diagnostic in result.stderr, result
            assert {p.name for p in case.iterdir()} == {"stand.key", "bm.cfg", "bad.cfg"}, options

        # Compare actual volume output on a normal multistand projection.
        volumes = []
        for name, option in [("default", ()), ("override", ("--component-config=bm.cfg",))]:
            case = scratch / name
            case.mkdir()
            for file in ("iet01.key", "iet01.tre"):
                shutil.copy2(ROOT / "tests/FVSie" / file, case)
            shutil.copy2(scratch / "bm.cfg", case)
            result = run(str(exe), "--variant=IE", "--keywordfile=iet01.key", *option, cwd=case)
            # The deck finishes with the legacy STOP keyword (status 20).
            assert result.returncode == 20, (name, result.stderr)
            if option:
                assert "bark-ratio,BM,explicit,crosswalk" in result.stdout and result.stdout.count(END) == 1
                table = result.stdout.split("BARK-RATIO CROSSWALK (donor BM)\n")[1].split(f"{END}\n")[0]
                rows = csv.DictReader(table.splitlines())
                assert [(r["Base index"], r["Donor index"], r["Method"]) for r in rows] == [
                    (r["base_index"], r["donor_index"], r["method"]) for r in crosswalk("IE,BM")
                ]
            with closing(sqlite3.connect(case / "iet01_out.db")) as database:
                assert database.execute("select count(distinct CaseID) from FVS_Summary").fetchone()[0] > 1
                volumes.append(database.execute("select Year, TCuFt, MCuFt from FVS_Summary order by 1,2,3").fetchall())
        assert len(volumes[0]) == len(volumes[1]) > 0 and volumes[0] != volumes[1]

    print(f"PASS {(2*len(initial)+len(bc_rows))*len(POINTS)} mapped bark ratios, run setup and multistand projection")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build", type=Path, nargs="?", default=ROOT / "bin")
    parser.add_argument("--reference-bin", type=Path)
    parser.add_argument("--probe", nargs=argparse.REMAINDER, help=argparse.SUPPRESS)
    args = parser.parse_args()
    if args.probe:
        library, variant, *setups = args.probe
        probe(Path(library), variant, setups)
    else:
        check(args.build.resolve(), (args.reference_bin or args.build).resolve())


if __name__ == "__main__":
    main()
