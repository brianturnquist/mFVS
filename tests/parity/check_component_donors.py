"""Check SP23 component donors against their native equations and tables.

Bark-ratio, height-diameter, crown-width, fire and snag donors are compared,
for every qualified donor and every eligible base, with the same donor's dispatcher or
initializer in a natively selected library. The script also checks run
setup errors, library setup and reset, the startup report and projections.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor
import csv
import ctypes as C
from contextlib import closing
import json
from pathlib import Path
import re
import shutil
import sqlite3
import struct
import subprocess
import sys
import tempfile

from check_variant_defaults import ROOT, WINDOWS, active_limits, binding_report


RESULT = "DONOR PROBE "
END = "END FVS COMPONENT CONFIGURATION"
MAXSP = 108
VARIANTS = ["AK", "BC", "BM", "CA", "CI", "CR", "CS", "EC", "EM", "IE", "KT", "LS",
            "NC", "NE", "OC", "ON", "OP", "PN", "SN", "SO", "TT", "UT", "WC", "WS"]
# (D, H) for mode 0 uses D; mode 1 uses H. Heights stay below every
# populated equation's asymptote, so the inverse equation stays finite.
HD_POINTS = [(0.6, 6.0), (2.5, 9.5), (6.0, 18.0), (14.0, 35.0), (31.0, 60.0)]
# Diameter, height and crown ratio for crown width.
CW_POINTS = [(0.4, 3.0, 55), (3.0, 18.0, 45), (9.5, 52.0, 35), (24.0, 105.0, 30)]
# Latitude, longitude, elevation (100 ft), basal area and forest code: an
# R6 forest with crown-width forest factors, an R1 forest and a Lake States one.
LOCATIONS = [(45.3, -118.1, 40.0, 110.0, 616), (47.5, -116.2, 28.0, 70.0, 103), (44.8, -89.9, 12.0, 90.0, 903)]
FIRE_FIELDS = ["v2t", "leaflf", "tfall", "dkrcls", "lsw"]
SNAG_FIELDS = ["alldwn", "decayx", "fallx", "htx", "psoft"]


def fortran_list(name: str) -> list[str]:
    source = (ROOT / "base/component_config_mod.f90").read_text()
    return re.search(rf"{name} = '([A-Z ]*)'", source)[1].split()


def forest_tables() -> dict[str, list[tuple[int, int]]]:
    source = (ROOT / "base/component_config_mod.f90").read_text()
    tables = {}
    for donor, body in re.findall(r"integer, parameter :: (\w\w)_FORESTS\(2,\d+\) = reshape\(\[(.*?)\]", source, re.S):
        values = [int(v) for v in re.findall(r"\d+", body.replace("&", ""))]
        tables[donor] = list(zip(values[::2], values[1::2]))
    return tables


# ---------------------------------------------------------------------------
# Probes: one selected variant per process.

def load(library: str, variant: str):
    lib = C.CDLL(library)
    for routine in (lib.fvsSelectVariantC, lib.fvsSetCmdLineC):
        routine.argtypes, routine.restype = [C.c_char_p, C.POINTER(C.c_int), C.POINTER(C.c_int)], None
    status = C.c_int(-1)
    lib.fvsSelectVariantC(variant.encode(), C.byref(C.c_int(2)), C.byref(status))
    assert status.value == 0, variant
    return lib


def scalar(lib, name, kind):
    return kind.in_dll(lib, name)


def htdbh_values(lib, species: int, forest: int) -> list[float]:
    call = lib.__htdbh_mod_MOD_htdbh
    out = []
    for mode in (0, 1):
        for d, h in HD_POINTS:
            dd, hh = C.c_float(d if mode == 0 else 0.0), C.c_float(h if mode == 1 else 0.0)
            call(C.byref(C.c_int(forest)), C.byref(C.c_int(species)), C.byref(dd), C.byref(hh), C.byref(C.c_int(mode)))
            out.append(hh.value if mode == 0 else dd.value)
    return out


def set_location(lib, location) -> None:
    lat, long, elev, ba, kodfor = location
    scalar(lib, "__plot_mod_MOD_tlat", C.c_float).value = lat
    scalar(lib, "__plot_mod_MOD_tlong", C.c_float).value = long
    scalar(lib, "__plot_mod_MOD_elev", C.c_float).value = elev
    scalar(lib, "__plot_mod_MOD_ba", C.c_float).value = ba
    scalar(lib, "__plot_mod_MOD_kodfor", C.c_int).value = kodfor
    scalar(lib, "__plot_mod_MOD_ifor", C.c_int).value = 1


def bratio_values(lib, species: int) -> list[float]:
    call = lib.__bratio_mod_MOD_bratio
    call.restype = C.c_float
    return [call(C.byref(C.c_int(species)), C.byref(C.c_float(d)), C.byref(C.c_float(h))) for d, h in HD_POINTS]


def cwcalc_values(lib, species: int) -> list[float]:
    out = []
    for location in LOCATIONS:
        set_location(lib, location)
        for d, h, cr in CW_POINTS:
            cw = C.c_float(-1.0)
            lib.__cwcalc_mod_MOD_cwcalc(C.byref(C.c_int(species)), C.byref(C.c_float(150.0)), C.byref(C.c_float(d)),
                                        C.byref(C.c_float(h)), C.byref(C.c_float(cr)), C.byref(C.c_int(cr)),
                                        C.byref(cw), C.byref(C.c_int(0)), C.byref(C.c_int(16)))
            out.append(cw.value)
    return out


def table_rows(lib, count: int) -> list[dict]:
    lib.__fmvinit_mod_MOD_fmvinit()
    real = lambda n, size=MAXSP: (C.c_float * size).in_dll(lib, f"__fmcom_mod_MOD_{n}")
    tfall, htx = real("tfall", MAXSP * 6), real("htx", MAXSP * 4)
    dkrcls = (C.c_int * MAXSP).in_dll(lib, "__fmcom_mod_MOD_dkrcls")
    lsw = (C.c_int * MAXSP).in_dll(lib, "__fmfcom_mod_MOD_lsw")
    rows = []
    for i in range(count):
        rows.append({"v2t": real("v2t")[i], "leaflf": real("leaflf")[i],
                     "tfall": [tfall[k * MAXSP + i] for k in range(6)], "dkrcls": dkrcls[i], "lsw": lsw[i] != 0,
                     "alldwn": real("alldwn")[i], "decayx": real("decayx")[i], "fallx": real("fallx")[i],
                     "htx": [htx[k * MAXSP + i] for k in range(4)], "psoft": real("psoft")[i]})
    return rows


def probe(library: str, variant: str, kind: str, argument: str) -> None:
    lib = load(library, variant)
    count = active_limits(variant)["MAXSP"]
    result: dict = {}
    if kind == "setup":
        species, *setups = json.loads(argument)
        result["steps"] = []
        for setup in [None, *setups]:
            status = C.c_int(0)
            if setup is not None:
                command = setup.encode()
                lib.fvsSetCmdLineC(command, C.byref(C.c_int(len(command))), C.byref(status))
            result["steps"].append([status.value, [htdbh_values(lib, s, 1) for s in species]])
        print(RESULT + json.dumps(result), flush=True)
        return
    if kind == "override":
        command = argument.encode()
        status = C.c_int(-1)
        lib.fvsSetCmdLineC(command, C.byref(C.c_int(len(command))), C.byref(status))
        result["status"] = status.value
        sys.stdout.flush()
        if status.value != 0:
            print(RESULT + json.dumps(result), flush=True)
            return
        kinds = ["native"]
        request = json.loads(sys.stdin.read())
        used, components = set(request["used"]), request["components"]
    else:
        kinds = [kind]
        used = set(range(1, count + 1))
    for name in kinds:
        if name == "forkod":
            for code, _ in forest_tables()[variant]:
                scalar(lib, "__plot_mod_MOD_kodfor", C.c_int).value = code
                lib.__forkod_mod_MOD_forkod()
                result.setdefault("forkod", []).append([code, scalar(lib, "__plot_mod_MOD_ifor", C.c_int).value])
            continue
        forests = sorted({index for _, index in forest_tables().get(variant, [])}) or [1]
        if kind == "override":
            forests = [1]
        if (variant in fortran_list("HEIGHT_DIAMETER_DONORS") if kind != "override"
                else "height-diameter" in components):
            result["htdbh"] = {f: {s: htdbh_values(lib, s, f) for s in used} for f in forests}
        result["cwcalc"] = {s: cwcalc_values(lib, s) for s in used}
        result["bratio"] = {s: bratio_values(lib, s) for s in used}
        result["tables"] = table_rows(lib, count)
    print(RESULT + json.dumps(result), flush=True)


# ---------------------------------------------------------------------------

def same(a, b) -> bool:
    """Bitwise float equality (NaN equals NaN), recursively."""
    if isinstance(a, float) or isinstance(b, float):
        return struct.pack("<f", a) == struct.pack("<f", b)
    if isinstance(a, dict):
        return a.keys() == b.keys() and all(same(a[k], b[k]) for k in a)
    if isinstance(a, list):
        return len(a) == len(b) and all(same(x, y) for x, y in zip(a, b))
    return a == b


class Checker:
    def __init__(self, build: Path, reference: Path, scratch: Path):
        self.exe = build / ("FVS.exe" if WINDOWS else "FVS")
        name = "FVS.dll" if WINDOWS else "FVS.so"
        self.library, self.reference = build / name, reference / name
        self.scratch = scratch
        (scratch / "stand.key").write_text("STOP\n")
        self.count = 0

    def run(self, *args, cwd=None, stdin=""):
        return subprocess.run(args, cwd=cwd or self.scratch, input=stdin, capture_output=True, text=True, timeout=120)

    def probe(self, library: Path, variant: str, kind: str, argument: str = "", stdin: str = "", cwd=None):
        cwd = cwd or Path(tempfile.mkdtemp(dir=self.scratch))
        result = self.run(sys.executable, "-B", str(Path(__file__).resolve()), "--probe", str(library), variant, kind,
                          argument, cwd=cwd, stdin=stdin)
        assert result.returncode == 0, (variant, kind, argument, result.stdout[-2000:], result.stderr[-2000:])
        line, = [l for l in result.stdout.splitlines() if l.startswith(RESULT)]
        return json.loads(line.removeprefix(RESULT)), result.stdout

    def crosswalk(self, base: str, donor: str) -> list[dict]:
        result = self.run(str(self.exe), f"--species-crosswalk={base},{donor}")
        assert result.returncode == 0, result.stderr
        return list(csv.DictReader(result.stdout.splitlines()))

    def configure(self, base: str, entries: dict[str, str], location: int = 0) -> tuple[str, dict[str, list[int]]]:
        """A config resolving every unmapped row with donor row 1."""
        lines, maps = [], {}
        for component, donor in entries.items():
            lines.append(f"{component}={donor}")
            mapping = []
            for row in self.crosswalk(base, donor):
                index, method = int(row["donor_index"]), row["method"]
                if index == 0 and method != "unused":
                    lines.append(f"{component}-surrogate={row['base_index']}:1")
                    index = 1
                mapping.append(index)
            maps[component] = mapping
        if location:
            lines.append(f"height-diameter-location={location}")
        return "\n".join(lines) + "\n", maps


def report_sections(stdout: str) -> dict[str, list[dict]]:
    sections = {}
    for title, body in re.findall(r"^([A-Z-]+) CROSSWALK \(donor \w\w\)\n(.*?)(?=^[A-Z-]+ (?:CROSSWALK|LOCATION)|^END FVS)",
                                  stdout, re.M | re.S):
        sections[title.lower()] = list(csv.DictReader(body.splitlines()))
    return sections


def check(build: Path, reference: Path) -> None:
    from check_merged_families import FAMILIES, provenance

    rows, _ = binding_report()
    hd_donors, cw_donors = fortran_list("HEIGHT_DIAMETER_DONORS"), fortran_list("CROWN_WIDTH_DONORS")
    table_donors = fortran_list("TABLE_DONORS")
    stub_bases, eastern = fortran_list("NO_HTDBH_BASES"), fortran_list("EASTERN_FIRE_BASES")

    # The qualification lists follow the binding table and the sources.
    assert stub_bases == sorted(v for v in VARIANTS if rows[v].get("HTDBH", "HTDBH_STUB") == "HTDBH_STUB")
    assert sorted(cw_donors) == sorted(v for v in VARIANTS if v not in ("CA", "OC", "NC", "SO", "WS")), cw_donors
    family_path, _ = FAMILIES["FMVINIT"]
    origins = {v: tag for tag, _, variants in provenance("FMVINIT", family_path) for v in variants}
    assert sorted(eastern) == sorted(v for v in VARIANTS if origins.get(v) in ("CS", "LS", "NE", "SN"))
    source = (ROOT / family_path).read_text()
    for donor in table_donors:
        assert origins[donor] == donor and rows[donor]["FMVINIT"] == "FMVINIT_FAMILY", donor
        assert re.search(rf"subroutine FMVINIT_{donor}_SPECIES\(I,ROW\)", source), donor
    assert set(forest_tables()) == {"BM", "PN", "SO", "WC"}

    with tempfile.TemporaryDirectory(prefix="mfvs-donors-") as directory:
        checker = Checker(build, reference, Path(directory))
        pool = ThreadPoolExecutor(8)

        # Native donor values from the reference library, and default
        # values from both libraries for every variant.
        native = dict(pool.map(lambda v: (v, checker.probe(checker.reference, v, "native")[0]), VARIANTS))
        current = dict(pool.map(lambda v: (v, checker.probe(checker.library, v, "native")[0]), VARIANTS))
        for variant in VARIANTS:
            assert same(native[variant], current[variant]), f"default values changed for {variant}"
        for donor in forest_tables():
            forkod = checker.probe(checker.reference, donor, "forkod")[0]["forkod"]
            assert [tuple(pair) for pair in forkod] == forest_tables()[donor], (donor, forkod)
        compared = 0

        # Every qualified donor with every eligible base.
        cases = []
        for n, (base, donor) in enumerate((b, d) for d in hd_donors for b in VARIANTS if b not in stub_bases):
            table = forest_tables().get(donor)
            location = table[n % len(table)][0] if table else 0
            cases.append((base, {"height-diameter": donor}, location))
        for base in VARIANTS:
            for donor in cw_donors:
                cases.append((base, {"crown-width": donor}, 0))
            for donor in fortran_list("BARK_RATIO_DONORS"):
                cases.append((base, {"bark-ratio": donor}, 0))
        western = [v for v in VARIANTS if v not in eastern]
        for n, base in enumerate(western):
            for k, donor in enumerate(table_donors):
                cases.append((base, {"fire": donor, "snags": table_donors[(k + n + 1) % len(table_donors)]}, 0))

        cases = [(b, {c: d for c, d in e.items() if d != b}, l) for b, e, l in cases]
        cases = [(b, e, l if "height-diameter" in e else 0) for b, e, l in cases if e]

        def run_case(case):
            base, entries, location = case
            text, maps = checker.configure(base, entries, location)
            cwd = Path(tempfile.mkdtemp(dir=checker.scratch))
            (cwd / "c.cfg").write_text(text)
            shutil.copy2(checker.scratch / "stand.key", cwd)
            used = sorted({i + 1 for m in maps.values() for i, j in enumerate(m) if j > 0})
            result, stdout = checker.probe(checker.library, base, "override",
                                           "--component-config=c.cfg --keywordfile=stand.key",
                                           stdin=json.dumps({"used": used, "components": list(entries)}), cwd=cwd)
            return case, maps, result, stdout

        for (base, entries, location), maps, result, stdout in pool.map(run_case, cases):
            assert result["status"] == 0, (base, entries, stdout)
            assert stdout.count(END) == 1
            sections = report_sections(stdout)
            for component, donor in entries.items():
                assert f"{component},{donor},explicit,crosswalk" in stdout
                assert [int(r["Donor index"]) for r in sections[component]] == maps[component], (base, component)
            if location:
                forest = dict(forest_tables()[entries["height-diameter"]])[location]
                assert f"LOCATION (donor {entries['height-diameter']} forest code {location}, forest index {forest})" in stdout
            count = active_limits(base)["MAXSP"]
            for component, donor in entries.items():
                mapping = maps[component]
                for i in range(count):
                    j = mapping[i]
                    if component == "height-diameter" and j:
                        expected = native[donor]["htdbh"][str(forest if location else 1)][str(j)]
                        assert same(result["htdbh"]["1"][str(i + 1)], expected), (base, donor, i + 1, j)
                        compared += len(expected)
                    if component == "bark-ratio" and j:
                        expected = native[donor]["bratio"][str(j)]
                        assert same(result["bratio"][str(i + 1)], expected), (base, donor, i + 1, j)
                        compared += len(expected)
                    if component == "crown-width" and j:
                        expected = native[donor]["cwcalc"][str(j)]
                        assert same(result["cwcalc"][str(i + 1)], expected), (base, donor, i + 1, j)
                        compared += len(expected)
                    if component in ("fire", "snags"):
                        fields = FIRE_FIELDS if component == "fire" else SNAG_FIELDS
                        source = native[donor]["tables"][j - 1] if j else native[base]["tables"][i]
                        for field in fields:
                            assert same(result["tables"][i][field], source[field]), (base, component, donor, i + 1, field)
                        compared += 1
            # Components without a donor keep the base values.
            if "fire" not in entries and "snags" not in entries:
                assert same(result["tables"], native[base]["tables"]), base
            if "crown-width" not in entries:
                used = [k for k in result["cwcalc"]]
                assert all(same(result["cwcalc"][k], native[base]["cwcalc"][k]) for k in used), base
            if "bark-ratio" not in entries:
                assert all(same(result["bratio"][k], native[base]["bratio"][k]) for k in result["bratio"]), base

        # Library setup: install, retain after a failed setup, then reset.
        text, maps = checker.configure("SO", {"height-diameter": "BM"}, 616)
        so_species = [i + 1 for i, j in enumerate(maps["height-diameter"]) if j]
        (checker.scratch / "hd.cfg").write_text(text)
        setup, _ = checker.probe(checker.library, "SO", "setup", json.dumps([
            so_species, "--component-config=hd.cfg --keywordfile=stand.key",
            "--component-config=hd.cfg --restart=absent.stop --keywordfile=stand.key",
            "--component-config=hd.cfg --keywordfile=absent.key", "--keywordfile=stand.key"]), cwd=checker.scratch)
        default = [native["SO"]["htdbh"]["1"][str(s)] for s in so_species]
        override = [native["BM"]["htdbh"]["4"][str(j)] for j in maps["height-diameter"] if j]
        codes = [status for status, _ in setup["steps"]]
        assert codes == [0, 0, 8, 1, 0], codes
        values = [v for _, v in setup["steps"]]
        assert same(values[0], default) and same(values[1], override) and same(values[2], override)
        assert same(values[3], override) and same(values[4], default)

        # Run setup errors stop before any run file is opened.
        errors = [
            ("IE", "height-diameter=BM\nheight-diameter-location=616\n", (), "has no inventory height-diameter equation"),
            ("SO", "height-diameter=BM\n", (), "requires height-diameter-location"),
            ("SO", "height-diameter=BM\nheight-diameter-location=601\n", (), "604 607 614 616 619"),
            ("SO", "height-diameter=CA\nheight-diameter-location=616\n", (), "do not use a location"),
            ("SO", "height-diameter=BM\nheight-diameter-location=616\nheight-diameter-location=604\n", (),
             "duplicate height-diameter-location"),
            ("SO", "crown-width-location=616\n", (), "only height-diameter takes a donor location"),
            ("SO", "crown-width-surrogate=3:DF\n", (), "crown-width surrogates require a different donor"),
            ("IE", "crown-width=CA\n", (), "The crown-width component accepts"),
            ("IE", "crown=BM\n", (), "requires a qualified component (SP22/SP23)"),
            ("IE", "mortality=BM\n", (), "requires a qualified component (SP22/SP23)"),
            ("LS", "fire=BM\n", (), "western fire-model bases only"),
            ("IE", "snags=SO\n", (), "The snags component accepts"),
            ("IE", "fire=BM\n", ("--stoppoint=2,1990,unexpected.stop",), "without --stoppoint or --restart"),
            ("IE", "crown-width=KT\n", ("--restart=absent.stop",), "without --stoppoint or --restart"),
        ]
        for index, (base, text, options, diagnostic) in enumerate(errors):
            case = checker.scratch / f"error{index}"
            case.mkdir()
            shutil.copy2(checker.scratch / "stand.key", case)
            (case / "c.cfg").write_text(text)
            result = checker.run(str(checker.exe), f"--variant={base}", "--component-config=c.cfg",
                                 "--keywordfile=stand.key", *options, cwd=case)
            assert result.returncode == 1 and not result.stdout and diagnostic in result.stderr, (text, result)
            assert {p.name for p in case.iterdir()} == {"stand.key", "c.cfg"}, text

        # Projections: each override changes the outputs that use it.
        def project(name, variant, files, deck, text, folder):
            case = checker.scratch / name
            case.mkdir()
            for file in files:
                shutil.copy2(ROOT / folder / file, case)
            options = ()
            if text:
                (case / "c.cfg").write_text(text)
                options = ("--component-config=c.cfg",)
            result = checker.run(str(checker.exe), f"--variant={variant}", f"--keywordfile={deck}", *options, cwd=case)
            assert result.returncode in (0, 20), (name, result.stderr[-2000:])
            assert result.stdout.count(END) == (1 if text else 0), name
            return case

        so = [project(n, "SO", ["sot01.key", "sot01.tre"], "sot01.key", t, "tests/FVSso")
              for n, t in [("so0", ""), ("so1", "height-diameter=BM\nheight-diameter-location=616\n")]]
        assert (so[0] / "sot01.sum").read_text() != (so[1] / "sot01.sum").read_text()

        def table(case, name):
            with closing(sqlite3.connect(case / "FVSieFireOutput.db")) as database:
                columns = [c[1] for c in database.execute(f"pragma table_info({name})") if c[1] != "CaseID"]
                return database.execute(f"select {','.join(columns)} from {name} order by 1,2,3").fetchall()

        fire_files = ["fireTest.key", "FVS_Data.db"]
        default = project("fire0", "IE", fire_files, "fireTest.key", "", "tests/FVSie")
        for name, text, changed in [("cw", "crown-width=BM\n", "FVS_CanProfile"), ("fire", "fire=BM\n", "FVS_Fuels"),
                                    ("snags", "snags=BM\n", "FVS_SnagDet")]:
            case = project(name, "IE", fire_files, "fireTest.key", text, "tests/FVSie")
            assert table(default, changed) != table(case, changed), name

    print(f"PASS {len(cases)} donor configurations ({compared} mapped values or rows), "
          f"{len(VARIANTS)} unchanged defaults, setup, {len(errors)} rejected setups and projections")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build", type=Path, nargs="?", default=ROOT / "bin")
    parser.add_argument("--reference-bin", type=Path)
    parser.add_argument("--probe", nargs=argparse.REMAINDER, help=argparse.SUPPRESS)
    args = parser.parse_args()
    if args.probe:
        library, variant, kind, *argument = args.probe
        probe(library, variant, kind, argument[0] if argument else "")
    else:
        check(args.build.resolve(), (args.reference_bin or args.build).resolve())


if __name__ == "__main__":
    main()
