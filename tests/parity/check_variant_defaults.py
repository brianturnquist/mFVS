"""Check SP15's table against SP14 and optionally probe both library builds.

Use --report to print a CSV table generated from the Fortran source. Use
--build-bin and --reference-bin with already built libraries. Each probe
loads one configuration in a fresh process.
"""

from __future__ import annotations

import argparse
import csv
import ctypes as C
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile

from module_inventory import ROOT, split_fields, statements
from prepare_builds import git

SP14 = "5d5becbf"
EXTENSIONS = {"climate": "CLINIT", "cover": "CVINIT", "economics": "ECINIT", "fertilization": "FFIN",
              "mistletoe": "MISIN", "organon": "ORIN", "root_disease": "RDINIT", "canadian_fire": "FMCFIM"}
EXTENTS = {"species": "MAXSP", "trees": "MAXTRE", "plots": "MAXPLT",
           "sprouting": "NSPSPE", "forests": "MXFRCDS"}
WINDOWS = sys.platform == "win32"


def binding_report() -> tuple[dict[str, dict[str, str]], set[str]]:
    table = ROOT / "base/variant_defaults_mod.f90"
    rows = {}
    code = ""
    for _, statement in statements(str(table)):
        if match := re.fullmatch(r"case \('([A-Z]{2})'\)", statement):
            code = match[1]
        if match := re.fullmatch(r"DEFAULT = VARIANT_DEFAULT\((.*)\)", statement):
            assert code and code not in rows, code
            fields = [f.partition("=") for f in split_fields(match[1])]
            assert all(sep and value.strip() for _, sep, value in fields)
            row = {key.strip(): value.strip() for key, _, value in fields}
            assert len(row) == len(fields)
            rows[code] = row

    source = table.read_text()
    # Each typed table component belongs to the corresponding dispatcher.
    registered = {binding for member, binding, argument in re.findall(
        r"if \(associated\(DEFAULT%(\w+)\)\) call (\w+)_BIND\(DEFAULT%(\w+)\)", source)
                  if member == argument == binding}
    fields = set(re.findall(r"procedure\(\w+\), pointer, nopass :: (\w+) => null\(\)", source))
    assert fields - {"initialize"} == registered
    return rows, registered


def active_limits(code: str) -> dict[str, int]:
    """A default's active tree, species and plot limits, read from the table."""
    code = code.upper()
    row = binding_report()[0][code]
    native_extents = (ROOT / "base/native_extents_mod.f90").read_text()

    def value(key: str, parameter: str) -> int:
        named = row[key]
        if named == f"{parameter}_{code}":
            named = re.search(rf"\b{named}\s*=\s*(\d+)", native_extents)[1]
        return int(named)

    return {"MAXTRE": value("trees", "MAXTRE"), "MAXSP": value("species", "MAXSP"),
            "MAXPLT": value("plots", "MAXPLT")}


def check_table(rows: dict[str, dict[str, str]], fields: set[str]) -> None:
    manifests = git(ROOT, "ls-tree", "--name-only", f"{SP14}:bin")
    variants = sorted(code.upper() for code in re.findall(r"(?m)^FVS([a-z]{2})_sourceList\.txt$", manifests))
    assert len(variants) == 24 and sorted(rows) == variants
    from merged_sources import provenance
    # Merged modules that hold other routines than the one they are named after.
    routines = {
        "CROWN": ("CROWN", "CRCONS"),
        "CUTSTK": ("AUTSTK", "CLSSTK"),
        "ESIN": ("ESIN", "ESKEY", "ESNOAU"),
        "ESINIT": ("ESINIT", "ESEZCR"),
        "FMCBA": ("FMCBA", "SNGCOE", "PNFGS", "PNWET"),
        "FMIN": ("FMIN", "FMKEY", "FMKEYDMP", "FMKEYRDR"),
        "FMPOFL": ("FMPOFL", "FMPOFL_FMPTRH", "FMPOFL_NPROB"),
        "MISIN": ("MISIN", "MISKEY"),
    }
    merged = {}
    for path in sorted((ROOT / "vbase").glob("*_family_mod.f90")):
        family = path.name.removesuffix("_family_mod.f90").upper()
        # NAM01: a routine that serves every default is called directly, without a dispatcher.
        direct = re.search(rf"(?m)^module {family}_MOD$", path.read_text()) is not None
        for table, _, served in provenance(family, path.relative_to(ROOT).as_posix()):
            for routine in routines.get(family, (family,)):
                symbol = routine if direct else f"{routine}_FAMILY"
                if routine == "ESSUBH" and table in ("CS", "LS", "NE"):
                    symbol = "ESSUBH_SITE_FAMILY"
                merged.update(((f"{routine}_{table}", variant), symbol) for variant in served)
    # MRG04 groups that share only part of a dispatch family.
    # Every binding of a replaced implementation moves to the listed entry.
    replacements = {
        "SITSET_CA": "SITSET_CALIFORNIA", "SITSET_OC": "SITSET_CALIFORNIA",
        "SITSET_PN": "SITSET_PACIFIC", "SITSET_WC": "SITSET_PACIFIC",
        "SITSET_TT": "SITSET_TETONS_UTAH", "SITSET_UT": "SITSET_TETONS_UTAH",
        "FINDAG_TT": "FINDAG_FAMILY", "FINDAG_UT": "FINDAG_FAMILY",
        "HTCALC_PN": "HTCALC_FAMILY", "HTCALC_WC": "HTCALC_FAMILY",
        "BRATIO_CA": "BRATIO_PACIFIC", "BRATIO_PN": "BRATIO_PACIFIC", "BRATIO_WC": "BRATIO_PACIFIC",
        "BRATIO_CR": "BRATIO_ROCKIES", "BRATIO_TT": "BRATIO_ROCKIES", "BRATIO_UT": "BRATIO_ROCKIES",
        "HTDBH_CS": "HTDBH_EAST", "HTDBH_LS": "HTDBH_EAST", "HTDBH_NE": "HTDBH_EAST",
        "CCFCAL_TT": "CCFCAL_FAMILY", "CCFCAL_UT": "CCFCAL_FAMILY",
        "R6CRWD_BC": "R6CRWD_VSO",
        # MRG04j, MRG04l and MRG04m.
        "HTGF_CA": "HTGF_CALIFORNIA", "HTGF_OC": "HTGF_CALIFORNIA",
        "HTGF_OP": "HTGF_PACIFIC", "HTGF_WC": "HTGF_PACIFIC",
        "HTCONS_CA": "HTCONS_FAMILY", "HTCONS_OC": "HTCONS_FAMILY",
        "HTCONS_OP": "HTCONS_FAMILY", "HTCONS_WC": "HTCONS_FAMILY",
        "ESADVH_IE": "ESADVH_FAMILY", "ESADVH_KT": "ESADVH_FAMILY",
        "ESDLAY_EM": "ESDLAY_FAMILY", "ESDLAY_VBASE": "ESDLAY_FAMILY",
        "ESPSUB_EM": "ESPSUB_FAMILY", "ESPSUB_ESTB": "ESPSUB_FAMILY",
        "ESPXCS_EM": "ESPXCS_FAMILY", "ESPXCS_ESTB": "ESPXCS_FAMILY",
        "ESXCSH_CI": "ESXCSH_FAMILY", "ESXCSH_EM": "ESXCSH_FAMILY",
        "ESXCSH_IE": "ESXCSH_FAMILY", "ESXCSH_KT": "ESXCSH_FAMILY",
        "ESTAB_LS": "ESTAB_FAMILY", "ESTAB_STRP": "ESTAB_FAMILY",
        "FMCONS_BC": "FMCONS_FAMILY", "FMCONS_IE": "FMCONS_FAMILY",
        "FMCFMD_CA": "FMCFMD_FAMILY", "FMCFMD_NC": "FMCFMD_FAMILY", "FMCFMD_WS": "FMCFMD_FAMILY",
    }
    for code, row in rows.items():
        lower = code.lower()
        native = git(ROOT, "show", f"{SP14}:bin/FVS{lower}_sourceList.txt").removeprefix("../")
        prgprm = git(ROOT, "show", f"{SP14}:{native}")
        binder = Path(native).parent.parent / f"bindimpl_{lower}_mod.f90"
        bindings = git(ROOT, "show", f"{SP14}:{binder.as_posix()}")
        expected = dict(re.findall(r"(?m)^ *call (\w+)_BIND\((\w+)\)", bindings))
        # Unused routines that later tasks removed.
        for name in ("CUTSTK", "GETEQN_LEN10", "GETEQN_LEN11"):
            expected.pop(name, None)
        # FIX22 gave SO's SMHTGF a tenth argument.
        if "SMHTGF_ARGS9" in expected:
            expected["SMHTGF_ARGS10_SO"] = expected.pop("SMHTGF_ARGS9")
        # MRG02 onwards: a merged family replaces the implementations its
        # provenance header lists, for exactly the variants listed there.
        expected = {key: merged.get((value, code), replacements.get(value, value)) for key, value in expected.items()}
        called_directly = {key for key, value in expected.items() if key == value}
        assert len(called_directly) == 27 and not called_directly & fields, code
        expected = {key: value for key, value in expected.items() if key not in called_directly}
        assert {key: value for key, value in row.items() if key in fields} == expected, code
        assert row["initialize"] == f"BLKINIT_{code}", code
        for key, parameter in EXTENTS.items():
            size = re.search(rf"\b{parameter}_NATIVE\s*=\s*(\d+)", prgprm)[1]
            value = row[key]
            if key in {"species", "sprouting", "forests"}:
                assert value == f"{parameter}_{code}", (code, key)
                native_extents = (ROOT / "base/native_extents_mod.f90").read_text()
                value = re.search(rf"\b{value}\s*=\s*(\d+)", native_extents)[1]
            assert value == size, (code, key, value, size)
        metric = re.search(r"\bLMETRICVAR\s*=\s*(\.true\.|\.false\.)", prgprm)[1]
        assert row["metric"] == metric, code
        for name, binding in EXTENSIONS.items():
            value = ".false." if expected[binding].endswith("_STUB") else ".true."
            assert row[name] == value, (code, name)
        assert set(row) == set(expected) | set(EXTENTS) | set(EXTENSIONS) | {"metric", "initialize"}


def library_data(path: Path, variant: str, combined: bool) -> dict:
    lib = C.CDLL(str(path.resolve()))
    ptr = C.POINTER(C.c_int)
    dim = lib.fvsdimsizes_
    dim.argtypes, dim.restype = [ptr] * 7, None
    species = lib.fvsSpeciesCodeC
    species.argtypes, species.restype = [C.c_char_p, C.c_char_p, C.c_char_p, ptr], None
    attr = lib.fvsSpeciesAttrC
    attr.argtypes = [C.c_char_p, ptr, C.c_char_p, C.POINTER(C.c_double), ptr]
    attr.restype = None
    status = C.c_int()

    def dims() -> list[int]:
        values = [C.c_int() for _ in range(7)]
        dim(*(C.byref(value) for value in values))
        return [value.value for value in values]

    def codes(index: int) -> list[str]:
        names = [C.create_string_buffer(size) for size in (5, 5, 7)]
        species(*names, C.byref(C.c_int(index)))
        return [name.value.decode() for name in names]

    def species_attr(action: bytes, values) -> int:
        attr(b"baimult", C.byref(C.c_int(7)), action, values, C.byref(status))
        return status.value

    if combined:
        select = lib.fvsSelectVariantC
        select.argtypes, select.restype = [C.c_char_p, ptr, ptr], None
        run = lib.fvs_
        run.argtypes, run.restype = [ptr], None
        cmdline = lib.fvsSetCmdLineC
        cmdline.argtypes, cmdline.restype = [C.c_char_p, ptr, ptr], None

        def select_code(code: bytes) -> int:
            select(code, C.byref(C.c_int(len(code))), C.byref(status))
            return status.value

        assert dims() == [-5] * 7
        assert codes(1) == ["", "", ""]
        run(C.byref(status))
        assert status.value == 5
        command = b"--keywordfile=must-not-open.key"
        cmdline(command, C.byref(C.c_int(len(command))), C.byref(status))
        assert status.value == 5
        sentinel = (C.c_double * 1)(-1.0)
        assert species_attr(b"get", sentinel) == 5 and sentinel[0] == -1.0
        assert select_code(b"?") == 6 and select_code(b"ZZ") == 6
        assert dims() == [-5] * 7
        assert select_code(variant.lower().encode()) == 0

    limits = dims()
    count = limits[4]
    assert count > 0
    species_codes = [codes(i) for i in range(1, count + 1)]
    values = (C.c_double * count)()
    assert species_attr(b"get", values) == 0
    image = {"dimensions": limits, "species": species_codes, "baimult": list(values)}
    if combined:
        values[0] = .75
        assert species_attr(b"set", values) == 0
        assert select_code(variant.encode()) == 0
        other = b"BC" if variant != "BC" else b"IE"
        assert select_code(other) == 7
        command = b"--variant=" + other + b" --keywordfile=must-not-open.key"
        cmdline(command, C.byref(C.c_int(len(command))), C.byref(status))
        assert status.value == 7
        assert not list(Path.cwd().glob("must-not-open.*"))
        assert dims() == limits and codes(count) == species_codes[-1]
        assert species_attr(b"get", values) == 0 and values[0] == .75
    return image


def check_binaries(build: Path, reference: Path, rows: dict[str, dict[str, str]]) -> None:
    suffix = ".dll" if WINDOWS else ".so"
    exe = build / ("FVS.exe" if WINDOWS else "FVS")
    with tempfile.TemporaryDirectory(prefix="mfvs-select-") as directory:
        def run(*args, **options):
            return subprocess.run(args, cwd=directory, capture_output=True, text=True, timeout=20, **options)

        for selected in [(), ("--variant=ZZ",), ("--variant=BC", "--variant=ON"), ("--variant",)]:
            call = run(str(exe), *selected, "--keywordfile=must-not-open.key", input="")
            assert call.returncode and "variant" in call.stderr, selected
            assert "open error" not in call.stdout and not list(Path(directory).iterdir()), selected
        for code, expected in [("bc", "BC FVS METRIC VARIANT"), ("oN", "ON FVS METRIC VARIANT"),
                               ("ie", "IE FVS VARIANT")]:
            call = run(str(exe), f"--variant={code}", f"--variant={code.upper()}", input="")
            assert expected in call.stdout, (code, call.stdout, call.stderr)
        assert run(str(exe), "--version").returncode == 0
        for code in rows:
            def probe(path: Path, mode: str) -> dict:
                result = run(sys.executable, "-B", str(Path(__file__).resolve()), "--probe", str(path), code, mode)
                if result.returncode:
                    raise RuntimeError(f"{code}, {path}: {result.stderr}")
                return json.loads(result.stdout)

            reference_library = reference / f"FVS{suffix}"
            original = (probe(reference_library, "combined") if reference_library.is_file()
                        else probe(reference / f"FVS{code.lower()}{suffix}", "native"))
            selected = probe(build / f"FVS{suffix}", "combined")
            assert selected == original, code
        print(f"PASS {len(rows)}/24 first-call library images and selection guards")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--report", action="store_true")
    parser.add_argument("--build-bin", type=Path)
    parser.add_argument("--reference-bin", type=Path)
    parser.add_argument("--probe", nargs=3, help=argparse.SUPPRESS)
    args = parser.parse_args()
    if args.probe:
        path, code, mode = args.probe
        print(json.dumps(library_data(Path(path), code, mode == "combined")))
        return
    if bool(args.build_bin) != bool(args.reference_bin):
        parser.error("--build-bin and --reference-bin are used together")

    rows, fields = binding_report()
    check_table(rows, fields)
    if args.report:
        columns = sorted(fields) + list(EXTENTS) + ["metric", *EXTENSIONS, "initialize"]
        writer = csv.writer(sys.stdout, lineterminator="\n")
        writer.writerow(["variant", *columns])
        for code, row in rows.items():
            writer.writerow([code, *(row.get(name, "") for name in columns)])
    else:
        print(f"PASS {len(rows)} defaults and {sum(len(fields & row.keys()) for row in rows.values())} SP14 bindings")
    if args.build_bin:
        check_binaries(args.build_bin.resolve(), args.reference_bin.resolve(), rows)


if __name__ == "__main__":
    main()
