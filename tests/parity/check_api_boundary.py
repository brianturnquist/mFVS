"""Exercise the shared-library ABI of a built FVS library after selecting a default."""

from __future__ import annotations

import argparse
from contextlib import chdir
import ctypes as C
from pathlib import Path
import shutil
import sys
import tempfile

from check_variant_defaults import active_limits
from check_suite import variants_in
from module_inventory import ROOT

INT = C.POINTER(C.c_int)
DOUBLE = C.POINTER(C.c_double)
STRING = C.POINTER(C.c_char_p)
REF = C.byref


# GNU ABI names from the SP17 library. Exercise signatures below, and keep
# the remaining entry points resolvable for existing callers. FIX02 gave the
# two version routines their upstream C names.
API_SYMBOLS = """
fvsgetbuildinfo_ fvsgetversion_
CfvsCloseFile CfvsEvmonAttr CfvsFFEAttrs CfvsSVSObjData
CfvsSelectVariant CfvsSetCmdLine CfvsSpeciesAttr CfvsSpeciesCode
CfvsStandID CfvsTreeAttr CfvsUnitConversion clearrestartcode_
fvsCloseFileC fvsEvmonAttrC fvsFFEAttrsC fvsSVSObjDataC
fvsSelectVariantC fvsSetCmdLineC fvsSpeciesAttrC fvsSpeciesCodeC
fvsStandIDC fvsTreeAttrC fvsUnitConversionC fvs_
fvsaddactivity_ fvsaddtrees_ fvsbrucedemars_ fvscleartable_
fvsclosefile_ fvscuttrees_ fvsdimsizes_ fvsevmonattr_
fvsffeattrs_ fvsgeticcode_ fvsgetkeywordfilename_ fvsgetrestartcode_
fvsgetrtncode_ fvsgetstoppointcodes_ fvshannbare_ fvsoldfst_
fvsoldgro_ fvsoldsec_ fvsrestart_ fvsrestartlaststand_
fvssetcmdline_ fvssetmemorytables_ fvssetrtncode_ fvssetstoppointcodes_
fvssierralog_ fvsspeciesattr_ fvsspeciescode_ fvsstandid_
fvsstd_ fvsstoppoint_ fvssummary_ fvssvsdimsizes_
fvssvsobjdata_ fvstablecolumns_ fvstabledims_ fvstablelist_
fvstablenum_ fvstabletxt_ fvstreeattr_ fvsunitconversion_
fvsvol_ getamstopping_
""".split()


def bind(library: C.CDLL, name: str, *arguments):
    procedure = getattr(library, name)
    procedure.argtypes = list(arguments)
    procedure.restype = None
    return procedure


def check_library(path: Path, variant: str, species_only: bool) -> None:
    library = C.CDLL(str(path))
    missing = [name for name in API_SYMBOLS if not hasattr(library, name)]
    assert not missing, f"missing FVS API symbols: {', '.join(missing)}"
    select = bind(library, "fvsSelectVariantC", C.c_char_p, INT, INT)
    dim_sizes = bind(library, "fvsdimsizes_", *([INT] * 7))
    species_attr = bind(library, "fvsSpeciesAttrC", C.c_char_p, INT, C.c_char_p, DOUBLE, INT)
    legacy_species_attr = bind(library, "CfvsSpeciesAttr", STRING, INT, STRING, DOUBLE, INT)
    species_code = bind(library, "CfvsSpeciesCode", STRING, STRING, STRING, INT)

    def dimensions() -> tuple[int, ...]:
        sizes = [C.c_int(-1) for _ in range(7)]
        dim_sizes(*(REF(value) for value in sizes))
        return tuple(value.value for value in sizes)

    # Clients select a default first, then may ask for dimensions and species.
    rc = C.c_int(-1)
    select(variant.encode(), REF(C.c_int(len(variant))), REF(rc))
    assert rc.value == 0, f"fvsSelectVariantC rc={rc.value}"
    active = active_limits(variant)
    limits = dimensions()[3:6]
    assert limits == tuple(active[key] for key in ("MAXTRE", "MAXSP", "MAXPLT")), limits
    maxtrees, maxspecies, _ = limits
    codes = [C.create_string_buffer(size) for size in (5, 5, 7)]
    addresses = [C.cast(code, C.c_char_p) for code in codes]
    species_code(*(REF(address) for address in addresses), REF(C.c_int(maxspecies)))
    assert all(code.value for code in codes)

    # Insert guards around exactly maxspecies entries. Use the legacy C shim
    # to set the values and the direct Fortran C binding to read them back.
    guard = -12345.0
    values = tuple(i / 8 for i in range(1, maxspecies + 1))
    buffer = (C.c_double * (maxspecies + 2))(guard, *values, guard)
    attr = C.cast(REF(buffer, C.sizeof(C.c_double)), DOUBLE)
    name = C.c_char_p(b"baimult")
    set_action = C.c_char_p(b"set")
    length, rc = C.c_int(len(name.value)), C.c_int(-1)
    legacy_species_attr(REF(name), REF(length), REF(set_action), attr, REF(rc))
    assert rc.value == 0 and buffer[0] == buffer[-1] == guard
    for i in range(1, maxspecies + 1):
        buffer[i] = 0
    species_attr(name, REF(length), b"get", attr, REF(rc))
    assert rc.value == 0 and tuple(buffer[1:-1]) == values
    assert buffer[0] == buffer[-1] == guard
    # FIX02: sawlog specs, and the settings that the API refuses. Method 10 can
    # only come from a keyword, and FIAVBC locks the cubic specs.
    def specs(name: bytes, action: bytes, value: float) -> tuple[int, float]:
        data = (C.c_double * maxspecies)(*([value] * maxspecies))
        species_attr(name, REF(C.c_int(len(name))), action, data, REF(rc))
        return rc.value, data[maxspecies - 1]

    for spec in (b"scfmind", b"scftopd", b"scfstmp", b"mcmeth", b"bfmeth"):
        assert specs(spec, b"set", 6.0) == (0, 6.0) and specs(spec, b"get", 0.0) == (0, 6.0), spec
    for spec in (b"mcmeth", b"bfmeth"):
        assert specs(spec, b"set", 10.0)[0] == 3 and specs(spec, b"get", 0.0) == (0, 6.0), spec
    fiavbc = C.c_int.in_dll(library, "__contrl_mod_MOD_lfianvb")
    before, fiavbc.value = fiavbc.value, 1
    for spec in (b"mcmind", b"mctopd", b"mcstmp", b"mcmeth", b"scfmind", b"scftopd", b"scfstmp"):
        assert specs(spec, b"set", 7.0)[0] == 2, spec
    assert specs(b"bfmind", b"set", 7.0)[0] == 0 and specs(b"scfmind", b"get", 0.0) == (0, 6.0)
    fiavbc.value = before
    text, used = C.create_string_buffer(256), C.c_int()
    bind(library, "fvsgetversion_", C.c_char_p, INT, INT)(text, REF(C.c_int(256)), REF(used))
    assert 0 < used.value <= 256
    print(f"PASS {variant}: first-call dimensions {limits}, species codes, guarded species get/set and volume specs")
    if species_only:
        return

    # Use the same IE input files as the R client. A stop at point 6 leaves
    # the tree list open for inspection and modification through the API.
    cmdline = bind(library, "CfvsSetCmdLine", STRING, INT, INT)
    set_stops = bind(library, "fvssetstoppointcodes_", INT, INT)
    get_stops = bind(library, "fvsgetstoppointcodes_", INT, INT)
    fvs = bind(library, "fvs_", INT)
    stop_point = bind(library, "fvsstoppoint_", INT, INT)
    restart_code = bind(library, "fvsgetrestartcode_", INT)
    clear_restart = bind(library, "clearrestartcode_")
    am_stopping = bind(library, "getamstopping_", INT)
    tree_attr = bind(library, "CfvsTreeAttr", STRING, INT, STRING, INT, DOUBLE, INT)
    add_trees = bind(library, "fvsaddtrees_", *([DOUBLE] * 6), INT, INT)
    cut_trees = bind(library, "fvscuttrees_", DOUBLE, INT, INT)

    command = C.c_char_p(b"--keywordfile=base.key")
    cmdline(REF(command), REF(C.c_int(len(command.value))), REF(rc))
    assert rc.value == 0, rc.value
    set_stops(REF(C.c_int(6)), REF(C.c_int(-1)))
    code, year = C.c_int(), C.c_int()
    get_stops(REF(code), REF(year))
    assert (code.value, year.value) == (6, -1)
    fvs(REF(rc))
    assert rc.value == 0, rc.value
    restart_code(REF(code))
    assert code.value == 6, code.value
    count = dimensions()[0]
    assert 0 < count < maxtrees, count

    # FIX02: the API schedules only known activities. 33 is COMPUTE, 217 the
    # former VOLUME, 490 a metric activity, 1 and 99999 no activity at all.
    add_activity = bind(library, "fvsaddactivity_", INT, INT, DOUBLE, INT, INT)
    for activity, expected in ((1, 4), (33, 4), (217, 4), (490, 4), (99999, 4), (80, 0)):
        add_activity(REF(C.c_int(2010)), REF(C.c_int(activity)), (C.c_double * 1)(0.0), REF(C.c_int(1)), REF(rc))
        assert rc.value == expected, (activity, rc.value)

    def get_tree_attr(name: bytes, ntrees: int, expected_rc: int = 0):
        buffer = (C.c_double * ntrees)(*([guard] * ntrees))
        tree_attr(REF(C.c_char_p(name)), REF(C.c_int(len(name))), REF(C.c_char_p(b"get")),
                  REF(C.c_int(ntrees)), buffer, REF(rc))
        assert rc.value == expected_rc, (name, ntrees, rc.value)
        return buffer

    columns = (b"dbh", b"species", b"ht", b"cratio", b"plot", b"tpa")
    first = [get_tree_attr(column, count)[0] for column in columns]
    assert first[0] > 0 and 1 <= first[1] <= maxspecies
    new_tree = [(C.c_double * 1)(value) for value in first]
    add_trees(*new_tree, REF(C.c_int(1)), REF(rc))
    assert rc.value == 0 and dimensions()[0] == count + 1
    for column, expected in zip(columns, first):
        assert get_tree_attr(column, count + 1)[-1] == expected, column

    # Both the successful add and over-limit calls use real caller buffers.
    # Padded storage leaves the same native cut-off and stub return code.
    too_many = maxtrees + 1
    buffer = (C.c_double * too_many)()
    add_trees(*([buffer] * 6), REF(C.c_int(too_many)), REF(rc))
    assert rc.value == 1 and dimensions()[0] == count + 1
    assert all(value == 0 for value in get_tree_attr(b"dbh", too_many, expected_rc=2))
    for ntrees in (1, too_many):
        buffer[0] = 1
        cut_trees(buffer, REF(C.c_int(ntrees)), REF(rc))
        assert rc.value == 1 and buffer[0] == 0 and dimensions()[0] == count + 1

    # Invoke the two old ENTRY pairs in order on the same model state.
    stop_point(REF(C.c_int(-1)), REF(code))
    assert code.value == 1
    am_stopping(REF(code))
    assert code.value == 1
    restart_code(REF(code))
    assert code.value == 100
    clear_restart()
    restart_code(REF(code))
    assert code.value == 0
    stop_point(REF(C.c_int(0)), REF(code))
    am_stopping(REF(code))
    assert code.value == 0
    print(f"PASS {variant}: add/get tree {count + 1}, native limits, cut stub and stop/restart entries")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("library", type=Path)
    parser.add_argument("--variant", choices=variants_in(ROOT), default="ie")
    parser.add_argument("--species-only", action="store_true", help="skip the IE tree and restart deck")
    args = parser.parse_args()
    if args.variant != "ie" and not args.species_only:
        parser.error("the tree and restart deck uses IE")
    library = args.library.resolve(strict=True)
    # The loaded library keeps the deck's files open; Windows cannot remove them.
    with (tempfile.TemporaryDirectory(prefix="mfvs-api-boundary-", ignore_cleanup_errors=sys.platform == "win32")
          as temporary, chdir(temporary)):
        if not args.species_only:
            for name in ("base.key", "base.tre"):
                shutil.copy2(ROOT / "tests/APIviaR" / name, temporary)
        check_library(library, args.variant, args.species_only)


if __name__ == "__main__":
    main()
