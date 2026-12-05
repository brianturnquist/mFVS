"""Verify every SP21 crosswalk row against native codes and the donor's SPCTRN rules."""

from __future__ import annotations

import argparse
from collections import Counter, defaultdict
import csv
import itertools
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile

from check_variant_defaults import ROOT, WINDOWS, binding_report
from module_inventory import statements


REPORT_FIELDS = ["base", "base_index", "base_fvs", "base_fia", "base_plants",
                 "donor", "donor_index", "donor_fvs", "donor_fia", "donor_plants", "method"]
LEGACY_COLUMNS = {
    "vie": "AK BM CA CI CR EC EM IE KT NC PN SO TT UT WC WS OC OP".split(),
    "vls": "CS LS NE SN".split(),
}
UNRESOLVED = {"unmapped", "unused", "ambiguous", "conflict"}
NATIVE = {"fia+plants", "fia", "plants"}
SURROGATE = {"donor-both", "donor-fia", "donor-plants"}


def recorded_surrogates() -> dict[str, list[tuple[str, str, str]]]:
    """Read legacy DATA rows, using their column order before SP21."""
    rules = {}
    for family, variants in LEGACY_COLUMNS.items():
        table: dict[int, dict[int, str]] = defaultdict(dict)
        for _, statement in statements(f"{family}/spctrn_{family}_mod.f90"):
            match = re.fullmatch(r"data \(\(ASPT\(I,J\),J = (\d+),(\d+)\),I = (\d+),(\d+)\) /(.*)/", statement)
            if match:
                c1, c2, r1, r2 = map(int, match.groups()[:4])
                positions = itertools.product(range(r1, r2+1), range(c1, c2+1))
                constants = re.findall(r"'([^']*)'", match[5])
                for (row, column), value in zip(positions, constants, strict=True):
                    assert column not in table[row], (family, row, column)
                    table[row][column] = value.strip()
        assert len(table) == {"vie": 442, "vls": 562}[family]
        for column, variant in enumerate(variants, 4):
            rules[variant] = [(row[2], row[3], row[column]) for row in table.values()]
    return rules


def check_mapping(base, donor, base_codes, donor_codes, row, rules) -> None:
    index = int(row["donor_index"])
    method = row["method"]
    reported = [row[name] for name in ("donor_fvs", "donor_fia", "donor_plants")]
    if base == donor:
        assert method == "identity" and index == int(row["base_index"]) and reported == base_codes, row
        return
    if method in UNRESOLVED:
        assert index == 0 and not any(reported), row
        assert (method == "unused") == (not any(base_codes)), row
        return

    assert 1 <= index <= len(donor_codes) and reported == donor_codes[index-1], row
    alpha, donor_fia, donor_plants = reported
    _, fia, plants = base_codes
    if base == "BC" and plants in {"SOFT", "HARD"}:
        fia = ""
    if donor == "BC" and donor_plants in {"SOFT", "HARD"}:
        donor_fia = ""
    if method in NATIVE:
        if "fia" in method:
            assert fia and fia == donor_fia, row
        if "plants" in method:
            assert plants and plants == donor_plants, row
        return

    assert method in SURROGATE and donor in rules, row
    fia_rules = [target for code, _, target in rules[donor] if fia and code == fia]
    plants_rules = [target for _, code, target in rules[donor] if plants and code == plants]
    both = [target for f, p, target in rules[donor] if fia and plants and (f, p) == (fia, plants)]
    assert set(both or fia_rules + plants_rules) == {alpha}, row
    expected = "donor-both" if fia_rules and plants_rules else "donor-fia" if fia_rules else "donor-plants"
    assert method == expected, row


def check(executable: Path, library: Path) -> None:
    variants = binding_report()[0]
    rules = recorded_surrogates()
    probe = Path(__file__).with_name("check_variant_defaults.py").resolve()
    counts: Counter[str] = Counter()
    with tempfile.TemporaryDirectory(prefix="mfvs-crosswalk-") as scratch:
        def run(*args):
            return subprocess.run(args, cwd=scratch, input="", capture_output=True, text=True, timeout=20)

        def report(pair, *args):
            result = run(str(executable), f"--species-crosswalk={pair}", *args)
            assert result.returncode == 0, (pair, args, result.stderr)
            reader = csv.DictReader(result.stdout.splitlines())
            assert reader.fieldnames == REPORT_FIELDS, reader.fieldnames
            return list(reader)

        catalogs = {}
        for code in variants:
            result = run(sys.executable, "-B", str(probe), "--probe", str(library), code, "combined")
            assert result.returncode == 0, (code, result.stderr)
            catalogs[code] = json.loads(result.stdout)["species"]

        for base, donor in itertools.product(variants, repeat=2):
            rows = report(f"{base},{donor}")
            assert len(rows) == len(catalogs[base]), (base, donor)
            for i, (row, base_codes) in enumerate(zip(rows, catalogs[base]), 1):
                assert (row["base"], row["donor"], row["base_index"]) == (base, donor, str(i)), row
                assert [row[name] for name in ("base_fvs", "base_fia", "base_plants")] == base_codes, row
                check_mapping(base, donor, base_codes, catalogs[donor], row, rules)
                counts[row["method"]] += 1

        def expect(pair, row, index, method, *args):
            entry = report(pair, *args)[row-1]
            assert (entry["donor_index"], entry["method"]) == (str(index), method), entry

        expect("ie,bc", 1, 1, "fia+plants")     # Western white pine WP -> PW
        expect("IE,BC", 3, 3, "fia+plants")     # Douglas-fir, excluding BC other conifers
        expect("AK,BC", 5, 0, "unmapped")      # BC alpha aliases are local names
        expect("AK,BC", 17, 0, "unmapped")     # Alaska birch, excluding BC other hardwoods
        expect("BC,IE", 14, 0, "unmapped")     # BC other conifers aren't Douglas-fir
        expect("IE,ON", 1, 0, "unmapped")      # ON WP denotes a different species
        expect("LS,ON", 5, 0, "ambiguous")     # Natural and planted white pine
        expect("LS,ON", 5, 70, "explicit", "--surrogate=5:wp")
        expect("LS,ON", 5, 5, "explicit", "--surrogate=5:#5")
        expect("AK,BC", 5, 8, "explicit", "--surrogate=5:SW")    # Explicit BC spruce alias
        expect("CA,IE", 23, 23, "donor-both")  # VIE giant sequoia rule
        expect("AK,CS", 5, 6, "donor-both")    # VLS white spruce rule
        expect("IE,OP", 21, 0, "unmapped")     # OP's PB rule has no native row
        expect("IE,OP", 21, 39, "explicit", "--surrogate=21:OT")
        expect("CS,IE", 14, 0, "unused")
        for flags in [
            ("--species-crosswalk",), ("--species-crosswalk=IE",), ("--species-crosswalk=XX,IE",),
            ("--species-crosswalk=IE,ON", "--keywordfile=unexpected.key"),
            ("--species-crosswalk=LS,ON", "--surrogate=5:WI"),
            ("--species-crosswalk=LS,ON", "--surrogate=5:#0"),
            ("--species-crosswalk=LS,ON", "--surrogate=0:PW"),
            ("--species-crosswalk=LS,ON", "--surrogate=5:PW", "--surrogate=5:WP"),
            ("--species-crosswalk=AK,BC", "--surrogate=5:ZZ"),
            ("--species-crosswalk=IE,BC", "--surrogate=1:FD"),
            ("--species-crosswalk=CS,IE", "--surrogate=14:WP"),
            ("--species-crosswalk=BC,CS", "--surrogate=14:#14"),
        ]:
            result = run(str(executable), *flags)
            assert result.returncode == 1 and not result.stdout and "crosswalk" in result.stderr, (flags, result)
        assert not list(Path(scratch).iterdir()), "The query opened run files"

    expected = {"unmapped", "unused", "ambiguous", "identity", "fia+plants"} | SURROGATE
    assert expected <= counts.keys(), counts
    print(f"PASS {len(variants)**2} crosswalks, {sum(counts.values())} native index rows")
    print(", ".join(f"{name} {count}" for name, count in sorted(counts.items())))


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build_bin", type=Path, nargs="?", default=ROOT / "bin")
    args = parser.parse_args()
    build = args.build_bin.resolve()
    check(build / ("FVS.exe" if WINDOWS else "FVS"), build / ("FVS.dll" if WINDOWS else "FVS.so"))


if __name__ == "__main__":
    main()
