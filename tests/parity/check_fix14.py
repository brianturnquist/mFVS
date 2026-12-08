"""Check bugs 162–168 with small keyword decks.

  python3 -B tests/parity/check_fix14.py /path/to/bin/FVS

Each run writes its own listing in a temporary directory.
"""

from __future__ import annotations

import argparse
from pathlib import Path
import re
import subprocess
import tempfile

from initre_decks import TREEFMT, card, tree


def run(program: Path, variant: str, *stands: list[str]) -> str:
    with tempfile.TemporaryDirectory(prefix="mfvs-fix14-") as directory:
        key = Path(directory) / "case.key"
        records = [line for stand in stands for line in [*stand, "PROCESS"]]
        key.write_text("\n".join([*records, "STOP", ""]))
        result = subprocess.run([str(program), f"--variant={variant}", f"--keywordfile={key.name}"],
                                cwd=directory, capture_output=True, text=True, errors="replace")
        # Some decks intentionally produce a warning, which FVS reports as 10.
        assert result.returncode in (0, 10), f"{variant}: exit {result.returncode}\n{result.stderr}"
        return key.with_suffix(".out").read_text(errors="replace")


def stand(name, forest=None, habitat=None, reference=None):
    records = ["STDIDENT", f"{name:<8} FIX14", card("INVYEAR", 1990), card("NUMCYCLE", 1)]
    if forest is not None:
        records.append(card("STDINFO", forest, habitat, 60, 315, 30, 50, reference))
    return records


def check_mistletoe(program):
    def mistletoe(name, *diameter):
        return [*stand(name), "NOTREES", "MISTOE", card("MISTPRT", *diameter), "END"]

    listing = run(program, "bc", mistletoe("DEFAULT"), mistletoe("SET", 5), mistletoe("NEXT"))
    values = re.findall(r"MISTPRT .*DBH >= (\S+)", listing)
    assert values == ["2.5", "5.0", "2.5"], values


def volumes(name, forest, keywords, records):
    return [*stand(name, forest, 40), card("DESIGN", -1, 1), *keywords,
            *TREEFMT, card("TREEDATA", 15), *records, "-999", "ECHOSUM"]


def inventory(listing, label, units):
    """Read the first (inventory-year) volume total for this row."""
    values = re.search(rf"^\s*{label} +(?:[\d.]+ +){{6}}([\d.]+) {units}\b", listing, re.M)
    assert values, f"missing {label} ({units})"
    return float(values[1])


ORGVOLS = ["ORGANON", card("ORGVOLS", 1), "END"]


def check_econ(program):
    econ = ["ECON", card("STRTECON", 1, 4), card("HRVVRCST", 5, 2, 0, 999),
            card("HRVRVN", 300, 3, 4, "DF"), "END"]
    # Two records make both tree indices reachable in the ECON volume calls.
    records = [tree(1, 1, "202", 20.0, 65.0), tree(1, 2, "202", 24.0, 70.0)]
    for variant, forest in (("oc", 711), ("op", 708)):
        listing = run(program, variant, volumes("ECON", forest, [*ORGVOLS, *econ], records))
        assert inventory(listing, "MERCH", "BDFT") > 0, variant


def check_reservations(program):
    listing = run(program, "ci", [*stand("DUCK", 7721, 40), "NOTREES"],
                  [*stand("HALL", 8107, 40), "NOTREES"])
    locations = re.findall(r"STDINFO +FOREST-LOCATION CODE= +(\d+)", listing)
    assert locations == ["402", "402", "414", "414"], locations


def check_pv_warning(program):
    listing = run(program, "nc", [*stand("UNKNOWN", 505, "XYZ", 999), "NOTREES"])
    warnings = re.findall(r"FVS(32|33) WARNING", listing)
    assert sorted(warnings) == ["32", "33"], warnings


def check_negative_habitat(program):
    for variant, forest in (("ca", 505), ("nc", 505), ("oc", 505), ("so", 505),
                            ("tt", 415), ("ut", 401), ("ws", 517)):
        listing = run(program, variant, [*stand("NEGATIVE", forest, -40), "NOTREES"])
        assert re.search(r"FVS14 WARNING", listing), variant
        assert re.search(r"STDINFO .*HABITAT TYPE=(?:UNKNOWN\s+\(CODE\s+0\)|\s*0);", listing), variant


def check_underflow(program):
    listing = run(program, "op", volumes("SLENDER", 708, ORGVOLS, [tree(1, 1, "202", 10.0, 100.0)]))
    assert inventory(listing, "MERCH", "BDFT") > 0


def check_fia_defect(program):
    # Damage codes 26 and 27 set cubic-foot and board-foot defect separately.
    for variant, forest in (("oc", 711), ("op", 708), ("pn", 708)):
        results = []
        for damage in ((0, 0), (26, 20), (27, 40)):
            listing = run(program, variant, volumes("FIA", forest, ["FIAVBC"], [tree(1, 1, "202", 16.0, 80.0, damage)]))
            results.append((inventory(listing, "MERCH", "CUFT"), inventory(listing, "CUBIC SAW", "CUFT"),
                            inventory(listing, "MERCH", "BDFT")))
        gross, cubic, board = results
        assert all(gross), (variant, gross)
        assert abs(cubic[0] - 0.8 * gross[0]) <= 1 and cubic[1:] == gross[1:], (variant, results)
        assert abs(board[2] - 0.6 * gross[2]) <= 1 and board[:2] == gross[:2], (variant, results)


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n", 1)[0])
    parser.add_argument("program", type=Path, help="path to a built FVS executable")
    args = parser.parse_args()
    checks = (check_mistletoe, check_econ, check_reservations, check_pv_warning,
              check_negative_habitat, check_underflow, check_fia_defect)
    failed = 0
    for bug, check in enumerate(checks, 162):
        try:
            check(args.program.resolve())
        except AssertionError as error:
            failed += 1
            print(f"FAIL {bug}: {error}")
        else:
            print(f"PASS {bug}")
    return bool(failed)


if __name__ == "__main__":
    raise SystemExit(main())
