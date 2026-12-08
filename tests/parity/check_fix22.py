"""Check the growth of small white oaks in SO (bug 177).

  python3 -B tests/parity/check_fix22.py /path/to/bin/FVS

White oak is species 27, and its equation used the percentile of tree record 27.
The order of the tree records must not change an oak's growth.
"""

from __future__ import annotations

import argparse
from math import exp, log
from pathlib import Path
import re

from check_fix14 import run
from initre_decks import TREEFMT, card, tree

SITE = 60.0
OAKS = [(diameter, round(5 + 3 * diameter, 1)) for diameter in (1.0, 1.4, 1.8, 2.2, 2.6, 3.0)]
PINES = [(round(3.2 + 0.3 * n, 1), 20.0 + n) for n in range(24)]
NUMBER = r" +(-?[\d.]+(?:E[+-]\d+)?)"


def growth(program: Path, records: list[tuple]) -> tuple[dict, list]:
    """Return each oak's 5-year potential growth by height, and the calibration estimates."""
    trees = []
    for number, (species, diameter, height) in enumerate(records, 1):
        record = tree(1, number, species, diameter, height)
        # Columns 43 to 46 hold the measured height growth.
        trees.append(record[:42] + " 2.0" + record[46:] if species == "815" else record)
    listing = run(program, "so", [
        "STDIDENT", "OAK      FIX22", card("INVYEAR", 1990), card("NUMCYCLE", 1), card("DESIGN", -1, 1),
        card("SITECODE", 27, SITE), card("DEBUG"), "NOTRIPLE", *TREEFMT, card("TREEDATA", 15), *trees, "-999"])
    # ICYC, ISPC, H, CR, TEMT, POTHTG
    potential = re.findall(r"SMHTGF-ICYC,ISPC,H,CR,TEMT,POTHTG= *\n +1 +27" + NUMBER * 4, listing)
    estimates = re.findall(r"ISPC= 27,  H= *([\d.]+).*\n.*EDH= *([\d.]+)", listing)
    return {round(float(v[0]), 1): float(v[3]) for v in potential}, sorted(estimates)


def check(program: Path):
    oaks = [("815", *oak) for oak in OAKS]
    pines = [("122", *pine) for pine in PINES]
    # Record 27 is an oak, the smallest pine and the largest pine.
    orders = (pines + oaks, oaks + pines[4:] + pines[:4], oaks + pines[3:] + pines[:3])
    results = [growth(program, records) for records in orders]
    for (diameter, height), larger in zip(OAKS, (sorted(OAKS + PINES)[n:] for n in range(1, 7))):
        # Each record is 10 trees per acre.
        basal_area = sum(10 * 0.005454154 * d * d for d, _ in larger)
        expected = exp(3.817 - 0.7829 * log(max(basal_area, 5))) * (0.8 + 0.004 * (SITE - 50))
        for potential, _ in results:
            assert abs(potential[height] - expected) < 0.0001, (diameter, potential[height], expected)
    # Calibration compares the same estimates with the measured growth.
    assert len(results[0][1]) == len(OAKS), results[0][1]
    assert all(estimates == results[0][1] for _, estimates in results), results


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("program", type=Path, help="path to a built FVS executable")
    check(parser.parse_args().program.resolve())
    print("PASS 177")
