"""Check the heights of trees planted in SO (bug 176).

  python3 -B tests/parity/check_fix21.py /path/to/bin/FVS

White pine, western juniper and redcedar are the species whose equations use
the two arguments that ESSUBH did not set.
"""

from __future__ import annotations

import argparse
from math import exp
from pathlib import Path
import re

from check_fix14 import run
from initre_decks import card

SITE = 60.0


def curve(c1, c2, c3, c4):
    """Return height growth from age 0 for SMHTGF's nonlinear equation."""
    def height(age):
        return SITE / c1 * ((1 - c2 * exp(c3 * age)) ** c4 - (1 - c2) ** c4)
    return height


# Juniper's equation does not use age. From a height of zero it gives SITE/5.
HEIGHTS = {1: curve(0.375045, 0.92503, -0.020796, 2.48811),
           11: lambda age: SITE / 5,
           18: curve(0.752842, 1.0, -0.0174, 1.4711)}


def tally(listing):
    row = re.search(r"^ +(?:WP|WJ|RC) +300\. +100\. +300\. +100\. +([\d.]+) ", listing, re.M)
    assert row, "missing regeneration tally"
    return row[1]


def check(program: Path):
    for species, expected in HEIGHTS.items():
        # The unset values varied with the number of cycles and with debugging.
        averages = set()
        for cycles in (1, 2, 4):
            def planted(*debug):
                return run(program, "so", [
                    "STDIDENT", "PLANTED  FIX21", card("INVYEAR", 1990), card("NUMCYCLE", cycles), "NOTREES",
                    card("SITECODE", species, SITE), *debug,
                    card("ESTAB", 1990), card("PLANT", 1991, species, 300), "END"])

            # ICYC, I, AGE, TRAGE, TIME, DELAY, HHT
            listing = planted(card("DEBUG", 0, 1), "ESSUBH")
            leaving = [line.split("=", 1)[1].split() for line in listing.splitlines() if "LEAVE ESSUBH" in line]
            assert leaving, f"species {species}: ESSUBH was not called"
            for values in leaving:
                height = expected(float(values[2]))
                assert int(values[1]) == species and abs(float(values[6]) - height) < 0.001, \
                    (species, cycles, values, height)
            averages |= {tally(listing), tally(planted())}
        assert len(averages) == 1, (species, averages)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("program", type=Path, help="path to a built FVS executable")
    check(parser.parse_args().program.resolve())
    print("PASS 176")
