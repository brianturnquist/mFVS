"""Check CR's Region 2 habitat sequence bounds (bug 170)."""

from __future__ import annotations

import argparse
from pathlib import Path
import re

from check_fix14 import run
from initre_decks import card


def stand(forest, habitat):
    return ["STDIDENT", "CRHAB    FIX16", card("INVYEAR", 1990), card("NUMCYCLE", 1),
            card("STDINFO", forest, habitat, 60, 315, 30, 50), "NOTREES"]


def check(program: Path):
    for habitat in (-40, -1, 0, 377):
        listing = run(program, "cr", stand(201, habitat))
        assert "FVS14 WARNING" in listing, habitat
        assert re.search(r"HABITAT TYPE=UNKNOWN\s+\(CODE\s+0\)", listing), habitat

    # An invalid override should leave the stand's valid Region 2 habitat in place.
    listing = run(program, "cr", [*stand(201, 1), card("SETSITE", 1, -40)])
    assert "FVS14 WARNING" in listing
    assert re.search(r"^SETSITE[^\n]*\n *\n", listing, re.M)
    assert re.search(r"HABITAT TYPE=\s+\(CODE\s+1\)", listing)

    # Check the named code, both ends of the Region 2 table, and the adjacent Region 3 index.
    for forest, habitat, name, index in ((201, "00101", "00101", 1), (201, 1, "00101", 1),
                                         (201, 376, "20410", 376), (301, 377, "001010", 377)):
        listing = run(program, "cr", stand(forest, habitat))
        assert "FVS14 WARNING" not in listing, (forest, habitat)
        assert re.search(rf"HABITAT TYPE={name}\s+\(CODE\s+{index}\)", listing), (forest, habitat)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("program", type=Path, help="path to a built FVS executable")
    check(parser.parse_args().program.resolve())
    print("PASS 170")
