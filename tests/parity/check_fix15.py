"""Check habitat integer conversion through STDINFO and SETSITE (bug 169)."""

from __future__ import annotations

import argparse
from pathlib import Path
import re

from check_fix14 import run
from initre_decks import card


def stand(forest, habitat):
    return ["STDIDENT", "HABITAT  FIX15", card("INVYEAR", 1990), card("NUMCYCLE", 1),
            card("STDINFO", forest, habitat, 60, 315, 30, 50), "NOTREES"]


def check(program: Path):
    for keyword in ("STDINFO", "SETSITE"):
        # Check both signs, the top representable real below the integer limit,
        # and the value that rounds up to that limit in the keyword's real field.
        for habitat in ("-1.0E+30", "1.0E+30", "2147483520", "2147483647"):
            if keyword == "STDINFO":
                listing = run(program, "ut", stand(401, habitat))
                assert re.search(r"HABITAT TYPE=UNKNOWN\s+\(CODE\s+0\)", listing), (keyword, habitat)
            else:
                listing = run(program, "ut", [*stand(401, 40), card("SETSITE", 1, habitat)])
                assert re.search(r"^SETSITE[^\n]*\n *\n", listing, re.M), (keyword, habitat)
                assert re.search(r"HABITAT TYPE=41970\s+\(CODE\s+40\)", listing), (keyword, habitat)
            assert "FVS14 WARNING" in listing, (keyword, habitat)

    # The UT code in the table and its numeric position resolve to the same habitat.
    for habitat in ("41970", 40):
        listing = run(program, "ut", [*stand(401, habitat), card("SETSITE", 1, habitat)])
        assert re.search(r"HABITAT TYPE=41970\s+\(CODE\s+40\)", listing), habitat
        assert re.search(r"^SETSITE[^\n]*\n +HABITAT TYPE= +40$", listing, re.M), habitat
        assert "FVS14 WARNING" not in listing, habitat

    # SN also exercises the shared alphanumeric decoder and its numeric fallback.
    listing = run(program, "sn", [*stand(801, "231DA"), card("SETSITE", 1, "231DB")])
    assert "ECOLOGICAL UNIT CODE USED IN THIS PROJECTION IS 231DA" in listing
    assert re.search(r"^SETSITE[^\n]*\n +HABITAT TYPE= +120$", listing, re.M)
    assert "FVS14 WARNING" not in listing
    listing = run(program, "sn", stand(801, "1.0E+30"))
    assert "ECOLOGICAL UNIT CODE USED IN THIS PROJECTION IS 231DD" in listing


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("program", type=Path, help="path to a built FVS executable")
    check(parser.parse_args().program.resolve())
    print("PASS 169")
