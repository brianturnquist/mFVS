"""Check SN's NVEL and NVB site-setup debug traces (bug 171)."""

from __future__ import annotations

import argparse
from pathlib import Path
import re

from check_fix14 import run
from initre_decks import card


TRACE = "VAR,IREGN,FORST,DIST,IFIASP,PROD,VOLEQ"


def stand():
    return ["STDIDENT", "SNTRACE  FIX17", card("INVYEAR", 1990), card("NUMCYCLE", 1),
            card("STDINFO", 80106, "231Dd", 60, 315, 30, 7, None, "230"), "NOTREES"]


def check(program: Path):
    debug = [*stand(), card("DEBUG", 0, 1), "SITSET"]

    # The regular volume lookup still reports the status returned by NVEL.
    nvel = [line.strip() for line in run(program, "sn", debug).splitlines() if TRACE in line]
    assert nvel and all(line.startswith(TRACE + ",ERRFLAG= SN") for line in nvel), nvel[:1]
    assert all(re.search(r"\s-?\d+$", line) for line in nvel), nvel[:1]

    # FIAVBC selects method 10. Its trace ends with the equation name.
    nvb = [line.strip() for line in run(program, "sn", [*debug, "FIAVBC"]).splitlines() if TRACE in line]
    assert len(nvb) == len(nvel), (len(nvb), len(nvel))
    assert all(line.startswith(TRACE + "= SN") for line in nvb), nvb[:1]
    assert nvb[0].endswith("NVB0230010"), nvb[0]
    assert TRACE not in run(program, "sn", [*stand(), "FIAVBC"])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("program", type=Path, help="path to a built FVS executable")
    check(parser.parse_args().program.resolve())
    print("PASS 171")
