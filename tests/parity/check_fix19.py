"""Check AK's warning about an invalid forest code (bug 173).

  python3 -B tests/parity/check_fix19.py /path/to/bin/FVS

Each stand must get the same warning whichever stand comes before it.
"""

from __future__ import annotations

import argparse
from pathlib import Path
import re

from check_fix14 import run, stand

VALID, INVALID = 1005, 999


def check(program: Path):
    # 1002 is an old code that FORKOD maps to 1005 without a warning.
    for forests in ((INVALID,), (VALID,), (VALID, INVALID), (INVALID, VALID), (INVALID, INVALID),
                    (1002, INVALID), (VALID, INVALID, VALID, INVALID)):
        listing = run(program, "ak", *([*stand(f"STAND{i}", forest), "NOTREES"]
                                       for i, forest in enumerate(forests)))
        # STDINFO appears twice for each stand, after any warning about its code.
        events = re.findall(r"(FVS03) WARNING|FOREST CODE USED IN THIS PROJECTION IS (\d+)"
                            r"|STDINFO +FOREST-LOCATION CODE= +(\d+)", listing)
        expected = []
        for forest in forests:
            if forest == INVALID:
                expected += ["FVS03", "1005"]
            expected += ["1005", "1005"]
        assert ["".join(event) for event in events] == expected, (forests, events)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("program", type=Path, help="path to a built FVS executable")
    check(parser.parse_args().program.resolve())
    print("PASS 173")
