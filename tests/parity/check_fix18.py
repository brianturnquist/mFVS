"""Check the all-species row of the regeneration tally (bug 172).

  python3 -B tests/parity/check_fix18.py /path/to/bin/FVS

The row is the same with and without the repair. To reproduce the bug, compile
vbase/estab_family_mod.f90 with -fcheck=bounds. NE then stopped at TOTTPA(109).
"""

from __future__ import annotations

import argparse
from contextlib import closing
from pathlib import Path
import sqlite3
import subprocess
import tempfile

from initre_decks import card
from module_inventory import REGIONS

VARIANTS = sorted(REGIONS)
METRIC = ("bc", "on")


def tally(program: Path, variant: str) -> list[tuple]:
    """Plant two species on bare ground and return the tally rows."""
    # Species 1 stopped SO before FIX21 (bug 176).
    deck = ["STDIDENT", "TALLY    FIX18", card("INVYEAR", 1990), card("NUMCYCLE", 1), "NOTREES",
            card("ESTAB", 1990), card("PLANT", 1991, 2, 300), card("PLANT", 1991, 3, 200), "END",
            "DATABASE", "DSNOUT", "case.db", "REGREPTS", "END", "PROCESS", "STOP", ""]
    units, small = ("_Metric", "TphLt76cm") if variant in METRIC else ("", "TpaSmall")
    prefix = small[:3]
    with tempfile.TemporaryDirectory(prefix="mfvs-fix18-") as directory:
        Path(directory, "case.key").write_text("\n".join(deck))
        result = subprocess.run([str(program), f"--variant={variant}", "--keywordfile=case.key"],
                                cwd=directory, capture_output=True, text=True, errors="replace")
        # FVS returns 10 after a warning.
        assert result.returncode in (0, 10), f"{variant}: exit {result.returncode}\n{result.stderr}"
        with closing(sqlite3.connect(Path(directory, "case.db"))) as database:
            return database.execute(
                f"SELECT TallyNumber, SpeciesFVS, {prefix}All, {prefix}Best, {small}, AverageHt, PctOfTotalAll, "
                f"PctOfTotalBest, PctOfTotal{small[3:]} FROM FVS_Regen_Tally{units} ORDER BY rowid").fetchall()


def check(program: Path, variant: str):
    rows = tally(program, variant)
    *species, total = [row[1:] for row in rows]
    # AK and the northern Rocky Mountain variants add natural regeneration.
    assert len(species) >= 2 and total[0] == "ALL", (variant, rows)
    # Each count is rounded on its own.
    rounding = (len(species) + 1) / 2
    for column in (1, 2, 3):
        assert abs(sum(row[column] for row in species) - total[column]) <= rounding, (variant, rows)
    height = sum(row[2] * row[4] for row in species) / total[2]
    assert abs(height - total[4]) < 0.05, (variant, height, rows)
    assert total[5:] == (100, 100, 100), (variant, rows)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("program", type=Path, help="path to a built FVS executable")
    parser.add_argument("--variants", nargs="+", default=VARIANTS, choices=VARIANTS)
    args = parser.parse_args()
    for name in args.variants:
        check(args.program.resolve(), name)
    print("PASS 172:", *args.variants)
