"""Check that Make's ignored errors cannot hide a dying FVS process."""

import os
from pathlib import Path
import subprocess
import tempfile
import unittest

from check_suite import WINDOWS, run_decks


MODEL = r"""
#include <signal.h>
#include <stdio.h>
#include <string.h>
#ifdef _WIN32
#include <windows.h>
#endif

int main(int argc, char **argv)
{
    if (argc != 2) return 99;
    FILE *out = fopen("model.out", "wb");
    if (!out) return 98;
    fputs("the same model output\n", out);
    fclose(out);
    if (strcmp(argv[1], "crash") == 0) {
#ifdef _WIN32
        ExitProcess(0xc0000005);
#else
        raise(SIGILL);
#endif
    }
    return strcmp(argv[1], "stop") == 0 ? 20 : 0;
}
"""


class SuiteStatusChecks(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        temporary = tempfile.TemporaryDirectory(prefix="mfvs suite status ")
        cls.addClassCleanup(temporary.cleanup)
        cls.root = Path(temporary.name)
        cls.program = cls.root / "bin" / ("FVSkt.exe" if WINDOWS else "FVSkt")
        cls.program.parent.mkdir()
        source = cls.root / "model.c"
        source.write_text(MODEL)
        subprocess.run(["gcc", str(source), "-o", str(cls.program)], check=True)

    def run_fixture(self, case: str, recipe: str = "FVSie") -> list[str]:
        deck = self.root / f"{case}-{recipe}" / "FVSie"
        deck.mkdir(parents=True)
        (deck / "makefile").write_text(f"all:\n\t-../../bin/{recipe}\n\t@echo Test fixture ended\n")
        return run_decks(deck, "ie", f"FVSkt {case}", self.program, deck / "suite.log", os.environ)

    def test_success_and_normal_nonzero_stop(self) -> None:
        self.assertIn("FVS process status 0", self.run_fixture("pass"))
        self.assertIn("FVS process status 20", self.run_fixture("stop"))
        self.assertIn("FVS process status 0", self.run_fixture("pass", "FVS --variant=ie"))

    def test_crash_after_writing_expected_output(self) -> None:
        with self.assertRaisesRegex(RuntimeError, r"FVS invocation 1 crashed"):
            self.run_fixture("crash")
        self.assertEqual((self.root / "crash-FVSie" / "FVSie" / "model.out").read_bytes(),
                         b"the same model output\n")

    def test_missing_status(self) -> None:
        deck = self.root / "unrun" / "FVSie"
        deck.mkdir(parents=True)
        (deck / "makefile").write_text("all:\n\t@echo Test fixture ended\n"
                                       "unused:\n\t-../../bin/FVSie pass\n")
        with self.assertRaisesRegex(RuntimeError, r"recorded 0 of 1 FVS invocations"):
            run_decks(deck, "ie", "FVSkt", self.program, deck / "suite.log", os.environ)


if __name__ == "__main__":
    unittest.main()
