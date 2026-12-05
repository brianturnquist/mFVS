"""Check the SP20 startup report and option guards against built FVS binaries."""

from __future__ import annotations

import argparse
import csv
import ctypes as C
import json
from pathlib import Path
import subprocess
import sys
import tempfile

from check_variant_defaults import ROOT, WINDOWS, binding_report


COMPONENTS = (
    "bark-ratio", "crown-width", "height-diameter", "crown", "mortality",
    "establishment", "fire", "snags", "diameter-growth", "height-growth", "volume",
)
START = "FVS COMPONENT CONFIGURATION (default {})"
END = "END FVS COMPONENT CONFIGURATION"


def check_report(stdout: str, code: str, explicit: str = "") -> list[list[str]]:
    lines = stdout.splitlines()
    assert lines[0] == START.format(code) and lines.count(END) == 1, stdout
    assert lines[1] == "Component,Source variant,Selection,Species mapping", lines[:2]
    species_header = 2 + len(COMPONENTS)
    expected = {name: "default" for name in COMPONENTS}
    expected["volume"] = "keyword-selectable"
    if explicit:
        expected[explicit] = "explicit"
    assert list(csv.reader(lines[2:species_header])) == [
        [name, code, selection, "native-identity"] for name, selection in expected.items()
    ], lines[2:species_header]
    assert lines[species_header] == "Default index,Source index,FVS code,FIA code,PLANTS code", lines[species_header]
    return list(csv.reader(lines[species_header+1:lines.index(END)]))


def check_api(library: Path) -> None:
    """Reject an invalid setup, then use the same selected library for a run."""
    lib = C.CDLL(str(library))
    ptr = C.POINTER(C.c_int)
    for routine in (lib.fvsSelectVariantC, lib.fvsSetCmdLineC):
        routine.argtypes, routine.restype = [C.c_char_p, ptr, ptr], None

    def setup(text: bytes) -> int:
        status = C.c_int(-99)
        lib.fvsSetCmdLineC(text, C.byref(C.c_int(len(text))), C.byref(status))
        return status.value

    status = C.c_int(-99)
    lib.fvsSelectVariantC(b"IE", C.byref(C.c_int(2)), C.byref(status))
    assert status.value == 0
    Path("stand.key").write_text("STOP\n")
    assert setup(b"--component-config=donor.cfg --stoppoint=4,2010,unexpected.stop --keywordfile=stand.key") == 8
    assert not Path("unexpected.stop").exists() and not Path("stand.out").exists()
    # The equals sign at the end of the last legacy option is part of the
    # filename. Stripping the config token must leave it there.
    Path("stand.key=").write_text("STOP\n")
    assert setup(b"--keywordfile=stand.key= --component-config=empty.cfg") == 0
    assert Path("stand.out").is_file()
    # The next setup omits the option. The parent's report count checks that
    # the previous file was not retained as part of the selected library.
    assert setup(b"--keywordfile=stand.key") == 0


def check_binaries(build: Path) -> None:
    executable = build / ("FVS.exe" if WINDOWS else "FVS")
    library = build / ("FVS.dll" if WINDOWS else "FVS.so")
    variants, _ = binding_report()
    with tempfile.TemporaryDirectory(prefix="mfvs-components-") as temp:
        directory = Path(temp)

        def run(*args: str) -> subprocess.CompletedProcess[str]:
            return subprocess.run(args, cwd=directory, input="", capture_output=True, text=True, timeout=20)

        (directory / "empty.cfg").touch()
        # Compare each default's native identity report with the existing
        # library API, including padded variants and BC/ON metric variants.
        for code in variants:
            config = directory / "explicit config.txt"
            # Leave the last assignment without a newline. Check that the
            # parser still reads it as the explicit row.
            config.write_text(f"# Startup report\n\n\tbark-ratio = {code.lower()} # identity")
            call = run(str(executable), f"--variant={code}", f"--component-config={config.name}")
            rows = check_report(call.stdout, code, "bark-ratio")
            probe = Path(__file__).with_name("check_variant_defaults.py").resolve()
            result = run(sys.executable, "-B", str(probe), "--probe", str(library), code, "combined")
            assert result.returncode == 0, result.stderr
            expected = json.loads(result.stdout)["species"]
            assert rows == [[str(i), str(i), *codes] for i, codes in enumerate(expected, 1)], code

        opt_in = run(str(executable), "--variant=IE", "--component-config=empty.cfg")
        check_report(opt_in.stdout, "IE")
        default = run(str(executable), "--variant=IE")
        assert opt_in.stdout.split(END + "\n")[1] == default.stdout
        assert (opt_in.returncode, opt_in.stderr) == (default.returncode, default.stderr)

        if not WINDOWS:
            # On systems without Windows' legacy path limit, exercise a path
            # longer than setup's legacy buffer for a single argument.
            long_directory = directory / ("a" * 125) / ("b" * 125)
            long_directory.mkdir(parents=True)
            long_config = long_directory / "empty.cfg"
            long_config.touch()
            long_path = run(str(executable), f"--component-config={long_config}", "--variant=IE")
            assert long_path.stdout == opt_in.stdout and long_path.stderr == opt_in.stderr

        bad_files = {
            "malformed": ("bark-ratio IE\n", "expected component=variant"),
            "unknown-component": ("unknown=IE\n", "unknown component"),
            "unknown-variant": ("bark-ratio=ZZ\n", "known two-letter donor variant"),
            "donor": ("bark-ratio=BC\n", "requires a qualified component"),
            "duplicate": ("bark-ratio=IE\nbark-ratio=IE\n", "duplicate component"),
            "long-record": ("bark-ratio=IE #" + "x" * 256, "record exceeds 255 characters"),
        }
        negative = [
            (("--component-config",), "requires --component-config=FILE"),
            (("--component-config=",), "requires --component-config=FILE"),
            (("--component-config=empty.cfg", "--component-config=empty.cfg"), "only one"),
            (("--component-config=missing.cfg",), "missing.cfg"),
        ]
        for name, (content, diagnostic) in bad_files.items():
            (directory / f"{name}.cfg").write_text(content)
            negative.append(((f"--component-config={name}.cfg",), diagnostic))

        for options, diagnostic in negative:
            call = run(str(executable), "--variant=IE", "--stoppoint=4,2010,unexpected.stop",
                       "--keywordfile=missing.key", *options)
            assert call.returncode == 1 and diagnostic in call.stderr, (options, call)
            assert not call.stdout and not (directory / "unexpected.stop").exists(), (options, call)

        api = run(sys.executable, "-B", str(Path(__file__).resolve()), "--api", str(library))
        assert api.returncode == 0, (api.stdout, api.stderr)
        assert "requires a qualified component" in api.stderr, api.stderr
        check_report(api.stdout, "IE")
    print(f"PASS {len(variants)}/24 species reports, default output, CLI validation and library setup")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build_bin", type=Path, nargs="?", default=ROOT / "bin")
    parser.add_argument("--api", type=Path, help=argparse.SUPPRESS)
    args = parser.parse_args()
    if args.api:
        check_api(args.api)
    else:
        check_binaries(args.build_bin.resolve())


if __name__ == "__main__":
    main()
