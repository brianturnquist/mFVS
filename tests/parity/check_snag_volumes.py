"""Check the Canadian snag-volume argument and merchantability repairs.

Use the selected native COMMON dimensions and the real Behre correction.
Small volume-provider stubs isolate their documented two-result contracts;
the full-suite and native snag decks remain separate integration checks.
"""

from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from prepare_builds import source_entries

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]


def main() -> None:
    with tempfile.TemporaryDirectory(prefix="mfvs-snag-volumes-") as temporary:
        directory = Path(temporary)
        for variant in ("bc", "on"):
            manifest = ROOT / "bin" / f"FVS{variant}_sourceList.txt"
            selected = {(manifest.parent / name).name: (manifest.parent / name).resolve()
                        for name in source_entries(manifest)}
            # MOD12 + SP10: FMSVOL imports the BRATIO, CFTOPK and CFVOL
            # dispatchers; the driver binds them (CFTOPK to the real CFTOPK_IE).
            # SP11 + MOD14: FMSVOL itself is the variant's FMSVOL_TAG in its
            # own module, reached through FMSVOL_MOD and its legacy externals;
            # BIND_FMSVOL binds the variant's implementation as BINDIMPL does.
            # SP12: FMSVOL_BASE imports NATCRS_MOD; the driver binds OCFVOL.
            # MOD13c: CFTOPK_IE imports BEHPRM_MOD and BEHRE_MOD, whose legacy
            # files keep the external wrappers.
            implementation = next(name for name in selected
                                  if name.startswith("fmsvol_") and name not in ("fmsvol_mod.f90", "fmsvol_ext.f90"))
            tag = implementation[len("fmsvol_"):-len("_mod.f90")].upper()
            sources = ("varcfg_mod.f90", "dispatch_mod.f90", "natcrs_mod.f90", "bratio_mod.f90", "cftopk_mod.f90",
                       "cfvol_mod.f90", "cftopk_ext.f90", "behprm_mod.f90", "behre_mod.f90", "cftopk_ie_mod.f90",
                       "fmsvol_mod.f90", "fmsvol_ext.f90", implementation, "behprm.f90", "behre.f90")
            for name in ("PRGPRM.f90", "FMPARM.f90", "FMCOM.f90", "CONTRL.f90", "COEFFS.f90") + sources:
                shutil.copy2(selected[name], directory / name)
            (directory / "bind_fmsvol.f90").write_text(
                "subroutine BIND_FMSVOL\n"
                "  use FMSVOL_MOD, only: FMSVOL_BIND, FMSVL2_BIND\n"
                f"  use FMSVOL_{tag}_MOD, only: FMSVOL_{tag}, FMSVL2_{tag}\n"
                "  implicit none\n"
                f"  call FMSVOL_BIND(FMSVOL_{tag})\n"
                f"  call FMSVL2_BIND(FMSVL2_{tag})\n"
                "end subroutine BIND_FMSVOL\n")
            sources += ("bind_fmsvol.f90",)
            shutil.copy2(Path(__file__).with_name("snag_volume_cases.f90"), directory / "driver.f90")
            for extra in ([], ["-finit-real=snan"]):
                subprocess.run(["gfortran", "-g", "-fcheck=all",
                                "-ffpe-trap=invalid,zero,underflow,overflow", "-fbacktrace",
                                *extra, *sources, "driver.f90", "-o", "check"], cwd=directory, check=True)
                subprocess.run([str(directory / "check")], cwd=directory, check=True)


if __name__ == "__main__":
    main()
