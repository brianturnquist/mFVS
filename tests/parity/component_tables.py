"""Generate or check the tables in COMPONENTS.md (SP24).

The tables come from the Fortran sources: the SP15 variant table, the
variant guards that choose a DGF or MORTS kernel, and the donor
qualification lists in base/component_config_mod.f90. By default the
script checks that COMPONENTS.md is current; --write rewrites its
generated sections. Text outside the markers is left unchanged.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
from functools import lru_cache
from pathlib import Path
import re
import sys

from check_variant_defaults import binding_report
from module_inventory import ROOT, statements

DOCUMENT = ROOT / "COMPONENTS.md"
VARIANTS = ["AK", "BC", "BM", "CA", "CI", "CR", "CS", "EC", "EM", "IE", "KT", "LS",
            "NC", "NE", "OC", "ON", "OP", "PN", "SN", "SO", "TT", "UT", "WC", "WS"]
MARKER = re.compile(r"(<!-- BEGIN GENERATED: (\w+) -->\n)(.*?)(<!-- END GENERATED: \2 -->)", re.S)
# Configuration component, column title and dispatched families that carry it.
COMPONENTS = [
    ("bark-ratio", "Bark ratio", ["BRATIO"]),
    ("crown-width", "Crown width", ["CWCALC"]),
    ("height-diameter", "Height-diameter", ["HTDBH"]),
    ("crown", "Crown ratio", ["CROWN"]),
    ("mortality", "Mortality", ["MORTS", "VARMRT_ARGS3", "VARMRT_ARGS4"]),
    ("establishment", "Establishment", ["ESTAB"]),
    ("fire", "Fire tables", ["FMVINIT"]),
    ("snags", "Snag tables and fall", ["FMVINIT", "FMSFALL"]),
    ("diameter-growth", "Diameter growth", []),
    ("height-growth", "Height growth", ["HTGF"]),
]


def guarded_calls(path: str, prefix: str) -> dict[str, str]:
    """Variant -> procedure for `if (CFG_VARIANTCD.eq.'XX'...) call PREFIX...` guards."""
    chosen = {}
    for _, statement in statements(path):
        match = re.fullmatch(rf"if \((.*)\) call ({prefix}\w*)\(\w+\)", statement)
        if match and "CFG_VARIANTCD" in match[1]:
            for code in re.findall(r"CFG_VARIANTCD\.eq\.'([A-Z]{2})'", match[1]):
                assert code not in chosen, (path, code)
                chosen[code] = match[2]
    return chosen


@lru_cache(maxsize=None)
def defaults() -> dict[str, dict[str, str]]:
    rows, _ = binding_report()
    assert sorted(rows) == VARIANTS
    return rows


def kernels() -> tuple[dict[str, str], dict[str, str]]:
    dgf = guarded_calls("vbase/dgf_mod.f90", "DGF")
    morts = guarded_calls("vbase/morts_vbase_mod.f90", "MOR")
    assert sorted(dgf) == VARIANTS, sorted(dgf)
    shared = sorted(v for v in VARIANTS if defaults()[v]["MORTS"] == "MORTS_VBASE")
    assert sorted(morts) == shared, sorted(morts)
    return dgf, morts


def cell(component: str, variant: str) -> str:
    row = defaults()[variant]
    dgf, morts = kernels()
    if component == "diameter-growth":
        return f"`{dgf[variant]}`"
    if component == "mortality":
        main = row["MORTS"]
        text = f"`{morts[variant]}`" if main == "MORTS_VBASE" else f"`{main}`"
        extra = row.get("VARMRT_ARGS3") or row.get("VARMRT_ARGS4")
        return text + (f" + `{extra}`" if extra else "")
    if component == "height-diameter":
        value = row.get("HTDBH", "")
        return "none" if value in ("", "HTDBH_STUB") else f"`{value}`"
    if component == "snags":
        return f"`{row['FMVINIT']}` + `{row['FMSFALL']}`"
    family, = [f for name, _, families in COMPONENTS if name == component for f in families]
    return f"`{row[family]}`"


def defaults_table() -> str:
    lines = ["| Variant | " + " | ".join(title for _, title, _ in COMPONENTS) + " |",
             "|---|" + "---|" * len(COMPONENTS)]
    for variant in VARIANTS:
        lines.append(f"| {variant} | " + " | ".join(cell(name, variant) for name, _, _ in COMPONENTS) + " |")
    return "\n".join(lines) + "\n"


def config_source() -> str:
    return (ROOT / "base/component_config_mod.f90").read_text()


def fortran_list(name: str) -> list[str]:
    return re.search(rf"{name} = '([A-Z ]*)'", config_source())[1].split()


def forest_tables() -> dict[str, list[int]]:
    tables = {}
    for donor, body in re.findall(r"integer, parameter :: (\w\w)_FORESTS\(2,\d+\) = reshape\(\[(.*?)\]",
                                  config_source(), re.S):
        values = [int(v) for v in re.findall(r"\d+", body.replace("&", ""))]
        tables[donor] = values[::2]
    return tables


def qualification() -> dict[str, tuple[list[str], list[str]]]:
    """Component -> (qualified donors, bases that reject every donor)."""
    tables = fortran_list("TABLE_DONORS")
    eastern = fortran_list("EASTERN_FIRE_BASES")
    return {"bark-ratio": (fortran_list("BARK_RATIO_DONORS"), []),
            "height-diameter": (fortran_list("HEIGHT_DIAMETER_DONORS"), fortran_list("NO_HTDBH_BASES")),
            "crown-width": (fortran_list("CROWN_WIDTH_DONORS"), []),
            "fire": (tables, eastern), "snags": (tables, eastern)}


def donors_table() -> str:
    # Each component listed as qualified must be handled by QUALIFIED_DONORS.
    source = config_source()
    for component, list_name in [("BARK_RATIO", "BARK_RATIO_DONORS"), ("HEIGHT_DIAMETER", "HEIGHT_DIAMETER_DONORS"),
                                 ("CROWN_WIDTH", "CROWN_WIDTH_DONORS"), ("FIRE,SNAGS", "TABLE_DONORS")]:
        assert re.search(rf"case \({component}\)\s*\n\s*LIST = {list_name}", source), component
    forests = forest_tables()
    lines = ["| Component | Qualified donors | Location input | Bases without donors |", "|---|---|---|---|"]
    for name, title, _ in COMPONENTS:
        if name not in qualification():
            lines.append(f"| `{name}` | none | | all |")
            continue
        donors, refused = qualification()[name]
        location = ""
        if name == "height-diameter":
            location = "; ".join(f"{d}: " + ", ".join(map(str, codes)) for d, codes in forests.items())
        lines.append(f"| `{name}` | {', '.join(donors)} | {location} | {', '.join(refused) or 'none'} |")
    return "\n".join(lines) + "\n"


def base_table() -> str:
    names = list(qualification())
    lines = ["| Base | " + " | ".join(f"`{n}`" for n in names) + " |", "|---|" + "---|" * len(names)]
    for base in VARIANTS:
        cells = []
        for name in names:
            donors, refused = qualification()[name]
            accepted = [d for d in donors if d != base]
            cells.append("none" if base in refused or not accepted else ", ".join(accepted))
        lines.append(f"| {base} | " + " | ".join(cells) + " |")
    return "\n".join(lines) + "\n"


@lru_cache(maxsize=None)
def definitions() -> dict[str, list[str]]:
    """Procedure name -> repository paths that define it."""
    found = defaultdict(list)
    for path in sorted(ROOT.rglob("*.f90")):
        relative = path.relative_to(ROOT).as_posix()
        if relative.startswith(("bin/", "volume/NVEL/")):
            continue
        text = path.read_text(encoding="latin1")
        for name in re.findall(r"(?im)^\s*(?:(?:pure|elemental|recursive|integer|real|logical)\s+)*"
                               r"(?:subroutine|function|entry)\s+(\w+)", text):
            found[name.upper()].append(relative)
    return found


def implementations_table() -> str:
    dgf, morts = kernels()
    used = defaultdict(list)
    for variant in VARIANTS:
        row = defaults()[variant]
        for _, _, families in COMPONENTS:
            for family in families:
                if row.get(family) and row[family] != "HTDBH_STUB":
                    used[row[family]].append(variant)
        used[dgf[variant]].append(variant)
        if variant in morts:
            used[morts[variant]].append(variant)
    lines = ["| Implementation | Variants | Source |", "|---|---|---|"]
    for name in sorted(used):
        path, = definitions()[name]
        lines.append(f"| `{name}` | {', '.join(sorted(set(used[name])))} | [{path}]({path}) |")
    return "\n".join(lines) + "\n"


def families_table() -> str:
    rows, fields = binding_report()
    lines = ["| Family | Implementation: variants |", "|---|---|"]
    for field in sorted(fields):
        groups = defaultdict(list)
        for variant in VARIANTS:
            groups[rows[variant].get(field, "unbound")].append(variant)
        text = "; ".join(f"`{impl}`: {', '.join(variants)}" for impl, variants in sorted(groups.items()))
        lines.append(f"| `{field}` | {text} |")
    return "\n".join(lines) + "\n"


SECTIONS = {"defaults": defaults_table, "donors": donors_table, "bases": base_table,
            "implementations": implementations_table, "families": families_table}


def render(text: str) -> str:
    names = [m[2] for m in MARKER.finditer(text)]
    assert sorted(names) == sorted(SECTIONS), names
    return MARKER.sub(lambda m: m[1] + SECTIONS[m[2]]() + m[4], text)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--write", action="store_true", help="rewrite the generated sections")
    args = parser.parse_args()
    text = DOCUMENT.read_text()
    current = render(text)
    if args.write:
        DOCUMENT.write_text(current)
        print(f"wrote {DOCUMENT.relative_to(ROOT)}")
    elif current != text:
        sys.exit(f"{DOCUMENT.relative_to(ROOT)} is out of date; run {Path(__file__).name} --write")
    else:
        print(f"PASS {DOCUMENT.relative_to(ROOT)} matches the code: {len(SECTIONS)} generated tables")


if __name__ == "__main__":
    main()
