"""Measure how much per-variant implementation code is shared logic (MRG01).

Rename-and-dispatch kept every per-variant implementation as it was. This
report groups those implementations into families and measures, for each
implementation, how much of its logic is absent from its closest sibling once
comments, layout, variant tags and numeric literals are ignored. Nothing is
written to the checkout.

Implementations and families
  A live Fortran source (NVEL, ORGANON and the other library boundaries
  excluded) is an implementation candidate if its file name carries a variant
  or shared-directory tag (htgf_ie_mod.f90, fmcblk_base_mod.f90) or if fewer
  than all 24 defaults reach it (fire/sn/fmcblk_mod.f90). Its family is the
  file stem without that tag and without `_mod`; families whose files bind
  the same dispatched name are joined (VARVOL_ON and FVSVOL_VVOLUME).
  Dispatchers, stubs, native initializer wrappers and legacy `_CHECKED`
  wrappers are not candidates: a
  stub is the absence of an extension, and a wrapper only forwards to the
  module beside it. An already merged family (MRG02 onwards, see
  merged_sources.merged_modules) is listed, not measured.

Variants served
  For each default, reachability starts from the main program, the MOD09 API
  units and every bind(C) routine, together with the procedures that default
  binds in the SP15 table (base/variant_defaults_mod.f90), and follows the
  index's resolved calls and USE statements. The table itself is not
  followed, since it names every implementation. Calls inside shared code that
  are guarded by a variant test are followed for every default, so a variant
  set may be larger than the one that runs, never smaller.
  A dispatched implementation reports the defaults that bind it. This
  applies to merged and separate implementations alike. Other files report
  reachability, which can include optional donor code and shared helpers.

Normalization
  Each statement comes from module_inventory.statements(): comments and
  labels removed, continuations joined. Outside character literals, text is
  upper-cased, runs of blanks are collapsed, and a variant or shared-directory
  tag inside an identifier (HTGF_IE_MOD, BLKINIT_KT) becomes `<T>`. Numeric
  literals are masked exactly by type and kind: `#I` integer, `#R` default
  real, `#D` double precision (D exponent), followed by any kind suffix
  (`#R_DP`). A sign is part of the literal after `=`, `(`, `,`, `/`, `:` or
  a dotted operator; elsewhere it is an operator. `2.EQ.X` is the integer 2
  and the operator. Character literals and FORMAT statements stay as
  written.

Measures
  DATA statements, initialized declarations and whole-table assignments
  (an array constructor whose only names are the target's and RESHAPE,
  SPREAD, SHAPE or a type spec, as in the SP07 initializers) are data;
  every other statement is logic. An implementation's absent fraction is the share of its
  logic statements, counted with repeats, whose normalized text never occurs
  in a sibling's logic. Its closest sibling is the one with the smallest
  fraction (ties by path). A family's measure is the statement-weighted
  fraction over its implementations; its tier is that measure's band
  (<=5%, 5-15%, 15-30%, >30%). Distinct logic counts the family's distinct
  normalized logic statements: a lower bound on a merged routine's size that
  ignores order, added branches and the tables.

Use --family NAME to list each implementation's absent statements, and
--json for the full report.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
from functools import lru_cache
import json
from pathlib import Path
import re
import sys

from check_variant_defaults import binding_report
from merged_sources import merged_modules
from module_inventory import STRINGS, build_index, statements

sys.dont_write_bytecode = True
VARIANTS = ["AK", "BC", "BM", "CA", "CI", "CR", "CS", "EC", "EM", "IE", "KT", "LS",
            "NC", "NE", "OC", "ON", "OP", "PN", "SN", "SO", "TT", "UT", "WC", "WS"]
# Tags that name the variant or shared source directory an implementation
# came from. Each is a top-level source directory, except NVEL, which tags the
# shared volume-equation default beside VOLEQDEF_BC.
SHARED_TAGS = {"base", "vbase", "metric", "rd", "mistoe", "estb", "vestb", "strp", "vstrp", "econ",
               "covr", "vcovr", "pg", "organon", "vorganon", "vdbsqlite", "vie", "vls", "vso", "vut",
               "vvolume", "nvel"}
TAGS = {v.lower() for v in VARIANTS} | SHARED_TAGS
TABLE = "base/variant_defaults_mod.f90"
TIERS = [(0.05, "<=5%"), (0.15, "5-15%"), (0.30, "15-30%"), (1.01, ">30%")]

OPERATOR = r"(?:EQ|NE|LT|LE|GT|GE|AND|OR|NOT|EQV|NEQV|TRUE|FALSE)\."
NUMBER = re.compile(
    r"(?<![A-Z0-9_$\x00])"
    r"(?:(?P<real>(?:\d+\.(?!" + OPERATOR + r")\d*|\.\d+)(?:(?P<rexp>[ED])[+-]?\d+)?"
    r"|\d+(?P<iexp>[ED])[+-]?\d+)"
    r"|(?P<int>\d+))"
    r"(?P<kind>_[A-Z0-9_]+)?(?![A-Z0-9_])")
TAG = re.compile(r"(?<=[A-Z0-9])_(" + "|".join(sorted((t.upper() for t in TAGS), key=len, reverse=True))
                 + r")(?=_|\b)")
SIGN_CONTEXT = re.compile(r"(?:[=(,/:]|\.[A-Z]+\.)\s*$")
TABLE_WORDS = {"RESHAPE", "SPREAD", "SHAPE", "REAL", "INTEGER", "LOGICAL", "CHARACTER", "DOUBLE",
               "PRECISION", "KIND", "LEN"}
TYPE_SPEC = re.compile(r"^(INTEGER|REAL|DOUBLE\s*PRECISION|LOGICAL|CHARACTER|COMPLEX|TYPE\s*\()", re.I)


def literal_token(match: re.Match) -> str:
    if match["int"] is not None:
        token = "#I"
    elif (match["rexp"] or match["iexp"] or "").upper() == "D":
        token = "#D"
    else:
        token = "#R"
    return token + (match["kind"] or "")


def normalize(statement: str) -> str:
    """Upper-case and mask the code; keep character literals as written."""
    strings = []

    def hold(match: re.Match) -> str:
        strings.append(match[0])
        return f"\x00{len(strings) - 1}\x01"

    code = re.sub(r"\s+", " ", STRINGS.sub(hold, statement).upper()).strip()
    code = TAG.sub("_<T>", code)
    if re.match(r"FORMAT\s*\(", code):
        # Edit descriptors (F10.2, 1X) are layout, not values.
        return re.sub("\x00(\\d+)\x01", lambda m: strings[int(m[1])], code)
    out, position = "", 0
    for match in NUMBER.finditer(code):
        before = code[position:match.start()]
        stripped = before.rstrip()
        # A sign directly before a literal is part of it in a value context.
        if stripped[-1:] in ("-", "+"):
            context = (out + stripped[:-1]).rstrip()
            if not context or SIGN_CONTEXT.search(context):
                before = stripped[:-1]
        out += before + literal_token(match)
        position = match.end()
    out += code[position:]
    return re.sub("\x00(\\d+)\x01", lambda m: strings[int(m[1])], out)


def is_data(statement: str) -> bool:
    """DATA, an initialized declaration, or a whole-table assignment."""
    code = STRINGS.sub("''", statement).upper()
    if re.match(r"^DATA\b", code):
        return True
    if TYPE_SPEC.match(code) and "::" in code:
        body = code.split("::", 1)[1]
        return bool(re.search(r"(?<![=<>/])=(?![=>])", body))
    # SP07 initializers: TABLE(...) = [real :: ...] or reshape([...], shape(TABLE)).
    if match := re.fullmatch(r"([A-Z]\w*(?:\(.*?\))?)\s*=(?![=>])\s*(.+)", code):
        target, value = match[1], match[2]
        if "[" in value or "(/" in value:
            names = set(re.findall(r"(?<![.\w])[A-Z]\w*", re.sub(r"\.[A-Z]+\.", " ", value)))
            names -= set(re.findall(r"[A-Z]\w*", target)) | TABLE_WORDS
            return not names
    return False


@lru_cache(maxsize=None)
def source_statements(path: str) -> tuple[tuple[str, ...], tuple[str, ...], tuple[str, ...]]:
    """(normalized logic, normalized data, raw logic) statements of one file."""
    logic, data, raw = [], [], []
    for _, code in statements(path):
        text = normalize(code)
        if is_data(code):
            data.append(text)
        else:
            logic.append(text)
            raw.append(code)
    return tuple(logic), tuple(data), tuple(raw)


def family_key(path: str) -> tuple[str, str]:
    """(family, tag) from the file name; tag is '' when the directory carries it."""
    stem = Path(path).stem.lower().removesuffix("_mod")
    if match := re.fullmatch(r"(.+)_([a-z0-9]+)", stem):
        if match[2] in TAGS:
            return match[1], match[2]
    return stem, ""


def variants_served(index: dict) -> dict[str, set[str]]:
    """Source path -> defaults that reach it (an over-approximation; see module docstring)."""
    rows, _ = binding_report()
    assert sorted(rows) == VARIANTS
    units = {u["id"]: u for u in index["units"]}
    by_name = defaultdict(list)
    modules = defaultdict(list)
    for unit in index["units"]:
        by_name[unit["name"]].append(unit["id"])
        for entry in unit["entries"]:
            by_name[entry["name"]].append(unit["id"])
        if unit["kind"] == "module":
            modules[unit["name"]].append(unit["id"])
    children = defaultdict(list)
    for unit in index["units"]:
        if unit["parent"]:
            children[unit["parent"]].append(unit["id"])
    roots = [u["id"] for u in index["units"]
             if u["kind"] == "program" or u["family"].startswith("MOD09")
             or "bind(c" in u["signature"].lower()]
    served = defaultdict(set)
    for variant, row in rows.items():
        stack = list(roots) + [uid for value in row.values() for uid in by_name.get(value.upper(), [])]
        seen = set()
        while stack:
            uid = stack.pop()
            if uid in seen:
                continue
            seen.add(uid)
            unit = units[uid]
            served[unit["source"]].add(variant)
            if unit["source"] == TABLE:
                continue
            if unit["parent"]:
                stack.append(unit["parent"])
            for call in unit["calls"]:
                stack.extend(call["definitions"])
            for use in unit["uses"]:
                if match := re.match(r"use\s*(?:,\s*\w+\s*::)?\s*(\w+)", use, re.I):
                    stack.extend(modules.get(match[1].upper(), []))
    return served


def tier(fraction: float) -> str:
    return next(name for bound, name in TIERS if fraction <= bound)


def absent(own: tuple[str, ...], other: tuple[str, ...]) -> list[int]:
    present = set(other)
    return [i for i, text in enumerate(own) if text not in present]


def build_report(index: dict | None = None) -> dict:
    index = index or build_index()
    served = variants_served(index)
    rows, fields = binding_report()
    default_entries = {variant: {row[field].upper() for field in fields & row.keys()}
                       for variant, row in rows.items()}
    initializers = {row["initialize"].upper() for row in rows.values()}
    defined = defaultdict(set)
    for unit in index["units"]:
        defined[unit["source"]].add(unit["name"])
        defined[unit["source"]].update(e["name"] for e in unit["entries"])

    # A shared helper or optional donor can make a file reachable without
    # binding its model. Report both merged and native models by their binding.
    bound_variants = {path: {variant for variant, entries in default_entries.items() if names & entries}
                      for path, names in defined.items()}
    initializer_calls = {d for u in index["units"] if u["name"].startswith("BLKINIT_")
                         for c in u["calls"] for d in c["definitions"]}
    initializer_files = {d.split(":", 1)[0] for d in initializer_calls}

    # Legacy external wrappers (FVSVOL calling FVSVOL_CHECKED) stay for
    # outside callers; the module beside each is the implementation.
    units_in = defaultdict(list)
    for unit in index["units"]:
        units_in[unit["source"]].append(unit)
    wrappers = {path for path, found in units_in.items()
                if all(any(re.search(r"\w+_CHECKED\s*=>", use, re.I) for use in u["uses"]) for u in found)}
    wrappers.update(path for path, found in units_in.items()
                    if all(u["name"] in initializers and u["parent"] is None for u in found))

    candidates, merged, merged_names = [], [], merged_modules()
    for path, record in sorted(index["files"].items()):
        if (not path.endswith(".f90") or record["include"] or record["family"].startswith("boundary")
                or path.startswith("dispatch/") or path == TABLE):
            continue
        if path in merged_names:
            merged.append({"family": merged_names[path][0].lower(), "path": path,
                           "variants": sorted(bound_variants.get(path) or served.get(path, ()))})
            continue
        key, tag = family_key(path)
        if key.endswith("_stub") or path in wrappers:
            continue
        if tag or len(served.get(path, ())) < len(VARIANTS):
            candidates.append((key, path))

    # Files that implement the same dispatched name belong to one family
    # (VARVOL_ON beside FVSVOL_VVOLUME).
    parent = {key: key for key, _ in candidates}

    def find(key: str) -> str:
        while parent[key] != key:
            key = parent[key]
        return key

    family_of = {path: key for key, path in candidates}
    for name in sorted({k for row in rows.values() for k in row}):
        keys = {family_of[path] for row in rows.values() for path, names in defined.items()
                if row.get(name, "").upper() in names and path in family_of}
        roots_found = sorted({find(k) for k in keys})
        for other in roots_found[1:]:
            parent[other] = roots_found[0]
    joined = defaultdict(set)
    for key, _ in candidates:
        joined[find(key)].add(key)
    grouped = defaultdict(list)
    for key, path in candidates:
        grouped["+".join(sorted(joined[find(key)]))].append(path)
    families, singletons = [], []
    for key, paths in sorted(grouped.items()):
        members = []
        for path in paths:
            logic, data, _ = source_statements(path)
            bound = bound_variants.get(path)
            members.append({"path": path, "variants": sorted(bound or served.get(path, ())),
                            "logic": len(logic), "data": len(data),
                            "role": ("dispatched" if bound else
                                     "initializer" if path in initializer_files or defined[path] & initializers
                                     else "helper")})
        if len(members) == 1:
            singletons.append(members[0] | {"family": key})
            continue
        for member in members:
            logic = source_statements(member["path"])[0]
            best = None
            for other in members:
                if other is member:
                    continue
                missing = len(absent(logic, source_statements(other["path"])[0]))
                if best is None or missing < best[0]:
                    best = (missing, other["path"])
            member["closest"] = best[1]
            member["absent"] = best[0]
            member["absent_fraction"] = best[0] / member["logic"] if member["logic"] else 0.0
        total = sum(m["logic"] for m in members)
        missing = sum(m["absent"] for m in members)
        distinct = {text for m in members for text in source_statements(m["path"])[0]}
        fraction = missing / total if total else 0.0
        families.append({
            "family": key, "implementations": members, "tier": tier(fraction),
            "absent_fraction": fraction, "max_absent_fraction": max(m["absent_fraction"] for m in members),
            "logic": total, "data": sum(m["data"] for m in members),
            "distinct_logic": len(distinct),
            "variants": sorted({v for m in members for v in m["variants"]}),
            "roles": sorted({m["role"] for m in members}),
        })

    summary = []
    for _, name in TIERS:
        chosen = [f for f in families if f["tier"] == name]
        summary.append({"tier": name, "families": len(chosen),
                        "files": sum(len(f["implementations"]) for f in chosen),
                        "statements": sum(f["logic"] + f["data"] for f in chosen),
                        "distinct_logic": sum(f["distinct_logic"] for f in chosen),
                        "data": sum(f["data"] for f in chosen)})
    multi = [m for f in families for m in f["implementations"]]
    return {
        "method": __doc__.split("\n\n", 1)[1].strip(),
        "candidates": len(candidates),
        "candidate_statements": sum(sum(map(len, source_statements(p)[:2])) for _, p in candidates),
        "singletons": singletons,
        "merged": merged,
        "families": families,
        "summary": summary,
        "mean_shared_with_closest": (1 - sum(m["absent_fraction"] for m in multi) / len(multi)) if multi else 0.0,
    }


def print_report(report: dict) -> None:
    families = report["families"]
    files = sum(len(f["implementations"]) for f in families)
    print(f"Implementation candidates: {report['candidates']} files, "
          f"{report['candidate_statements']} statements")
    print(f"No sibling: {len(report['singletons'])} files; "
          f"{len(families)} families hold {files} files")
    if report["merged"]:
        print("Already merged (follow-on C): " + ", ".join(
            f"{m['family']} ({len(m['variants'])} variants)" for m in report["merged"]))
    print(f"Mean share of an implementation's logic found in its closest sibling: "
          f"{report['mean_shared_with_closest']:.0%}")
    print()
    print(f"{'tier':8} {'families':>8} {'files':>6} {'statements':>10} {'distinct':>9} {'data':>7}")
    for row in report["summary"]:
        print(f"{row['tier']:8} {row['families']:8d} {row['files']:6d} {row['statements']:10d} "
              f"{row['distinct_logic']:9d} {row['data']:7d}")
    print()
    print(f"{'family':16} {'tier':7} {'absent':>6} {'max':>5} {'impl':>4} {'var':>3} {'logic':>6} "
          f"{'distinct':>8} {'data':>6}  roles")
    for f in sorted(families, key=lambda f: (f["absent_fraction"], f["family"])):
        print(f"{f['family']:16} {f['tier']:7} {f['absent_fraction']:6.1%} {f['max_absent_fraction']:5.0%} "
              f"{len(f['implementations']):4d} {len(f['variants']):3d} {f['logic']:6d} "
              f"{f['distinct_logic']:8d} {f['data']:6d}  {','.join(f['roles'])}")


def print_family(report: dict, name: str) -> None:
    family = next((f for f in report["families"] if name.lower() in f["family"].split("+")), None)
    if family is None:
        raise SystemExit(f"No multi-implementation family named {name}")
    print(f"{family['family']}: tier {family['tier']}, {family['absent_fraction']:.1%} absent, "
          f"{family['distinct_logic']} distinct logic statements")
    for member in family["implementations"]:
        print()
        print(f"{member['path']} ({' '.join(member['variants']) or 'unreached'}; {member['role']}): "
              f"{member['logic']} logic, {member['data']} data, {member['absent']} absent from "
              f"{member['closest']}")
        logic, _, raw = source_statements(member["path"])
        for i in absent(logic, source_statements(member["closest"])[0]):
            print(f"  {raw[i]}")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n", 1)[0])
    parser.add_argument("--json", action="store_true", help="print the full report as JSON")
    parser.add_argument("--family", help="list each implementation's statements absent from its closest sibling")
    args = parser.parse_args()
    report = build_report()
    if args.json:
        json.dump(report, sys.stdout, indent=1)
        print()
    elif args.family:
        print_family(report, args.family)
    else:
        print_report(report)


if __name__ == "__main__":
    main()
