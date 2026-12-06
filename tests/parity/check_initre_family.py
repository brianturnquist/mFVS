"""Compare the stand keyword reader with the original code in a live FVS library.

Each deck of initre_decks.py is read by the original INITRE and by the shared
reader, both linked to the same FVS library. The reader is called again for
each further stand until the keyword file ends, as FVS does. The two runs must
leave the same exit status, output files and return codes, and after every
call the same bytes in the library's storage: each module variable and saved
local, located through the symbol table. Symbols that differ between
repeated runs of the original reader (procedure pointers, SQLite's
tables, CASEID) are left out.

The gcov run covers the shared reader and the three originals. Every executable
line must either run or be unreachable: in a branch for a variant that does not use
that reader, which is worked out from the source, or in UNREACHABLE.
"""

from __future__ import annotations

import argparse
from array import array
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import re
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True

from check_merged_families import FAMILIES, FLAGS, ROOT, gcov_command, git_show, provenance
from check_state_images import owner_symbols
from compare_outputs import compare_directories
from initre_decks import PACKETS, abort, decks, files

ANCHOR = "__contrl_mod_MOD_icyc"
UNSTABLE = re.compile(r"^jumptable|^A\.|_impl$|___vtab|_MOD_active_override$|_MOD_caseid$")
CALIBRATIONS = 4

HASH = """\
module HASH_STATE
  use iso_c_binding, only: c_f_pointer, c_int8_t, c_null_ptr
  use iso_fortran_env, only: int64
  implicit none
  integer, allocatable :: OFFSETS(:),SIZES(:)
contains
  subroutine SNAPSHOT(UNIT,BASE)
    integer, intent(in) :: UNIT
    integer(int64), intent(in) :: BASE
    integer(int64) :: H(size(OFFSETS))
    integer(int64), pointer :: WORDS(:)
    integer(c_int8_t), pointer :: BYTES(:)
    integer :: I,J,N
    do I = 1,size(OFFSETS)
       N = SIZES(I)/8
       call c_f_pointer(transfer(BASE+OFFSETS(I),c_null_ptr),BYTES,[SIZES(I)])
       call c_f_pointer(transfer(BASE+OFFSETS(I),c_null_ptr),WORDS,[N])
       H(I) = 1469598103934665603_int64
       do J = 1,N
          H(I) = ieor(H(I),WORDS(J))*1099511628211_int64
          H(I) = ieor(H(I),shiftr(H(I),29))
       end do
       do J = N*8+1,SIZES(I)
          H(I) = ieor(H(I),int(BYTES(J),int64))*1099511628211_int64
       end do
    end do
    write(UNIT) H
  end subroutine SNAPSHOT
end module HASH_STATE
"""

DRIVER = """\
program CHECK_INITRE
  use HASH_STATE, only: OFFSETS, SIZES, SNAPSHOT
  use iso_fortran_env, only: int64
  use VARIANT_SELECTION_MOD, only: FVS_SELECT_VARIANT
  use FVS_CONTROL_MOD, only: fvsSetCmdLine, fvsRestart
  use CMDLINE_MOD, only: fvsGetRtnCode
  use CONTRL_MOD, only: ICL1,LSTART,LFLAG,ICYC
  use INITRE_FAMILY_MOD, only: INITRE_FAMILY
  use INITRE_BC_MOD, only: INITRE_BC
  use INITRE_ON_MOD, only: INITRE_ON
  use INITRE_VBASE_MOD, only: INITRE_VBASE
  implicit none
  character(len=2) :: VARIANT
  character(len=3) :: WHICH
  character(len=1000) :: TABLE
  character(len=*), parameter :: COMMAND = '--keywordfile=probe.key'
  integer :: STATUS,RESTART,UNIT,N,I
  integer(int64) :: BASE
  call get_command_argument(1,VARIANT)
  call get_command_argument(2,WHICH)
  call get_command_argument(3,TABLE)
  open(newunit=UNIT,file=TABLE,status='old')
  read(UNIT,*) N
  allocate(OFFSETS(N),SIZES(N))
  read(UNIT,*) (OFFSETS(I),SIZES(I),I = 1,N)
  close(UNIT)
  BASE = loc(ICYC)
  call FVS_SELECT_VARIANT(VARIANT,STATUS)
  if (STATUS /= 0) error stop 'select'
  call fvsSetCmdLine(COMMAND,len(COMMAND),STATUS)
  if (STATUS /= 0) error stop 'cmdline'
  call fvsRestart(RESTART)
  call fvsGetRtnCode(STATUS)
  if (STATUS /= 0 .or. RESTART /= 0) error stop 'initial call'
  open(newunit=UNIT,file='probe.state',status='replace',access='stream',form='unformatted')
  do I = 1,10
     ICL1 = 0
     LSTART = .true.
     LFLAG = .true.
     ICYC = 0
     if (WHICH == 'new') then
        call INITRE_FAMILY()
     else
        select case(VARIANT)
        case('BC')
           call INITRE_BC()
        case('ON')
           call INITRE_ON()
        case default
           call INITRE_VBASE()
        end select
     end if
     call fvsGetRtnCode(STATUS)
     write(UNIT) int(STATUS,int64)
     call SNAPSHOT(UNIT,BASE)
     if (STATUS /= 0) exit
  end do
  if (STATUS == 0) error stop 'keyword file did not end'
  close(UNIT)
end program
"""


# ------------------------------------------------------------- reachability

# Lines no keyword file can reach in any variant, by the statement label that
# owns them (up to the next option) or by the statement itself.
UNREACHABLE = {
    "20": "KEYRDR returns 0, 2, 3 or a PARMS field, never 1",
    "4000": "KEYRDR upper-cases the name, so it cannot equal xSALVAGE",
    "11800": "FNDKEY stops at the first blank table entry, 114",
    "12000": "FNDKEY stops at the first blank table entry, 114",
}
UNREACHABLE_STATEMENTS = {
    ("100", "jrecnt=irecnt"): "only after NOECHO, whose record count PROCESS always exceeds",
}
# BC and ON only: BC's GRINIT and ON's SITSET set species 3, and SITECODE
# replaces only a zero or stores a valid species. The two statements for a
# stand without a site species never run there. U.S. decks run them.
METRIC_UNREACHABLE = {"stndsi=0.", "write(jostnd,213)isisp"}


def split_comment(line: str) -> str:
    """The code before a trailing comment."""
    quote = ""
    for i, char in enumerate(line):
        if quote:
            quote = "" if char == quote else quote
        elif char in "'\"":
            quote = char
        elif char == "!":
            return line[:i].rstrip()
    return line.rstrip()


def statements(path: Path):
    """(first line, last line, label, text in lower case without blanks) for each statement."""
    start, parts = None, []
    for number, line in enumerate(path.read_text().splitlines(), 1):
        code = split_comment(line).strip()
        if not code or code.startswith("#"):
            continue
        start = start or number
        parts.append(code.strip("&"))
        if code.endswith("&"):
            continue
        label, text = re.fullmatch(r"(?:(\d+)\s+)?(.*)", "".join(parts)).groups()
        yield start, number, label or "", re.sub(r"\s+", "", text).lower()
        start, parts = None, []


def split_top(text: str, separator: str) -> list[str]:
    """Split at a separator outside parentheses."""
    parts, depth, begin = [], 0, 0
    for i, char in enumerate(text):
        depth += (char == "(") - (char == ")")
        if depth == 0 and text.startswith(separator, i):
            parts.append(text[begin:i])
            begin = i + len(separator)
    return [*parts, text[begin:]]


def decide(condition: str, schema: str, variant: str) -> bool | None:
    """Evaluate the variant tests in a condition; None when the input decides."""
    for separator, winner in ((".or.", True), (".and.", False)):
        parts = split_top(condition, separator)
        if len(parts) > 1:
            values = [decide(part, schema, variant) for part in parts]
            return winner if winner in values else None if None in values else not winner
    if condition.startswith("(") and condition.endswith(")"):
        return decide(condition[1:-1], schema, variant)
    if match := re.fullmatch(r"varacd\.(eq|ne)\.'(\w\w)'", condition):
        return (variant == match[2].upper()) == (match[1] == "eq")
    if match := re.fullmatch(r"schema_(\w\w)==schema", condition):
        return schema == match[1].upper()
    if match := re.fullmatch(r"itopd8\.(gt|le)\.0\.?", condition):
        return match[1] == "le"  # 1 only for SN, which never uses the metric readers
    return None


def unreachable(path: Path, callers: set[tuple[str, str]]) -> dict[int, str]:
    """Line -> reason for code that no (schema, variant) caller reaches."""
    rows = list(statements(path))
    first = next(i for i, row in enumerate(rows) if row[3] == "lkecho=.true.")
    last = next(i for i, row in enumerate(rows[first:], first) if row[3].startswith("endsubroutine"))
    options = {number for *_, text in rows[first:last] if text.startswith("goto(")
               for number in re.findall(r"\d+", text.rsplit(",", 1)[0])}
    metric = not any(schema == "US" for schema, _ in callers)
    dead, stack, live, region, previous, option = {}, [], set(callers), "", "", ""
    cause = "another variant"

    for start, end, label, text in rows[first:last]:
        if label in options or label in UNREACHABLE or region == "20" and label:
            # An option starts outside every block, with any caller.
            assert not stack, (path, start)
            live, region, option = set(callers), label if label in UNREACHABLE else "", label
        why, body_only = cause if not live else "", False
        test = re.match(r"(?:else)?if(?=\()", text)
        if text == "endif" or text == "endselect":
            frame, cause = stack.pop(), "another variant"
            live = set(frame["outer"])
            if frame.get("lone") and previous.startswith("goto"):
                live -= frame["true"]  # the block always leaves
            why = ""
        elif text.startswith("selectcase("):
            stack.append({"on": text[11:-1], "outer": set(live), "left": set(live)})
            live = set()
        elif text.startswith("case(") or text == "casedefault":
            frame, why = stack[-1], ""
            if frame["on"] not in ("schema", "varacd"):
                live = set(frame["outer"])
            elif text == "casedefault":
                live = set(frame["left"])
            else:
                names = {name.upper() for name in re.findall(r"(?<=schema_)\w\w|(?<=')\w\w(?=')", text)}
                live = {caller for caller in frame["outer"] if caller[frame["on"] == "varacd"] in names}
                frame["left"] -= live
        elif text == "else":
            frame, why, cause = stack[-1], "", "another variant"
            frame["lone"] = False
            live = set(frame["left"])
        elif test:
            condition, body = re.fullmatch(r"\((.*)\)(then)", text[test.end():]).groups() \
                if text.endswith(")then") else (text[test.end():], "")
            if not body:  # one statement: its condition ends at the matching parenthesis
                depth = 0
                for i, char in enumerate(condition):
                    depth += (char == "(") - (char == ")")
                    if not depth:
                        condition = condition[1:i]
                        break
                # gcov counts the test's line, so only a continued body is skipped.
                if live and all(decide(condition, *caller) is False for caller in live):
                    why, body_only = "another variant", True
            else:
                if text.startswith("if"):
                    stack.append({"on": "if", "outer": set(live), "left": set(live), "lone": True, "seen": set()})
                else:
                    stack[-1]["lone"] = False
                frame = stack[-1]
                why = "" if frame["left"] else "another variant"
                answers = {caller: decide(condition, *caller) for caller in frame["left"]}
                live = {caller for caller, answer in answers.items() if answer is not False}
                frame["true"] = {caller for caller, answer in answers.items() if answer}
                frame["left"] -= frame["true"]
                cause = "another variant"
                if condition in frame["seen"]:
                    live, cause = set(), "repeats an earlier branch's test"
                frame["seen"].add(condition)
        elif not why and (option, text) in UNREACHABLE_STATEMENTS:
            why = UNREACHABLE_STATEMENTS[option, text]
        elif not why and metric and text in METRIC_UNREACHABLE:
            why = "BC and ON always have a site species"
        why = UNREACHABLE[region] if region else why
        if why:
            dead.update(dict.fromkeys(range(start + body_only, end + 1), why))
        previous = text
    assert not stack, path
    return dead


PAD = "NUMBER = NUMBER"


def padded(text: str) -> str:
    """End each CASE body with a no-op on its own line.

    gcov credits the code after END SELECT to the last line of a CASE body,
    so a statement there can look as if it ran. The no-op takes that count.
    """
    head, start, body = text.partition("    LKECHO = .true.\n")
    assert start
    lines = []
    for line in body.splitlines():
        code = line.strip().lower()
        opened = next((row.strip().lower() for row in reversed(lines) if row.strip() and row.strip()[0] != "!"), "")
        if code == "end select" or re.match(r"case\b", code) and not opened.startswith("select case"):
            lines.append(PAD)
        lines.append(line)
    return head + start + "\n".join(lines) + "\n"


def reconcile(build: Path, sources: dict[Path, set]) -> list[str]:
    """Compare gcov's line counts with the reachability of each reader."""
    problems = []
    for source, callers in sources.items():
        subprocess.run([gcov_command(), "-o", str(build), str(source)], cwd=build, check=True, stdout=subprocess.DEVNULL)
        dead, ran, skipped, pads = unreachable(source, callers), 0, {}, 0
        for row in (build / (source.name + ".gcov")).read_text().splitlines():
            count, number, code = row.split(":", 2)
            count, number = count.strip(), int(number)
            pads += code == PAD
            where = f"{source.name}:{number - pads}"  # the line in the unpadded source
            # A SELECT that never ran shows in its cases; gcov does not count
            # the line of a character SELECT reliably.
            if count == "-" or not number or code == PAD or code.strip().startswith("select case"):
                continue
            if count.startswith("#"):
                if number in dead:
                    skipped[dead[number]] = skipped.get(dead[number], 0) + 1
                else:
                    problems.append(f"{where}: not run: {code.strip()}")
            else:
                ran += 1
                if number in dead:
                    problems.append(f"{where}: ran, but listed as unreachable ({dead[number]})")
        print(f"  {source.name}: {ran} lines ran, {sum(skipped.values())} cannot", flush=True)
        for reason, lines in sorted(skipped.items(), key=lambda item: -item[1]):
            print(f"    {lines:4d} {reason}")
    return problems


# -------------------------------------------------------------------- cases

def symbol_table(library: Path, path: Path) -> list[str]:
    """Write each data symbol's offset from ICYC and size; return the names."""
    symbols = owner_symbols(library)
    anchor = symbols[ANCHOR][0]
    items = sorted((address, name) for name, (address, _, data) in symbols.items() if data)
    rows = [(name, address - anchor, after - address)
            for (address, name), (after, _) in zip(items, items[1:]) if after > address]
    path.write_text(f"{len(rows)}\n" + "".join(f"{offset} {size}\n" for _, offset, size in rows))
    return [name for name, _, _ in rows]


def run(exe: Path, library: Path, table: Path, case: Path, variant: str, version: str, deck: str, extra: dict):
    case.mkdir(parents=True)
    if sys.platform == "darwin" and not (case.parent / "FVS.so").exists():
        # The Make library has a relative installation name.
        (case.parent / "FVS.so").symlink_to(library)
    (case / "probe.key").write_text(deck)
    for name, content in extra.items():
        (case / name).write_text(content)
    result = subprocess.run([str(exe), variant, version, str(table)], cwd=case, capture_output=True, timeout=120)
    state = case / "probe.state"
    words = array("q", state.read_bytes()) if state.exists() and result.returncode == 0 else array("q")
    skip = {"probe.key", "probe.state", *extra}
    return result, words, [p.name for p in case.iterdir() if p.is_file() and p.name not in skip]


def compare_case(name: str, variant: str, launch, case: Path, names: list[str], stable: list[int], deck: str,
                 setting: str):
    extra = files(name)
    (a, old, old_files), (b, new, new_files) = (launch(case / version, variant, version, deck, extra)
                                                for version in ("old", "new"))
    title = f"{variant} {name}"
    expected = abort(name, variant, setting)
    if expected:
        if not a.returncode or a.returncode != b.returncode or \
                any(expected[1] not in r.stderr.decode(errors="replace") for r in (a, b)):
            return f"{title}: exits {a.returncode} and {b.returncode} without the expected {expected[0]} error"
    elif a.returncode or b.returncode:
        return f"{title}: exits {a.returncode} and {b.returncode}\n{b.stderr.decode(errors='replace')}"
    width = len(names) + 1
    if len(old) != len(new):
        return f"{title}: {len(old) // width} reader calls in the original, {len(new) // width} now"
    for at in range(0, len(old), width):
        if old[at] != new[at]:
            return f"{title}: call {at // width + 1} returned {old[at]} in the original, {new[at]} now"
        changed = [names[i] for i in stable if old[at + 1 + i] != new[at + 1 + i]]
        if changed:
            return f"{title}: call {at // width + 1} changed {', '.join(changed[:8])}"
    compared = compare_directories(case / "old", case / "new", old_files, new_files)
    return None if compared["equal"] else f"{title}: output differs: {compared['errors']}"


def check(bin_dir: Path, packets: list[str], settings: list[str], variants: list[str]) -> None:
    source, revision = FAMILIES["INITRE"]
    family = ROOT / source
    tables = provenance("INITRE", source)
    served = {tag: set(names) for tag, _, names in tables}
    everyone = sorted(v for names in served.values() for v in names)
    selected = [v for v in everyone if not variants or v in variants]
    extents = (ROOT / "base/native_extents_mod.f90").read_text()
    limits = {v: int(n) for v, n in re.findall(r"MAXSP_(\w\w) = (\d+)", extents)}
    library = bin_dir / ("FVS.dll" if sys.platform == "win32" else "FVS.so")

    with tempfile.TemporaryDirectory(prefix="mfvs-initre-") as directory:
        work = Path(directory).resolve()
        (work / "hash_state.f90").write_text(HASH)
        (work / "driver.f90").write_text(DRIVER)
        originals = {}
        for tag, path, names in tables:
            original = work / Path(path).name
            original.write_text(git_show(revision, path))
            schema = next((v for v in ("BC", "ON") if v in names), "US")
            originals[original] = {(schema, v) for v in names}
        readers = {family: set().union(*originals.values()), **originals}
        table = work / "symbols.txt"
        names = symbol_table(library, table)

        for setting in settings:
            build = work / setting
            build.mkdir()
            sources = readers
            if setting == "gcov":
                sources = {}
                for path, callers in readers.items():
                    copy = build / path.name
                    copy.write_text(padded(path.read_text()))
                    sources[copy] = callers
            if sys.platform == "darwin":
                (build / "FVS.so").symlink_to(library)
            command = ["gfortran", "-g", "-w", "-cpp", f"-I{ROOT / 'common'}", f"-I{bin_dir / 'FVS_buildDir'}",
                       f"-J{build}", f"-I{build}"]
            objects = []
            for path in (work / "hash_state.f90", *sources, work / "driver.f90"):
                flags = FLAGS[setting] if path in sources else [f for f in FLAGS[setting] if f != "--coverage"]
                if path.stem == "hash_state":
                    flags = ["-O2", "-fwrapv"]
                objects.append(str(build / (path.stem + ".o")))
                subprocess.run([*command, *flags, "-c", str(path), "-o", objects[-1]], cwd=build, check=True)
            exe = build / "probe"
            subprocess.run([*command, *FLAGS[setting], *objects, str(library), "-o", str(exe)], cwd=build, check=True)

            def launch(case, variant, version, deck, extra):
                return run(exe, library, table, case, variant, version, deck, extra)

            repeats = [launch(build / "repeat" / str(n), "IE", "old", "NOTREES\nPROCESS\nSTOP\n", {})[1]
                       for n in range(CALIBRATIONS)]
            if not repeats[0]:
                raise SystemExit("the original reader failed its calibration run")
            width = len(names) + 1
            stable = [i for i, name in enumerate(names)
                      if not UNSTABLE.search(name) and (re.match(r"__\w+_MOD_|[a-z_0-9]+\.\d+$|equiv", name))
                      and all(r[at + 1 + i] == repeats[0][at + 1 + i] for r in repeats
                              for at in range(0, len(r), width))]
            for path in build.glob("*.gcda"):
                path.unlink()
            cases = [(name, variant, deck) for variant in selected
                     for name, deck in decks(variant, limits[variant], packets).items()]

            def compare(job):
                name, variant, deck = job
                return compare_case(name, variant, launch, build / variant / name.replace("/", "_"), names, stable, deck,
                                    setting)

            with ThreadPoolExecutor(8) as pool:
                errors = [error for error in pool.map(compare, cases) if error]
            if errors:
                raise SystemExit("\n".join(errors[:40] + [f"{len(errors)} of {len(cases)} INITRE {setting} cases failed"]))
            print(f"PASS INITRE {setting}: {len(cases)} cases, {len(stable)} storage symbols after every call", flush=True)
            if setting == "gcov" and len(packets) == len(PACKETS) and selected == everyone:
                problems = reconcile(build, sources)
                if problems:
                    raise SystemExit("\n".join(problems))
                print("PASS INITRE gcov: every reachable line ran in all four readers")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("build_bin", type=Path, help="GNU Make bin directory with FVS.so and FVS_buildDir")
    parser.add_argument("--packet", choices=list(PACKETS), action="append", help="run only this packet (repeatable)")
    parser.add_argument("--setting", choices=list(FLAGS), action="append", help="use only this build (repeatable)")
    parser.add_argument("--variants", nargs="*", type=str.upper, default=[], help="restrict the defaults")
    args = parser.parse_args()
    check(args.build_bin.resolve(), args.packet or list(PACKETS), args.setting or list(FLAGS), args.variants)


if __name__ == "__main__":
    main()
